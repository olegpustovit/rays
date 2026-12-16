//! World tracing checks unbiased CDF/MIS sampling, lower variance, miss backgrounds and hittable rectangle lights. Sixteen samples per render amortize GPU round trips without changing sample count.
use crate::common;
use common::pt::{self, get, mean_red, pixels, rgb, rmse};
use rays::world as w;
use rays_math::vec3;
use rays_pathtracer::rays_pathtracer as p;

const SPP: i64 = 16;

fn v3(x: f64, y: f64, z: f64) -> vec3::T {
    vec3::create(x, y, z)
}

fn white() -> w::Rgb {
    w::rgb(1., 1., 1.)
}

fn gradient(c: w::Rgb) -> w::Layer {
    w::Layer::Gradient { zenith: c, horizon: c, nadir: c, sharpness: 1. }
}

fn world(background: w::Background, sun: (f64, f64), layers: Vec<w::Layer>) -> w::Baked {
    let mut definition = w::default();
    definition.layers = layers.into_iter().map(|layer| w::Entry { name: "layer".to_string(), layer, visible: true }).collect();
    definition.background = background;
    definition.exposure = 0.;
    definition.sun = w::SunMode::Manual(sun.0, sun.1);
    w::bake(Some(1), None, 64, 32, &definition).expect("bake")
}

fn environment_world(layers: Vec<w::Layer>) -> w::Baked {
    world(w::Background::Environment, (0., 1.), layers)
}

fn black_dome() -> p::Environment {
    p::Environment { sky: rgb(0., 0., 0.), ground: rgb(0., 0., 0.), panels: vec![] }
}

/// A lone analytic sphere: convex, so every path is direct light and the indirect firefly clamp never
/// applies.
fn scene(material: p::Material, lights: Vec<p::Light>) -> p::Scene {
    p::Scene {
        objects: vec![],
        strands: vec![],
        spheres: vec![p::Sphere { center: v3(0., 0., 0.), radius: 1., sphere_material: material }],
        environment: black_dome(),
        lights,
    }
}

fn matte() -> p::Scene {
    scene(p::material(Some(1.), None, None, None, rgb(0.8, 0.8, 0.8)), vec![])
}

fn create(bsdf_only: bool, scene: &p::Scene) -> p::PathTracer {
    get(p::create(&p::CreateOptions { spp: Some(SPP), bsdf_only: Some(bsdf_only), ..Default::default() }, 32, 32, scene))
}

/// Keep all corner rays inside the sphere's projected disc for the furnace.
fn camera(fov: f64) -> rays::camera::Camera {
    rays::camera::perspective(Some(fov), None, None, v3(0., 0., 6.), v3(0., 0., 0.)).unwrap()
}

/// `samples` samples per pixel of `baked` (after two settling frames).
fn capture(tracer: &mut p::PathTracer, camera: &rays::camera::Camera, baked: &w::Baked, samples: i64) -> Vec<u8> {
    let started = std::time::Instant::now();
    get(p::set_world(tracer, Some(baked)));
    pt::frames(tracer, camera, 2);
    p::reset(tracer);
    let frames = (samples + SPP - 1) / SPP;
    pt::frames(tracer, camera, frames);
    assert_eq!(p::samples(tracer), frames * SPP);
    let out = pixels(tracer);
    assert_eq!(out.len(), 32 * 32 * 4);
    if std::env::var_os("RAYS_PT_TIME").is_some() {
        eprintln!("capture {samples} samples: {:.2}s", started.elapsed().as_secs_f64());
    }
    out
}

/// The resolve's ACES fit and 2.2 gamma, for an exact background check.
fn resolved(x: f64) -> u8 {
    let c = rays_math::color::aces(x);
    ((c.max(0.).min(1.)).powf(1. / 2.2) * 255. + 0.5) as u8
}

fn furnace_mis() {
    if !common::gpu() {
        return;
    }
    let baseline = pt::live_handles();
    let matte = matte();
    let mut tracer = create(false, &matte);
    let mut bsdf = create(true, &matte);
    let cam = camera(0.2);
    let furnace = environment_world(vec![gradient(white())]);
    let uniform = capture(&mut tracer, &cam, &furnace, 256);
    let furnace_mean = mean_red(&uniform);
    assert!((furnace_mean - 224.).abs() < 2., "furnace mean {furnace_mean}");
    for (i, v) in uniform.iter().enumerate() {
        if i % 4 == 3 {
            assert_eq!(*v, 255);
        }
    }
    // The camera sees the +Z side of the sphere. Put the sun and bright spot on that side so
    // low-sample BSDF-only rays can miss the concentrated illumination.
    let front = std::f64::consts::PI;
    let peaked = world(
        w::Background::Environment,
        (front, 0.45),
        vec![
            gradient(w::rgb(0.02, 0.02, 0.02)),
            w::Layer::Shape { shape: w::Shape::Circle, azimuth: front + 0.5, elevation: 0.5, width: 0.4, height: 0.4, softness: 0.05, color: white(), intensity: 8., emit: w::Emit::Dome },
            w::Layer::Sun { angular_radius: 0.18, intensity: 10., tint: white() },
        ],
    );
    let reference = capture(&mut tracer, &cam, &peaked, 4096);
    let bsdf_reference = capture(&mut bsdf, &cam, &peaked, 4096);
    let difference = (mean_red(&reference) - mean_red(&bsdf_reference)).abs();
    assert!(mean_red(&reference) > 0. && difference < 1.5, "converged mean difference {difference}");
    let converged_error = rmse(&reference, &bsdf_reference);
    assert!(converged_error < 4., "converged RMSE {converged_error}");
    let mis_short = capture(&mut tracer, &cam, &peaked, 16);
    let bsdf_short = capture(&mut bsdf, &cam, &peaked, 16);
    let (mis_error, bsdf_error) = (rmse(&mis_short, &reference), rmse(&bsdf_short, &reference));
    println!("furnace {furnace_mean:.2} diff {difference:.3} mis {mis_error:.3} bsdf {bsdf_error:.3}");
    assert!(mis_error < bsdf_error);
    println!("World: furnace {furnace_mean:.2}, converged mean difference {difference:.3}, 16-spp RMSE MIS {mis_error:.3} BSDF {bsdf_error:.3}");
    p::destroy(&mut bsdf);
    p::destroy(&mut tracer);
    drop(bsdf);
    drop(tracer);
    assert_eq!(pt::live_handles(), baseline);
}

fn backgrounds() {
    if !common::gpu() {
        return;
    }
    let baseline = pt::live_handles();
    let mut tracer = create(false, &matte());
    let miss_camera = rays::camera::perspective(Some(0.3), None, None, v3(0., 0., 6.), v3(0., 0., 7.)).unwrap();
    let background = w::rgb(0.2, 0.4, 0.6);
    let colored = capture(&mut tracer, &miss_camera, &world(w::Background::Color(background), (0., 1.), vec![gradient(white())]), 32);
    let expected = [resolved(background.r), resolved(background.g), resolved(background.b), 255];
    for (i, v) in colored.iter().enumerate() {
        assert_eq!(*v, expected[i % 4], "colored background byte {i}");
    }
    let transparent = capture(&mut tracer, &miss_camera, &world(w::Background::Transparent, (0., 1.), vec![gradient(white())]), 32);
    assert!(transparent.iter().all(|v| *v == 0));
    // With the sphere in view only the miss pixels are background: a corner is the colour or alpha 0, the
    // centre an opaque hit.
    let wide = camera(0.6);
    let center = (16 * 32 + 16) * 4;
    let over = capture(&mut tracer, &wide, &world(w::Background::Color(background), (0., 1.), vec![gradient(white())]), 32);
    for channel in 0..4 {
        assert_eq!(over[channel], expected[channel]);
    }
    assert!(over[center + 3] == 255 && over[center..center + 3] != over[0..3]);
    let cut = capture(&mut tracer, &wide, &world(w::Background::Transparent, (0., 1.), vec![gradient(white())]), 32);
    assert!(cut[3] == 0 && cut[center + 3] == 255);
    p::destroy(&mut tracer);
    drop(tracer);
    assert_eq!(pt::live_handles(), baseline);
}

fn mirror() {
    if !common::gpu() {
        return;
    }
    let baseline = pt::live_handles();
    let matte = matte();
    let mut tracer = create(false, &matte);
    let mut bsdf = create(true, &matte);
    let mirror = scene(p::material(Some(0.005), Some(1.), None, None, rgb(0.8, 0.8, 0.8)), vec![p::rect_light(4., (6., 6.), v3(0., 0., 0.), v3(0., 0., 8.))]);
    let geometry = get(p::mesh(Some(&mirror.spheres), None, &[]));
    get(p::replace_mesh(&mut tracer, &geometry));
    get(p::replace_mesh(&mut bsdf, &geometry));
    get(p::set_lights(&mut tracer, &mirror.lights));
    get(p::set_lights(&mut bsdf, &mirror.lights));
    let dark = environment_world(vec![gradient(w::rgb(0., 0., 0.))]);
    let cam = camera(0.2);
    let reflected = capture(&mut bsdf, &cam, &dark, 1024);
    let sampled = capture(&mut tracer, &cam, &dark, 1024);
    let center = (16 * 32 + 16) * 4;
    assert!(reflected[center] > 200);
    assert!((mean_red(&reflected) - mean_red(&sampled)).abs() < 2.);
    p::destroy(&mut bsdf);
    p::destroy(&mut tracer);
    drop(bsdf);
    drop(tracer);
    assert_eq!(pt::live_handles(), baseline);
    println!("pathtracer World: reflected rect and teardown checked");
}

fn offline_sample_limits_preserve_camera_emission_and_quiet_surface_energy() {
    if !common::gpu() {
        return;
    }
    let camera = camera(0.55);
    let background = w::rgb(0.12, 0.24, 0.48);
    let baked = world(w::Background::Color(background), (0., 1.), vec![gradient(w::rgb(0., 0., 0.))]);
    let area = |strength| p::rect_light(strength, (6., 6.), v3(0., 0., 0.), v3(0., 0., 8.));
    let input = scene(p::material(Some(0.85), None, None, None, rgb(0.7, 0.5, 0.3)), vec![area(90.)]);
    let bounds = p::OfflineTransport {
        sample_limit: 0.2,
        indirect_limit: 0.1,
        secondary_roughness: 0.25,
        ..Default::default()
    };
    let options = p::CreateOptions { bounces: Some(2), ..Default::default() };
    let mut regular = get(p::create(&options, 12, 12, &input));
    let mut limited = get(p::create(&p::CreateOptions { offline_transport: bounds, ..options }, 12, 12, &input));
    let film = |tracer: &mut p::PathTracer| {
        get(p::enable_checkpoints(tracer));
        p::reset(tracer);
        let mut scheduler = p::OfflineScheduler::new(std::time::Duration::from_millis(60));
        for _ in 0..2 {
            get(p::render_offline(tracer, &camera, &mut scheduler));
        }
        get(p::checkpoint(tracer)).chunks_exact(16).map(|p| {
            let word = |offset| f32::from_le_bytes(p[offset..offset+4].try_into().unwrap()) / 2.;
            [word(0), word(4), word(8)]
        }).collect::<Vec<_>>()
    };
    for tracer in [&mut regular, &mut limited] {
        get(p::set_world(tracer, Some(&baked)));
    }
    let baseline = film(&mut regular);
    let clamped = film(&mut limited);
    let luminance = |p: &[f32; 3]| 0.2126 * p[0] + 0.7152 * p[1] + 0.0722 * p[2];
    let peak = |pixels: &[[f32; 3]]| pixels.iter().map(luminance).fold(0., f32::max);
    assert!(peak(&baseline) > 2., "fixture peak {}", peak(&baseline));
    assert!(peak(&clamped) <= luminance(&[0.12, 0.24, 0.48]).max(0.2) + 1e-5, "limited peak {}", peak(&clamped));
    assert_eq!(baseline[0], clamped[0]);
    assert!(clamped[0][2] > 0.45, "primary background must bypass the limit");
    for tracer in [&mut regular, &mut limited] {
        get(p::set_lights(tracer, &[area(0.02)]));
    }
    let baseline = film(&mut regular);
    let clamped = film(&mut limited);
    assert!(baseline.iter().any(|p| p[0] > 0.001 && p[0] < 0.08), "quiet lit surface missing");
    let delta = baseline.iter().zip(clamped).map(|(a, b)| (luminance(a) - luminance(&b)).abs()).fold(0., f32::max);
    assert!(delta < 1e-5, "a quiet reflected sample shifted by {delta}");
    p::destroy(&mut regular);
    p::destroy(&mut limited);
}

fn offline_power_sampling_preserves_rect_lighting_energy() {
    if !common::gpu() {
        return;
    }
    let camera = camera(0.28);
    let black = environment_world(vec![gradient(w::rgb(0., 0., 0.))]);
    let input = scene(p::material(Some(0.27), None, None, None, rgb(0.8, 0.8, 0.8)), vec![
        p::rect_light(0.3, (6., 6.), v3(0., 0., 0.), v3(-3., 1., 7.5)),
        p::rect_light(12., (2., 2.), v3(0., 0., 0.), v3(2., 1., 5.5)),
    ]);
    let mean = |power_weighted_lights| {
        let options = p::CreateOptions {
            spp: Some(64),
            offline_transport: p::OfflineTransport { power_weighted_lights, ..Default::default() },
            ..Default::default()
        };
        let mut tracer = get(p::create(&options, 16, 16, &input));
        get(p::set_world(&mut tracer, Some(&black)));
        get(p::enable_checkpoints(&mut tracer));
        p::reset(&mut tracer);
        pt::frames(&mut tracer, &camera, 4);
        let film = get(p::checkpoint(&mut tracer));
        let out = film.chunks_exact(16).map(|p| f32::from_le_bytes(p[..4].try_into().unwrap())).sum::<f32>()
            / (256. * 16. * 16.);
        p::destroy(&mut tracer);
        out
    };
    let uniform = mean(false);
    let power = mean(true);
    assert!(uniform > 0.1 && (uniform - power).abs() < 0.025 * uniform, "uniform {uniform} vs power {power}");
    println!("rectangle lighting mean, uniform {uniform} vs power {power}");
}

/// Double precision quadrature of the fixture's direct lighting, with the source sphere excluded.
fn bead_shadow_reference() -> f64 {
    let v = v3;
    let eye = v(0., 0., 3.2);
    let lamp = v(2.1, 0.5, 1.6);
    let normal = vec3::normalize(lamp);
    let right = vec3::normalize(vec3::cross(v(0., 1., 0.), normal));
    let up = vec3::cross(normal, right);
    let blockers = [-1., 0., 1.].map(|i| v(0.47, 0.37 * i, 0.29));
    let dot = vec3::dot;
    let hit = |o, d, center, radius| {
        let q = vec3::sub(o, center);
        let b = dot(q, d);
        let delta: f64 = b * b - dot(q, q) + radius * radius;
        if delta >= 0. { -b - delta.sqrt() } else { -1. }
    };
    let mut total = 0.;
    let view = (0.28f64 * 0.5).tan();
    let pi = std::f64::consts::PI;
    let a2 = 0.8f64.powi(4);
    for y in 0..96 {
        for x in 0..96 {
            let nx = view * ((x as f64 + 0.5) / 48. - 1.);
            let ny = view * (1. - (y as f64 + 0.5) / 48.);
            let ray = vec3::normalize(v(nx, ny, -1.));
            let t = hit(eye, ray, vec3::zero(), 0.42);
            if t <= 0. || blockers.iter().any(|c| (0.0..t).contains(&hit(eye, ray, *c, 0.19))) {
                continue;
            }
            let point = vec3::add(eye, vec3::scale(ray, t));
            let n = vec3::normalize(point);
            let outgoing = vec3::scale(ray, -1.);
            let nov = dot(n, outgoing).max(0.0001);
            for ly in 0..6 {
                for lx in 0..6 {
                    let light = vec3::add(lamp, vec3::add(
                        vec3::scale(right, 0.18 * ((lx as f64 + 0.5) / 6. - 0.5)),
                        vec3::scale(up, 0.12 * ((ly as f64 + 0.5) / 6. - 0.5)),
                    ));
                    let to_light = vec3::sub(light, point);
                    let dist2 = dot(to_light, to_light);
                    let d = vec3::scale(to_light, dist2.sqrt().recip());
                    let nol = dot(n, d);
                    if nol <= 0. || blockers.iter().any(|c| (0.0..dist2.sqrt()).contains(&hit(point, d, *c, 0.19))) {
                        continue;
                    }
                    let h = vec3::normalize(vec3::add(d, outgoing));
                    let fr = 0.04 + 0.96 * (1. - dot(outgoing, h).max(0.0001)).powi(5);
                    let density = a2 / (pi * (1. + (a2 - 1.) * dot(n, h).max(0.).powi(2)).powi(2));
                    let smith = 0.5 / (nol * (a2 + (1. - a2) * nov * nov).sqrt()
                        + nov * (a2 + (1. - a2) * nol * nol).sqrt());
                    let brdf = 0.75 * (1. - fr) / pi + fr * density * smith;
                    total += 192. * 0.18 * 0.12 * brdf * nol * dot(normal, d).abs() / dist2;
                }
            }
        }
    }
    total / (96. * 96. * 6. * 6.)
}

fn offline_scale_aware_origins_preserve_submillimetre_shadows() {
    if !common::gpu() {
        return;
    }
    const SAMPLES: i64 = 128;
    let black = environment_world(vec![gradient(w::rgb(0., 0., 0.))]);
    let render = |scale: f64, scale_aware_origins, blockers| {
        let v = |x, y, z| v3(scale * x, scale * y, scale * z);
        let diffuse = p::material(Some(0.8), None, None, None, rgb(0.75, 0.75, 0.75));
        let dark = p::material(Some(0.8), None, None, None, rgb(0., 0., 0.));
        let mut scene = scene(diffuse.clone(), vec![p::rect_light(
            192., (0.18 * scale, 0.12 * scale), v(0., 0., 0.), v(2.1, 0.5, 1.6),
        )]);
        scene.spheres[0].radius = 0.42 * scale;
        if blockers {
            for i in -1..=1 {
                scene.spheres.push(p::Sphere {
                    center: v(0.47, 0.37 * f64::from(i), 0.29),
                    radius: 0.19 * scale,
                    sphere_material: dark.clone(),
                });
            }
        }
        let camera = rays::camera::perspective(Some(0.28), None, None, v(0., 0., 3.2), v(0., 0., 0.)).unwrap();
        let options = p::CreateOptions {
            spp: Some(32),
            bounces: Some(2),
            offline_transport: p::OfflineTransport { scale_aware_origins, ..Default::default() },
            ..Default::default()
        };
        let mut tracer = get(p::create(&options, 16, 16, &scene));
        get(p::set_world(&mut tracer, Some(&black)));
        get(p::enable_checkpoints(&mut tracer));
        p::reset(&mut tracer);
        pt::frames(&mut tracer, &camera, SAMPLES / 32);
        let film = get(p::checkpoint(&mut tracer));
        let mean = film.chunks_exact(16).map(|p| f32::from_le_bytes(p[..4].try_into().unwrap()) as f64)
            .sum::<f64>() / (16. * 16. * SAMPLES as f64);
        p::destroy(&mut tracer);
        mean
    };
    let reference = bead_shadow_reference();
    let tiny = render(0.001, true, true);
    let unoccluded = render(0.001, true, false);
    let old = render(0.001, false, true);
    println!("mean reference {reference:.6}, tiny {tiny:.6}, no blockers {unoccluded:.6}, legacy {old:.6}");
    assert!(reference > 0.015, "a dark render could hide self intersections");
    assert!((tiny - reference).abs() < 0.02 * reference, "moving the scale changed the shadowed mean");
    assert!(tiny < 0.8 * unoccluded, "the beads must block the light");
    assert!((old - reference).abs() > 0.10 * reference, "the fixture must expose the fixed-offset error");
}

fn terminal_nee_mean(offline: bool, power_weighted_lights: bool) -> f32 {
    let camera = camera(0.26);
    let dark = environment_world(vec![gradient(w::rgb(0., 0., 0.))]);
    let input = scene(p::material(Some(0.22), Some(0.4), None, None, rgb(0.8, 0.8, 0.8)), vec![
        p::rect_light(0.5, (4., 4.), v3(0., 0., 0.), v3(-3., 1., 7.5)),
        p::rect_light(36., (2., 2.), v3(0., 0., 0.), v3(0.4, 0.6, 8.)),
    ]);
    let options = p::CreateOptions {
        bounces: Some(1),
        spp: Some(64),
        offline,
        offline_transport: p::OfflineTransport {
            power_weighted_lights, scale_aware_origins: true, ..Default::default()
        },
        ..Default::default()
    };
    let mut tracer = get(p::create(&options, 16, 16, &input));
    get(p::set_world(&mut tracer, Some(&dark)));
    get(p::enable_checkpoints(&mut tracer));
    p::reset(&mut tracer);
    pt::frames(&mut tracer, &camera, 4);
    let film = get(p::checkpoint(&mut tracer));
    let mean = film.chunks_exact(16).map(|p| f32::from_le_bytes(p[..4].try_into().unwrap())).sum::<f32>()
        / (256. * 16. * 16.);
    p::destroy(&mut tracer);
    mean
}

fn depth_limited_nee_keeps_the_complete_direct_estimate() {
    if !common::gpu() {
        return;
    }
    // The convex sphere's direct light converged to 0.33226 with two bounces at 256 spp.
    // That path includes both MIS strategies, whereas this regression traces only NEE.
    let reference = 0.33226;
    let uniform = terminal_nee_mean(true, false);
    let power = terminal_nee_mean(true, true);
    println!("mean direct reference {reference:.5}, last-bounce uniform {uniform:.5}, power {power:.5}");
    // The percentage caps are deterministic regression tripwires. The Vulkan log from four
    // paired 64-spp blocks gave linear delta SEs of 0.0037750 (uniform vs complete), 0.0042916
    // (power vs complete) and 0.0078760 (power vs uniform). All observed gaps were within one SE.
    // Four SEs would exceed the caps for every pair.
    assert!(reference > 0.2, "the fixture needs a bright direct reflection");
    assert!((uniform - reference).abs() < 0.03 * reference, "uniform last-bounce NEE lost energy");
    assert!((power - reference).abs() < 0.03 * reference, "power-weighted last-bounce NEE lost energy");
    assert!((uniform - power).abs() < 0.025 * reference, "the light PMF changed the one-bounce mean");
}

fn interactive_terminal_light_matches_offline() {
    if !common::gpu() {
        return;
    }
    let uniform = terminal_nee_mean(true, false);
    let interactive = terminal_nee_mean(false, false);
    println!("mean terminal light, offline {uniform:.6}, interactive {interactive:.6}");
    // Both paths use the same camera, origins and draws. The indirect cap has no input at depth one.
    assert!((interactive - uniform).abs() < 0.00001 * 0.33226, "interactive and offline terminal light differ");
}

fn offline_zero_clamp_keeps_bright_indirect_energy() {
    if !common::gpu() {
        return;
    }
    let camera = rays::camera::perspective(Some(0.26), None, None, v3(0., 0.4, 1.7), v3(0., 0., 0.)).unwrap();
    let matte = p::material(Some(1.), None, None, None, rgb(0.95, 0.95, 0.95));
    let input = p::Scene {
        objects: [0., 0.8].map(|y| (common::meshes::box_mesh(v3(0., y, 0.), v3(2.4, 0.01, 2.4)), matte.clone())).to_vec(),
        spheres: vec![], strands: vec![], environment: black_dome(), lights: vec![],
    };
    let mean = |tracer: &mut p::PathTracer, level| {
        let black = w::Background::Color(w::rgb(0., 0., 0.));
        let environment = world(black, (0., 1.), vec![gradient(w::rgb(level, level, level))]);
        get(p::set_world(tracer, Some(&environment)));
        get(p::enable_checkpoints(tracer));
        p::reset(tracer);
        pt::frames(tracer, &camera, 4);
        get(p::checkpoint(tracer)).chunks_exact(16)
            .map(|p| f32::from_le_bytes(p[..4].try_into().unwrap())).sum::<f32>() / (64. * 12. * 12.)
    };
    let options = p::CreateOptions { spp: Some(16), bounces: Some(5), bsdf_only: Some(true), ..Default::default() };
    let options_offline = p::CreateOptions { offline: true, ..options.clone() };
    let mut offline = get(p::create(&options_offline, 12, 12, &input));
    let mut interactive = get(p::create(&options, 12, 12, &input));
    let reference = 32. * mean(&mut offline, 1.);
    let bright = mean(&mut offline, 32.);
    let implicit_limit = mean(&mut interactive, 32.);
    println!("bright indirect: linear reference {reference:.5}, zero clamp {bright:.5}, legacy cap {implicit_limit:.5}");
    assert!(reference > 5., "the fixture must deliver enough indirect light to hit the old cap");
    assert!((bright - reference).abs() < 0.0001 * reference, "a zero clamp changed linear light scaling");
    assert!(implicit_limit < 0.9 * reference, "the fixture must expose the legacy indirect limiter");
    p::destroy(&mut offline);
    p::destroy(&mut interactive);
}

fn independent_pilots_keep_rare_emitter_energy() {
    if !common::gpu() {
        return;
    }
    const WIDTH: i64 = 64;
    const HEIGHT: i64 = 48;
    const PIXELS: usize = (WIDTH * HEIGHT) as usize;
    let fov = 0.4f64;
    let size = 12. * (fov * 0.5).tan() / HEIGHT as f64;
    let bright = p::material(Some(1.), None, Some(rgb(4., 4., 4.)), None, rgb(0., 0., 0.));
    // Most camera samples miss. One small emitter per pixel gives rare hits throughout the film.
    let spheres = (0..HEIGHT).flat_map(|y| (0..WIDTH).map(move |x| (x, y))).map(|(x, y)| p::Sphere {
        center: v3((x as f64 + 0.5 - WIDTH as f64 * 0.5) * size,
                   (HEIGHT as f64 * 0.5 - y as f64 - 0.5) * size, 0.),
        radius: 0.10 * size,
        sphere_material: bright.clone(),
    }).collect();
    let scene = p::Scene { objects: vec![], strands: vec![], spheres, environment: black_dome(), lights: vec![] };
    let baked = world(w::Background::Color(w::rgb(0., 0., 0.)), (0., 1.), vec![gradient(w::rgb(0., 0., 0.))]);
    let camera = camera(fov);
    let render = |allocation, samples| {
        let options = p::CreateOptions { bounces: Some(1), ..Default::default() };
        let mut tracer = get(p::create(&options, WIDTH, HEIGHT, &scene));
        get(p::set_world(&mut tracer, Some(&baked)));
        get(p::enable_checkpoints(&mut tracer));
        if let Some(allocation) = allocation {
            get(p::enable_offline_noise(&mut tracer, Some(allocation)));
        }
        let mut schedule = p::OfflineScheduler::new(std::time::Duration::from_millis(60));
        for _ in 0..samples {
            get(p::render_offline(&mut tracer, &camera, &mut schedule));
        }
        let film = get(p::offline_checkpoint(&mut tracer));
        p::destroy(&mut tracer);
        film
    };
    let uniform = render(None, 144);
    let adaptive = render(Some(p::OfflineAllocation { min_spp: 6, relative_error: 0.21 }), 48);
    let width = 16 * PIXELS;
    let scalar = |film: &[u8], byte| f32::from_le_bytes(film[byte..byte+4].try_into().unwrap()) as f64;
    let film_mean = |film: &[u8]| {
        (0..PIXELS).map(|p| scalar(film, p*16) / scalar(film, p*16+12)).sum::<f64>() / PIXELS as f64
    };
    let uniform_mean = film_mean(&uniform);
    let independent_mean = film_mean(&adaptive);
    let pilots = &adaptive[2*width + 4*PIXELS..];
    let reused_mean = (0..PIXELS).map(|p| {
        (scalar(pilots, p*16) + scalar(pilots, width+p*16))
            / (scalar(pilots, p*16+12) + scalar(pilots, width+p*16+12))
    }).sum::<f64>() / PIXELS as f64;
    let frozen = (0..PIXELS).filter(|p| scalar(&adaptive, 2*width+4*p) > 0.).count();
    println!("mean uniform {uniform_mean:.5}, independent beauty {independent_mean:.5}, reused pilots {reused_mean:.5}, frozen {frozen}/{PIXELS}");
    assert!((0.09..0.17).contains(&uniform_mean), "the rare emitter fixture has unexpected energy");
    assert!(frozen > PIXELS / 2 && frozen < PIXELS, "the rare path fixture must exercise the mask");
    assert!(reused_mean < 0.8 * uniform_mean, "the fixture did not expose early-stopping bias");
    assert!((independent_mean - uniform_mean).abs() < 0.06 * uniform_mean, "stopping dimmed the independent beauty");
}

pub const CASES: &[(&str, fn())] = &[("furnace_mis", furnace_mis), ("backgrounds", backgrounds), ("mirror", mirror),
    ("offline_sample_limits", offline_sample_limits_preserve_camera_emission_and_quiet_surface_energy),
    ("offline_power_sampling", offline_power_sampling_preserves_rect_lighting_energy),
    ("offline_scale_aware_origins", offline_scale_aware_origins_preserve_submillimetre_shadows),
    ("offline_final_bounce_mis", depth_limited_nee_keeps_the_complete_direct_estimate),
    ("interactive_terminal_bounce_mis", interactive_terminal_light_matches_offline),
    ("offline_zero_clamp", offline_zero_clamp_keeps_bright_indirect_energy),

    ("independent_pilots", independent_pilots_keep_rare_emitter_energy),
];
