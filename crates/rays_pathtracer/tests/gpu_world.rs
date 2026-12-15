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

pub const CASES: &[(&str, fn())] = &[("furnace_mis", furnace_mis), ("backgrounds", backgrounds), ("mirror", mirror),
    ("offline_sample_limits", offline_sample_limits_preserve_camera_emission_and_quiet_surface_energy),
    ("offline_power_sampling", offline_power_sampling_preserves_rect_lighting_energy),
];
