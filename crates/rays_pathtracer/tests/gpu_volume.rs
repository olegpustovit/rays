//! Path-traced media and strands on the device against the CPU walker (`cpu_trace`, the same kernel walked in
//! binary64 over a brute-force CPU scene): homogeneous transmission, white furnace, rect-light shadow,
//! temperature emission, a scattering smoke sphere over a floor, determinism and strands. The CPU walker's own
//! analytic agreement is asserted where the answer is closed-form; the device must then match the walker's
//! 8-bit film (ACES, as the resolve) within the stated bounds.
use crate::common;
use common::meshes;
use common::pt::{self, get, rgb};
use common::walker;
use rays_math::vec3;
use rays_pathtracer::rays_pathtracer as p;
use std::sync::Arc;

struct Run {
    accum: Vec<f64>,
    film: Vec<u8>,
    different: usize,
}

fn environment(sky: [f64; 3], ground: [f64; 3]) -> p::Environment {
    p::Environment { sky: rgb(sky[0], sky[1], sky[2]), ground: rgb(ground[0], ground[1], ground[2]), panels: vec![] }
}

fn scene(objects: Vec<(rays::mesh::Mesh, p::Material)>, strands: Vec<p::Strand>, environment: p::Environment, lights: Vec<p::Light>) -> p::Scene {
    p::Scene { objects, spheres: vec![], strands, environment, lights }
}

/// A box far below every view, for scenes that should see only the medium.
fn hidden() -> (rays::mesh::Mesh, p::Material) {
    (meshes::box_mesh(vec3::create(0., -500., 0.), vec3::create(0.1, 0.1, 0.1)), pt::material(rgb(0.5, 0.5, 0.5)))
}

fn register(objects: &[(rays::mesh::Mesh, p::Material)], strands: &[p::Strand]) {
    let triangles = objects.iter().flat_map(|(m, _)| walker::triangles(m)).collect();
    let capsules = strands
        .iter()
        .flat_map(|s| s.points.windows(2).map(|w| ([w[0].x, w[0].y, w[0].z], [w[1].x, w[1].y, w[1].z], s.thickness * 0.5)).collect::<Vec<_>>())
        .collect();
    walker::register(triangles, capsules);
}

/// `frames` accumulation frames of `spp` samples on the device and on the CPU walker, from the same reset.
fn run(label: &str, s: &p::Scene, volume: Option<&p::Volume>, camera: &rays::camera::Camera, (w, h): (i64, i64), spp: i64, bounces: i64, frames: usize) -> Run {
    register(&s.objects, &s.strands);
    let mut t = get(p::create(&p::CreateOptions { spp: Some(spp), bounces: Some(bounces), ..Default::default() }, w, h, s));
    t.bands = 1;
    get(p::set_volume(&mut t, volume));
    p::reset(&mut t);
    let mut accum = vec![0.; (4 * w * h) as usize];
    for _ in 0..frames {
        accum = get(p::private::cpu_trace(&mut t, camera, &accum));
        get(p::render(&mut t, camera));
        get(p::flush(&mut t));
    }
    assert_eq!(p::samples(&t), spp * frames as i64);
    let film = pt::pixels(&t);
    p::destroy(&mut t);
    let (different, rmse, worst) = walker::compare(&accum, &film, (w * h) as usize);
    if std::env::var_os("PT_DIFF_MAP").is_some() {
        println!("{}", walker::diff_map(&accum, &film, w as usize, h as usize));
    }
    println!("{label}: {w}x{h}, {frames} frames x {spp} spp, {different} of {} channels differ, RMSE {rmse:.3e}, worst {worst} / 255", w * h * 3);
    Run { accum, film, different }
}

/// The film's mean radiance in a channel: every pixel accumulates the same sample count.
fn mean(accum: &[f64], channel: usize) -> f64 {
    let sum = |c: usize| accum.chunks_exact(4).map(|p| p[c]).sum::<f64>();
    sum(channel) / sum(3)
}

/// The device follows the walker sample for sample, but a float32 decision may flip a path where binary64
/// does not (a collision at a brick wall, an acceptance at the density ratio, a grazing hit): at most
/// `fraction` of the channels may differ. Over the film the two must agree statistically: per channel the
/// mean 8-bit difference is within four standard errors of the per-pixel differences plus half a step.
fn assert_parity(r: &Run, fraction: f64) {
    let channels = r.film.len() / 4 * 3;
    assert!((r.different as f64) <= fraction * channels as f64, "{} of {channels} channels differ", r.different);
    let aces = |x: f64| ((x * (2.51 * x + 0.03) / (x * (2.43 * x + 0.59) + 0.14)).clamp(0., 1.).powf(1. / 2.2) * 255.).round();
    let n = (r.film.len() / 4) as f64;
    for c in 0..3 {
        let d: Vec<f64> = r.film.chunks_exact(4).zip(r.accum.chunks_exact(4)).map(|(p, a)| p[c] as f64 - aces(a[c] / a[3].max(1.))).collect();
        let mean = d.iter().sum::<f64>() / n;
        let sd = (d.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / (n - 1.)).sqrt();
        let bound = 4. * sd / n.sqrt() + 0.5;
        println!("parity channel {c}: mean device - walker {mean:.4} / 255, bound {bound:.4}");
        assert!(mean.abs() <= bound, "channel {c}: mean difference {mean} > {bound}");
    }
}

fn uniform(resolution: [usize; 3], origin: [f64; 3], size: [f64; 3], absorption: [f64; 3], scattering: f64) -> p::Volume {
    p::Volume {
        dye: None,
        look: Default::default(),
        resolution,
        origin,
        size,
        density: Arc::new(vec![1.; resolution.iter().product()]),
        absorption,
        scattering: [scattering; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.,
        temperature: None,
    }
}

/// Smoke: the V0 fixture sphere's density (1 inside radius 0.6, a 0.1 linear edge) in a 2-unit box.
pub fn smoke_sphere(n: usize, origin: [f64; 3]) -> p::Volume {
    let mut density = Vec::with_capacity(n * n * n);
    for k in 0..n {
        for j in 0..n {
            for i in 0..n {
                let c = |a: usize| 2. * (a as f64 + 0.5) / n as f64 - 1.;
                let r = (c(i).powi(2) + c(j).powi(2) + c(k).powi(2)).sqrt();
                density.push(((0.65 - r) / 0.1).clamp(0., 1.));
            }
        }
    }
    p::Volume {
        dye: None,
        look: Default::default(),
        resolution: [n; 3],
        origin,
        size: [2.; 3],
        density: Arc::new(density),
        absorption: [0.4, 0.8, 1.6],
        scattering: [3.; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.3,
        temperature: None,
    }
}

fn looking(eye: [f64; 3], target: [f64; 3], fov: f64) -> rays::camera::Camera {
    rays::camera::perspective(Some(fov), None, None, vec3::create(eye[0], eye[1], eye[2]), vec3::create(target[0], target[1], target[2])).unwrap()
}

/// Ratio-tracked absorption through a 2-unit slab against Beer-Lambert per channel.
fn transmission() {
    if !common::gpu() {
        return;
    }
    let absorption = [0.25, 0.6, 1.2];
    let v = uniform([17, 9, 9], [-1., -2., -2.], [2., 5., 5.], absorption, 0.);
    let s = scene(vec![hidden()], vec![], environment([1.; 3], [1.; 3]), vec![]);
    let r = run("transmission", &s, Some(&v), &looking([-3., 0.5, 0.5], [0., 0.5, 0.5], 0.05), (32, 32), 4, 2, 4);
    for (c, sigma) in absorption.into_iter().enumerate() {
        let (got, expected) = (mean(&r.accum, c), (-2. * sigma).exp());
        println!("transmission channel {c}: walker {got:.4} vs Beer-Lambert {expected:.4}");
        assert!((got - expected).abs() < 0.015, "channel {c}: {got} vs {expected}");
    }
    assert_parity(&r, 0.01);
}

/// Two dyes in a uniform slab (0.6 of dye 0, 0.4 of dye 1 per cell, a third dye with none): the walker
/// sees exp(-tau_rgb) of the summed per-voxel absorption and the device's binary16 dye table follows it.
fn dye_transmission() {
    if !common::gpu() {
        return;
    }
    let mut v = uniform([17, 9, 9], [-1., -2., -2.], [2., 5., 5.], [0.1; 3], 0.);
    let cells: usize = v.resolution.iter().product();
    v.dye = Some(p::Dye { grid: Arc::new((0..cells).flat_map(|_| [0.6, 0.4, 0.]).collect()), absorption: [[0.2, 1.0, 1.5], [1.2, 0.3, 0.1], [9.; 3]] });
    let s = scene(vec![hidden()], vec![], environment([1.; 3], [1.; 3]), vec![]);
    let r = run("dye transmission", &s, Some(&v), &looking([-3., 0.5, 0.5], [0., 0.5, 0.5], 0.05), (32, 32), 4, 2, 4);
    for (c, sigma) in [0.1_f64 + 0.6 * 0.2 + 0.4 * 1.2, 0.1 + 0.6 * 1.0 + 0.4 * 0.3, 0.1 + 0.6 * 1.5 + 0.4 * 0.1].into_iter().enumerate() {
        let (got, expected) = (mean(&r.accum, c), (-2. * sigma).exp());
        println!("dye transmission channel {c}: walker {got:.4} vs Beer-Lambert {expected:.4}");
        assert!((got - expected).abs() < 0.015, "channel {c}: {got} vs {expected}");
    }
    assert_parity(&r, 0.01);
}

/// The smoke sphere with two dyes meeting in its middle (dye 0 on -x, dye 1 on +x): scattering stays grey,
/// absorption follows the dye, shadows and NEE included.
fn dye_smoke() {
    if !common::gpu() {
        return;
    }
    let (s, mut v, camera) = smoke_scene();
    let n = v.resolution[0];
    let grid = v.density.iter().enumerate().flat_map(|(i, rho)| {
        let x = (i % n) as f64 / (n - 1) as f64;
        [rho * (1. - x), rho * x, 0.]
    }).collect();
    v.absorption = [0.; 3];
    v.dye = Some(p::Dye { grid: Arc::new(grid), absorption: [[3., 0.4, 0.2], [0.3, 3., 0.6], [0.; 3]] });
    let r = run("dye smoke", &s, Some(&v), &camera, (24, 18), 2, 6, 2);
    assert_parity(&r, 0.03);
}

fn cubic_slab_transmission() {
    if !common::gpu() {
        return;
    }
    let absorption = [1., 2., 4.];
    let mut v = uniform([17, 1, 1], [0., -0.5, -0.5], [2., 1., 1.], absorption, 0.);
    v.density = Arc::new((0..17).map(|i| f64::from(i == 7 || i == 8)).collect());
    v.look.cubic_density = true;
    let s = scene(vec![hidden()], vec![], environment([1.; 3], [1.; 3]), vec![]);
    let r = run("cubic slab", &s, Some(&v), &looking([-3., 0., 0.], [0.; 3], 0.05), (32, 32), 4, 2, 4);
    for (c, sigma) in absorption.into_iter().enumerate() {
        let (got, expected) = (mean(&r.accum, c), (-sigma * 4. / 17.).exp());
        assert!((got - expected).abs() < 0.015, "channel {c}: {got} vs {expected}");
    }
    assert_parity(&r, 0.01);
}

fn prefilter_tilted_sheet() {
    if !common::gpu() {
        return;
    }
    let mut v = uniform([32, 24, 1], [0.; 3], [32., 24., 1.], [1.; 3], 0.);
    v.density = Arc::new((0..24).flat_map(|y| (0..32).map(move |x| {
        f64::from((2. ..4.).contains(&(y as f64 - 0.5 * x as f64)))
    })).collect());
    v.look.cubic_density = true;
    v.look.density_floor = 0.2;
    v.look.density_gamma = 0.5;
    let s = scene(vec![hidden()], vec![], environment([1.; 3], [1.; 3]), vec![]);
    let camera = looking([16., 9., 35.], [16., 9., 0.5], 0.6);
    let raw = run("tilted sheet", &s, Some(&v), &camera, (32, 24), 4, 2, 2);
    v.look.prefilter_density = true;
    let filtered = run("prefiltered tilted sheet", &s, Some(&v), &camera, (32, 24), 4, 2, 2);
    assert_ne!(raw.film, filtered.film);
    assert_parity(&raw, 0.01);
    assert_parity(&filtered, 0.01);
}

/// An albedo-one medium inside a uniform environment returns the environment on every path.
fn furnace() {
    if !common::gpu() {
        return;
    }
    let env = [0.25, 0.5, 1.];
    let v = uniform([16, 16, 16], [-1.; 3], [2.; 3], [0.; 3], 0.8);
    let s = scene(vec![hidden()], vec![], environment(env, env), vec![]);
    let r = run("furnace", &s, Some(&v), &looking([0., 0., 0.], [0., 0., -1.], 1.2), (24, 24), 2, 24, 2);
    for pixel in r.accum.chunks_exact(4) {
        for c in 0..3 {
            assert!((pixel[c] / pixel[3] - env[c]).abs() < 1e-9, "walker pixel {pixel:?}");
        }
    }
    assert!(r.different == 0, "device furnace pixels differ from the environment: {}", r.different);
}

/// A plane lit from far above through an absorbing slab: lit / clear = exp(-sigma) per channel.
fn shadow() {
    if !common::gpu() {
        return;
    }
    let floor = (meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(40., 0.1, 40.)), pt::material(rgb(0.8, 0.8, 0.8)));
    let light = p::rect_light(25., (200., 200.), vec3::zero(), vec3::create(0., 1000., 0.));
    let s = scene(vec![floor], vec![], environment([0.; 3], [0.; 3]), vec![light]);
    let camera = looking([0., 0.6, 2.], [0., 0., 0.], 0.6);
    let absorption = [0.25, 0.6, 1.2];
    let mut v = uniform([9, 9, 9], [-30., 1., -30.], [60., 1., 60.], [0.; 3], 0.);
    let clear = run("shadow clear", &s, Some(&v), &camera, (24, 16), 4, 1, 2);
    v.absorption = absorption;
    let shadowed = run("shadow", &s, Some(&v), &camera, (24, 16), 4, 1, 2);
    for (c, sigma) in absorption.into_iter().enumerate() {
        let (lit, open) = (mean(&shadowed.accum, c), mean(&clear.accum, c));
        assert!(open > 0.05, "the floor must receive light: {open}");
        let (got, expected) = (lit / open, (-sigma).exp());
        println!("shadow channel {c}: walker {got:.4} vs {expected:.4}");
        assert!((got - expected).abs() < 0.015, "channel {c}: {got} vs {expected}");
    }
    assert_parity(&clear, 0.01);
    assert_parity(&shadowed, 0.01);
}

/// A transparent hot slab (threshold 0.5, temperature 2) emits 1.5 x tint per unit length over 2 units.
fn emission() {
    if !common::gpu() {
        return;
    }
    let tint = [0.5, 0.25, 0.125];
    let mut v = uniform([9, 9, 9], [-1., -2., -2.], [2., 5., 5.], [0.; 3], 0.);
    v.density = Arc::new(vec![0.; 729]);
    v.temperature = Some(p::Temperature { grid: Arc::new(vec![2.; 729]), emission: tint, threshold: Some(0.5) });
    let s = scene(vec![hidden()], vec![], environment([0.; 3], [0.; 3]), vec![]);
    let r = run("emission", &s, Some(&v), &looking([-3., 0.5, 0.5], [0., 0.5, 0.5], 0.05), (24, 24), 4, 1, 4);
    for (c, tint) in tint.into_iter().enumerate() {
        let (got, expected) = (mean(&r.accum, c), 3. * tint);
        println!("emission channel {c}: walker {got:.4} vs {expected:.4}");
        // Poisson events at unit rate over 2 units, 1.5 x tint each: per-sample deviation 1.5 tint sqrt 2,
        // and four standard errors over the 9216 samples.
        let bound = 4. * 1.5 * tint * 2f64.sqrt() / 9216f64.sqrt();
        assert!((got - expected).abs() < bound, "channel {c}: {got} vs {expected} (bound {bound})");
    }
    assert_parity(&r, 0.01);
}

fn smoke_scene() -> (p::Scene, p::Volume, rays::camera::Camera) {
    let floor = (meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(6., 0.1, 6.)), pt::material(rgb(0.6, 0.6, 0.6)));
    let light = p::rect_light(30., (1.5, 1.5), vec3::create(0., 1., 0.), vec3::create(-1.5, 4., 1.5));
    let s = scene(vec![floor], vec![], environment([0.3, 0.35, 0.45], [0.1, 0.1, 0.1]), vec![light]);
    (s, smoke_sphere(21, [-1., 0.05, -1.]), looking([0., 1.4, 3.6], [0., 0.9, 0.], 0.8))
}

/// Delta-tracked multiple scattering, ratio-tracked absorption and shadows, NEE and the phase continuation
/// on a smoke sphere over a floor.
fn smoke() {
    if !common::gpu() {
        return;
    }
    let (s, v, camera) = smoke_scene();
    let r = run("smoke", &s, Some(&v), &camera, (24, 18), 2, 6, 2);
    assert_parity(&r, 0.03);
}

/// The smoke sphere glowing from its own density as temperature (V5's thresholded scene emission).
fn smoke_emission() {
    if !common::gpu() {
        return;
    }
    let (s, mut v, camera) = smoke_scene();
    v.temperature = Some(p::Temperature { grid: v.density.clone(), emission: [2., 0.8, 0.2], threshold: Some(0.3) });
    let r = run("smoke with emission", &s, Some(&v), &camera, (24, 18), 2, 6, 2);
    assert_parity(&r, 0.03);
}

/// Three frames twice from reset: equal bytes frame by frame; removing the medium restores the medium-free film.
fn determinism() {
    if !common::gpu() {
        return;
    }
    let (s, v, camera) = smoke_scene();
    let mut t = get(p::create(&p::CreateOptions { spp: Some(2), bounces: Some(4), ..Default::default() }, 32, 24, &s));
    t.bands = 1;
    let sequence = |t: &mut p::PathTracer, volume: Option<&p::Volume>| {
        get(p::set_volume(t, volume));
        p::reset(t);
        (0..3).map(|_| { pt::frame(t, &camera); pt::pixels(t) }).collect::<Vec<_>>()
    };
    let plain = sequence(&mut t, None);
    let first = sequence(&mut t, Some(&v));
    let second = sequence(&mut t, Some(&v));
    assert!(first == second, "media frames differ between runs");
    assert!(first[2] != plain[2], "the medium must change the film");
    let after = sequence(&mut t, None);
    assert!(after == plain, "a cleared medium must restore the medium-free film");
    p::destroy(&mut t);
    let mut fresh = get(p::create(&p::CreateOptions { spp: Some(2), bounces: Some(4), ..Default::default() }, 32, 24, &s));
    fresh.bands = 1;
    p::reset(&mut fresh);
    let fresh_frames: Vec<_> = (0..3).map(|_| { pt::frame(&mut fresh, &camera); pt::pixels(&fresh) }).collect();
    assert!(fresh_frames == plain, "a tracer that never had a medium renders the same bytes");
    p::destroy(&mut fresh);
}

fn spectral_grey_is_identical() {
    if !common::gpu() { return; }
    let mut volume = uniform([9, 1, 1], [-1., -2., -2.], [2., 4., 4.], [0.25; 3], 0.5);
    let scene = scene(vec![hidden()], vec![], environment([0.6; 3], [0.6; 3]), vec![]);
    let camera = looking([-3., 0., 0.], [0., 0., 0.], 0.4);
    let options = p::CreateOptions { spp: Some(2), bounces: Some(3), ..Default::default() };
    let mut tracer = get(p::create(&options, 16, 12, &scene));
    let capture = |tracer: &mut p::PathTracer, volume: &p::Volume| {
        get(p::set_volume(tracer, Some(volume)));
        p::reset(tracer);
        pt::frame(tracer, &camera);
        pt::pixels(tracer)
    };
    let rgb = capture(&mut tracer, &volume);
    volume.spectral = true;
    let spectral = capture(&mut tracer, &volume);
    p::destroy(&mut tracer);
    assert_eq!(rgb, spectral, "spectral toggle changed a grey medium");
}

fn baked_flow_fused_wavefront() {
    if !common::gpu() { return; }
    use rays::{scene3, volume};
    let resolution = [32, 24, 16];
    let cells = resolution.into_iter().product::<i64>() as usize;
    let origin = vec3::create(-1., -1., -0.5);
    let size = vec3::create(2., 2., 1.);
    let density = Arc::new(vec![0.8; cells]);
    let offsets = Arc::new([0.19, 0.13, -0.08].repeat(cells));
    let grid = volume::create_with_flow_map(resolution, origin, size, density, None, Some(offsets), None).unwrap();
    let mut medium = volume::ink(vec3::create(1.6, 0.9, 0.5), 0.).unwrap();
    medium.density_scale = 1.25;
    medium.look.density_floor = 0.14;
    medium.look.density_gamma = 1.3;
    medium.flow_frequency = 8.;
    medium.flow_strength = 0.9;
    medium.flow_phase = 0.36;
    let scene = scene(vec![hidden()], vec![], environment([0.6; 3], [0.6; 3]), vec![]);
    let camera = looking([0., 0., 3.], [0., 0., 0.], 0.45);
    let options = p::CreateOptions { spp: Some(8), bounces: Some(1), ..Default::default() };
    let mut tracer = get(p::create(&options, 36, 27, &scene));
    let scene = scene3::create(None, None, None, None, vec![scene3::volume(Some(medium), grid)]).unwrap();
    let source = rays_pathtracer::volume::scene_volume(&scene).unwrap().unwrap();
    get(p::set_scene_volume(&mut tracer, Some(&source)));
    let mut capture = |wavefront| {
        p::private::set_wavefront_override(&mut tracer, Some(wavefront));
        p::reset(&mut tracer);
        pt::frame(&mut tracer, &camera);
        pt::pixels(&tracer)
    };
    assert_eq!(capture("0"), capture("1"));
    assert!(p::private::wavefront_active(&tracer));
    p::destroy(&mut tracer);
}

fn wavefront_medium_determinism(spectral: bool, cubic: bool) {
    if !common::gpu() { return; }
    let (scene, mut volume, camera) = smoke_scene();
    volume.look.cubic_density = cubic;
    if spectral {
        volume.spectral = true;
        volume.scattering = [0.8, 2.5, 4.];
        volume.flow = Some(rays_pathtracer::volume::FlowMap {
            offsets: Arc::new([0.1, 0.02, -0.07].repeat(volume.density.len())),
            size: volume.size,
            frequency: 120.,
            phase: 0.37,
            strength: 0.8,
        });
    }
    let options = p::CreateOptions { spp: Some(2), bounces: Some(3), ..Default::default() };
    let mut tracer = get(p::create(&options, 24, 18, &scene));
    get(p::set_volume(&mut tracer, Some(&volume)));
    if cubic && ogpu_core::impl_::backend().as_deref() == Ok("vulkan") {
        assert!(p::private::volume_texture_active(&tracer));
    }
    let capture = |tracer: &mut p::PathTracer| {
        p::reset(tracer);
        for _ in 0..2 { pt::frame(tracer, &camera); }
        pt::pixels(tracer)
    };
    p::private::set_wavefront_override(&mut tracer, Some("0"));
    let fused = capture(&mut tracer);
    p::private::set_wavefront_override(&mut tracer, Some("1"));
    let wavefront = capture(&mut tracer);
    assert!(p::private::wavefront_active(&tracer));
    let worst = fused.iter().zip(&wavefront).map(|(&a, &b)| a.abs_diff(b)).max().unwrap();
    println!("fused/wavefront worst channel delta: {worst}/255");
    assert!(worst <= 2, "wavefront medium differs by {worst}/255");
    assert_eq!(capture(&mut tracer), wavefront);
    p::destroy(&mut tracer);
}

fn strand_scene() -> (p::Scene, rays::camera::Camera) {
    let floor = (meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(4., 0.1, 4.)), pt::material(rgb(0.5, 0.5, 0.5)));
    let mut strands = Vec::new();
    for i in 0..9 {
        let x = -0.8 + 0.2 * i as f64;
        let points = (0..6).map(|k| { let y = 0.1 + 0.2 * k as f64; vec3::create(x + 0.08 * (3. * y + i as f64).sin(), y, 0.15 * (2. * y).cos()) }).collect();
        let albedo = rgb(0.2 + 0.08 * i as f64, 0.5, 0.9 - 0.08 * i as f64);
        strands.push(p::Strand { points, thickness: 0.06, strand_material: p::material(Some(0.4), None, None, None, albedo) });
    }
    let light = p::rect_light(25., (1., 1.), vec3::create(0., 0.5, 0.), vec3::create(1., 3., 2.));
    (scene(vec![floor], strands, environment([0.3, 0.35, 0.45], [0.1, 0.1, 0.1]), vec![light]), looking([0., 0.7, 3.], [0., 0.6, 0.], 0.7))
}

fn wavefront_selection(with_strands: bool) {
    if !common::gpu() { return; }
    let (mut scene, camera) = strand_scene();
    let strands = std::mem::take(&mut scene.strands);
    let options = p::CreateOptions { spp: Some(1), bounces: Some(2), ..Default::default() };
    let mut tracer = get(p::create(&options, 16, 12, &scene));
    let volume = smoke_sphere(8, [-1., 0., -1.]);
    get(p::set_volume(&mut tracer, Some(&volume)));
    if with_strands {
        let mesh = get(p::mesh(None, Some(&strands), &scene.objects));
        get(p::replace_mesh(&mut tracer, &mesh));
    }

    p::private::set_wavefront_override(&mut tracer, None);
    pt::frames(&mut tracer, &camera, 2);
    assert_eq!(p::private::wavefront_active(&tracer), with_strands, "automatic selection with strands={with_strands}");

    let (mode, frames) = if with_strands { ("0", 1) } else { ("1", 2) };
    p::private::set_wavefront_override(&mut tracer, Some(mode));
    pt::frames(&mut tracer, &camera, frames);
    assert_eq!(p::private::wavefront_active(&tracer), !with_strands, "override {mode} with strands={with_strands}");
    p::destroy(&mut tracer);
}

/// Strands as the device traces them (native round curves where available, else one capsule per segment)
/// against analytic capsules on the CPU walker, with and without a medium around them.
fn strands() {
    if !common::gpu() {
        return;
    }
    let (s, camera) = strand_scene();
    let mut t = get(p::create(&pt::options(1), 8, 8, &s));
    println!("strands: native curves {}", t.gpu.native_curves);
    p::destroy(&mut t);
    let r = run("strands", &s, None, &camera, (40, 28), 2, 4, 2);
    assert_strands(&r);
}

fn strands_in_smoke() {
    if !common::gpu() {
        return;
    }
    let (s, camera) = strand_scene();
    let mut v = smoke_sphere(16, [-1., 0., -1.]);
    v.scattering = [0.6; 3];
    v.absorption = [0.1, 0.2, 0.3];
    let r = run("strands in smoke", &s, Some(&v), &camera, (32, 24), 2, 4, 2);
    assert_strands(&r);
}

fn assert_strands(r: &Run) {
    // Strands are about a pixel wide: grazing capsule hits differ between float32 and binary64.
    assert_parity(r, 0.03);
}

/// Two crossing emissive strands, red in front of green: wherever both cover a pixel the nearer one shows.
fn strand_order() {
    if !common::gpu() {
        return;
    }
    let strand = |z: f64, tilt: f64, color: p::Material| p::Strand {
        points: (0..9).map(|k| { let x = -0.8 + 0.2 * k as f64; vec3::create(x, tilt * x, z) }).collect(),
        thickness: 0.12,
        strand_material: color,
    };
    let red = p::material(None, None, Some(rgb(4., 0., 0.)), None, rgb(0., 0., 0.));
    let green = p::material(None, None, Some(rgb(0., 4., 0.)), None, rgb(0., 0., 0.));
    let black = environment([0.; 3], [0.; 3]);
    let s = scene(vec![hidden()], vec![strand(0.05, 0.3, red), strand(0., -0.3, green)], black, vec![]);
    let camera = looking([0., 0., 3.], [0., 0., 0.], 0.7);
    let r = run("strand order", &s, None, &camera, (64, 48), 1, 1, 1);
    let mut bad = Vec::new();
    for (i, (p, a)) in r.film.chunks_exact(4).zip(r.accum.chunks_exact(4)).enumerate() {
        if a[0] > 0.5 && p[1] > p[0] {
            bad.push((i % 64, i / 64, [p[0], p[1]]));
        }
    }
    assert!(bad.is_empty(), "the far strand shows through the near one at {bad:?}");
}

fn moving_camera_volume_preview() {
    if !common::gpu() {
        return;
    }
    let scene = scene(vec![hidden()], vec![], environment([0.; 3], [0.; 3]), vec![]);
    let mut volume = uniform([8; 3], [-1.; 3], [2.; 3], [0.; 3], 0.);
    volume.temperature = Some(p::Temperature {
        grid: Arc::new(vec![2.; 512]),
        emission: [2., 0., 0.],
        threshold: Some(0.5),
    });
    let outside = looking([0., 0., 4.], [4., 0., 4.], 0.6);
    let inside = looking([0., 0., 4.], [0.; 3], 0.6);
    let mut tracer = get(p::create(&p::CreateOptions { spp: Some(1), bounces: Some(1), ..Default::default() }, 64, 48, &scene));
    let measured = (|| {
        p::set_volume(&mut tracer, Some(&volume))?;
        let mut frame = |camera| -> Result<_, String> {
            let start = std::time::Instant::now();
            p::render(&mut tracer, camera)?;
            p::flush(&mut tracer)?;
            let elapsed = start.elapsed();
            let film = pt::pixels(&tracer);
            let red = film.chunks_exact(4).filter(|pixel| pixel[0] > 50).count();
            Ok((p::samples(&tracer), red, elapsed))
        };
        let _ = frame(&outside)?;
        let _ = frame(&inside)?;
        let leaving = frame(&outside)?;
        let arriving = frame(&inside)?;
        let settled = frame(&inside)?;
        Ok::<_, String>((leaving, arriving, settled))
    })();
    p::destroy(&mut tracer);
    let (leaving, arriving, settled) = get(measured);
    println!("volume preview GPU completion wall, leaving {:?}, arriving {:?}", leaving.2, arriving.2);
    assert_eq!((leaving.0, arriving.0), (0, 0));
    assert_eq!(leaving.1, 0, "the preview kept the volume after the camera turned away");
    assert!(arriving.1 > 200, "the preview did not show the volume after the camera turned back");
    assert_eq!(settled.0, 1, "the stopped camera did not resume accumulation");
}

pub const CASES: &[(&str, fn())] = &[
    ("moving_camera_volume_preview", moving_camera_volume_preview),
    ("medium_transmission", transmission),
    ("dye_transmission", dye_transmission),
    ("dye_smoke", dye_smoke),
    ("cubic_slab_transmission", cubic_slab_transmission),
    ("prefilter_tilted_sheet", prefilter_tilted_sheet),
    ("medium_furnace", furnace),
    ("spectral_grey_is_identical", spectral_grey_is_identical),
    ("baked_flow_fused_wavefront", baked_flow_fused_wavefront),
    ("medium_shadow", shadow),
    ("medium_emission", emission),
    ("medium_smoke", smoke),
    ("medium_smoke_emission", smoke_emission),
    ("medium_determinism", determinism),
    ("wavefront_medium_determinism", || wavefront_medium_determinism(false, false)),
    ("wavefront_spectral_flow_determinism", || wavefront_medium_determinism(true, false)),
    ("wavefront_cubic_spectral_flow_determinism", || wavefront_medium_determinism(true, true)),
    ("wavefront_selection_volume", || wavefront_selection(false)),
    ("wavefront_selection_strands_in_volume", || wavefront_selection(true)),
    ("strand_parity", strands),
    ("strand_parity_smoke", strands_in_smoke),
    ("strand_order", strand_order),
];
