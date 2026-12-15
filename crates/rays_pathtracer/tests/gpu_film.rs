//! the traced film is published as a GPU texture, byte
//! for byte the standalone render, sampled by Canvas, released and resized, with zero live-handle delta.
use crate::common;
use common::meshes;
use common::pt::{self, get, rgb};
use rays_math::vec3;
use rays_pathtracer::rays_pathtracer as p;

fn film() {
    if !common::gpu() {
        return;
    }
    let baseline = pt::live_handles();
    let cube = meshes::box_mesh(vec3::zero(), vec3::create(1., 1., 1.));
    let scene = p::Scene {
        objects: vec![(cube, pt::material(rgb(0.8, 0.6, 0.4)))],
        spheres: vec![],
        strands: vec![],
        environment: p::Environment { sky: rgb(0.6, 0.7, 0.8), ground: rgb(0.1, 0.1, 0.1), panels: vec![] },
        lights: vec![],
    };
    let camera = rays::camera::perspective(Some(0.9), None, None, vec3::create(0., 0., 4.), vec3::zero()).unwrap();
    let options = p::CreateOptions { bounces: Some(2), ..Default::default() };
    let mut standalone = get(p::create(&options, 24, 16, &scene));
    get(p::render(&mut standalone, &camera));
    get(p::flush(&mut standalone));
    assert_eq!(p::samples(&standalone), 1);
    let expected = pt::pixels(&standalone);
    p::destroy(&mut standalone);
    drop(standalone);
    assert_eq!(expected.len(), 24 * 16 * 4);
    assert_eq!(pt::live_handles(), baseline);
    let config = renderer::renderer::Configuration { logical_width: 24, logical_height: 16, drawable_width: 24, drawable_height: 16, title: "GPU film test".to_string(), ..renderer::renderer::default_configuration() };
    let target = runtime::open_window(&config.title, config.logical_width, config.logical_height, config.vsync, config.high_density).unwrap_or_else(|e| panic!("{}", ogpu_core::error::to_string(&e)));
    let coordinator = renderer::renderer::create(&config, &target).unwrap_or_else(|e| panic!("{}", ogpu_core::error::to_string(&e)));
    // A live shared lease keeps the window's device alive.
    let lease = renderer::renderer::acquire_gpu().unwrap();
    assert!(renderer::renderer::gpu_shared(&lease));
    assert!(renderer::renderer::destroy(&coordinator).is_err());
    renderer::renderer::release_gpu(&lease);
    let mut tracer = get(p::create(&options, 24, 16, &scene));
    get(p::render(&mut tracer, &camera));
    get(p::flush(&mut tracer));
    let image = rays::image::resource(&p::image(&tracer));
    let snapshot = |image: &runtime_resources::image::Image| match runtime_resources::image::gpu_snapshot(image) {
        Ok(Some((_, _, _, texture))) => texture,
        _ => panic!("traced film was published through CPU image storage"),
    };
    let texture = snapshot(&image);
    let direct = ogpu_core::backend::read_texture(&texture, 24 * 4).unwrap();
    assert_eq!(p::samples(&tracer), 1);
    assert!(direct == expected);
    assert!(pt::pixels(&tracer) == direct);
    let canvas = rays::canvas::create(24, 16).unwrap();
    get(rays::canvas::render(None, &canvas, &[get(rays::scene::image(&p::image(&tracer), (0, 0), None, None))]));
    let copied = get(rays::canvas::to_image(&canvas));
    let sampled = get(rays::image::pixels(&copied));
    let _ = rays::image::destroy(&copied);
    let _ = rays::canvas::destroy(&canvas);
    assert!(sampled == direct);
    let colors: std::collections::HashSet<u8> = direct.iter().step_by(4).cloned().collect();
    assert!(colors.len() > 1);
    let mut textures = std::collections::HashSet::new();
    textures.insert(ogpu_core::backend::texture_id(&texture));
    let frames = 6;
    for _ in 0..frames {
        pt::frame(&mut tracer, &camera);
        textures.insert(ogpu_core::backend::texture_id(&snapshot(&image)));
    }
    assert_eq!(textures.len(), 3);
    // a tracer at rest: the film goes, the picture stays, and the next frame is a first one
    let shown = pt::pixels(&tracer);
    let before = p::private::device_bytes(&tracer);
    get(p::release_film(&mut tracer));
    let released = before - p::private::device_bytes(&tracer);
    // Metal frees a buffer when its last Rust clone drops (ogpu_metal), not at destroy: the bytes are checked
    // where destroy frees them, and only printed on Metal
    println!("released {released} bytes (expected at least {})", 116 * 24 * 16);
    assert!(released >= 116 * 24 * 16 || ogpu_core::impl_::backend().map(|b| b == "metal").unwrap_or(false));
    assert!(pt::pixels(&tracer) == shown);
    assert_eq!(p::samples(&tracer), frames + 1);
    get(p::release_film(&mut tracer));
    get(p::render(&mut tracer, &camera));
    assert_eq!(p::samples(&tracer), 0);
    get(p::flush(&mut tracer));
    assert_eq!(p::samples(&tracer), 1);
    assert!(pt::pixels(&tracer) == expected);
    // released and resized, then drawn at the new size
    get(p::release_film(&mut tracer));
    get(p::resize(&mut tracer, 16, 12));
    pt::frame(&mut tracer, &camera);
    assert_eq!(pt::pixels(&tracer).len(), 16 * 12 * 4);
    // what a rest gives back at a real size: 116 of the film's 120 bytes a pixel
    let small = pt::pixels(&tracer);
    get(p::resize(&mut tracer, 96, 54));
    // the viewport never blanks: the last picture stays until the new film publishes
    assert!(pt::pixels(&tracer) == small, "a resize kept showing the old picture");
    pt::frame(&mut tracer, &camera);
    assert_eq!(pt::pixels(&tracer).len(), 96 * 54 * 4);
    let before = p::private::device_bytes(&tracer);
    get(p::release_film(&mut tracer));
    // Release drops the owners; settle deferred native destruction before measuring residency.
    pt::live_handles();
    let after = p::private::device_bytes(&tracer);
    println!("GPU film at rest: device {before} -> {after} bytes at 96x54");
    assert!(before - after >= 116 * 96 * 54);
    p::destroy(&mut tracer);
    drop(tracer);
    renderer::renderer::destroy(&coordinator).unwrap_or_else(|e| panic!("{}", ogpu_core::error::to_string(&e)));
    runtime::destroy(&mut target.borrow_mut()).unwrap();
    drop(coordinator);
    drop(texture);
    drop(image);
    drop(canvas);
    drop(copied);
    assert_eq!(pt::live_handles(), baseline);
    println!("GPU film: exact standalone/shared/Canvas bytes, direct texture, readback, zero live delta");
}

/// The film grade's curves (film-grade, on the CPU): ACES graded neutrally is the neutral film; every curve
/// keeps 0 at black, rises monotonically within [0, 1]; AgX and Filmic roll 16x mid grey off below white;
/// saturation 0 is grey, vignette darkens a corner, contrast darkens below mid grey.
fn film_grade() {
    let aces = |c: f64| (c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14)).clamp(0., 1.).powf(1. / 2.2);
    let ramp = [0., 0.01, 0.05, 0.18, 0.5, 1., 2., 2.88, 4., 8., 16., 64.];
    for tonemap in 1..=5 {
        let out = get(p::private::film_grade_cpu(&ramp.iter().map(|x| ([*x; 3], tonemap, 1., 1., 0.)).collect::<Vec<_>>()));
        let ys: Vec<f64> = out.iter().map(|c| c[0]).collect();
        assert!(ys[0] < 1e-3, "tonemap {tonemap} maps 0 to {}", ys[0]);
        assert!(ys.windows(2).all(|w| w[1] >= w[0]), "tonemap {tonemap} is not monotonic: {ys:?}");
        assert!(out.iter().all(|c| c.iter().all(|v| (0. ..=1.).contains(v))), "tonemap {tonemap} leaves [0, 1]");
        if tonemap == 1 {
            assert!(ramp.iter().zip(&ys).all(|(x, y)| (aces(*x) - y).abs() < 1e-9), "graded ACES differs: {ys:?}");
        }
        if tonemap == 2 || tonemap == 3 {
            assert!(ys[7] < 0.99 && ys[7] > 0.7, "tonemap {tonemap}: 16x mid grey at {}", ys[7]);
        }
    }
    let warm = [0.5, 0.1, 0.05];
    let [grey, neutral, vignetted, harder] = get(p::private::film_grade_cpu(&[
        (warm, 1, 1., 0., 0.),
        (warm, 1, 1., 1., 0.),
        (warm, 1, 1., 1., 0.5),
        ([0.05; 3], 1, 2., 1., 0.),
    ]))[..] else { unreachable!() };
    assert!((grey[0] - grey[1]).abs() < 1e-9 && (grey[1] - grey[2]).abs() < 1e-9, "saturation 0: {grey:?}");
    assert!(neutral.iter().zip(warm).all(|(y, x)| (aces(x) - y).abs() < 1e-9), "contrast 1, saturation 1, vignette 0: {neutral:?}");
    assert!(vignetted[0] < neutral[0] && harder[0] < aces(0.05));
}

pub const CASES: &[(&str, fn())] = &[("film", film), ("film_grade", film_grade)];
