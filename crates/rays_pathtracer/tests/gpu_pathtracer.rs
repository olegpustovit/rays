//! Hardware path-tracer cases split determinism, instancing, lens, residency, sample cap, furnace, motion/materials and strands into budgeted tests with owned geometry fixtures.
use crate::common;
use common::meshes;
use common::pt::{self, frame, frames, get, pixels, rgb};
use rays_math::{mat4, vec3};
use rays_pathtracer::rays_pathtracer as p;
use std::collections::HashSet;

fn metal() -> p::Material {
    p::material(Some(0.2), Some(1.), None, None, rgb(0.9, 0.7, 0.4))
}

fn matte() -> p::Material {
    p::material(Some(0.8), None, None, None, rgb(0.6, 0.6, 0.6))
}

struct Lit {
    sphere: rays::mesh::Mesh,
    floor: rays::mesh::Mesh,
    scene: p::Scene,
}

fn lit_scene() -> Lit {
    let sphere = meshes::uv_sphere(vec3::create(0., 1., 0.), 24, 12, 1.);
    let floor = meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(20., 0.1, 20.));
    let scene = p::Scene {
        objects: vec![(sphere.clone(), metal()), (floor.clone(), matte())],
        spheres: vec![],
        strands: vec![],
        environment: p::Environment { sky: rgb(0.5, 0.6, 0.8), ground: rgb(0.2, 0.2, 0.2), panels: vec![p::panel(None, 6., 0.5, 0.4, vec3::create(1., 2., 1.))] },
        lights: vec![p::rect_light(20., (2., 2.), vec3::zero(), vec3::create(-2., 5., 2.))],
    };
    Lit { sphere, floor, scene }
}

fn lit_camera() -> rays::camera::Camera {
    rays::camera::perspective(Some(0.9), None, None, vec3::create(0., 2., 6.), vec3::create(0., 0.8, 0.)).unwrap()
}

fn prepared(mesh: &rays::mesh::Mesh, material: p::Material) -> p::Mesh {
    get(p::mesh(None, None, &[(mesh.clone(), material)]))
}

/// `capture`: settle a camera change before resetting, so its preview cannot change the counted sample
/// total in a deterministic comparison.
fn capture(tracer: &mut p::PathTracer, camera: &rays::camera::Camera, count: i64) -> Vec<u8> {
    frames(tracer, camera, 2);
    p::reset(tracer);
    frames(tracer, camera, count);
    pixels(tracer)
}

/// A new tracer's first two frames from reset: no preview, four samples.
fn lit() {
    if !common::gpu() {
        return;
    }
    assert!(p::unavailable(&ogpu_core::caps::minimum_m1()).is_some());
    let mut caps = ogpu_core::caps::minimum_m1();
    caps.ray_tracing = true;
    assert!(p::unavailable(&caps).is_none());
    let initial_handles = pt::live_handles();
    let l = lit_scene();
    let mut tracer = get(p::create(&pt::options(2), 48, 32, &l.scene));
    let camera = lit_camera();
    let unsupported = rays::camera::orthographic(4., rays::camera::position(&camera), rays::camera::target(&camera)).unwrap();
    assert!(p::render(&mut tracer, &unsupported).is_err(), "orthographic path-tracer camera was accepted");
    assert_eq!(p::samples(&tracer), 0);
    p::reset(&mut tracer);
    frames(&mut tracer, &camera, 2);
    let cold = pixels(&tracer);
    assert_eq!(p::samples(&tracer), 4);
    let run = |tracer: &mut p::PathTracer| capture(tracer, &camera, 2);
    let first = run(&mut tracer);
    let second = run(&mut tracer);
    assert!(first == second && first.len() == 48 * 32 * 4);
    // A settled camera accumulates the frame the new tracer rendered.
    assert!(first == cold);
    assert_eq!(p::samples(&tracer), 4);
    let mut distinct = HashSet::new();
    for pixel in 0..48 * 32 {
        assert_eq!(first[pixel * 4 + 3], 255);
        distinct.insert(u32::from_le_bytes(first[pixel * 4..pixel * 4 + 4].try_into().unwrap()));
    }
    assert!(distinct.len() > 8);
    let moved = rays::camera::with_position(vec3::create(0.4, 2., 6.), &camera).unwrap();
    frame(&mut tracer, &moved);
    assert_eq!(p::samples(&tracer), 0);
    let preview = pixels(&tracer);
    let at = |dx: usize, dy: usize, x: usize, y: usize| u32::from_le_bytes(preview[(((2 * y + dy) * 48) + 2 * x + dx) * 4..][..4].try_into().unwrap());
    let mut varying_block = false;
    for y in 0..16 {
        for x in 0..24 {
            if at(0, 0, x, y) != at(1, 0, x, y) || at(0, 0, x, y) != at(0, 1, x, y) || at(0, 0, x, y) != at(1, 1, x, y) {
                varying_block = true;
            }
        }
    }
    assert!(varying_block);
    p::reset(&mut tracer);
    frame(&mut tracer, &camera);
    p::reset(&mut tracer);
    frame(&mut tracer, &moved);
    assert!(pixels(&tracer) != preview);
    // A camera move in the middle of an accumulation is deterministic too.
    let motion_run = |tracer: &mut p::PathTracer| {
        p::reset(tracer);
        frame(tracer, &camera);
        frame(tracer, &camera);
        frame(tracer, &moved);
        pixels(tracer)
    };
    let a = motion_run(&mut tracer);
    assert!(a == motion_run(&mut tracer));
    frame(&mut tracer, &moved);
    assert_eq!(p::samples(&tracer), 2);
    p::destroy(&mut tracer);
    drop(tracer);
    assert_eq!(pt::live_handles(), initial_handles);
    println!("pathtracer: deterministic lit render ok");
}

/// Depth of field: a lens blurs the image deterministically; a pinhole lens restores the exact pinhole
/// frame.
fn lens() {
    if !common::gpu() {
        return;
    }
    let l = lit_scene();
    let mut tracer = get(p::create(&pt::options(2), 48, 32, &l.scene));
    let camera = lit_camera();
    let pinhole = capture(&mut tracer, &camera, 2);
    let lensed = rays::camera::with_lens(rays::camera::Lens { aperture: 0.2, focus_distance: Some(2.) }, &camera).unwrap();
    let blurred = capture(&mut tracer, &lensed, 16);
    assert!(blurred != pinhole && capture(&mut tracer, &lensed, 16) == blurred);
    assert!(capture(&mut tracer, &camera, 2) == pinhole);
    p::destroy(&mut tracer);
    println!("pathtracer: depth of field ok");
}

/// Instancing against the same mesh transformed, queue_mesh superseding, and handle stability.
fn instanced() {
    if !common::gpu() {
        return;
    }
    let initial_handles = pt::live_handles();
    let mut l = lit_scene();
    // Use one material class so this instancing test compiles only the required flat and instanced kernels.
    l.scene.objects = vec![(l.sphere.clone(), pt::material(rgb(0.7, 0.5, 0.3))), (l.floor.clone(), matte())];
    let mut tracer = get(p::create(&pt::options(2), 48, 32, &l.scene));
    let camera = lit_camera();
    let matrix = mat4::mul(&mat4::translation(vec3::create(0.3, 0., 0.)), &mat4::mul(&mat4::rotation_y(0.23), &mat4::scaling(vec3::create(1.3, 0.8, 1.1))));
    let instance_material = pt::material(rgb(0.7, 0.5, 0.3));
    let instance_prototype = prepared(&l.sphere, instance_material.clone());
    let instanced = get(p::mesh_instanced(&instance_prototype, None, None, &[matrix.clone()]));
    get(p::replace_mesh(&mut tracer, &instanced));
    frames(&mut tracer, &camera, 2);
    let instanced_pixels = pixels(&tracer);
    let transformed = meshes::transform(&matrix, &l.sphere);
    let transformed_mesh = || prepared(&transformed, instance_material.clone());
    get(p::replace_mesh(&mut tracer, &transformed_mesh()));
    frames(&mut tracer, &camera, 2);
    let transformed_pixels = pixels(&tracer);
    assert_eq!(instanced_pixels.len(), transformed_pixels.len());
    let largest = instanced_pixels.iter().zip(&transformed_pixels).map(|(a, b)| (*a as i64 - *b as i64).abs()).max().unwrap();
    assert!(largest <= 2, "instanced vs transformed differ by {largest}");
    let expected = transformed_pixels;
    get(p::queue_mesh(&mut tracer, &instanced));
    get(p::queue_mesh(&mut tracer, &transformed_mesh()));
    get(p::flush(&mut tracer));
    assert_eq!(p::samples(&tracer), 0);
    frame(&mut tracer, &camera);
    assert_eq!(p::samples(&tracer), 0);
    // an edit's first frame is a preview
    frame(&mut tracer, &camera);
    // The last queued mesh wins and renders as when it was replaced directly.
    assert!(pixels(&tracer) == expected);
    let mut stable = None;
    for index in 1..=10 {
        let matrix = mat4::mul(&mat4::translation(vec3::create(index as f64 * 0.02, 0., 0.)), &mat4::scaling(vec3::create(1.3, 0.8, 1.1)));
        get(p::queue_mesh(&mut tracer, &get(p::mesh_instanced(&instance_prototype, None, None, &[matrix]))));
        get(p::flush(&mut tracer));
        if index == 1 {
            stable = Some(pt::live_handles());
        }
    }
    assert!(pt::live_handles() <= stable.unwrap());
    p::destroy(&mut tracer);
    drop(tracer);
    assert_eq!(pt::live_handles(), initial_handles);
    println!("pathtracer: instancing, queue_mesh, stable handles ok");
}

/// Every dispatch declares BLAS reads through its instance structure; later frames must not darken through residency eviction.
fn residency() {
    if !common::gpu() {
        return;
    }
    let floor = meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(20., 0.1, 20.));
    let big = meshes::uv_sphere(vec3::zero(), 96, 48, 0.4);
    let grid: Vec<mat4::T> = (0..64).map(|i| mat4::translation(vec3::create((i % 8) as f64 - 3.5, (i / 8) as f64 - 3.5, 0.))).collect();
    let lattice_material = p::material(Some(0.6), None, None, None, rgb(0.8, 0.8, 0.8));
    let lattice = get(p::mesh_instanced(&prepared(&big, lattice_material), None, None, &grid));
    let scene = p::Scene {
        objects: vec![(floor, pt::material(rgb(0.5, 0.5, 0.5)))],
        spheres: vec![],
        strands: vec![],
        environment: p::Environment { sky: rgb(0.02, 0.02, 0.02), ground: rgb(0.02, 0.02, 0.02), panels: vec![] },
        lights: vec![p::rect_light(12., (8., 8.), vec3::zero(), vec3::create(-6., 8., 8.))],
    };
    let mut tracer = get(p::create(&p::CreateOptions { spp: Some(1), bounces: Some(2), ..Default::default() }, 160, 160, &scene));
    get(p::replace_mesh(&mut tracer, &get(p::scene_mesh(&[(mat4::identity(), lattice)]))));
    let camera = rays::camera::perspective(Some(0.7), None, None, vec3::create(0., 0., 12.), vec3::zero()).unwrap();
    let fresh = |tracer: &mut p::PathTracer| {
        p::reset(tracer);
        frame(tracer, &camera);
        let sum: i64 = pixels(tracer).iter().enumerate().filter(|(i, _)| i % 4 != 3).map(|(_, v)| *v as i64).sum();
        assert!(sum > 0);
        sum
    };
    let first = fresh(&mut tracer);
    frames(&mut tracer, &camera, 20);
    let later = fresh(&mut tracer);
    p::destroy(&mut tracer);
    assert!((later - first).abs() * 50 <= first, "instanced scene faded: fresh frame sum {first} then {later}");
    println!("pathtracer: instance structure stays resident");
}

/// A capped progressive film remains device-valid, changes from its initial frame and converges toward its mean.
fn cap() {
    if !common::gpu() {
        return;
    }
    let l = lit_scene();
    let mut tracer = get(p::create(&pt::options(16), 320, 180, &l.scene));
    let camera = lit_camera();
    let distance = |a: &[u8], b: &[u8]| a.iter().zip(b).map(|(x, y)| (*x as i64 - *y as i64).abs()).sum::<i64>();
    frame(&mut tracer, &camera);
    let first = pixels(&tracer);
    while p::samples(&tracer) < 48 {
        frame(&mut tracer, &camera);
    }
    let near = pixels(&tracer);
    while p::samples(&tracer) < 64 {
        frame(&mut tracer, &camera);
    }
    assert_eq!(p::samples(&tracer), 64);
    let last = pixels(&tracer);
    assert!(distance(&first, &last) > 0);
    assert!(distance(&near, &last) * 2 < distance(&first, &last));
    p::destroy(&mut tracer);
    println!("pathtracer: 64 samples accumulate at 320x180");
}

/// Furnace: an albedo-0.8 floor under a uniform white dome reflects exactly 0.8 along every path, which the
/// ACES/2.2 resolve maps to 224. A zero-intensity panel exercises the MIS path (panel sampling plus the
/// weighted BSDF escape) and must not change the mean. The analytic sphere in the furnace conserves energy
/// like the floor, which checks sphere hits, normals, and the table binding.
fn furnace_mean(scene: &p::Scene, camera: &rays::camera::Camera) -> f64 {
    let mut tracer = get(p::create(&pt::options(4), 32, 32, scene));
    frames(&mut tracer, camera, 16);
    get(p::flush(&mut tracer));
    let sum: i64 = pixels(&tracer).iter().step_by(4).map(|v| *v as i64).sum();
    p::destroy(&mut tracer);
    sum as f64 / 1024.
}

fn furnace() {
    if !common::gpu() {
        return;
    }
    let floor = meshes::box_mesh(vec3::create(0., -0.05, 0.), vec3::create(20., 0.1, 20.));
    let white = rgb(1., 1., 1.);
    let furnace_scene = |panels: Vec<p::Panel>| p::Scene {
        objects: vec![(floor.clone(), p::material(Some(0.8), None, None, None, rgb(0.8, 0.8, 0.8)))],
        spheres: vec![],
        strands: vec![],
        environment: p::Environment { sky: white, ground: white, panels },
        lights: vec![],
    };
    let camera = rays::camera::perspective(Some(0.5), None, None, vec3::create(0., 4., 0.001), vec3::zero()).unwrap();
    let plain = furnace_mean(&furnace_scene(vec![]), &camera);
    let mis = furnace_mean(&furnace_scene(vec![p::panel(Some(0.2), 0., 0.9, 0.6, vec3::create(0.3, 1., 0.2))]), &camera);
    println!("pathtracer: furnace mean {plain:.1} / {mis:.1} (expected 224)");
    assert!((plain - 224.).abs() < 2.);
    assert!((mis - 224.).abs() < 2.);
}

fn sphere_furnace() {
    if !common::gpu() {
        return;
    }
    let white = rgb(1., 1., 1.);
    let scene = p::Scene {
        objects: vec![],
        strands: vec![],
        spheres: vec![p::Sphere { center: vec3::zero(), radius: 1., sphere_material: p::material(Some(0.8), None, None, None, rgb(0.8, 0.8, 0.8)) }],
        environment: p::Environment { sky: white, ground: white, panels: vec![] },
        lights: vec![],
    };
    // Every corner ray must hit the sphere, rather than the white sky.
    let camera = rays::camera::perspective(Some(0.2), None, None, vec3::create(0., 0., 6.), vec3::zero()).unwrap();
    let mean = furnace_mean(&scene, &camera);
    println!("pathtracer: sphere furnace mean {mean:.1} (expected 224)");
    assert!((mean - 224.).abs() < 2.);
}

/// Per-instance materials and motion blur. Two emissive instances of one prototype: the left one red, the
/// right one green, selected through the instance user id. With motion the right instance sweeps to the far
/// right, so its rest position is only partly covered and the far position is hit at all, which a static
/// build never does.
fn materials_motion() {
    if !common::gpu() {
        return;
    }
    let sphere = meshes::uv_sphere(vec3::create(0., 1., 0.), 24, 12, 1.);
    let black = p::Environment { sky: rgb(0., 0., 0.), ground: rgb(0., 0., 0.), panels: vec![] };
    let scene = p::Scene { objects: vec![(sphere.clone(), pt::material(rgb(0.5, 0.5, 0.5)))], spheres: vec![], strands: vec![], environment: black, lights: vec![] };
    let mut tracer = get(p::create(&pt::options(4), 64, 32, &scene));
    let place = |x: f64| mat4::translation(vec3::create(x, 0., 0.));
    let red = p::material(None, None, Some(rgb(4., 0., 0.)), None, rgb(0., 0., 0.));
    let green = p::material(None, None, Some(rgb(0., 4., 0.)), None, rgb(0., 0., 0.));
    let instance_prototype = prepared(&sphere, pt::material(rgb(0.5, 0.5, 0.5)));
    let static_mesh = get(p::mesh_instanced(&instance_prototype, Some(&[red.clone(), green.clone()]), None, &[place(-2.), place(2.)]));
    let camera = rays::camera::perspective(Some(0.9), None, None, vec3::create(0., 1., 10.), vec3::create(0., 1., 0.)).unwrap();
    let render_mesh = |tracer: &mut p::PathTracer, mesh: &p::Mesh| {
        get(p::replace_mesh(tracer, mesh));
        p::reset(tracer);
        frames(tracer, &camera, 16);
        pixels(tracer)
    };
    let static_pixels = render_mesh(&mut tracer, &static_mesh);
    let channel_at = |bytes: &[u8], point: vec3::T, channel: usize| {
        let point = rays::camera::world_to_screen((0, 0, 64, 32), &camera, point).unwrap().unwrap();
        let (x, y) = (point.x as usize, point.y as usize);
        bytes[((y * 64) + x) * 4 + channel] as i64
    };
    let left = vec3::create(-2., 1., 0.);
    let right = vec3::create(2., 1., 0.);
    let end_point = vec3::create(4.5, 1., 0.);
    assert!(channel_at(&static_pixels, left, 0) > 200 && channel_at(&static_pixels, left, 1) == 0);
    assert!(channel_at(&static_pixels, right, 1) > 200 && channel_at(&static_pixels, right, 0) == 0);
    let moving = get(p::mesh_instanced(&instance_prototype, Some(&[red.clone(), green.clone()]), Some(&[place(-2.), place(4.5)]), &[place(-2.), place(2.)]));
    let moving_pixels = render_mesh(&mut tracer, &moving);
    assert!(render_mesh(&mut tracer, &moving) == moving_pixels);
    assert_eq!(channel_at(&static_pixels, end_point, 1), 0);
    if p::private::motion_blurs(&tracer) {
        assert!(channel_at(&moving_pixels, end_point, 1) > 0);
        assert!(channel_at(&moving_pixels, right, 1) > 0 && channel_at(&moving_pixels, right, 1) < channel_at(&static_pixels, right, 1));
    } else {
        // no Ray_tracing_motion: the instance stands sharp at the shutter midpoint, x = 3.25
        assert!(channel_at(&moving_pixels, vec3::create(3.25, 1., 0.), 1) > 200);
        assert!(moving_pixels != static_pixels);
    }
    assert!(p::mesh_instanced(&prepared(&sphere, red.clone()), Some(&[red.clone()]), None, &[place(0.), place(1.)]).is_err(), "mismatched instance material count was accepted");
    assert_eq!(p::mesh_instanced(&instance_prototype, Some(&[red.clone()]), Some(&[place(0.)]), &[place(0.),place(1.)]).err().unwrap(), "path tracer instance materials must match the transform count");
    assert!(p::mesh_instanced(&prepared(&sphere, red), None, Some(&[place(0.)]), &[place(0.), place(1.)]).is_err(), "mismatched motion transform count was accepted");
    p::destroy(&mut tracer);
    println!("pathtracer: spheres, instance materials, motion ok");
}

/// Strands: native curves where the device has them, else one capsule test per segment.
fn strands() {
    if !common::gpu() {
        return;
    }
    let black = p::Environment { sky: rgb(0., 0., 0.), ground: rgb(0., 0., 0.), panels: vec![] };
    let strand_scene = p::Scene {
        objects: vec![],
        spheres: vec![],
        strands: vec![p::Strand {
            points: vec![vec3::create(-0.6, 0., 0.), vec3::zero(), vec3::create(0.6, 0., 0.)],
            thickness: 0.2,
            strand_material: p::material(None, None, Some(rgb(4., 0., 0.)), None, rgb(0., 0., 0.)),
        }],
        environment: black,
        lights: vec![],
    };
    let mut tracer = get(p::create(&pt::options(1), 32, 32, &strand_scene));
    let camera = rays::camera::perspective(Some(0.5), None, None, vec3::create(0., 0., 4.), vec3::zero()).unwrap();
    frame(&mut tracer, &camera);
    let red = pixels(&tracer).iter().enumerate().filter(|(i, v)| i % 4 == 0 && **v > 200).count();
    assert!(red > 0);
    p::destroy(&mut tracer);
    println!("pathtracer: strands ok");
}

fn ribbon_hit_normal() {
    use ogpu_core::{backend as b, types::{BufferDescriptor, BufferUsage, Memory}};
    use rays::material::StrandMethod::{Instanced, Ribbon, Tube};
    if !common::gpu() { return; }
    let black = rgb(0., 0., 0.);
    let segment = |method, x| {
        let mut surface = p::material(None, None, None, None, black.clone());
        surface.strand_method = Some(method);
        p::Strand {
            points: vec![vec3::create(x, -1., 0.), vec3::create(x, 1., 0.)],
            thickness: 0.2, strand_material: surface,
        }
    };
    let mut scene = p::Scene {
        objects: vec![], spheres: vec![], lights: vec![],
        strands: vec![segment(Ribbon, 0.)],
        environment: p::Environment { sky: black.clone(), ground: black.clone(), panels: vec![] },
    };
    let camera = |x| get(rays::camera::perspective(Some(0.00001), None, None, vec3::create(x, 0., 3.), vec3::create(x, 0., 0.)));
    let hit = |tracer: &mut p::PathTracer, x: f64, depth| {
        let output = b::create_buffer(&tracer.device, BufferDescriptor {
            label: Some("strand-normal-test".into()), size: 16, usage: vec![BufferUsage::Storage],
        }, Some(Memory::Shared)).unwrap();
        let slot = tracer.history_slot ^ 1;
        let old = std::mem::replace(&mut tracer.film.as_mut().unwrap().history_geometry[slot], output.clone());
        b::destroy_buffer(&old).unwrap();
        frame(tracer, &camera(x));
        let data = b::read_buffer(&output, 0, 16).unwrap();
        let got: Vec<_> = data.chunks_exact(4).map(|p| f32::from_le_bytes(p.try_into().unwrap())).collect();
        for (got, want) in got.iter().zip([0.5, 0., 0.75f32.sqrt(), depth]) {
            assert!((*got - want).abs() < 0.001, "x={x}: {got} vs {want}");
        }
    };
    let mut tracer = get(p::create(&pt::options(1), 1, 1, &scene));
    hit(&mut tracer, 0.05, 3.);
    p::destroy(&mut tracer);
    scene.strands.extend([segment(Tube, 1.), segment(Instanced, -1.)]);
    let mut tracer = get(p::create(&pt::options(1), 1, 1, &scene));
    hit(&mut tracer, 0.05, 3.);
    hit(&mut tracer, 1.05, 3. - 0.0075f32.sqrt());
    hit(&mut tracer, -0.95, 3. - 0.0075f32.sqrt());
    p::destroy(&mut tracer);
}

fn curve_tube_agreement(method: rays::material::StrandMethod) {
    use rays::material::StrandMethod;
    if !common::gpu() { return; }
    let camera = get(rays::camera::perspective(Some(0.5), None, None, vec3::create(0., 0., 4.), vec3::zero()));
    let black = rgb(0., 0., 0.);
    let mut surface = p::material(Some(0.6), None, None, None, rgb(0.75, 0.55, 0.35));
    surface.strand_method = Some(StrandMethod::Tube);
    let mut scene = p::Scene {
        objects: vec![], spheres: vec![],
        lights: vec![p::rect_light(6., (1., 1.), vec3::zero(), vec3::create(1., 1., 3.))],
        strands: vec![p::Strand {
            points: vec![vec3::create(-0.2, -0.8, 0.), vec3::create(0.2, 0.8, 0.)],
            thickness: 0.12, strand_material: surface,
        }],
        environment: p::Environment { sky: black.clone(), ground: black, panels: vec![] },
    };
    let mut tracer = get(p::create(&p::CreateOptions { spp: Some(4), bounces: Some(1), ..Default::default() }, 40, 40, &scene));
    let tube = capture(&mut tracer, &camera, 2);
    scene.strands[0].strand_material.strand_method = Some(method);
    let mesh = get(p::mesh(None, Some(&scene.strands), &[]));
    get(p::replace_mesh(&mut tracer, &mesh));
    p::private::set_wavefront_override(&mut tracer, None);
    let comparison = capture(&mut tracer, &camera, 2);
    if tracer.gpu.shape.curve_method == flow_shader::trace::Curves::TriangleInstances {
        let vulkan = ogpu_core::impl_::backend().as_deref() == Ok("vulkan");
        assert_eq!(p::private::wavefront_active(&tracer), !vulkan);
    }
    let mut error = 0;
    let mut coverage = 0;
    for (a, b) in tube.chunks_exact(4).zip(comparison.chunks_exact(4)) {
        if a[0] > 8 || b[0] > 8 { coverage += 1; }
        error += (0..3).map(|i| usize::from(a[i].abs_diff(b[i]))).sum::<usize>();
    }
    assert!(coverage > 40, "{coverage} lit pixels");
    let mean = error as f64 / (3 * coverage) as f64;
    assert!(mean < 25., "{method:?} lit-region mean RGB error {mean}/255");
    p::destroy(&mut tracer);
}

fn wavefront_strand_determinism(split_shadows: bool, mixed_materials: bool) {
    if !common::gpu() { return; }
    let black = rgb(0., 0., 0.);
    let mut scene = p::Scene {
        objects: vec![], spheres: vec![],
        lights: vec![p::rect_light(6., (1., 1.), vec3::zero(), vec3::create(1., 1., 3.))],
        strands: vec![p::Strand {
            points: vec![vec3::create(-0.2, -0.8, 0.), vec3::create(0.2, 0.8, 0.)],
            thickness: 0.16, strand_material: matte(),
        }],
        environment: p::Environment { sky: black.clone(), ground: black, panels: vec![] },
    };
    if mixed_materials {
        scene.strands.push(p::Strand {
            points: vec![vec3::create(0.7, -0.8, 0.), vec3::create(0.6, 0.8, 0.)],
            thickness: 0.16, strand_material: metal(),
        });
    }
    let camera = get(rays::camera::perspective(Some(0.5), None, None, vec3::create(0., 0., 4.), vec3::zero()));
    let options = p::CreateOptions { spp: Some(2), bounces: Some(2), ..Default::default() };
    let mut tracer = get(p::create(&options, 40, 40, &scene));
    p::private::set_wavefront_override(&mut tracer, Some("0"));
    let fused = capture(&mut tracer, &camera, 2);
    p::private::set_wavefront_override(&mut tracer, Some(if split_shadows { "split" } else { "1" }));
    let wavefront = capture(&mut tracer, &camera, 2);
    assert!(p::private::wavefront_active(&tracer));
    assert_eq!(p::private::wavefront_shadows_split(&tracer), split_shadows);
    assert_eq!(p::private::wavefront_materials_split(&tracer), mixed_materials);
    let peak = fused.iter().zip(&wavefront).map(|(&a, &b)| a.abs_diff(b)).max().unwrap();
    assert!(fused.iter().any(|&v| v > 32 && v < 255));
    assert!(peak <= 2, "wavefront strand differs by {peak}/255");
    assert_eq!(capture(&mut tracer, &camera, 2), wavefront);
    p::destroy(&mut tracer);

    scene.strands.clear();
    scene.objects = lit_scene().scene.objects;
    let mut tracer = get(p::create(&options, 16, 16, &scene));
    p::private::set_wavefront_override(&mut tracer, Some("0"));
    let fused = capture(&mut tracer, &camera, 1);
    p::private::set_wavefront_override(&mut tracer, Some(if split_shadows { "split" } else { "1" }));
    assert_eq!(capture(&mut tracer, &camera, 1), fused);
    assert!(!p::private::wavefront_active(&tracer));
    p::destroy(&mut tracer);
}

fn image_emission() {
    use rays::mesh::{Vec3Buffer, view::create_packed_owned};
    use rays_math::{color, vec2};

    if !common::gpu() {
        return;
    }
    let texture = get(rays::texture::create_owned(2, 2, vec![
        color::red(), color::rgb(0, 255, 0), color::rgb(0, 0, 255), color::white(),
    ]));
    let screen = get(create_packed_owned(
        None, Some(vec![0, 1, 2, 0, 2, 3]),
        Some(Vec3Buffer::of_planes(vec![0.; 4], vec![0.; 4], vec![1.; 4])),
        None, Some(vec![vec2::create(0., 1.), vec2::create(1., 1.), vec2::create(1., 0.), vec2::create(0., 0.)]),
        Vec3Buffer::of_planes(vec![-1., 1., 1., -1.], vec![-1., -1., 1., 1.], vec![0.; 4]),
    ));
    let black = rgb(0., 0., 0.);
    let mut material = p::material(None, None, Some(rgb(1., 1., 1.)), None, black.clone());
    material.texture = Some(get(rays::texture::private::trace_pixels(&texture)));
    let scene = p::Scene {
        objects: vec![(screen.clone(), material)],
        spheres: vec![], strands: vec![], lights: vec![],
        environment: p::Environment { sky: black.clone(), ground: black, panels: vec![] },
    };
    let camera = get(rays::camera::perspective(Some(0.5), None, None, vec3::create(0., 0., 3.), vec3::zero()));
    let mut tracer = get(p::create(&p::CreateOptions { spp: Some(2), bounces: Some(1), ..Default::default() }, 32, 24, &scene));
    tracer.bands = 1;
    frame(&mut tracer, &camera);
    let one = pixels(&tracer);
    let check = |rgba: &[u8]| {
        let pixel = |x: usize, y: usize| &rgba[(y * 32 + x) * 4..(y * 32 + x) * 4 + 4];
        for (x, y, dominant) in [(3, 3, 0), (28, 3, 1), (3, 20, 2)] {
            let c = pixel(x, y);
            assert!(c[dominant] > 180 && c.iter().take(3).enumerate().all(|(i, &v)| i == dominant || v < 10), "{x},{y}: {c:?}");
        }
        let white = pixel(28, 20);
        assert!(white.iter().take(3).all(|&v| v > 180), "{white:?}");
        let middle = pixel(16, 12);
        assert!(middle.iter().take(3).all(|&v| (50..200).contains(&v)), "{middle:?}");
    };
    check(&one);
    use rays::{canvas, material, scene, scene3};
    let drawn = scene3::mesh(Some(material::unlit(color::white())), Some(scene3::textured(None, texture)), None, Some(scene3::Cull::CullNone), None, screen);
    let solid = get(scene3::create(None, None, None, None, vec![drawn]));
    let canvas = get(canvas::create(32, 24));
    get(canvas::render(None, &canvas, &[scene::view3d(None, &camera, solid)]));
    let image = get(canvas::to_image(&canvas));
    check(&get(rays::image::pixels(&image)));
    get(rays::image::destroy(&image));
    get(canvas::destroy(&canvas));
    p::reset(&mut tracer);
    tracer.bands = 3;
    frame(&mut tracer, &camera);
    assert!(pixels(&tracer) == one, "banded emission differs from a single dispatch");
    p::destroy(&mut tracer);
}

pub const CASES: &[(&str, fn())] = &[
        ("lit", lit),
        ("image_emission", image_emission),
        ("lens", lens),
        ("instanced", instanced),
        ("residency", residency),
        ("cap", cap),
        ("furnace", furnace),
        ("sphere_furnace", sphere_furnace),
        ("materials_motion", materials_motion),
        ("strands", strands),
        ("wavefront_strand_determinism", || wavefront_strand_determinism(false, false)),
        ("wavefront_shadow_determinism", || wavefront_strand_determinism(true, false)),
        ("wavefront_material_determinism", || wavefront_strand_determinism(true, true)),
        ("ribbon_hit_normal", ribbon_hit_normal),
        ("ribbon_tube_agreement", || curve_tube_agreement(rays::material::StrandMethod::Ribbon)),
        ("instanced_strand_tube_agreement", || curve_tube_agreement(rays::material::StrandMethod::Instanced)),
    ];
