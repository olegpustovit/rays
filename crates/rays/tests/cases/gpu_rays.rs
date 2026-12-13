//! Native offscreen geometry, World, depth and upload cases release the helper device lease before lifetime assertions.
use crate::common;
use rays::camera;
use rays::canvas;
use rays::material;
use rays::mesh;
use rays::scene::{self, layer};
use rays::scene3 as d3;
use rays::volume;
use rays::world;
use rays_math::{color, mat4, vec3};
use renderer::renderer as rr;
use renderer::scene_execution as se;
use scene_command::ui_batch;
use std::sync::Arc;

fn live_handles() -> i64 {
    ogpu_core::impl_::live_handles().expect("live handles")
}

fn require(condition: bool, message: &str) {
    assert!(condition, "{message}");
}

fn render(canvas_: &canvas::Canvas, density: Option<i64>, scene_: &[scene::Node]) {
    canvas::render(density, canvas_, scene_).unwrap_or_else(|e| fail(&format!("Canvas.render: {e}")));
}

fn stats(canvas_: &canvas::Canvas) -> rr::Stats {
    canvas::private::native_stats(canvas_).expect("native stats")
}

fn rgba(canvas_: &canvas::Canvas, x: i64, y: i64) -> (i64, i64, i64, i64) {
    color::to_tuple(canvas::pixel(canvas_, x, y).expect("pixel").expect("in bounds"))
}

fn snapshot(canvas_: &canvas::Canvas) -> Vec<u8> {
    let image = canvas::to_image(canvas_).expect("to_image");
    let pixels = rays::image::pixels(&image).expect("pixels");
    let _ = rays::image::destroy(&image);
    pixels
}

fn mesh_node(material_: material::Material, cull: d3::Cull, m: &mesh::Mesh) -> d3::Node {
    d3::mesh(Some(material_), None, None, Some(cull), None, m.clone())
}

fn scene_of(nodes: Vec<d3::Node>) -> d3::Scene3 {
    d3::create(None, None, None, None, nodes).expect("scene3")
}

fn gpu_rays_camera_depth() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let canvas_ = canvas::create(32, 32).expect("canvas");
    let plane = mesh::plane(1., 1.).expect("plane");
    let cameras = [
        camera::orthographic(2., vec3::create(0., 0., 2.), vec3::zero()).expect("camera"),
        camera::perspective(None, None, None, vec3::create(0., 0., 0.15), vec3::zero()).expect("camera"),
    ];
    for cam in &cameras {
        let far = d3::translate(vec3::create(0., 0., -0.02), vec![mesh_node(material::unlit(color::red()), d3::Cull::CullNone, &plane)]);
        let near = mesh_node(material::unlit(color::rgb(0, 255, 0)), d3::Cull::CullNone, &plane);
        let s = vec![scene::clear(color::black()), scene::view3d(None, cam, scene_of(vec![near, far]))];
        render(&canvas_, None, &s);
        require(rgba(&canvas_, 16, 16) == (0, 255, 0, 255), "camera native near/far clipping or depth order");
        let first = snapshot(&canvas_);
        render(&canvas_, None, &s);
        require(snapshot(&canvas_) == first, "camera depth retained replay pixels");
        let transforms = [mat4::identity(), mat4::translation(vec3::create(0., 0., -0.02))];
        let instances = d3::instances_array(Some(material::unlit(color::rgb(0, 0, 255))), None, Some(d3::Cull::CullNone), None, plane.clone(), &transforms);
        let s = vec![scene::clear(color::black()), scene::view3d(None, cam, scene_of(vec![instances]))];
        render(&canvas_, None, &s);
        require(rgba(&canvas_, 16, 16) == (0, 0, 255, 255), "camera native instance clipping");
        let first = snapshot(&canvas_);
        render(&canvas_, None, &s);
        require(snapshot(&canvas_) == first, "camera instance retained replay pixels");
    }
    let _ = canvas::destroy(&canvas_);
    assert_eq!(live_handles(), baseline, "camera native live-handle delta");
}

fn gpu_rays_canvas_resize_density() {
    if !common::gpu() {
        return;
    }
    let canvas_ = canvas::create(8, 8).expect("canvas");
    render(&canvas_, None, &[scene::clear(color::rgb(255, 0, 0))]);
    require(rgba(&canvas_, 3, 3) == (255, 0, 0, 255), "canvas clear");
    require(canvas::pixel(&canvas_, 8, 0).expect("pixel").is_none(), "out of bounds pixel");
    let before = snapshot(&canvas_);
    render(&canvas_, None, &[scene::clear(color::rgb(255, 0, 0))]);
    require(snapshot(&canvas_) == before, "repeat render pixels");
    require(canvas::render(Some(0), &canvas_, &[]).is_err(), "density 0 accepted");
    let _ = canvas::destroy(&canvas_);
    require(canvas::render(None, &canvas_, &[]).is_err(), "destroyed canvas rendered");
}

fn tone(linear: f64, exposure: f64) -> i64 {
    let c = color::aces(linear * exposure);
    ((rays::num::fmin(1., rays::num::fmax(0., c)).powf(1. / 2.2) * 255.) + 0.5) as i64
}

fn near(tolerance: i64, name: &str, expected: i64, c: color::T) {
    for (channel, value) in [("r", c.r), ("g", c.g), ("b", c.b)] {
        assert!((value - expected).abs() <= tolerance, "{name}: {channel} channel {value}, expected {expected} +- {tolerance}");
    }
}

fn uniform(l: f64) -> world::World {
    let c = world::rgb(l, l, l);
    world::World {
        layers: vec![world::Entry {
            name: "furnace".to_string(),
            visible: true,
            layer: world::Layer::Gradient { zenith: c, horizon: c, nadir: c, sharpness: 1. },
        }],
        ..world::default()
    }
}

fn sphere() -> d3::Node {
    d3::mesh(Some(material::matte(color::white())), None, None, None, None, sphere_mesh())
}

fn sphere_mesh() -> mesh::Mesh {
    let (segments, rings) = (24_i64, 16_i64);
    let row = segments + 1;
    let normals: Vec<vec3::T> = (0..row * (rings + 1))
        .map(|index| {
            let theta = (index % row) as f64 / segments as f64 * 2. * std::f64::consts::PI;
            let phi = (index / row) as f64 / rings as f64 * std::f64::consts::PI;
            vec3::create(phi.sin() * theta.cos(), phi.cos(), phi.sin() * theta.sin())
        })
        .collect();
    let mut indices = vec![0i64; (segments * rings * 6) as usize];
    for cell in 0..segments * rings {
        let a = (cell / segments * row) + (cell % segments);
        let (b, d) = (a + 1, a + row);
        indices[(cell * 6) as usize..(cell * 6 + 6) as usize].copy_from_slice(&[a, b, d + 1, a, d + 1, d]);
    }
    let planes = |v: &[vec3::T]| mesh::Vec3Buffer::of_planes(v.iter().map(|p| p.x).collect(), v.iter().map(|p| p.y).collect(), v.iter().map(|p| p.z).collect());
    mesh::view::create_packed_owned(None, Some(indices), Some(planes(&normals)), None, None, planes(&normals)).expect("sphere")
}

fn gpu_rays_world_furnace() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let radiance = 0.5;
    let baked = world::bake(Some(1), None, 64, 32, &uniform(radiance)).expect("bake");
    let cam = camera::perspective(None, None, None, vec3::create(0., 0., 4.), vec3::zero()).expect("camera");
    let sphere_node = sphere();
    let scene_ = |baked: &world::Baked| {
        vec![scene::clear(color::black()), scene::view3d(None, &cam, d3::with_world(baked.clone(), &scene_of(vec![sphere_node.clone()])))]
    };
    let canvas_ = canvas::create(64, 64).expect("canvas");
    let uploaded = || stats(&canvas_).uploaded_bytes;
    let pixel = |x: i64, y: i64| canvas::pixel(&canvas_, x, y).expect("pixel").expect("in bounds");
    // Furnace: a white Lambertian under constant L reflects L; the camera map behind it is L too,
    // both through the same tone map.
    let expected = tone(radiance, 1.);
    render(&canvas_, None, &scene_(&baked));
    let first = uploaded();
    near(3, "furnace sphere centre", expected, pixel(32, 32));
    near(1, "camera-map background", expected, pixel(1, 1));
    // One upload per bake: an identical frame re-sends no texture.
    render(&canvas_, None, &scene_(&baked));
    let delta = uploaded() - first;
    require(delta < 16384, &format!("World maps re-uploaded: {delta} bytes"));
    // Color background paints that radiance; only background changed, so the shared maps stay
    // uploaded. Exposure is stops through the tone map.
    let before = uploaded();
    let tinted = world::with_background(&baked, world::Background::Color(world::rgb(0.1, 0.1, 0.1)), Some(1.));
    render(&canvas_, None, &scene_(&tinted));
    let delta = uploaded() - before;
    require(delta < 16384, &format!("background change re-uploaded maps: {delta} bytes"));
    near(1, "color background", tone(0.1, 2.), pixel(1, 1));
    near(3, "exposed sphere", tone(radiance, 2.), pixel(32, 32));
    let clear = world::with_background(&baked, world::Background::Transparent, None);
    render(&canvas_, None, &scene_(&clear));
    require(pixel(1, 1) == color::black(), "transparent background keeps the clear");
    let _ = canvas::destroy(&canvas_);
    // Degenerate drawings draw nothing instead of failing the frame: an empty mesh (a cook with
    // no triangles), a zero-length line, a zero circle.
    let canvas_ = canvas::create(32, 32).expect("canvas");
    let empty = mesh::view::create_owned(Some(mesh::Mode::Triangles), Some(Vec::new()), &[]).expect("empty mesh");
    render(
        &canvas_,
        None,
        &[scene::view3d(None, &cam, scene_of(vec![d3::mesh(None, None, None, None, None, empty), sphere()]))],
    );
    render(
        &canvas_,
        None,
        &[scene::line((4, 4), (4, 4), Some(color::white()), Some(1)).expect("line"), scene::circle((8, 8), 0, Some(color::white()), None).expect("circle")],
    );
    let _ = canvas::destroy(&canvas_);
    assert_eq!(live_handles(), baseline, "World raster native handle delta");
}

/// A World sun straight down (+Z here) through the GPU sun map: the plane under a floating box is
/// darker than beside it, the same scene without a sun shows no patch, and an identical re-render
/// reuses the map.
fn gpu_rays_world_sun_shadow() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let baked = world::bake(Some(1), None, 64, 32, &uniform(0.2)).expect("bake");
    let sun = world::Sun { direction: vec3::unit_z(), radiance: world::rgb(2000., 2000., 2000.), angular_radius: 0.02 };
    let cam = camera::perspective(None, None, None, vec3::create(0., -4., 5.), vec3::zero()).expect("camera");
    let matte = material::matte(color::white());
    let plane = d3::mesh(Some(matte.clone()), None, None, None, None, mesh::plane(8., 8.).expect("plane"));
    let box_ = d3::mesh(Some(matte), None, None, None, None, box_mesh());
    // Rebuilt around the same meshes, a scene keeps its sun map.
    let scene_ = |baked: &world::Baked| {
        vec![
            scene::clear(color::black()),
            scene::view3d(
                None,
                &cam,
                d3::with_world(baked.clone(), &scene_of(vec![plane.clone(), d3::translate(vec3::create(0., 0., 1.5), vec![box_.clone()])])),
            ),
        ]
    };
    let canvas_ = canvas::create(128, 128).expect("canvas");
    let luminance = |p: vec3::T| {
        let s = camera::world_to_screen((0, 0, 128, 128), &cam, p).expect("projection").expect("off screen");
        let c = canvas::pixel(&canvas_, s.x as i64, s.y as i64).expect("pixel").expect("in bounds");
        c.r + c.g + c.b
    };
    let under = vec3::create(0., 0.2, 0.);
    let beside = vec3::create(2.5, 0., 0.);
    let passes = || stats(&canvas_).sun_shadow_passes;
    let with_sun = |s: &world::Sun| world::with_sun(&baked, Some(s.clone()));
    let lit = scene_(&with_sun(&sun));
    render(&canvas_, None, &lit);
    let (shadowed, open) = (luminance(under), luminance(beside));
    require(shadowed + 150 <= open, &format!("no sun shadow under the box: {shadowed} vs {open} beside"));
    let first = passes();
    require(first == 1, &format!("{first} sun map passes, expected 1"));
    render(&canvas_, None, &lit);
    render(&canvas_, None, &scene_(&with_sun(&sun)));
    require(passes() == first, "identical scene re-rendered the sun map");
    let tilted = world::Sun { direction: vec3::normalize(vec3::create(0.3, 0., 1.)), ..sun.clone() };
    render(&canvas_, None, &scene_(&with_sun(&tilted)));
    require(passes() == first + 1, "a moved sun kept the old sun map");
    render(&canvas_, None, &scene_(&baked));
    let (a, b) = (luminance(under), luminance(beside));
    require((a - b).abs() <= 3, &format!("sunless World shows a patch: {a} vs {b}"));
    let _ = canvas::destroy(&canvas_);
    assert_eq!(live_handles(), baseline, "World sun shadow native handle delta");
}

fn box_mesh() -> mesh::Mesh {
    let half = 0.5;
    let faces = [
        (vec3::unit_x(), vec3::unit_y(), vec3::unit_z()),
        (vec3::neg(vec3::unit_x()), vec3::unit_z(), vec3::unit_y()),
        (vec3::unit_y(), vec3::unit_z(), vec3::unit_x()),
        (vec3::neg(vec3::unit_y()), vec3::unit_x(), vec3::unit_z()),
        (vec3::unit_z(), vec3::unit_x(), vec3::unit_y()),
        (vec3::neg(vec3::unit_z()), vec3::unit_y(), vec3::unit_x()),
    ];
    let (mut positions, mut normals, mut indices) = (Vec::new(), Vec::new(), Vec::new());
    for (face, (n, u, v)) in faces.iter().enumerate() {
        for (su, sv) in [(-1., -1.), (1., -1.), (1., 1.), (-1., 1.)] {
            let p = vec3::add(*n, vec3::add(vec3::scale(*u, su), vec3::scale(*v, sv)));
            positions.push(vec3::create(p.x * half, p.y * half, p.z * half));
            normals.push(*n);
        }
        let o = face as i64 * 4;
        indices.extend_from_slice(&[o, o + 1, o + 2, o, o + 2, o + 3]);
    }
    let planes = |v: &[vec3::T]| mesh::Vec3Buffer::of_planes(v.iter().map(|p| p.x).collect(), v.iter().map(|p| p.y).collect(), v.iter().map(|p| p.z).collect());
    mesh::view::create_packed_owned(None, Some(indices), Some(planes(&normals)), None, None, planes(&positions)).expect("box")
}

/// Camera orbit preserves the uploaded Scene3 geometry.
fn gpu_rays_lowering_orbit_uploads() {
    if !common::gpu() {
        return;
    }
    let canvas_ = canvas::create(64, 64).expect("canvas");
    let count = 4096_i64;
    let points: Vec<vec3::T> = (0..count).map(|i| vec3::create(((i % 64) as f64 / 32.) - 1., ((i / 64) as f64 / 32.) - 1., 0.)).collect();
    let indices: Vec<i64> = (0..(count - 2) * 3).map(|i| if i % 3 == 0 { 0 } else { (i / 3) + (i % 3) }).collect();
    let planes = mesh::Vec3Buffer::of_planes(points.iter().map(|p| p.x).collect(), points.iter().map(|p| p.y).collect(), points.iter().map(|p| p.z).collect());
    let normals = mesh::Vec3Buffer::of_planes(vec![0.; count as usize], vec![0.; count as usize], vec![1.; count as usize]);
    let heavy = mesh::view::create_packed_owned(None, Some(indices), Some(normals), None, None, planes).expect("heavy");
    let world_ = scene_of(vec![d3::mesh(Some(material::unlit(color::red())), None, None, None, None, heavy)]);
    let cam_at = |p: vec3::T| camera::orthographic(2., p, vec3::zero()).expect("camera");
    render(&canvas_, None, &[scene::clear(color::black()), scene::view3d(Some((0, 0, 64, 64)), &cam_at(vec3::create(0., 0., 2.)), world_.clone())]);
    let after_first = stats(&canvas_).uploaded_bytes;
    render(&canvas_, None, &[scene::clear(color::black()), scene::view3d(Some((0, 0, 64, 64)), &cam_at(vec3::create(0.2, 0., 2.)), world_)]);
    let delta = stats(&canvas_).uploaded_bytes - after_first;
    require(delta <= 32_768, &format!("camera orbit reuploaded Scene3 vertices ({delta} bytes)"));
    let _ = canvas::destroy(&canvas_);
}

/// A recoloured triangle uploads only its 36-byte attribute stream and coalesces identically.
fn gpu_rays_float32_attribute_stream() {
    if !common::gpu() {
        return;
    }
    let (cam, scene_context) = (camera::orthographic(2., vec3::create(0., 0., 2.), vec3::zero()).expect("camera"), layer::create_cache_context());
    let mut done = false;
    layer::with_cache_context(&scene_context, &mut || {
        let colors = vec![color::rgb(255, 0, 0), color::rgb(0, 255, 0), color::rgb(0, 0, 255)];
        let vertices = mesh::Vec3Buffer::of_planes(vec![-0.70000001, 0.60000001, 0.10000001], vec![-0.60000001, -0.50000001, 0.80000001], vec![0., 0., 0.]);
        let normals = mesh::Vec3Buffer::of_planes(vec![0., 0., 0.], vec![0., 0., 0.], vec![1., 1., 1.]);
        let indices = Arc::new(vec![0u32, 1, 2]);
        let make = |colors: Vec<color::T>| {
            mesh::view::create_packed_shared(None, Some(indices.clone()), Some(normals.clone()), Some(Arc::new(colors)), None, vertices.clone()).expect("mesh")
        };
        let stage = |m: &mesh::Mesh| {
            let s = scene_of(vec![d3::mesh(Some(material::unlit(color::white())), None, None, None, None, m.clone())]);
            layer::stage_native(128, 128, &[scene::view3d(None, &cam, s)]).expect("stage").scene3[0].entries[0].clone()
        };
        let (first, second) = (stage(&make(colors)), stage(&make(vec![color::rgb(255, 255, 0); 3])));
        let configuration = rr::Configuration {
            logical_width: 128,
            logical_height: 128,
            drawable_width: 128,
            drawable_height: 128,
            ..rr::default_configuration()
        };
        let runtime = rr::create_offscreen(&configuration).unwrap();
        let draw = |entry: &se::SampledDraw| {
            rr::prepared_draw(entry.family, Some(entry.blend), entry.texture.clone(), entry.auxiliary.clone(), entry.vertex_attributes.clone(), Some(entry.samples), entry.draw.clone())
        };
        let render_entry = |entry: &se::SampledDraw| {
            rr::draw(Some((0., 0., 0., 1.)), &runtime, &[draw(entry)]).unwrap();
            rr::read_pixels(&runtime, 512).unwrap()
        };
        let current = render_entry(&first);
        let before = rr::stats(&runtime).unwrap().uploaded_bytes;
        let changed = render_entry(&second);
        let uploaded = rr::stats(&runtime).unwrap().uploaded_bytes - before;
        assert!(changed != current, "recolour did not change visible triangle pixels");
        assert!(uploaded == 36, "color edit reuploaded geometry ({uploaded} bytes)");
        let many: Vec<_> = (0..65).map(|_| draw(&second)).collect();
        rr::draw(Some((0., 0., 0., 1.)), &runtime, &many).unwrap();
        let combined = rr::read_pixels(&runtime, 512).unwrap();
        assert!(combined == changed, "coalescing lost the float32 attribute stream");
        let _ = rr::destroy(&runtime);
        done = true;
    });
    assert!(done);
}

/// Native circle rim, packed/singular alpha parity and the 100000-instance single draw.
fn gpu_rays_primitives() {
    if !common::gpu() {
        return;
    }
    let canvas_ = canvas::create(64, 64).expect("canvas");
    let cyan = color::rgb(0, 255, 255);
    let rgba = |c: color::T| ((c.r << 24) | (c.g << 16) | (c.b << 8) | c.a) as u32 as i32;
    let px = |canvas_: &canvas::Canvas| canvas::pixels(canvas_).expect("pixels");
    let mut b = ui_batch::Builder::create();
    b.circle(32., 32., 12., Some(rgba(cyan)), None, 0.).expect("circle");
    let packed = scene::shapes(b.publish().expect("publish"));
    render(&canvas_, None, &[scene::clear(color::black()), scene::circle((32, 32), 12, Some(cyan), None).expect("circle")]);
    let polygon = px(&canvas_);
    render(&canvas_, None, &[scene::clear(color::black()), packed]);
    let sdf = px(&canvas_);
    let boundary: Vec<(f64, f64)> = (0..32)
        .map(|i| {
            let angle = 2. * std::f64::consts::PI * i as f64 / 32.;
            ((32 + (12. * angle.cos()) as i64) as f64, (32 + (12. * angle.sin()) as i64) as f64)
        })
        .collect();
    let distance = |(x, y): (f64, f64), (ax, ay): (f64, f64), (bx, by): (f64, f64)| {
        let (dx, dy) = (bx - ax, by - ay);
        let length2 = dx * dx + dy * dy;
        let t = if length2 == 0. { 0. } else { rays::num::fmax(0., rays::num::fmin(1., ((x - ax) * dx + (y - ay) * dy) / length2)) };
        (x - ax - t * dx).hypot(y - ay - t * dy)
    };
    let mut worst: f64 = 0.;
    for (i, expected) in polygon.iter().enumerate() {
        if sdf[i] != *expected {
            let sample = ((i % 64) as f64 + 0.5, (i / 64) as f64 + 0.5);
            let d = (0..32).map(|k| distance(sample, boundary[k], boundary[(k + 1) % 32])).fold(f64::INFINITY, f64::min);
            worst = worst.max(d);
        }
    }
    require(worst <= 2f64.sqrt(), "circle differs more than one pixel per axis from the reference 32-gon rim");
    let batch = |count: i64| {
        let mut b = ui_batch::Builder::with_capacity(count);
        for i in 0..count {
            b.circle(8. + ((i % 19) as f64 * 2.), 8. + ((i % 13) as f64 * 2.), 3., Some(rgba(color::rgba(40, 120, 180, 70))), None, 0.).expect("circle");
        }
        b.publish().expect("publish")
    };
    let wrap = |nodes: Vec<scene::Node>| {
        vec![scene::clip((7, 9), 43, 37, vec![scene::translate(27, 23, vec![scene::rotate(0.37, vec![scene::scale(1.7, 0.8, nodes)])])])]
    };
    for count in [63, 64, 65] {
        let mut frame = vec![scene::clear(color::black())];
        frame.extend(wrap(vec![scene::shapes(batch(count))]));
        render(&canvas_, None, &frame);
        let expected = px(&canvas_);
        require(expected.iter().any(|p| *p != color::black()), "packed circles drew nothing");
        let single: Vec<scene::Node> = (0..count)
            .map(|i| {
                let mut one = ui_batch::Builder::with_capacity(1);
                one.circle(8. + ((i % 19) as f64 * 2.), 8. + ((i % 13) as f64 * 2.), 3., Some(rgba(color::rgba(40, 120, 180, 70))), None, 0.).expect("circle");
                scene::shapes(one.publish().expect("publish"))
            })
            .collect();
        let mut frame = vec![scene::clear(color::black())];
        frame.extend(wrap(single));
        render(&canvas_, None, &frame);
        require(px(&canvas_) == expected, "packed/singular transform clip alpha parity");
    }
    for count in [63, 64, 65, 100_000] {
        let mut builder = ui_batch::Builder::with_capacity(count);
        let mut reference = vec![scene::clear(color::black())];
        for i in 0..count {
            let (x, y) = (8 + (2 * (i % 19)), 8 + (2 * (i % 13)));
            builder.shape_rect(x as f64, y as f64, 2., 2., rgba(cyan), 0).expect("rect");
            reference.push(scene::rect((x, y), 2, 2, Some(cyan), None).expect("rect"));
        }
        render(&canvas_, None, &reference);
        let expected = px(&canvas_);
        render(&canvas_, None, &[scene::clear(color::black()), scene::shapes(builder.publish().expect("publish"))]);
        require(px(&canvas_) == expected, &format!("legacy/packed rectangle pixels at {count} instances"));
    }
    let dense = batch(100_000);
    render(&canvas_, None, &[scene::clear(color::black()), scene::shapes(dense.clone())]);
    let before = stats(&canvas_);
    render(&canvas_, None, &[scene::clear(color::black()), scene::shapes(dense)]);
    let after = stats(&canvas_);
    require(after.logical_draws - before.logical_draws == 1, "100000 instances one draw");
    require(after.uploaded_bytes == before.uploaded_bytes, "static shapes reuploaded");
    let _ = canvas::destroy(&canvas_);
}

fn gpu_rays_volume_sphere_and_beer_lambert() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let canvas_ = canvas::create(32, 32).expect("canvas");
    let cam = camera::orthographic(2.4, vec3::create(0., 0., 3.), vec3::zero()).expect("camera");

    // 1. Homogeneous absorbing box matches Beer-Lambert exp(-sigma_t * L) per channel over white.
    let box_vol = volume::homogeneous_box([8, 8, 8], vec3::create(-1., -1., -1.), vec3::create(2., 2., 2.), 0.5).expect("box");
    let ink = volume::ink(vec3::create(1.0, 2.0, 0.3), 0.0).expect("ink");
    let ink_scene = d3::create(None, None, None, None, vec![d3::volume(Some(ink), box_vol)]).expect("scene");
    render(&canvas_, None, &[scene::clear(color::white()), scene::view3d(None, &cam, ink_scene)]);
    let (r, g, b, _) = rgba(&canvas_, 16, 16);
    for (chan, got, k) in [("R", r, 1.0f64), ("G", g, 2.0), ("B", b, 0.3)] {
        let expected = (-0.5 * k * 2.0).exp();
        let actual = got as f64 / 255.0;
        require((actual - expected).abs() <= 0.02, &format!("Beer-Lambert {chan}: got {actual:.3} expected {expected:.3}"));
    }

    // 2. Fixture sphere renders lit smoke bounded inside the sphere and matches CPU reference order.
    let sphere = volume::fixture_sphere([24, 24, 24]).expect("sphere");
    let med = volume::smoke(3.0, 0.5, 0.3).expect("smoke");
    let key = rays::light::directional(None, Some(12.0), vec3::create(-0.6, -0.7, -0.4)).expect("light");
    let sphere_scene = d3::create(Some(vec![key]), Some(color::rgb(51, 51, 51)), None, None, vec![d3::volume(Some(med), sphere)]).expect("scene");
    let frame = vec![scene::clear(color::rgb(13, 13, 20)), scene::view3d(None, &cam, sphere_scene)];
    render(&canvas_, None, &frame);
    let corner = rgba(&canvas_, 0, 0);
    let center = rgba(&canvas_, 16, 16);
    let lit = rgba(&canvas_, 20, 12);
    let shadow = rgba(&canvas_, 11, 20);
    require(corner == (13, 13, 20, 255), "volume sphere corner altered background");
    require(center.0 > corner.0, "volume sphere center should brighten over dark background");
    require(lit.0 > shadow.0, "volume sphere lit side should exceed shadowed side");
    let first = snapshot(&canvas_);
    render(&canvas_, None, &frame);
    require(snapshot(&canvas_) == first, "volume sphere replay pixels differed");

    // An offscreen strand changes only the neutral volume's compositing route.
    let (sphere, med, key, _) = sphere_frame();
    let strand = mesh::view::create_owned(Some(mesh::Mode::Lines), None,
        &[vec3::create(10., -1., 0.), vec3::create(10., 1., 0.)]).expect("offscreen strand");
    let strand = mesh::view::with_strand_widths(strand, vec![0.01]).expect("strand width");
    let sphere_scene = |nodes| d3::create(Some(vec![key.clone()]), Some(color::rgb(51, 51, 51)), None, None, nodes).expect("scene");
    let volume = d3::volume(Some(med), sphere);
    let bg = scene::clear(color::rgb(13, 13, 20));
    render(&canvas_, None, &[bg.clone(), scene::view3d(None, &cam, sphere_scene(vec![volume.clone()]))]);
    let two_pass = snapshot(&canvas_);
    let line = mesh_node(material::unlit(color::white()), d3::Cull::CullNone, &strand);
    render(&canvas_, None, &[bg, scene::view3d(None, &cam, sphere_scene(vec![line, volume]))]);
    let one_pass = snapshot(&canvas_);
    let worst = one_pass.iter().zip(&two_pass).map(|(a, b)| a.abs_diff(*b)).max().unwrap();
    assert!(worst <= 1, "neutral volume compositing differed by {worst}/255");

    let _ = canvas::destroy(&canvas_);
    assert_eq!(live_handles(), baseline, "volume native live-handle delta");
}

fn gpu_rays_baked_flow_matches_grid() {
    if !common::gpu() { return; }
    let [nx, ny, nz] = [18, 12, 12];
    let resolution = [nx, ny, nz];
    let origin = vec3::create(-1., -1., -0.5);
    let size = vec3::create(2., 2., 1.);
    let cells = (nx * ny * nz) as usize;
    let raw = Arc::new(vec![0.8; cells]);
    let offset = vec3::create(0.19, 0.13, -0.08);
    let offsets = Arc::new([offset.x, offset.y, offset.z].repeat(cells));
    let flow = volume::create_with_flow_map(resolution, origin, size, raw, None, Some(offsets), None).unwrap();
    let mut medium = volume::smoke(1.0, 0.4, 0.).unwrap();
    medium.emission = volume::emission(vec3::create(0.3, 0.2, 0.1), 0.4, 0.1).unwrap();
    medium.density_scale = 1.25;
    medium.look.density_floor = 0.15;
    medium.look.density_gamma = 1.4;
    medium.flow_strength = 0.9;
    medium.flow_frequency = 8.;
    medium.flow_phase = 0.37;
    let per_sample = |a: f64, p: vec3::T| {
        let b = (a + 0.5).fract();
        let ramp = 1. - (2. * a - 1.).abs();
        let weight = ramp * ramp * (3. - 2. * ramp);
        let pattern = |p: vec3::T| {
            let p = vec3::scale(p, medium.flow_frequency);
            (p.x + 0.41 * p.y).sin() * (p.y + 0.63 * p.z).sin() * (p.z + 0.57 * p.x).sin()
        };
        let pa = pattern(vec3::sub(p, vec3::scale(offset, a)));
        let pb = pattern(vec3::sub(p, vec3::scale(offset, b)));
        medium.look.remap(1.) * (1. + 0.5 * medium.flow_strength * (weight * pa + (1. - weight) * pb - pattern(p)))
    };
    let reference = |phase| {
        let density = (0..nx * ny * nz).map(|i| {
            let p = vec3::create(2. * ((i % nx) as f64 + 0.5) / nx as f64,
                2. * ((i / nx % ny) as f64 + 0.5) / ny as f64, ((i / (nx * ny)) as f64 + 0.5) / nz as f64);
            per_sample(phase, p)
        }).collect();
        volume::create(resolution, origin, size, Arc::new(density), Some(Arc::new(vec![1.; cells]))).unwrap()
    };
    let light = rays::light::directional(None, Some(4.), vec3::create(-0.2, -0.5, -0.8)).unwrap();
    let scene = |medium, grid| d3::create(Some(vec![light.clone()]), None, None, None, vec![d3::volume(Some(medium), grid)]).unwrap();
    let canvas_ = canvas::create(36, 24).unwrap();
    let cam = camera::orthographic(2.4, vec3::create(0., 0., 3.), vec3::zero()).unwrap();
    let orbit = camera::orthographic(2.4, vec3::create(0.4, 0., 3.), vec3::zero()).unwrap();
    let capture = |cam, scene| {
        render(&canvas_, None, &[scene::clear(color::white()), scene::view3d(None, cam, scene)]);
        snapshot(&canvas_)
    };
    let baked_scene = scene(medium, flow.clone());
    let baked = capture(&cam, baked_scene.clone());
    let fills = || canvas::private::native_stats(&canvas_).unwrap().device_volume_fills;
    let initial_fills = fills();
    capture(&orbit, baked_scene);
    assert_eq!(fills(), initial_fills, "camera motion rebaked the density");
    let later = capture(&cam, scene(volume::Medium { flow_phase: 0.62, ..medium }, flow.clone()));
    assert_eq!(fills(), initial_fills + 1, "changing flow phase must update the baked density");
    assert_ne!(baked, later);
    let mut plain = medium;
    plain.density_scale = 1.;
    plain.look.density_floor = 0.;
    plain.look.density_gamma = 1.;
    for (phase, actual) in [(0.37, baked), (0.62, later)] {
        let expected = capture(&cam, scene(plain, reference(phase)));
        let worst = expected.iter().zip(actual).map(|(a, b)| a.abs_diff(b)).max().unwrap();
        println!("raster flow phase {phase}: max channel difference {worst}/255");
        assert!(worst <= 3, "baked grid differs from the reference at phase {phase}");
    }
    // Integrate the continuous flow-modulated field along orthographic rays as a per-sample
    // reference, independent of both grid interpolation and the GPU's jittered march.
    let ink = volume::Medium {
        absorption: vec3::create(1., 1., 1.), scattering: vec3::zero(),
        emission: volume::no_emission(), ..medium
    };
    let rendered = capture(&cam, scene(ink, flow));
    let mut total_error: f64 = 0.;
    let mut worst: f64 = 0.;
    for y in 2..22 {
        for x in 8..28 {
            let px = 1. + (x as f64 + 0.5 - 18.) * 0.1;
            let py = 1. + (12. - y as f64 - 0.5) * 0.1;
            let depth = (0..128).map(|z| per_sample(medium.flow_phase,
                vec3::create(px, py, (f64::from(z) + 0.5) / 128.))).sum::<f64>() / 128.;
            let error = (f64::from(rendered[4 * (y * 36 + x)]) - 255. * (-depth).exp()).abs();
            total_error += error;
            worst = worst.max(error);
        }
    }
    let mae = total_error / 400.;
    println!("raster bake vs continuous per-sample reference: mean {mae:.3}/255, max {worst:.3}/255");
    assert!(mae < 2. && worst < 6.);
    canvas::destroy(&canvas_).unwrap();
}

fn gpu_rays_resident_volume_bounds() {
    if !common::gpu() { return; }
    use ogpu_core::{backend, types::{BufferDescriptor, BufferUsage}};
    thread_local! { static DENSITY: std::cell::RefCell<Option<backend::Buffer>> = const { std::cell::RefCell::new(None) }; }
    struct Resident;
    impl volume::DeviceVolume for Resident {
        fn has_temperature(&self) -> bool { false }
        fn read(&self) -> Result<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>), String> { panic!("raster materialized the density") }
        fn buffers(&self) -> Option<Box<dyn std::any::Any>> {
            let density = DENSITY.with(|cell| cell.borrow().as_ref().unwrap().clone());
            Some(Box::new((density, None::<backend::Buffer>)))
        }
    }
    let lease = rr::acquire_gpu().expect("GPU lease");
    let device = rr::gpu_device(&lease);
    let mut density = vec![0u8; 12 * 8 * 4 * 4];
    let index = 4 * (5 + 12 * (4 + 8));
    density[index..index + 4].copy_from_slice(&2f32.to_le_bytes());
    let buffer = backend::create_buffer(&device, BufferDescriptor {
        label: Some("sparse resident density".into()), size: density.len() as i64,
        usage: vec![BufferUsage::Storage, BufferUsage::CopyDst],
    }, None).expect("density buffer");
    backend::write_buffer(&buffer, 0, &density).expect("write density");
    DENSITY.with(|cell| cell.replace(Some(buffer.clone())));
    let grid = volume::create_device([12, 8, 4], vec3::create(-1., -1., -1.), vec3::create(2., 2., 2.), Arc::new(Resident)).expect("resident grid");
    let cam = camera::orthographic(2.4, vec3::create(0., 0., 3.), vec3::zero()).expect("camera");
    let canvas_ = canvas::create(48, 48).expect("canvas");
    let line = mesh::view::create_owned(Some(mesh::Mode::Lines), None,
        &[vec3::create(10., -1., 0.), vec3::create(10., 1., 0.)]).expect("offscreen strand");
    let line = mesh::view::with_strand_widths(line, vec![0.01]).expect("strand width");
    let volume = d3::volume(Some(volume::smoke(1.0, 0.1, 0.0).unwrap()), grid);
    let frame = |nodes| [scene::clear(color::white()), scene::view3d(None, &cam, scene_of(nodes))];
    render(&canvas_, None, &frame(vec![volume.clone()]));
    let original = snapshot(&canvas_);
    let strand = mesh_node(material::unlit(color::white()), d3::Cull::CullNone, &line);
    render(&canvas_, None, &frame(vec![strand, volume]));
    let bounded = snapshot(&canvas_);
    assert!(original.chunks_exact(4).any(|pixel| pixel[0] < 220));
    let worst = original.iter().zip(bounded).map(|(a, b)| a.abs_diff(b)).max().unwrap();
    assert!(worst <= 1, "resident bounds lost visible density: {worst}/255");
    canvas::destroy(&canvas_).expect("destroy canvas");
    DENSITY.with(|cell| cell.replace(None));
    backend::destroy_buffer(&buffer).expect("destroy density buffer");
    rr::release_gpu(&lease);
}


// ---- V5 raster volume qualification (RTX lane) ----

fn volume_fixture(name: &str) -> String {
    format!("{}/tests/fixtures/volume/{name}.png", env!("CARGO_MANIFEST_DIR"))
}

/// Per-channel tolerance against a golden rendered on this backend family: Vulkan blends and
/// filters a channel off by 1-2 (rays_graph scope_pixels allows the same), CPU drivers by 3.
fn golden_tolerance() -> u8 {
    let lease = rr::acquire_gpu().expect("gpu");
    let cpu = ogpu_core::backend::capabilities(&rr::gpu_device(&lease)).cpu_device;
    rr::release_gpu(&lease);
    if cpu { 3 } else if ogpu_core::impl_::backend().expect("backend") == "vulkan" { 2 } else { 0 }
}

/// Compares the canvas to its golden (refreshed with RAYS_UPDATE_FIXTURES=1); returns a failure line.
fn golden_mismatch(canvas_: &canvas::Canvas, name: &str, tolerance: u8) -> Option<String> {
    let path = volume_fixture(name);
    if std::env::var("RAYS_UPDATE_FIXTURES").as_deref() == Ok("1") {
        std::fs::create_dir_all(std::path::Path::new(&path).parent().expect("dir")).expect("fixture dir");
        canvas::save_png(canvas_, &path).expect("refresh golden");
    }
    let actual = snapshot(canvas_);
    let golden = match rays::image::load(&path) {
        Ok(g) => g,
        Err(e) => return Some(format!("{name}: golden {path}: {e}")),
    };
    let expected = rays::image::pixels(&golden).expect("golden pixels");
    let _ = rays::image::destroy(&golden);
    let worst = actual.iter().zip(&expected).map(|(a, b)| a.abs_diff(*b)).max().unwrap_or(0);
    let different = actual.chunks(4).zip(expected.chunks(4)).filter(|(a, b)| a.iter().zip(*b).any(|(x, y)| x.abs_diff(*y) > tolerance)).count();
    if actual.len() != expected.len() || different != 0 {
        let _ = canvas::save_png(canvas_, &format!("{}/volume_{name}.actual.png", std::env::temp_dir().display()));
        Some(format!("{name}: {different} pixels differ past {tolerance} (max channel {worst})"))
    } else {
        None
    }
}

fn to_byte(v: f64) -> i64 {
    (v.clamp(0., 1.) * 255. + 0.5) as i64
}

/// Worst channel difference and count of pixels past tolerance between the canvas and a CPU
/// reference image of linear RGBA floats (the canvas target is linear RGBA8).
fn cpu_mismatch(canvas_: &canvas::Canvas, reference: &[f64], tolerance: i64) -> (i64, usize) {
    let actual = snapshot(canvas_);
    let mut worst = 0;
    let mut count = 0;
    for (a, r) in actual.chunks(4).zip(reference.chunks(4)) {
        let d = (0..3).map(|c| (a[c] as i64 - to_byte(r[c])).abs()).max().unwrap_or(0);
        worst = worst.max(d);
        count += usize::from(d > tolerance);
    }
    (worst, count)
}

fn sphere_frame() -> (volume::Volume, volume::Medium, rays::light::Light, camera::Camera) {
    let sphere = volume::fixture_sphere([32, 32, 32]).expect("sphere");
    let med = volume::smoke(3.0, 0.5, 0.3).expect("smoke");
    let key = rays::light::directional(None, Some(12.0), vec3::create(-0.6, -0.7, -0.4)).expect("light");
    let cam = camera::orthographic(2.4, vec3::create(0.3, 0.4, 3.), vec3::zero()).expect("camera");
    (sphere, med, key, cam)
}

/// The fixture sphere (32^3, smoke, one key light, ambient 51) matches its golden on this device
/// and the CPU reference ray marcher (`scene_core::volume::render_view`, same jitter) within the
/// filtered tier: half-float 3D texture taps and f32 light volume, 3/255 per channel.
fn gpu_rays_volume_sphere_golden() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let (sphere, med, key, cam) = sphere_frame();
    let (w, h) = (96, 96);
    let canvas_ = canvas::create(w, h).expect("canvas");
    let ambient = color::rgb(51, 51, 51);
    let bg = color::rgb(13, 13, 20);
    let s = d3::create(Some(vec![key.clone()]), Some(ambient), None, None, vec![d3::volume(Some(med), sphere.clone())]).expect("scene");
    render(&canvas_, None, &[scene::clear(bg), scene::view3d(None, &cam, s)]);
    let mut failures: Vec<String> = golden_mismatch(&canvas_, "sphere_96", golden_tolerance()).into_iter().collect();
    let a = 51. / 255.;
    let reference = volume::render_view(&sphere, &med, &mat4::identity(), &cam, (0, 0, w, h), &[key], vec3::create(a, a, a),
        vec3::create(13. / 255., 13. / 255., 20. / 255.), None, true).expect("cpu reference");
    let (worst, count) = cpu_mismatch(&canvas_, &reference, 3);
    if count != 0 {
        failures.push(format!("sphere vs CPU reference: {count} pixels past 3/255 (max {worst})"));
    }
    // A camera orbit re-sends no volume data: the 3D texture, the brick table and the light bake
    // stay cached (only the per-view uniforms change).
    let before = stats(&canvas_).uploaded_bytes;
    let orbit = camera::orthographic(2.4, vec3::create(-0.5, 0.2, 3.), vec3::zero()).expect("camera");
    let s = d3::create(Some(vec![sphere_frame().2]), Some(ambient), None, None, vec![d3::volume(Some(sphere_frame().1), sphere)]).expect("scene");
    render(&canvas_, None, &[scene::clear(bg), scene::view3d(None, &orbit, s)]);
    let delta = stats(&canvas_).uploaded_bytes - before;
    if delta >= 16384 {
        failures.push(format!("camera orbit re-uploaded {delta} bytes"));
    }
    let _ = canvas::destroy(&canvas_);
    assert!(failures.is_empty(), "volume sphere: {}", failures.join("; "));
    assert_eq!(live_handles(), baseline, "volume golden live-handle delta");
}

/// The fixture sphere with every look control (density remap, blackbody emission from density,
/// dual-lobe phase, three scattering octaves over an unshadowed bake, a 24^3 light grid) matches the
/// CPU reference ray marcher within the filtered tier, 3/255 per channel.
fn gpu_rays_volume_look_matches_cpu() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let (sphere, smoke, key, cam) = sphere_frame();
    let look = volume::look(volume::Look {
        cubic_density: false,
        prefilter_density: false,
        density_floor: 0.2,
        density_gamma: 1.5,
        ramp: volume::Ramp::Blackbody,
        kelvin: 3000.,
        phase_back: -0.3,
        phase_mix: 0.3,
        octaves: 3,
        octave_falloff: 0.5,
        light_resolution: 24,
    })
    .expect("look");
    let med = volume::Medium { emission: volume::emission(vec3::create(1., 0.9, 0.8), 0.02, 0.2).expect("emission"), look, ..smoke };
    let (w, h) = (96, 96);
    let canvas_ = canvas::create(w, h).expect("canvas");
    let ambient = color::rgb(51, 51, 51);
    let bg = color::rgb(13, 13, 20);
    let s = d3::create(Some(vec![key.clone()]), Some(ambient), None, None, vec![d3::volume(Some(med), sphere.clone())]).expect("scene");
    render(&canvas_, None, &[scene::clear(bg), scene::view3d(None, &cam, s)]);
    let a = 51. / 255.;
    let reference = volume::render_view(&sphere, &med, &mat4::identity(), &cam, (0, 0, w, h), &[key], vec3::create(a, a, a),
        vec3::create(13. / 255., 13. / 255., 20. / 255.), None, true).expect("cpu reference");
    let (worst, count) = cpu_mismatch(&canvas_, &reference, 3);
    let centre = rgba(&canvas_, w / 2, h / 2);
    let _ = canvas::destroy(&canvas_);
    assert!(count == 0, "look sphere vs CPU reference: {count} pixels past 3/255 (max {worst})");
    assert!(centre.0 > centre.2 + 20, "blackbody core is warm: {centre:?}");
    assert_eq!(live_handles(), baseline, "volume look live-handle delta");
}

/// A homogeneous ink box over white matches Beer-Lambert per channel at every pixel (the CPU
/// reference is exact here: constant density), and an opaque surface inside the box and one in
/// front of it occlude by depth: in front untouched, inside attenuated over the half chord.
fn gpu_rays_volume_beer_lambert_and_depth() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let (w, h) = (48, 48);
    let canvas_ = canvas::create(w, h).expect("canvas");
    let cam = camera::orthographic(2.4, vec3::create(0., 0., 3.), vec3::zero()).expect("camera");
    let box_vol = volume::homogeneous_box([8, 8, 8], vec3::create(-1., -1., -1.), vec3::create(2., 2., 2.), 0.5).expect("box");
    let k = [1.0, 2.0, 0.3];
    let ink = volume::ink(vec3::create(k[0], k[1], k[2]), 0.0).expect("ink");
    let only = d3::create(None, None, None, None, vec![d3::volume(Some(ink), box_vol.clone())]).expect("scene");
    render(&canvas_, None, &[scene::clear(color::white()), scene::view3d(None, &cam, only)]);
    let reference = volume::render_view(&box_vol, &ink, &mat4::identity(), &cam, (0, 0, w, h), &[], vec3::zero(), vec3::create(1., 1., 1.), None, true)
        .expect("cpu reference");
    let (worst, count) = cpu_mismatch(&canvas_, &reference, 1);
    require(count == 0, &format!("Beer-Lambert box: {count} pixels past 1/255 of exp(-sigma_t L) (max {worst})"));
    let (r, g, b, _) = rgba(&canvas_, w / 2, h / 2);
    for (chan, got, kc) in [("R", r, k[0]), ("G", g, k[1]), ("B", b, k[2])] {
        let expected = to_byte((-0.5 * kc * 2.0f64).exp());
        require((got - expected).abs() <= 1, &format!("Beer-Lambert {chan}: got {got} expected {expected}"));
    }

    // Surfaces: the left half behind an unlit plane at z = 0 (inside the box), the upper right
    // quadrant behind an unlit plane at z = 1.5 (in front of the box).
    let plane = mesh::plane(1.2, 2.4).expect("plane");
    let small = mesh::plane(1.0, 1.0).expect("plane");
    let gray = material::unlit(color::rgb(200, 180, 120));
    let blue = material::unlit(color::rgb(40, 90, 220));
    let surfaces = || vec![
        d3::translate(vec3::create(-0.6, 0., 0.), vec![mesh_node(gray.clone(), d3::Cull::CullNone, &plane)]),
        d3::translate(vec3::create(0.6, 0.6, 1.5), vec![mesh_node(blue.clone(), d3::Cull::CullNone, &small)]),
    ];
    render(&canvas_, None, &[scene::clear(color::white()), scene::view3d(None, &cam, scene_of(surfaces()))]);
    let plain = snapshot(&canvas_);
    let mut nodes = surfaces();
    nodes.push(d3::volume(Some(ink), box_vol));
    render(&canvas_, None, &[scene::clear(color::white()), scene::view3d(None, &cam, scene_of(nodes))]);
    let mixed = snapshot(&canvas_);
    let at = |img: &[u8], x: i64, y: i64| -> [i64; 3] { let o = ((y * w + x) * 4) as usize; [img[o] as i64, img[o + 1] as i64, img[o + 2] as i64] };
    // Pixel centres: x in [-1.2, 1.2] over 48 columns, 0.05 a pixel; the box spans columns 4..44.
    for (x, y, chord, name) in [(12, 30, 1.0, "behind z=0 plane"), (36, 36, 2.0, "open box"), (36, 12, 0.0, "front plane")] {
        let before = at(&plain, x, y);
        let after = at(&mixed, x, y);
        for c in 0..3 {
            let expected = to_byte(before[c] as f64 / 255. * (-0.5 * k[c] * chord).exp());
            require((after[c] - expected).abs() <= 1, &format!("{name} ({x},{y}) channel {c}: got {} expected {expected} (surface {})", after[c], before[c]));
        }
    }
    let _ = canvas::destroy(&canvas_);
    assert_eq!(live_handles(), baseline, "volume depth live-handle delta");
}

/// Scene3 frames without a volume render byte-identical to their goldens, which were rendered
/// before the volume optimisations (base 41e69474a): lit sphere, instances, World furnace sphere.
fn gpu_rays_volume_free_parity() {
    if !common::gpu() {
        return;
    }
    common::release_keepalive();
    let baseline = live_handles();
    let canvas_ = canvas::create(64, 64).expect("canvas");
    let cam = camera::perspective(None, None, None, vec3::create(0.4, 0.7, 4.), vec3::zero()).expect("camera");
    let key = rays::light::directional(None, Some(1.5), vec3::create(-0.6, -0.7, -0.4)).expect("light");
    let lit = d3::create(Some(vec![key]), Some(color::rgb(40, 40, 40)), None, None, vec![sphere()]).expect("scene");
    let plane = mesh::plane(0.6, 0.6).expect("plane");
    let transforms: Vec<mat4::T> = (0..9).map(|i| mat4::translation(vec3::create((i % 3) as f64 - 1., (i / 3) as f64 - 1., -(i as f64) * 0.1))).collect();
    let inst = scene_of(vec![d3::instances_array(Some(material::matte(color::rgb(200, 120, 60))), None, Some(d3::Cull::CullNone), None, plane, &transforms)]);
    let baked = world::bake(Some(1), None, 64, 32, &uniform(0.5)).expect("bake");
    let furnace = d3::with_world(baked, &scene_of(vec![sphere()]));
    let mut failures = Vec::new();
    for (name, s) in [("parity_lit", lit), ("parity_instances", inst), ("parity_world", furnace)] {
        render(&canvas_, None, &[scene::clear(color::rgb(10, 20, 30)), scene::view3d(None, &cam, s)]);
        failures.extend(golden_mismatch(&canvas_, name, 0));
    }
    let _ = canvas::destroy(&canvas_);
    assert!(failures.is_empty(), "volume-free frames changed: {}", failures.join("; "));
    assert_eq!(live_handles(), baseline, "parity live-handle delta");
}


/// Deterministic smoke-like plume in the box [-1, 1]^3: a column rising along +y that widens and
/// wobbles, modulated by three octaves of separable sine turbulence (most cells are empty).
fn smoke_plume(n: i64) -> volume::Volume {
    let nn = n as usize;
    let c: Vec<f64> = (0..nn).map(|i| (i as f64 + 0.5) / n as f64).collect();
    let octaves = [(7.0, 0.3, 1.1, 2.3, 0.5), (15.0, 1.7, 0.4, 2.9, 0.25), (31.0, 2.2, 3.1, 0.7, 0.125)];
    let table = |f: f64, p: f64| -> Vec<f64> { c.iter().map(|x| (x * f + p).sin()).collect() };
    let tx: Vec<Vec<f64>> = octaves.iter().map(|o| table(o.0, o.1)).collect();
    let ty: Vec<Vec<f64>> = octaves.iter().map(|o| table(o.0 * 1.3, o.2)).collect();
    let tz: Vec<Vec<f64>> = octaves.iter().map(|o| table(o.0 * 0.9, o.3)).collect();
    let cx: Vec<f64> = c.iter().map(|y| 0.5 + 0.12 * (y * 9.0).sin() * y).collect();
    let cz: Vec<f64> = c.iter().map(|y| 0.5 + 0.10 * (y * 7.0 + 1.0).cos() * y).collect();
    let radius: Vec<f64> = c.iter().map(|y| 0.06 + 0.32 * y).collect();
    let mut d = Vec::with_capacity(nn * nn * nn);
    for k in 0..nn {
        for j in 0..nn {
            for i in 0..nn {
                let (dx, dz) = (c[i] - cx[j], c[k] - cz[j]);
                let r2 = (dx * dx + dz * dz) / (radius[j] * radius[j]);
                if r2 >= 1.0 || c[j] > 0.94 || c[j] < 0.04 {
                    d.push(0.0);
                    continue;
                }
                let t: f64 = (0..3).map(|o| octaves[o].4 * tx[o][i] * ty[o][j] * tz[o][k]).sum();
                d.push(((1.0 - r2) * (0.55 + t)).max(0.0) * 2.0);
            }
        }
    }
    volume::create([n, n, n], vec3::create(-1., -1., -1.), vec3::create(2., 2., 2.), Arc::new(d), None).expect("plume")
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    sorted[((sorted.len() - 1) as f64 * p).round() as usize]
}

/// 1920x1080 ray-march timings, opt-in (RAYS_VOL_PERF=1, with RAYS_SLOW=1 for the 60 s limit).
/// Vulkan has no GPU timestamps in OGPU yet, so each sample is the warm wall time of render +
/// one-pixel readback (submit + wait); the same for a volume-free frame is reported so the
/// volume's own cost is the difference. "stream" renders 20 frames back to back, then reads once.
/// Lines go to stderr and to RAYS_VOL_PERF_OUT when set; RAYS_VOL_PNG_DIR keeps each frame as a PNG.
fn gpu_rays_volume_perf() {
    if !common::gpu() || std::env::var("RAYS_VOL_PERF").as_deref() != Ok("1") {
        return;
    }
    common::release_keepalive();
    let (w, h) = (1920, 1080);
    let iterations = 24;
    let canvas_ = canvas::create(w, h).expect("canvas");
    let cam = camera::perspective(None, None, None, vec3::create(0.3, 0.4, 3.3), vec3::create(0., 0.05, 0.)).expect("camera");
    let key = rays::light::directional(None, Some(6.0), vec3::create(-0.6, -0.7, -0.4)).expect("light");
    let smoke = volume::smoke(3.0, 0.5, 0.3).expect("smoke");
    let mut fine = smoke;
    fine.steps = 256;
    let mut one = smoke;
    one.steps = 1;
    let ink = volume::ink(vec3::create(3.0, 4.0, 1.5), 0.0).expect("ink");
    let floor = d3::transform(mat4::mul(&mat4::translation(vec3::create(0., -0.3, 0.)), &mat4::rotation_x(-std::f64::consts::FRAC_PI_2)),
        vec![mesh_node(material::matte(color::rgb(150, 150, 150)), d3::Cull::CullNone, &mesh::plane(4., 4.).expect("plane"))]);
    let profile = if cfg!(debug_assertions) { "debug" } else { "release" };
    let started = std::time::Instant::now();
    let sphere64 = volume::fixture_sphere([64, 64, 64]).expect("sphere");
    let plume128 = smoke_plume(128);
    let plume256 = smoke_plume(256);
    let occupied = volume::density(&plume256).iter().filter(|v| **v > 0.0).count() as f64 / volume::cells(&plume256) as f64;
    let mut lines = vec![format!("# {profile} {w}x{h} iterations {iterations}; plume256 occupancy {:.3}; fields built in {:.2}s", occupied, started.elapsed().as_secs_f64())];
    let cases: Vec<(&str, Vec<d3::Node>)> = vec![
        ("empty", vec![]),
        ("floor_only", vec![floor.clone()]),
        ("sphere64", vec![d3::volume(Some(smoke), sphere64)]),
        ("plume128", vec![d3::volume(Some(smoke), plume128.clone())]),
        ("plume256", vec![d3::volume(Some(smoke), plume256.clone())]),
        ("plume256_steps256", vec![d3::volume(Some(fine), plume256.clone())]),
        ("plume128_floor", vec![floor, d3::volume(Some(smoke), plume128)]),
        ("plume256_steps1", vec![d3::volume(Some(one), plume256.clone())]),
        ("plume256_ink", vec![d3::volume(Some(ink), plume256.clone())]),
    ];
    let mut out = |line: String| {
        eprintln!("VOLPERF {line}");
        lines.push(line);
    };
    for (name, nodes) in cases {
        let s = d3::create(Some(vec![key.clone()]), Some(color::rgb(40, 40, 40)), None, None, nodes).expect("scene");
        let frame = vec![scene::clear(color::rgb(13, 13, 20)), scene::view3d(None, &cam, s)];
        let wait = || { let _ = rgba(&canvas_, 0, 0); };
        let t = std::time::Instant::now();
        render(&canvas_, None, &frame);
        wait();
        let cold = t.elapsed().as_secs_f64() * 1e3;
        for _ in 0..3 {
            render(&canvas_, None, &frame);
            wait();
        }
        let mut samples: Vec<f64> = (0..iterations).map(|_| {
            let t = std::time::Instant::now();
            render(&canvas_, None, &frame);
            wait();
            t.elapsed().as_secs_f64() * 1e3
        }).collect();
        samples.sort_by(f64::total_cmp);
        let t = std::time::Instant::now();
        for _ in 0..20 {
            render(&canvas_, None, &frame);
        }
        wait();
        let stream = t.elapsed().as_secs_f64() * 1e3 / 20.0;
        out(format!("{profile} {name} median {:.3} p90 {:.3} min {:.3} stream {:.3} cold {:.1} ms",
            percentile(&samples, 0.5), percentile(&samples, 0.9), samples[0], stream, cold));
        if let Ok(dir) = std::env::var("RAYS_VOL_PNG_DIR") {
            let _ = canvas::save_png(&canvas_, &format!("{dir}/{profile}-{name}.png"));
        }
    }
    // The same plume on a 64x64 canvas: what does not scale with pixels.
    let small = canvas::create(64, 64).expect("canvas");
    for (name, nodes) in [("small_empty", vec![]), ("small_plume256", vec![d3::volume(Some(smoke), plume256.clone())])] {
        let s = d3::create(Some(vec![key.clone()]), Some(color::rgb(40, 40, 40)), None, None, nodes).expect("scene");
        let frame = vec![scene::clear(color::rgb(13, 13, 20)), scene::view3d(None, &cam, s)];
        for _ in 0..3 {
            render(&small, None, &frame);
        }
        let mut samples: Vec<f64> = (0..iterations).map(|_| {
            let t = std::time::Instant::now();
            render(&small, None, &frame);
            let _ = rgba(&small, 0, 0);
            t.elapsed().as_secs_f64() * 1e3
        }).collect();
        samples.sort_by(f64::total_cmp);
        out(format!("{profile} {name} 64x64 median {:.3} p90 {:.3} ms", percentile(&samples, 0.5), percentile(&samples, 0.9)));
    }
    let _ = canvas::destroy(&small);
    if let Ok(path) = std::env::var("RAYS_VOL_PERF_OUT") {
        let mut text = std::fs::read_to_string(&path).unwrap_or_default();
        text.push_str(&lines.join("\n"));
        text.push('\n');
        std::fs::write(&path, text).expect("perf out");
    }
    let _ = canvas::destroy(&canvas_);
}

pub const CASES: &[(&str, fn())] = &[
    ("gpu_rays_primitives", gpu_rays_primitives),
    ("gpu_rays_camera_depth", gpu_rays_camera_depth),
    ("gpu_rays_canvas_resize_density", gpu_rays_canvas_resize_density),
    ("gpu_rays_world_furnace", gpu_rays_world_furnace),
    ("gpu_rays_world_sun_shadow", gpu_rays_world_sun_shadow),
    ("gpu_rays_lowering_orbit_uploads", gpu_rays_lowering_orbit_uploads),
    ("gpu_rays_float32_attribute_stream", gpu_rays_float32_attribute_stream),
    ("gpu_rays_volume_sphere_and_beer_lambert", gpu_rays_volume_sphere_and_beer_lambert),
    ("gpu_rays_resident_volume_bounds", gpu_rays_resident_volume_bounds),
    ("gpu_rays_baked_flow_matches_grid", gpu_rays_baked_flow_matches_grid),
    ("gpu_rays_volume_sphere_golden", gpu_rays_volume_sphere_golden),
    ("gpu_rays_volume_look_matches_cpu", gpu_rays_volume_look_matches_cpu),
    ("gpu_rays_volume_beer_lambert_and_depth", gpu_rays_volume_beer_lambert_and_depth),
    ("gpu_rays_volume_free_parity", gpu_rays_volume_free_parity),
    ("gpu_rays_volume_perf", gpu_rays_volume_perf),
];

/// A failed check panics: the window harness releases the shared Vulkan device, then exits 101.
/// (process::exit with the device still leased hangs in driver teardown on Windows/NVIDIA.)
fn fail(message: &str) -> ! {
    panic!("{message}")
}
