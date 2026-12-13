//! Path-traced volume throughput at 1920x1080 on the native device.
//! cargo run [--release] -p rays_pathtracer --example volume_bench -- [scene] [frames]
//! Scenes: sphere (the V0 fixture sphere, 64^3), smoke (a 128^3 smoke plume), smoke-look (smoke with a
//! density remap and dual-lobe phase), smoke-fire (smoke-look with blackbody emission), none (no medium).
//! Prints the warm median and p90 of the device time per frame (queue timestamps when the backend has them)
//! and of the host's submit+wait wall time, samples/s, and Mrays/s from the CPU walker's rays per sample.
use flow_check::ray_host::{self, Hit};
use rays_math::{color::linear, vec3};
use rays_pathtracer::rays_pathtracer as p;
use std::sync::{Arc, atomic::{AtomicU64, Ordering}};
use std::time::Instant;

fn select() {
    #[cfg(any(windows, target_os = "linux"))]
    ogpu_core::impl_::select(ogpu_core::impl_::Impl {
        backend: ogpu_vulkan::impl_::BACKEND,
        create_driver: || ogpu_vulkan::backend::create_with_validation((false, false)),
        live_handles: ogpu_vulkan::impl_::live_handles,
    });
    #[cfg(target_os = "macos")]
    ogpu_core::impl_::select(ogpu_metal::impl_::implementation());
}

fn hash(mut x: u32) -> f64 {
    x ^= x >> 16;
    x = x.wrapping_mul(0x7feb352d);
    x ^= x >> 15;
    x = x.wrapping_mul(0x846ca68b);
    x ^= x >> 16;
    x as f64 / u32::MAX as f64
}

/// Trilinear value noise on a lattice of `cell` voxels.
fn noise(i: usize, j: usize, k: usize, cell: usize, seed: u32) -> f64 {
    let at = |x: usize, y: usize, z: usize| hash((x as u32).wrapping_mul(73856093) ^ (y as u32).wrapping_mul(19349663) ^ (z as u32).wrapping_mul(83492791) ^ seed);
    let (x, y, z) = (i / cell, j / cell, k / cell);
    let f = |a: usize| { let t = (a % cell) as f64 / cell as f64; t * t * (3. - 2. * t) };
    let (fx, fy, fz) = (f(i), f(j), f(k));
    let lerp = |a: f64, b: f64, t: f64| a + (b - a) * t;
    let y0 = lerp(lerp(at(x, y, z), at(x + 1, y, z), fx), lerp(at(x, y + 1, z), at(x + 1, y + 1, z), fx), fy);
    let y1 = lerp(lerp(at(x, y, z + 1), at(x + 1, y, z + 1), fx), lerp(at(x, y + 1, z + 1), at(x + 1, y + 1, z + 1), fx), fy);
    lerp(y0, y1, fz)
}

fn sphere(n: usize) -> Vec<f64> {
    let mut d = Vec::with_capacity(n * n * n);
    for k in 0..n {
        for j in 0..n {
            for i in 0..n {
                let c = |a: usize| 2. * (a as f64 + 0.5) / n as f64 - 1.;
                let r = (c(i).powi(2) + c(j).powi(2) + c(k).powi(2)).sqrt();
                d.push(((0.65 - r) / 0.1).clamp(0., 1.));
            }
        }
    }
    d
}

/// A rising plume: a column widening upward, carved by three octaves of value noise.
fn smoke(n: usize) -> Vec<f64> {
    let mut d = Vec::with_capacity(n * n * n);
    for k in 0..n {
        for j in 0..n {
            for i in 0..n {
                let c = |a: usize| 2. * (a as f64 + 0.5) / n as f64 - 1.;
                let (x, y, z) = (c(i), c(j), c(k));
                let radius = 0.25 + 0.35 * (y + 1.) / 2.;
                let shape = ((radius - (x * x + z * z).sqrt()) / 0.25).clamp(0., 1.) * ((0.95 - y.abs()) / 0.1).clamp(0., 1.);
                let fbm = 0.55 * noise(i, j, k, 16, 1) + 0.3 * noise(i, j, k, 8, 2) + 0.15 * noise(i, j, k, 4, 3);
                d.push((shape * (fbm * 2.2 - 0.7)).max(0.) * 1.5);
            }
        }
    }
    d
}

fn volume(scene: &str) -> Option<p::Volume> {
    let (n, density, absorption, scattering, g) = match scene {
        "sphere" => (64, sphere(64), [0.4, 0.8, 1.6], 3., 0.3),
        "smoke" | "smoke-look" | "smoke-fire" => (128, smoke(128), [0.3, 0.3, 0.35], 6., 0.4),
        _ => return None,
    };
    // smoke-look: the density remap and a dual-lobe phase; smoke-fire: also blackbody emission
    // from a temperature of twice the density above 0.3
    let look = match scene {
        "smoke-look" | "smoke-fire" => rays::volume::Look {
            density_floor: 0.05,
            density_gamma: 1.4,
            ramp: if scene == "smoke-fire" { rays::volume::Ramp::Blackbody } else { rays::volume::Ramp::Constant },
            kelvin: 1500.,
            phase_back: -0.3,
            phase_mix: 0.25,
            ..Default::default()
        },
        _ => Default::default(),
    };
    let temperature = (scene == "smoke-fire").then(|| p::Temperature {
        grid: Arc::new(density.iter().map(|d| 2. * d).collect()),
        emission: [0.05; 3],
        threshold: Some(0.3),
    });
    Some(p::Volume { dye: None, look, resolution: [n; 3], origin: [-1., 0.05, -1.], size: [2.; 3], density: Arc::new(density), absorption, scattering: [scattering; 3], spectral: false, flow: None, anisotropy: g, temperature })
}

fn box_mesh(center: vec3::T, size: vec3::T) -> rays::mesh::Mesh {
    use rays::mesh::{self, view};
    let (hx, hy, hz) = (size.x / 2., size.y / 2., size.z / 2.);
    let faces = [
        ([1., 0., 0.], [0., 1., 0.], [0., 0., 1.]), ([-1., 0., 0.], [0., 0., 1.], [0., 1., 0.]),
        ([0., 1., 0.], [0., 0., 1.], [1., 0., 0.]), ([0., -1., 0.], [1., 0., 0.], [0., 0., 1.]),
        ([0., 0., 1.], [1., 0., 0.], [0., 1., 0.]), ([0., 0., -1.], [0., 1., 0.], [1., 0., 0.]),
    ];
    let (mut ps, mut ns, mut idx) = (Vec::new(), Vec::new(), Vec::new());
    for (n, u, v) in faces {
        let base = ps.len() as i64;
        for (a, b) in [(-1., -1.), (1., -1.), (1., 1.), (-1., 1.)] {
            ps.push(vec3::create(center.x + hx * (n[0] + a * u[0] + b * v[0]), center.y + hy * (n[1] + a * u[1] + b * v[1]), center.z + hz * (n[2] + a * u[2] + b * v[2])));
            ns.push(vec3::create(n[0], n[1], n[2]));
        }
        idx.extend_from_slice(&[base, base + 1, base + 2, base, base + 2, base + 3]);
    }
    let planes = |l: &[vec3::T]| mesh::Vec3Buffer::of_planes(l.iter().map(|v| v.x).collect(), l.iter().map(|v| v.y).collect(), l.iter().map(|v| v.z).collect());
    view::create_packed_owned(None, Some(idx), Some(planes(&ns)), None, None, planes(&ps)).expect("mesh")
}

fn percentile(sorted: &[f64], q: f64) -> f64 {
    sorted[((sorted.len() - 1) as f64 * q).round() as usize]
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let name = args.first().map(String::as_str).unwrap_or("sphere");
    let frames: usize = args.get(1).and_then(|a| a.parse().ok()).unwrap_or(30);
    let (width, height) = (1920, 1080);
    select();
    let lease = renderer::renderer::acquire_gpu().unwrap_or_else(|e| panic!("{}", ogpu_core::error::to_string(&e)));
    let floor_mesh = box_mesh(vec3::create(0., -0.05, 0.), vec3::create(6., 0.1, 6.));
    let floor = (floor_mesh.clone(), p::material(Some(0.8), None, None, None, linear::rgb(0.6, 0.6, 0.6)));
    let scene = p::Scene {
        objects: vec![floor],
        spheres: vec![],
        strands: vec![],
        environment: p::Environment { sky: linear::rgb(0.3, 0.35, 0.45), ground: linear::rgb(0.1, 0.1, 0.1), panels: vec![] },
        lights: vec![p::rect_light(30., (1.5, 1.5), vec3::create(0., 1., 0.), vec3::create(-1.5, 4., 1.5))],
    };
    let camera = rays::camera::perspective(Some(0.8), None, None, vec3::create(0., 1.4, 3.6), vec3::create(0., 0.9, 0.)).unwrap();
    let v = volume(name);
    let mut t = p::create(&p::CreateOptions { spp: Some(1), ..Default::default() }, width, height, &scene).unwrap();
    p::set_volume(&mut t, v.as_ref()).unwrap();
    t.bands = 1;
    p::reset(&mut t);
    // warm: kernel compile and first frames
    for _ in 0..3 {
        p::render(&mut t, &camera).unwrap();
        p::flush(&mut t).unwrap();
    }
    let (mut wall, mut gpu) = (Vec::new(), Vec::new());
    for _ in 0..frames {
        t.bands = 1;
        let start = Instant::now();
        p::render(&mut t, &camera).unwrap();
        p::flush(&mut t).unwrap();
        wall.push(start.elapsed().as_secs_f64());
        if let Some(s) = t.last_frame_gpu {
            gpu.push(s);
        }
    }
    let checksum = rays::image::pixels(&p::image(&t)).unwrap().iter().fold(0u64, |h, &b| (h ^ b as u64).wrapping_mul(0x100000001b3));
    // rays per sample from the CPU walker on a 96x54 crop of the same view
    let calls = Arc::new(AtomicU64::new(0));
    let counter = calls.clone();
    let tris: Vec<[[f64; 3]; 3]> = {
        let view = rays::mesh::view::packed_view(&floor_mesh).unwrap();
        let at = |k: u32| { let q = view.vertices.get(k as usize); [q.x, q.y, q.z] };
        view.indices.chunks_exact(3).map(|c| [at(c[0] as u32), at(c[1] as u32), at(c[2] as u32)]).collect()
    };
    ray_host::register(1, Arc::new(move |q: &[f64]| {
        counter.fetch_add(1, Ordering::Relaxed);
        let sub = |a: [f64; 3], b: [f64; 3]| [a[0] - b[0], a[1] - b[1], a[2] - b[2]];
        let dot = |a: [f64; 3], b: [f64; 3]| a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
        let cross = |a: [f64; 3], b: [f64; 3]| [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]];
        let o = [q[0], q[1], q[2]];
        let k = dot([q[3], q[4], q[5]], [q[3], q[4], q[5]]).sqrt();
        let d = [q[3] / k, q[4] / k, q[5] / k];
        let mut best = ray_host::MISS;
        for (i, [p0, p1, p2]) in tris.iter().enumerate() {
            let (e1, e2) = (sub(*p1, *p0), sub(*p2, *p0));
            let pv = cross(d, e2);
            let det = dot(e1, pv);
            if det.abs() > 1e-12 {
                let tv = sub(o, *p0);
                let (u, qv) = (dot(tv, pv) / det, cross(tv, e1));
                let (vv, tt) = (dot(d, qv) / det, dot(e2, qv) / det);
                if u >= 0. && vv >= 0. && u + vv <= 1. && tt >= q[6] && tt <= q[7] && (!best.hit || tt < best.t) {
                    let n = cross(e1, e2);
                    let l = dot(n, n).sqrt();
                    best = Hit { t: tt, prim: i as i64, u, v: vv, nx: n[0] / l, ny: n[1] / l, nz: n[2] / l, hit: true, instance: 0 };
                }
            }
        }
        best
    }));
    let (cw, ch) = (96, 54);
    let mut small = p::create(&p::CreateOptions { spp: Some(1), ..Default::default() }, cw, ch, &scene).unwrap();
    p::set_volume(&mut small, v.as_ref()).unwrap();
    p::reset(&mut small);
    p::private::cpu_trace(&mut small, &camera, &vec![0.; (4 * cw * ch) as usize]).unwrap();
    let rays_per_sample = calls.load(Ordering::Relaxed) as f64 / (cw * ch) as f64;
    p::destroy(&mut small);
    p::destroy(&mut t);
    renderer::renderer::release_gpu(&lease);
    wall.sort_by(f64::total_cmp);
    gpu.sort_by(f64::total_cmp);
    let samples = (width * height) as f64;
    let profile = if cfg!(debug_assertions) { "debug" } else { "release" };
    let line = |label: &str, v: &[f64]| {
        if v.is_empty() {
            println!("{label}: unavailable");
        } else {
            let (m, p90) = (percentile(v, 0.5), percentile(v, 0.9));
            println!("{label}: median {:.2} ms, p90 {:.2} ms, {:.1} Msamples/s, {:.0} Mrays/s", m * 1e3, p90 * 1e3, samples / m / 1e6, samples * rays_per_sample / m / 1e6);
        }
    };
    println!("volume_bench {name} {profile} {width}x{height} 1 spp/frame, {frames} warm frames, rays/sample {rays_per_sample:.2}, film checksum {checksum:016x}");
    line("gpu", &gpu);
    line("wall submit+wait", &wall);
}
