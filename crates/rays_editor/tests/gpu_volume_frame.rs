//! A resident smoke step drawn into a raster frame: the volume stays on the device end to end
//! (no payload readback, no host materialisation), matches the host route's image, and the
//! end-to-end frame (cook + render + wait) is timed (RAYS_VOL_FRAME_BENCH=1, with RAYS_SLOW=1).
#[allow(unused_imports)]
#[path = "../../flow_gpu/tests/common/mod.rs"]
mod common;

use std::sync::Arc;
use std::time::Instant;

use flow_gpu::host;
use flow_ir::flow_ir::gpu;
use flow_sop::{lisp_sop, lower};
use flow_syntax::syntax;
use ogpu_core::backend as ogpu;
use rays::{camera, canvas, scene, scene3 as d3};
use rays_math::{color, vec3};
use sop::{context, node, payload, session, volume};

fn ok<T>(result: Result<T, rays_diagnostic::Diagnostic>) -> T {
    result.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}

/// A smoke box seeded with a dense lower blob and a warm source, stepped by the production node.
fn source(n: i64, sweeps: i64) -> String {
    format!(r#"(workspace volume_frame
      (defn seed :context value [(k : float)]
        (let* [s (volume_shape [{n} {n} {n}] [-1 -1 -1] [2 2 2])
               count (grid_count s)
               blob (map (fn [(i : int)]
                      (let* [p (grid_position s i) d (- 0.55 (length (- p [0.0 -0.4 0.0])))]
                        (* k (max 0.0 (min 1.0 (* d 6.0))))))
                    (array/range count :type int))]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
            :velocity (array/vec3 count [0.0 0.0 0.0]) :density blob :temperature blob}}))
      (graph simulation :context sop
        (sop/smoke_solve (sop/volume_pack (seed 1.0)) (sop/volume_pack (seed 0.5))
          :dt 0.04 :sweeps {sweeps} :buoyancy 2.0)))"#)
}

struct Rig {
    host: host::T,
    queue: ogpu::Queue,
    root: node::T,
    session: session::T,
}

fn rig(n: i64, sweeps: i64) -> Rig {
    rig_for_source(&source(n, sweeps), "simulation", false)
}

fn rig_for_source(source: &str, name: &str, defer: bool) -> Rig {
    let lease = common::lease();
    let host = host::create(&|| 0.0, &lease);
    let config = gpu::Config { backend: Some(Arc::from(host::backend(&host))), fast: true, policy: gpu::Policy::Qualification, ..gpu::default() };
    let forms = syntax::parse(source).unwrap();
    let workspace = ok(lower::workspace(None, vec![], lower::Options { gpu: config, defer, ..Default::default() }, &forms));
    let graph = workspace.graphs.iter().find(|g| g.name == name).unwrap();
    let root = lisp_sop::root(&workspace, graph).unwrap();
    Rig { host, queue: renderer::renderer::gpu_queue(&lease), root, session: session::create(8, 2 << 30).unwrap() }
}

const REFINED_INK_SOURCE: &str = r#"(workspace refined_ink_host
      (defn seed :context value [(n : float) (v : vec3)]
        (let* [s (volume_shape [n n n] [-1 -1 -1] [2 2 2])
               field (exact (grid_map s (fn [(p : vec3)] (* (max 0.0 (- 1.0 (length p))) v))))]
          (assoc s :dye field)))
      (graph dye :context sop (sop/volume_pack (seed 48.0 [0.8 0.2 0.1])))
      (graph velocity :context sop
        (let* [s (volume_shape [24 24 24] [-1 -1 -1] [2 2 2])]
          (sop/volume_pack (assoc s :velocity (exact (grid_map s (fn [(p : vec3)] (* -0.1 p))))))))
      (graph simulation :context sop
        (sop/ink_solve_refined (ref velocity) (ref dye) (ref velocity) (ref dye)
          :dt 0.04 :sweeps 2 :dye_advection "donor")))"#;

/// A deferred procedural dye grid must be born on the device.
fn gpu_refined_ink_source_is_resident() {
    if !common::gpu() { return; }
    let mut seeds = rig_for_source(REFINED_INK_SOURCE, "dye", true);
    let seed = cook(&mut seeds, 0);
    let source_is_resident = !volume::device(&seed).is_empty() && !volume::on_host(&seed);
    let source_reads = host::stats(&seeds.host).payload_readback_bytes;
    drop(seed);
    close(seeds);
    assert!(source_is_resident, "the computed dye source must be born on the device");
    assert_eq!(source_reads, 0);
}

/// The procedural inputs and refined solver output must reach the tracer without a readback.
fn gpu_refined_ink_trace_host_footprint() {
    if !common::gpu() { return; }
    use rays_editor::editor_renderer;
    use rays_pathtracer::rays_pathtracer as trace;

    let mut rig = rig_for_source(REFINED_INK_SOURCE, "simulation", true);
    let baseline = mem_sys::phys_footprint();
    let rust_baseline = mem_sys::peak_allocated_bytes();
    let materialised = volume::materialisations();
    let readback = host::stats(&rig.host).payload_readback_bytes;
    let cooked = cook(&mut rig, 0);
    let output_is_resident = !volume::device(&cooked).is_empty() && !volume::on_host(&cooked);
    let scratch_released = host::trim_resident_scratch(&rig.host, true);
    assert_eq!(host::trim_resident_scratch(&rig.host, true), 0);
    let vol = rays_editor::cook::volume_of_sop(&cooked).unwrap();
    let medium = rays::volume::Medium {
        look: rays::volume::Look { cubic_density: true, ..Default::default() },
        ..rays::volume::smoke(3.0, 0.5, 0.3).unwrap()
    };
    let scene = d3::create(None, None, None, None, vec![d3::volume(Some(medium), vol)]).unwrap();
    let (_, mesh, first, volume) = editor_renderer::traced_scene(&editor_renderer::empty_meshes(), &scene).unwrap();
    let input = trace::Scene {
        objects: vec![first], spheres: vec![], strands: vec![], lights: vec![],
        environment: trace::Environment { sky: trace::Linear_color::rgb(0.65, 0.65, 0.65),
            ground: trace::Linear_color::rgb(0.65, 0.65, 0.65), panels: vec![] },
    };
    let mut tracer = trace::create(&trace::CreateOptions { spp: Some(1), bounces: Some(1), ..Default::default() }, 16, 16, &input).unwrap();
    trace::replace_mesh(&mut tracer, &mesh).unwrap();
    trace::set_scene_volume(&mut tracer, volume.as_ref()).unwrap();
    let camera = camera::perspective(None, None, None, vec3::create(0., 0., 4.), vec3::zero()).unwrap();
    trace::render(&mut tracer, &camera).unwrap();
    trace::flush(&mut tracer).unwrap();
    let footprint = baseline.zip(mem_sys::phys_footprint()).map(|(before, after)| after - before);
    let rust_peak = mem_sys::peak_allocated_bytes() - rust_baseline;
    let reads = host::stats(&rig.host).payload_readback_bytes - readback;
    let materialisations = volume::materialisations() - materialised;
    trace::set_scene_volume(&mut tracer, None).unwrap();
    drop((cooked, scene, volume));
    let warm = cook(&mut rig, 1);
    let warm_is_resident = !volume::device(&warm).is_empty() && !volume::on_host(&warm);
    drop(warm);
    trace::destroy(&mut tracer);
    close(rig);

    assert!(output_is_resident && warm_is_resident);
    assert!(scratch_released > 0, "offline tracing should release idle solver buffers");
    assert_eq!(materialisations, 0);
    assert_eq!(reads, 0);
    println!("refined ink cook plus trace: released {scratch_released} scratch bytes, private footprint delta {footprint:?}, Rust peak increase {rust_peak}");
    assert!(footprint.is_none_or(|bytes| bytes < 256 * 1024 * 1024));
    assert!(rust_peak < 64 * 1024 * 1024);
}

/// A dyed medium over the resident refined ink step: the tracer builds its dye table on the device from
/// the solver's dye grid, so tracing reads nothing back and materialises nothing; the image matches the
/// host route (the same step read back, its dye table built on the host) within 3/255 per channel.
fn gpu_refined_ink_dye_trace_stays_resident() {
    if !common::gpu() { return; }
    use rays_editor::editor_renderer;
    use rays_pathtracer::rays_pathtracer as trace;

    let mut rig = rig_for_source(REFINED_INK_SOURCE, "simulation", true);
    let cooked = cook(&mut rig, 0);
    let output_is_resident = !volume::device(&cooked).is_empty() && !volume::on_host(&cooked);
    let medium = rays::volume::Medium {
        dye_absorption: [vec3::create(6.0, 0.6, 0.3), vec3::create(0.4, 5.0, 0.8), vec3::create(0.2, 0.4, 4.0)],
        ..rays::volume::smoke(1.5, 0.0, 0.3).unwrap()
    };
    let camera = camera::perspective(None, None, None, vec3::create(0., 0., 4.), vec3::zero()).unwrap();
    let render = |vol: rays::volume::Volume| -> Result<Vec<u8>, String> {
        let scene = d3::create(None, None, None, None, vec![d3::volume(Some(medium), vol)]).unwrap();
        let (_, mesh, first, volume) = editor_renderer::traced_scene(&editor_renderer::empty_meshes(), &scene)?;
        let input = trace::Scene {
            objects: vec![first], spheres: vec![], strands: vec![], lights: vec![],
            environment: trace::Environment { sky: trace::Linear_color::rgb(0.8, 0.8, 0.8),
                ground: trace::Linear_color::rgb(0.8, 0.8, 0.8), panels: vec![] },
        };
        let mut tracer = trace::create(&trace::CreateOptions { spp: Some(4), bounces: Some(2), ..Default::default() }, 32, 32, &input)?;
        let result = (|| {
            trace::replace_mesh(&mut tracer, &mesh)?;
            trace::set_scene_volume(&mut tracer, volume.as_ref())?;
            trace::render(&mut tracer, &camera)?;
            trace::flush(&mut tracer)?;
            rays::image::pixels(&trace::image(&tracer))
        })();
        trace::destroy(&mut tracer);
        result
    };
    let (readback, materialised) = (host::stats(&rig.host).payload_readback_bytes, volume::materialisations());
    let device = rays_editor::cook::volume_of_sop(&cooked).and_then(|vol| {
        let resident = rays::volume::device(&vol).is_some();
        render(vol).map(|pixels| (resident, pixels))
    });
    let reads = host::stats(&rig.host).payload_readback_bytes - readback;
    let materialisations = volume::materialisations() - materialised;
    let host_route = volume::materialise(&cooked).map_err(|d| rays_diagnostic::to_string(&d))
        .and_then(|_| rays_editor::cook::volume_of_sop(&cooked)).and_then(render);
    drop(cooked);
    close(rig);

    assert!(output_is_resident);
    let (resident, device) = device.unwrap();
    assert!(resident, "the scene volume must keep the solver's device grids");
    assert_eq!((reads, materialisations), (0, 0), "a resident dye trace reads back {reads} bytes, materialises {materialisations}");
    let host_px = host_route.unwrap();
    let worst = device.iter().zip(&host_px).map(|(a, b)| a.abs_diff(*b)).max().unwrap_or(255);
    // the ink seed is dye [0.8 0.2 0.1]: dye 0 absorbs red, so the plume reads cyan against grey
    let tinted = device.chunks_exact(4).filter(|p| u16::from(p[2]) > u16::from(p[0]) + 20).count();
    println!("resident dye trace: max channel difference {worst}/255 against the host route, {tinted} tinted pixels");
    assert!(worst <= 3, "device and host dye routes differ by {worst}/255");
    assert!(tinted > 50, "the dye must colour the plume ({tinted} tinted pixels)");
}

fn cook(rig: &mut Rig, frame: i64) -> volume::T {
    let context = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
    payload::volume(&ok(session::cook(&mut rig.session, None, &context, &rig.root)).payload).unwrap()
}

fn frame_of(vol: &rays::volume::Volume) -> Vec<scene::Node> {
    frame_with(vol, bench_medium())
}

/// The bench's medium: smoke, or with RAYS_VOL_LOOK=1 the same smoke with every look control on
/// (remap, blackbody glow, dual lobe, four octaves) at the default quality, and with RAYS_VOL_LOOK=2
/// also at the plume's quality (160 steps, 96 light steps, a 128^3 light grid).
fn bench_medium() -> rays::volume::Medium {
    let smoke = rays::volume::smoke(3.0, 0.5, 0.3).expect("smoke");
    let level = std::env::var("RAYS_VOL_LOOK").ok().and_then(|v| v.parse::<i64>().ok()).unwrap_or(0);
    if level == 0 {
        return smoke;
    }
    let look = rays::volume::Look {
        density_floor: 0.05,
        density_gamma: 1.4,
        ramp: rays::volume::Ramp::Blackbody,
        kelvin: 2500.,
        phase_back: -0.3,
        phase_mix: 0.25,
        octaves: 4,
        light_resolution: if level >= 2 { 128 } else { 64 },
        ..Default::default()
    };
    let emission = rays::volume::emission(vec3::create(1.0, 1.0, 1.0), 0.05, 0.3).expect("emission");
    let (steps, light_steps) = if level >= 2 { (160, 96) } else { (smoke.steps, smoke.light_steps) };
    rays::volume::Medium { look: rays::volume::look(look).expect("look"), emission, steps, light_steps, ..smoke }
}

/// Smoke that glows where its temperature passes 0.3: emission comes from the temperature grid, so
/// the marcher keeps bricks whose temperature maximum passes the threshold and skips the rest.
fn glowing() -> rays::volume::Medium {
    let emission = rays::volume::emission(vec3::create(1.0, 0.45, 0.15), 2.0, 0.3).expect("emission");
    rays::volume::medium(Some(vec3::create(0.5, 0.5, 0.5)), Some(vec3::create(1.5, 1.5, 1.5)), Some(0.3), Some(emission), None, None, None).expect("medium")
}

fn frame_with(vol: &rays::volume::Volume, medium: rays::volume::Medium) -> Vec<scene::Node> {
    let cam = camera::perspective(None, None, None, vec3::create(0.4, 0.5, 3.4), vec3::create(0., -0.1, 0.)).expect("camera");
    let key = rays::light::directional(None, Some(6.0), vec3::create(-0.6, -0.7, -0.4)).expect("light");
    let s = d3::create(Some(vec![key]), Some(color::rgb(40, 40, 40)), None, None, vec![d3::volume(Some(medium), vol.clone())]).expect("scene");
    vec![scene::clear(color::rgb(13, 13, 20)), scene::view3d(None, &cam, s)]
}

fn wait(rig: &Rig) {
    let submitted = ogpu::gpu_timing(&rig.queue).submitted_epoch;
    if submitted > ogpu::completed_epoch(&rig.queue) {
        ogpu::complete_through(&rig.queue, submitted).unwrap();
    }
}

fn pixels(c: &canvas::Canvas) -> Vec<u8> {
    let image = canvas::to_image(c).expect("to_image");
    let bytes = rays::image::pixels(&image).expect("pixels");
    let _ = rays::image::destroy(&image);
    bytes
}

fn close(mut rig: Rig) {
    session::close(&mut rig.session);
    host::close(&rig.host);
}

/// Four solver frames into a raster frame: from the packed step to the finished frame nothing is read
/// back, nothing is materialised on the host and the volume texture is packed on the device; the
/// device route's image matches the host route's (the same step read back and uploaded as before)
/// within 3/255 per channel. Results are collected and the device closed before asserting, so a
/// failure reports instead of hanging.
/// ponytail: the solver step itself still reads its incoming state record to the host
/// (flow_ir core_exec general_values -> host_value: 5 floats a cell from the second frame) and
/// its exact solid grid (1 float a cell); assert zero for the whole frame once the device lane
/// keeps both on the device.
fn gpu_volume_frame_stays_resident() {
    if !common::gpu() {
        return;
    }
    let mut rig = rig(16, 8);
    let c = canvas::create(160, 120).expect("canvas");
    let mut failures = Vec::new();
    let mut compared = None;
    for frame in 0..4 {
        let readback = host::stats(&rig.host).payload_readback_bytes;
        let materialised = volume::materialisations();
        let fills = canvas::private::native_stats(&c).map_or(0, |s| s.device_volume_fills);
        let cooked = cook(&mut rig, frame);
        let read_by_cook = host::stats(&rig.host).payload_readback_bytes - readback;
        let vol = match rays_editor::cook::volume_of_sop(&cooked) {
            Ok(vol) => vol,
            Err(e) => {
                failures.push(format!("frame {frame}: {e}"));
                break;
            }
        };
        if rays::volume::device(&vol).is_none() {
            failures.push(format!("frame {frame}: the solver step is not on the device"));
        }
        if let Err(e) = canvas::render(None, &c, &frame_of(&vol)) {
            failures.push(format!("frame {frame}: {e}"));
            break;
        }
        wait(&rig);
        let read = host::stats(&rig.host).payload_readback_bytes - readback - read_by_cook;
        let made = volume::materialisations() - materialised;
        let filled = canvas::private::native_stats(&c).map_or(0, |s| s.device_volume_fills) - fills;
        println!("frame {frame}: readback after the cook {read} bytes (inside the solver step {read_by_cook}), {made} host materialisations, {filled} device fills");
        if read != 0 || made != 0 || filled != 1 {
            failures.push(format!("frame {frame}: readback after the cook {read} bytes, {made} host materialisations, {filled} device fills"));
        }
        if frame == 3 {
            let device = pixels(&c);
            // Temperature emission through the device brick table.
            let glow_device = canvas::render(None, &c, &frame_with(&vol, glowing())).ok().map(|()| pixels(&c));
            // The host route: the same step read to the host, packed and uploaded.
            volume::materialise(&cooked).expect("read the step");
            let host_vol = rays_editor::cook::volume_of_sop(&cooked).expect("host scene volume");
            if canvas::render(None, &c, &frame_of(&host_vol)).is_ok() {
                let host_px = pixels(&c);
                let worst = device.iter().zip(&host_px).map(|(a, b)| a.abs_diff(*b)).max().unwrap_or(255);
                let lit = device.chunks(4).filter(|p| p[0] > 30).count();
                compared = Some((worst, lit));
            }
            match (glow_device, canvas::render(None, &c, &frame_with(&host_vol, glowing())).ok().map(|()| pixels(&c))) {
                (Some(device), Some(host_px)) => {
                    let worst = device.iter().zip(&host_px).map(|(a, b)| a.abs_diff(*b)).max().unwrap_or(255);
                    // red over green marks the glow (the smoke alone is grey)
                    let glowing = device.chunks(4).filter(|p| p[0] as i64 - p[1] as i64 > 20).count();
                    println!("emission, device vs host route: max channel difference {worst}/255, {glowing} glowing pixels");
                    if worst > 3 {
                        failures.push(format!("emission: device route differs from the host route by {worst}/255"));
                    }
                    if glowing <= 100 {
                        failures.push(format!("emission must be visible ({glowing} glowing pixels)"));
                    }
                }
                _ => failures.push("emission frames did not render".to_owned()),
            }
        }
    }
    let _ = canvas::destroy(&c);
    close(rig);
    match compared {
        Some((worst, lit)) => {
            println!("device vs host route: max channel difference {worst}/255, {lit} lit pixels");
            if lit <= 200 {
                failures.push(format!("the plume must be visible ({lit} lit pixels)"));
            }
            if worst > 3 {
                failures.push(format!("device route differs from the host route by {worst}/255"));
            }
        }
        None if failures.is_empty() => failures.push("no image comparison".to_owned()),
        None => {}
    }
    assert!(failures.is_empty(), "{}", failures.join("; "));
}

/// A resident one-slice volume uses a Texture3d and matches the host-uploaded image.
/// Upload the grid directly to isolate the raster path from solver startup.
fn gpu_one_slice_volume_frame_stays_resident() {
    if !common::gpu() {
        return;
    }
    use ogpu_core::types::{BufferDescriptor, BufferUsage, Memory};
    use rays::volume as scene_volume;

    thread_local! {
        static SLICE: std::cell::RefCell<Option<ogpu::Buffer>> = const { std::cell::RefCell::new(None) };
    }

    struct Plane;

    impl scene_volume::DeviceVolume for Plane {
        fn has_temperature(&self) -> bool { true }

        fn read(&self) -> Result<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>), String> {
            panic!("the raster path read the resident slice")
        }

        fn buffers(&self) -> Option<Box<dyn std::any::Any>> {
            SLICE.with_borrow(|buffer| buffer.as_ref().map(|b| Box::new((b.clone(), Some(b.clone()))) as Box<dyn std::any::Any>))
        }
    }

    let lease = common::lease();
    let device = renderer::renderer::gpu_device(&lease);
    let shape = [32, 32, 1];
    let origin = vec3::create(-1., -1., -1.);
    let size = vec3::create(2., 2., 2.);
    let samples: Vec<f64> = (0..1024).map(|i| {
        let x = (i % 32) as f64 / 16. - 1.;
        let y = (i / 32) as f64 / 16. - 1.;
        (1. - 2. * (x * x + y * y).sqrt()).max(0.)
    }).collect();
    let bytes: Vec<u8> = samples.iter().flat_map(|&v| (v as f32).to_le_bytes()).collect();
    let buffer = ogpu::create_buffer(&device, BufferDescriptor {
        label: Some("resident single slice regression".into()),
        size: bytes.len() as i64,
        usage: vec![BufferUsage::Storage],
    }, Some(Memory::Shared)).unwrap();
    ogpu::write_buffer(&buffer, 0, &bytes).unwrap();
    SLICE.replace(Some(buffer.clone()));
    let resident = scene_volume::create_device(shape, origin, size, Arc::new(Plane)).unwrap();
    let samples = Arc::new(samples);
    let reference = scene_volume::create(shape, origin, size, samples.clone(), Some(samples)).unwrap();
    let c = canvas::create(160, 120).expect("canvas");
    let compare = (|| -> Result<_, String> {
        let fills = canvas::private::native_stats(&c).map_or(0, |s| s.device_volume_fills);
        canvas::render(None, &c, &frame_with(&resident, glowing())).map_err(|e| e.to_string())?;
        let fills = canvas::private::native_stats(&c).map_or(0, |s| s.device_volume_fills) - fills;
        let actual = pixels(&c);
        canvas::render(None, &c, &frame_with(&reference, glowing())).map_err(|e| e.to_string())?;
        let expected = pixels(&c);
        let worst = actual.iter().zip(&expected).map(|(a, b)| a.abs_diff(*b)).max().unwrap_or(255);
        let lit = actual.chunks_exact(4).filter(|p| i16::from(p[0]) - i16::from(p[1]) > 20).count();
        Ok((fills, worst, lit))
    })();
    canvas::destroy(&c).unwrap();
    SLICE.take();
    ogpu::destroy_buffer(&buffer).unwrap();
    let (fills, worst, lit) = compare.unwrap();
    println!("single slice: {fills} device fill(s), max channel difference {worst}/255, {lit} glowing pixels");
    assert_eq!(fills, 1);
    assert!(worst <= 3, "one-slice resident image differs by {worst}/255");
    assert!(lit > 100, "one-slice emission must be visible ({lit} pixels)");
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    sorted[((sorted.len() - 1) as f64 * p).round() as usize]
}

/// End-to-end wall per frame (cook + 1080p render + wait) for the device route and the host route
/// (each step read back and uploaded, as before), with GPU time from queue timestamps.
fn bench(n: i64, host_route: bool) {
    if !common::gpu() || std::env::var("RAYS_VOL_FRAME_BENCH").as_deref() != Ok("1") {
        return;
    }
    let profile = if cfg!(debug_assertions) { "debug" } else { "release" };
    {
        let mut rig = rig(n, 40);
        let c = canvas::create(1920, 1080).expect("canvas");
        let (mut wall, mut cook_ms, mut gpu_ms) = (Vec::new(), Vec::new(), Vec::new());
        let (readback0, materialised0) = (host::stats(&rig.host).payload_readback_bytes, volume::materialisations());
        // 256^3 debug steps take seconds: 10 measured frames keep the case inside its limit
        let measured = if n >= 256 { 10 } else { 20 };
        for frame in 0..3 + measured {
            let timing = ogpu::gpu_timing(&rig.queue);
            let start = Instant::now();
            let cooked = cook(&mut rig, frame);
            if host_route {
                volume::materialise(&cooked).expect("read the step");
            }
            let vol = rays_editor::cook::volume_of_sop(&cooked).expect("scene volume");
            let cooked_at = start.elapsed().as_secs_f64() * 1e3;
            canvas::render(None, &c, &frame_of(&vol)).expect("render");
            wait(&rig);
            if frame >= 3 {
                wall.push(start.elapsed().as_secs_f64() * 1e3);
                cook_ms.push(cooked_at);
                gpu_ms.push((ogpu::gpu_timing(&rig.queue).gpu_seconds - timing.gpu_seconds) * 1e3);
            }
        }
        let readback = (host::stats(&rig.host).payload_readback_bytes - readback0) as f64 / (3 + measured) as f64 / (1 << 20) as f64;
        let materialised = volume::materialisations() - materialised0;
        for v in [&mut wall, &mut cook_ms, &mut gpu_ms] {
            v.sort_by(f64::total_cmp);
        }
        let line = format!(
            "{profile} smoke{} {n}^3 {} route: wall median {:.2} p90 {:.2} ms, cook median {:.2} ms, GPU median {:.2} p90 {:.2} ms, payload readback {:.1} MiB/frame, {materialised} host materialisations / {} frames ({measured} measured)",
            std::env::var("RAYS_VOL_LOOK").map_or(String::new(), |l| format!(" look{l}")),
            if host_route { "host" } else { "device" },
            percentile(&wall, 0.5), percentile(&wall, 0.9), percentile(&cook_ms, 0.5), percentile(&gpu_ms, 0.5), percentile(&gpu_ms, 0.9), readback, 3 + measured
        );
        println!("VOLFRAME {line}");
        if let Ok(path) = std::env::var("RAYS_VOL_PERF_OUT") {
            use std::io::Write;
            let mut f = std::fs::OpenOptions::new().create(true).append(true).open(path).unwrap();
            writeln!(f, "{line}").unwrap();
        }
        let _ = canvas::destroy(&c);
        close(rig);
    }
}

/// `rays render --frame N` cooks frames 0..=N in one session: the editor restarts carried state on a
/// seek, so a single seeking render must step the solver N times and equal frame N of a sequence from 0.
/// Two editor sessions (~2 s each in a debug build) exceed the 5 s case limit: RAYS_SLOW=1 runs it (7.6 s).
fn gpu_render_seek_steps_solver() {
    if !common::gpu() || std::env::var("RAYS_SLOW").as_deref() != Ok("1") {
        return;
    }
    let source = r#"(workspace seek
      (defn seed :context value [(k : float)]
        (let* [s (volume_shape [4 4 4] [-1 -1 -1] [2 2 2])
               count (grid_count s)]
          {:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
           :velocity (array/vec3 count [0.0 0.0 0.0]) :density (array/float count k) :temperature (array/float count 0.0)}))
      (graph smoke :context sop
        (sop/smoke_solve (sop/volume_pack (seed 0.0)) (sop/volume_pack (seed 1.0)) :dt 0.25 :buoyancy 0.0 :sweeps 1))
      (graph scene :context scene
        (let* [cloud (scene/volume (ref smoke) :name "cloud" :absorption [0.5 0.5 0.5] :scattering [0.5 0.5 0.5] :density_scale 1.0)
               camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0])
               key (scene/light :name "key" :translate [2.0 3.0 2.0])]
          (scene/root (scene/merge cloud camera key) :camera camera :renderer "Path traced"
            :width 16 :height 16 :max_spp 1 :bounces 1))))"#;
    let doc = rays_editor::workspace::load_file("seek.rays", source).unwrap_or_else(|ds| panic!("{ds:?}"));
    let dir = std::env::temp_dir().join(format!("rays-seek-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let render = |frame, frames, name: &str| {
        let path = dir.join(name);
        ok(rays_editor::workspace::render_scene_frames(Some("main"), Some((16, 16)), None, None, frame, frames, true, path.to_str().unwrap(), &doc));
    };
    // The document traces, but an offline raster render draws its own output: cooking its frames
    // renders no viewport, so no step's volume is read back for a tracer.
    let materialised = sop::volume::materialisations();
    let targets = rays_editor::workspace::render_targets_created();
    render(0, 3, "seq.png");
    assert_eq!(sop::volume::materialisations(), materialised, "an offline raster render reads no volume back");
    assert_eq!(rays_editor::workspace::render_targets_created(), targets + 1, "a raster sequence renders through one canvas");
    render(2, 1, "seek.png");
    let read = |name: &str| std::fs::read(dir.join(name)).unwrap();
    assert_eq!(read("seek.png"), read("seq_0002.png"), "--frame 2 must equal frame 2 of a sequence from 0");
    assert_ne!(read("seek.png"), read("seq_0000.png"), "the smoke density grows between frame 0 and frame 2");
    std::fs::remove_dir_all(dir).unwrap();
}

fn gpu_strand_cook_stays_resident() {
    if !common::gpu() { return; }
    let lease = common::lease();
    let host = host::create(&|| 0.0, &lease);
    let gpu = gpu::Config {
        backend: Some(Arc::from(host::backend(&host))),
        fast: true,
        ..gpu::default()
    };
    let sketch = include_str!("../../../sketches/smoke_strands.rays");
    let (_, strands) = sketch.split_once("  (graph strands :context sop").unwrap();
    let strands = strands.split_once("  (graph scene").unwrap().0
        .replace("(count : int 180)", "(count : int 5)")
        .replace("(segments : int 140)", "(segments : int 7)")
        .replace("(smooth_iters : int 18)", "(smooth_iters : int 4)");
    let (_, helpers) = sketch.split_once("  ; Soft world-space deflection").unwrap();
    let (helpers, _) = helpers.split_once("  ; Buoyant plume solved").unwrap();
    let helpers = format!("(workspace strand_cook\n  ; Soft world-space deflection{helpers}");
    let seed = r#"
      (graph seed :context sop
        (let* [s (volume_shape [8 16 8] [-1 -1.4 -1] [2 3 2])
               density (grid_map s (fn [(p : vec3)] (+ 0.5 (* 0.25 p.y))))]
          (sop/volume_pack {:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
                            :density (exact density) :temperature (array/float (grid_count s) 0.0)
                            :velocity (array/vec3 (grid_count s) [0.0 0.0 0.0])})))
    "#;
    // Publish the analytic density from a resident state step. Its samples are
    // dyadic, so doubling and subtracting preserves every value exactly.
    let device_volume = r#"
      (defnode sop/resident_strand_seed :output volume [(source : volume)]
        (let* [s (sop/volume_shape source)
               density (sop/volume_grid source "density" :type "float")
               velocity (sop/volume_grid source "velocity" :type "vec3")
               initial (assoc (assoc s :density density) :velocity velocity)]
          (sop/volume_pack (state [previous initial]
            (let* [next_density (exact (map (fn [(d : float)] (- (* 2.0 d) d)) previous.density))
                   next_velocity (exact (map (fn [(v : vec3)] (- (* 2.0 v) v)) previous.velocity))]
              (assoc (assoc s :density next_density) :velocity next_velocity))))))
      (graph smoke :context sop (sop/resident_strand_seed (ref seed)))"#;
    let host_volume = "(graph smoke :context sop (ref seed))";
    let reference = strands.split_once("           ; The second map gathers").unwrap().0;
    let reference = reference.replace("strand_guide_step", "reference_guide_step");
    let reference_guide = helpers[helpers.find("  (defn strand_guide_step").unwrap()..]
        .split_once("  ; Compose all Taubin sweeps").unwrap().0
        .replace("strand_guide_step", "reference_guide_step")
        .replace("fluid_sample_float", "volume_sample")
        .replace("fluid_sample_vec3", "volume_sample_vec3");
    let reference = format!(r#"(graph reference :context sop{reference}]
        (sop/curve_resample (sop/curve_smooth bent :iterations smooth_iters :mode "Taubin" :step 0.5 :pin_ends true)
                            :segments segments :method_ "Catmull-Rom")))"#);
    let lower = |source: &str, gpu| {
        let forms = syntax::parse(source).unwrap();
        ok(lower::workspace(None, vec![], lower::Options { gpu, record: false, defer: true, ..Default::default() }, &forms))
    };
    let device = lower(&format!("{helpers}{seed}{device_volume} (graph strands :context sop{strands})"), gpu);
    let cpu = lower(&format!("{helpers}{reference_guide}{seed}{host_volume} (graph strands :context sop{strands}{reference})"), gpu::default());
    let root = |graph: &lower::T, name| lisp_sop::root(graph, graph.graphs.iter().find(|g| g.name == name).unwrap()).unwrap();
    let profile = device.profile.clone();
    let vol = root(&device, "smoke");
    let strands = root(&device, "strands");
    let reference = root(&cpu, "reference");
    let cpu = root(&cpu, "strands");
    let mut device_cook = session::create(32, 64 << 20).unwrap();
    let context = |domains, frame| context::create(context::Options { domains: Some(domains), frame: Some(frame), ..Default::default() }).unwrap();
    let positions = |output: &session::Output| {
        let geo = payload::geometry(&output.payload).unwrap();
        let view = rdk_core::packed::float3::view::view(rdk_core::geometry::positions(&geo)).unwrap();
        [view.x.as_slice(), view.y.as_slice(), view.z.as_slice()].concat()
    };
    let cpu_positions = |root, domains| {
        let mut session = session::create(32, 64 << 20).unwrap();
        let p = positions(&ok(session::cook(&mut session, None, &context(domains, 0), root)));
        session::close(&mut session);
        p
    };
    let exact = cpu_positions(&cpu, 1);
    assert_eq!(exact.iter().map(|x| x.to_bits()).collect::<Vec<_>>(),
               cpu_positions(&cpu, 8).iter().map(|x| x.to_bits()).collect::<Vec<_>>());
    let reference = cpu_positions(&reference, 1);
    assert_eq!(exact.len(), reference.len());
    assert!(exact.iter().zip(&reference).all(|(a, b)| (a - b).abs() <= 1e-12));
    let mut error = 0.0_f64;
    // Cook the resident source first, as in the measured frames, then build
    // the static curtain topology before counting animated readbacks.
    let first = context(8, 0);
    ok(session::cook(&mut device_cook, None, &first, &vol));
    if let Err(error) = session::cook(&mut device_cook, Some(0), &first, &strands) {
        session::close(&mut device_cook);
        host::close(&host);
        panic!("{}", rays_diagnostic::to_string(&error));
    }
    for frame in 1..3 {
        let cx = context(8, frame);
        let cooked = ok(session::cook(&mut device_cook, None, &cx, &vol));
        let volume = payload::volume(&cooked.payload).unwrap();
        assert!(!volume::on_host(&volume), "frame {frame}: the fixture did not publish device grids ({:?})", host::stats(&host));
        let before = host::stats(&host).readback_bytes;
        let began = Instant::now();
        let output = ok(session::cook(&mut device_cook, Some(0), &cx, &strands));
        let cook = began.elapsed();
        let read = host::stats(&host).readback_bytes - before;
        println!("strand cook frame {frame}: {cook:?}, {read} readback bytes");
        let fallbacks = flow_ir::fallback::seen();
        assert_eq!(read, 0, "frame {frame}: {fallbacks:?}; volume on host: {}; placements: {:?}",
            volume::on_host(&volume), flow_ir::flow_ir::profile::placements(&profile));
        assert!(!volume::on_host(&volume));
        let geo = payload::geometry(&output.payload).unwrap();
        assert!(rdk_core::packed::float3::resident(rdk_core::geometry::positions(&geo)), "{fallbacks:?}");
        let actual = positions(&output);
        assert_eq!(actual.len(), 5 * 8 * 3);
        assert_eq!(actual.len(), reference.len());
        for (a, b) in actual.iter().zip(&reference) {
            let distance = (a - b).abs();
            assert!(distance.is_finite(), "non-finite strand position");
            error = error.max(distance);
        }
    }
    println!("strand cook max absolute CPU/Metal position difference {error:.3e}");
    assert!(error <= 1e-5, "CPU/device strand position error {error:.3e}");
    session::close(&mut device_cook);
    host::close(&host);
}

fn gpu_strand_display_stays_resident(trace_display: bool) {
    if !common::gpu() { return; }
    use flow_native::workspace_gpu as wg;
    use rays_editor::editor_renderer;
    use rays_pathtracer::rays_pathtracer as trace;
    use rdk_rays::surface;
    use std::rc::Rc;

    let gpu = wg::create(None);
    wg::qualification(&gpu);
    wg::with_backend(&gpu, true, &mut |config| {
        let forms = syntax::parse(r#"(workspace strand_display
          (graph g :context sop
            (let* [line (sop/line :origin [0.0 -0.5 0.0] :length 1.0)
                   sized (sop/with_attr line :width (array/float 2 0.14) :type float)
                   shaded (sop/material sized :color [0.6 0.2 0.1] :roughness 0.5)]
              (sop/with_attr shaded :P
                (exact (map (fn [(p : vec3)] (+ p [t 0.0 0.0])) (sop/attr shaded :P)))))))"#).unwrap();
        let lowered = ok(lower::workspace(None, vec![], lower::Options { gpu: config.clone(), ..Default::default() }, &forms));
        let root = lisp_sop::root(&lowered, &lowered.graphs[0]).unwrap();
        let mut session = session::create(16, 8 << 20).unwrap();
        let cx = context::create(context::Options { time: Some(0.1), ..Default::default() }).unwrap();
        let output = ok(session::cook(&mut session, Some(0), &cx, &root));
        let geometry = payload::geometry(&output.payload).unwrap();
        let before = wg::image_stats(&gpu).0.readback_bytes;
        let surface = surface::of_geometry(None, &geometry).unwrap();
        let bind = |g: &rdk_core::geometry::T| wg::display(&gpu, g).map(|(key, n, indices, width, radii, keep)| (key, n, indices, width, radii, Rc::from(keep)));
        let device = surface::scene3_result(None, Some(&bind), &surface).unwrap();
        rays::scene3::walk::iter_batches(&mut |d, _| assert!(rays::mesh::view::device(&d.mesh).is_some()), &device);
        let camera = camera::perspective(None, None, None, vec3::create(0., 0., 2.), vec3::zero()).unwrap();
        let instanced = |scene: &rays::scene3::Scene3| rays::scene3::walk::map_materials(&|material| {
            let mut material = material.clone();
            material.strand_method = Some(rays::material::StrandMethod::Instanced);
            material.emissive = rays_math::color::white();
            material
        }, scene);
        let instanced_supported = trace::device_strand_method_supported(Some(rays::material::StrandMethod::Instanced));
        if !trace_display {
            let canvas = canvas::create(32, 32).unwrap();
            canvas::render(None, &canvas, &[scene::view3d(None, &camera, device.clone())]).unwrap();
            assert_eq!(wg::image_stats(&gpu).0.readback_bytes, before);
            if instanced_supported {
                let raster = |scene| {
                    canvas::render(None, &canvas, &[scene::view3d(None, &camera, scene)]).unwrap();
                    canvas::pixels(&canvas).unwrap()
                };
                let gpu_pixels = raster(instanced(&device));
                assert_eq!(wg::image_stats(&gpu).0.readback_bytes, before);
                let host = surface::scene3_result(None, None, &surface).unwrap();
                let host_pixels = raster(instanced(&host));
                assert!(gpu_pixels.iter().any(|pixel| pixel.r > 128), "the strand should be visible");
                assert!(gpu_pixels.iter().zip(&host_pixels).all(|(a, b)| a.r.abs_diff(b.r) <= 1 && a.g.abs_diff(b.g) <= 1 && a.b.abs_diff(b.b) <= 1 && a.a == b.a),
                    "the GPU instance should match the ordinary draw of the transformed cylinder");
            }
            canvas::destroy(&canvas).unwrap();
        } else if trace::device_strands_supported() || instanced_supported {
            let trace_scene = |scene: &rays::scene3::Scene3, moved: Option<&rays::scene3::Scene3>| {
                let (_, mesh, first, _) = editor_renderer::traced_scene(&editor_renderer::empty_meshes(), scene).unwrap();
                let input = trace::Scene {
                    objects: vec![first], spheres: vec![], strands: vec![], lights: vec![],
                    environment: trace::Environment { sky: trace::Linear_color::rgb(0.65, 0.65, 0.65), ground: trace::Linear_color::rgb(0.65, 0.65, 0.65), panels: vec![] },
                };
                let mut tracer = trace::create(&trace::CreateOptions { spp: Some(2), bounces: Some(1), ..Default::default() }, 32, 32, &input).unwrap();
                trace::replace_mesh(&mut tracer, &mesh).unwrap();
                trace::render(&mut tracer, &camera).unwrap();
                trace::flush(&mut tracer).unwrap();
                let bytes = rays::image::pixels(&trace::image(&tracer)).unwrap();
                if let Some(moved) = moved {
                    let (_, mesh, _, _) = editor_renderer::traced_scene(&editor_renderer::empty_meshes(), moved).unwrap();
                    trace::replace_mesh(&mut tracer, &mesh).unwrap();
                    assert_eq!(trace::private::refits(&tracer), 1);
                    trace::reset(&mut tracer);
                    trace::render(&mut tracer, &camera).unwrap();
                    trace::flush(&mut tracer).unwrap();
                    assert_ne!(rays::image::pixels(&trace::image(&tracer)).unwrap(), bytes);
                }
                trace::destroy(&mut tracer);
                bytes
            };
            let later = context::create(context::Options { time: Some(0.35), ..Default::default() }).unwrap();
            let moved = ok(session::cook(&mut session, Some(0), &later, &root));
            let moved = surface::of_geometry(None, &payload::geometry(&moved.payload).unwrap()).unwrap();
            let moved = surface::scene3_result(None, Some(&bind), &moved).unwrap();
            let actual = trace::device_strands_supported().then(|| trace_scene(&device, Some(&moved)));
            assert_eq!(wg::image_stats(&gpu).0.readback_bytes, before);
            let native = instanced_supported.then(|| trace_scene(&instanced(&device), Some(&instanced(&moved))));
            assert_eq!(wg::image_stats(&gpu).0.readback_bytes, before);
            let host = surface::scene3_result(None, None, &surface).unwrap();
            if let Some(actual) = actual {
                assert_eq!(actual, trace_scene(&host, None));
            }
            if let Some(traced) = native {
                let expected_native = trace_scene(&instanced(&host), None);
                assert!(traced.chunks_exact(4).any(|p| p[0] > 128), "the instanced strand should be visible");
                assert!(traced.iter().zip(&expected_native).all(|(&a, &b)| a.abs_diff(b) <= 1),
                    "native triangle instances from device and host positions should match");
            }
        }
        session::close(&mut session);
    });
    wg::close(&gpu);
}

fn main() {
    common::window::run(&[
        ("gpu_strand_cook_stays_resident", gpu_strand_cook_stays_resident),
        ("gpu_strand_display_stays_resident", || gpu_strand_display_stays_resident(false)),
        ("gpu_strand_trace_stays_resident", || gpu_strand_display_stays_resident(true)),
        ("gpu_render_seek_steps_solver", gpu_render_seek_steps_solver),
        ("gpu_refined_ink_source_is_resident", gpu_refined_ink_source_is_resident),
        ("gpu_refined_ink_trace_host_footprint", gpu_refined_ink_trace_host_footprint),
        ("gpu_refined_ink_dye_trace_stays_resident", gpu_refined_ink_dye_trace_stays_resident),
        ("gpu_volume_frame_stays_resident", gpu_volume_frame_stays_resident),
        ("gpu_one_slice_volume_frame_stays_resident", gpu_one_slice_volume_frame_stays_resident),
        ("gpu_volume_frame_bench_128_device", || bench(128, false)),
        ("gpu_volume_frame_bench_128_host", || bench(128, true)),
        ("gpu_volume_frame_bench_256_device", || bench(256, false)),
        ("gpu_volume_frame_bench_256_host", || bench(256, true)),
    ]);
}
