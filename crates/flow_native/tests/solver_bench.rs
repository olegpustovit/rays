use std::sync::Arc;
use std::time::Instant;
use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicUsize, Ordering};

use flow_gpu::host;
use flow_ir::flow_ir::gpu::{self, Residency};
use flow_sop::{lisp_sop, lower};
use flow_syntax::syntax;
use ogpu_core::backend as ogpu;
use renderer::renderer;
use sop::{context, node, payload, session, volume};

mod common;
mod sampler;
#[path = "common/solver_fixture.rs"]
mod solver_fixture;

struct GridAllocationCounter;

#[global_allocator]
static ALLOCATOR: GridAllocationCounter = GridAllocationCounter;
static GRID_BYTES: AtomicUsize = AtomicUsize::new(0);
static GRID_ALLOCS: AtomicUsize = AtomicUsize::new(0);

fn count_grid_allocation(bytes: usize) {
    let grid = GRID_BYTES.load(Ordering::Relaxed);
    if grid != 0 && bytes >= grid && bytes.is_multiple_of(grid) {
        GRID_ALLOCS.fetch_add(1, Ordering::Relaxed);
    }
}

unsafe impl GlobalAlloc for GridAllocationCounter {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        count_grid_allocation(layout.size());
        unsafe { System.alloc(layout) }
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        count_grid_allocation(layout.size());
        unsafe { System.alloc_zeroed(layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        count_grid_allocation(size);
        unsafe { System.realloc(ptr, layout, size) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }
}

fn ok<T>(result: Result<T, rays_diagnostic::Diagnostic>) -> T {
    result.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}

fn native() -> (host::T, ogpu::Queue, gpu::Config) {
    assert!(common::gpu(), "the device benchmark needs a native GPU");
    let lease = common::lease();
    let host = host::create(&|| 0.0, &lease);
    let config = gpu::Config {
        backend: Some(Arc::from(host::backend(&host))),
        fast: true,
        policy: gpu::Policy::Qualification,
        ..gpu::default()
    };
    (host, renderer::gpu_queue(&lease), config)
}

fn root(source: &str, name: &str, gpu: gpu::Config) -> node::T {
    let forms = syntax::parse(source).unwrap();
    let options = lower::Options { gpu, ..Default::default() };
    let workspace = ok(lower::workspace(None, vec![], options, &forms));
    let graph = workspace.graphs.iter().find(|g| g.name == name).unwrap();
    lisp_sop::root(&workspace, graph).unwrap()
}

fn cook(session: &mut session::T, root: &node::T, frame: i64) -> session::Output {
    let context = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
    ok(session::cook(session, None, &context, root))
}

fn smoke_scalar_storage_kernel_parity() {
    use flow_ir::core_ir::region::{rebuild, Rebuild};
    use flow_syntax::{ty::Ty, value::Value};

    let (host, _, _) = native();
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let cells = 8 * 8 * 8;
    let ty = Ty::Array(Box::new(Ty::Float));
    // The uniform smoke scalar update is advection plus dt times the source.
    // The live range keeps the gather a device kernel instead of a static fold.
    let kernel = flow_ir::test_support::compile(
        "(let* [grid (map (fn [(i : int)] (float i)) (array/range 512 :type int))]
           (map (fn [(i : int)] (+ (array/nth grid i) (* 0.04 0.5)))
                (array/range (int/add 512 (frame/index)) :type int)))",
    );
    let live = input::at_time(0.0);
    assert_eq!(kernel.uniforms.len(), 1);
    let dispatches = host::stats(&host).resident_dispatches;
    for (field, seed) in [("density", 1.0), ("temperature", 0.6)] {
        let before = host::stats(&host);
        let start = ok(resident.fill(&ty, cells, &Value::Float(seed))).expect("f32 seed");
        let mut reference = start.clone();
        let mut compact = ok(resident.half(&start)).expect("binary16 seed");
        for _ in 0..2 {
            let advance = |grid: &Value, other: &Value| {
                let step = rebuild(&kernel, Rebuild { uniforms: Some(vec![grid.clone()]), ..Default::default() })
                    .expect("scalar step");
                let locals = [grid.clone(), other.clone()];
                ok(resident.invoke(&step, &[], &locals, &live)).expect("resident scalar dispatch")
            };
            reference = advance(&reference, &compact);
            let narrowed = ok(resident.half(&advance(&compact, &reference))).expect("binary16 output");
            compact = ok(resident.keep(&narrowed)).expect("retained binary16 output");
            let Value::Floats(1, handle) = &compact else { panic!("scalar output") };
            let (buffer, len, _, unpin) = flow_gpu::run::pin_half(handle).expect("native binary16 buffer");
            let bytes = ogpu::buffer_size(&buffer);
            unpin();
            assert_eq!(len, cells);
            assert_eq!(bytes, cells * 2);
        }
        let after = host::stats(&host);
        assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
        let Value::Floats(1, actual) = flow_eval::device::thaw(&compact) else { panic!("scalar output") };
        let Value::Floats(1, expected) = ok(resident.finish(&reference)) else { panic!("f32 output") };
        assert_eq!(actual.len(), cells as usize);
        assert_eq!(expected.len(), cells as usize);
        for (&a, &b) in actual.iter().zip(expected.iter()) {
            assert!((b - (seed + 0.04)).abs() <= 1e-5, "{field}: invalid f32 reference {b}");
            assert!((a - b).abs() <= 0.0025, "{field}: binary16 {a}, f32 {b}");
        }
    }
    assert_eq!(host::stats(&host).resident_dispatches - dispatches, 8);
    resident.close();
    drop(scope);
    host::close(&host);
}

// The reference and half cases share this uniform closed-box workload. The
// fields stay uniform through transport and accumulate their source each step.
fn smoke_storage_precision(half: bool) {
    let storage = if half { ":half" } else { ":f32" };
    let started = Instant::now();
    let log = std::env::var_os("RAYS_BENCH_LOG").is_some();
    let mark = |phase: &str| {
        if log { sample_line(&format!("{storage} {phase} {:.3} s", started.elapsed().as_secs_f64())); }
    };
    let (host, queue, config) = native();
    mark("device");
    let resolution = [16; 3];
    let cells = ok(volume::cell_count(resolution));
    let mut factories = lisp_sop::factories();
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    factories.push(solver_fixture::fixture_with_storage(resident.as_ref(), "bench_seed", resolution, true, 1.0, half));
    factories.push(solver_fixture::fixture_with_storage(resident.as_ref(), "bench_source", resolution, true, 0.5, half));
    resident.close();
    drop(scope);
    mark("fixtures");
    let source = format!(r#"(workspace smoke_storage
      (graph simulation :context sop
        (sop/smoke_solve (sop/bench_seed) (sop/bench_source) :sweeps 1 :storage {storage})))"#);
    let forms = syntax::parse(&source).unwrap();
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    let node = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
    mark("lowered");
    let mut session = session::create(8, 24 << 20).unwrap();
    let frames = 2;
    let mut output = None;
    for frame in 0..frames {
        let before = host::stats(&host);
        output = Some(cook(&mut session, &node, frame));
        if log { mark(&format!("frame {frame}")); }
        let after = host::stats(&host);
        assert!(after.resident_dispatches > before.resident_dispatches);
        assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
        let epoch = ogpu::gpu_timing(&queue).submitted_epoch;
        if epoch > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, epoch).unwrap();
        }
        let output = payload::volume(&output.as_ref().unwrap().payload).unwrap();
        assert_eq!(volume::device(&output).len(), 3);
        for field in ["density", "temperature"] {
            let (_, grid) = volume::device(&output).iter().find(|(name, _)| name == field).unwrap();
            let pin = if half { flow_gpu::run::pin_half } else { flow_gpu::run::pin };
            let (buffer, len, _, unpin) = pin(&grid.handle).expect("requested device storage");
            assert_eq!(len, cells as i64);
            let bytes = ogpu::buffer_size(&buffer);
            assert!(if half { bytes == len * 2 } else { bytes >= len * 4 });
            unpin();
        }
    }
    let output = payload::volume(&output.unwrap().payload).unwrap();
    for field in ["density", "temperature"] {
        let actual = volume::find(&output, field).unwrap();
        assert_eq!(actual.values.len(), cells);
        // F32 and binary16 are compared against the same analytic reference.
        // 0.0025 allows the accumulated error from the binary16 stores.
        let expected = 1.0 + frames as f64 * 0.04 * 0.5;
        let tolerance = if half { 0.0025 } else { 1e-5 };
        for &a in actual.values.iter() {
            assert!((a - expected).abs() <= tolerance, "{field}: device {a}, f32 reference {expected}");
        }
    }
    mark("fields checked");
    session::close(&mut session);
    drop(node);
    host::close(&host);
}

fn smoke_step_consumes_resident_volumes() {
    let resolution = [32; 3];
    let (host, _, config) = native();
    let forms = syntax::parse(r#"(workspace resident_fixture
      (graph simulation :context sop
        (sop/smoke_solve (sop/bench_seed) (sop/bench_source) :dt 0.04 :sweeps 3 :tier_b true)))"#).unwrap();
    let mut factories = lisp_sop::factories();
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let bytes = ok(volume::cell_count(resolution)) * size_of::<f64>();
    GRID_BYTES.store(bytes, Ordering::Relaxed);
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_seed", resolution, true, 1.0));
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_source", resolution, true, 0.5));
    resident.close();
    drop(scope);
    GRID_BYTES.store(0, Ordering::Relaxed);
    assert_eq!(GRID_ALLOCS.swap(0, Ordering::Relaxed), 0, "device-born seed and source");
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    let root = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
    let mut session = session::create(8, 8 << 20).unwrap();
    for frame in 0..2 {
        let before = host::stats(&host);
        GRID_BYTES.store(bytes, Ordering::Relaxed);
        let output = cook(&mut session, &root, frame);
        GRID_BYTES.store(0, Ordering::Relaxed);
        assert_eq!(GRID_ALLOCS.swap(0, Ordering::Relaxed), 0, "frame {frame} host grid allocations");
        let after = host::stats(&host);
        let volume = ok(payload::volume(&output.payload));
        assert_eq!(volume::device(&volume).len(), 3);
        assert!(after.resident_dispatches > before.resident_dispatches);
        assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
        if frame == 1 {
            let density = &volume::find(&volume, "density").unwrap().values;
            assert!(density.iter().all(|v| (v - 1.04).abs() < 1e-4));
        }
    }
    let scratch_peak = mem::report_with(mem::ReportOptions { walk: false, ..Default::default() }).owners
        .iter().filter(|owner| owner.name == "flow_gpu.resident" && owner.pool == mem::Pool::Device)
        .map(|owner| owner.peak).sum::<i64>();
    sample_line(&format!("32^3 smoke resident scratch peak {scratch_peak} bytes"));
    let scratch_limit = (ok(volume::cell_count(resolution)) * size_of::<f32>() * 24) as i64;
    assert!((1..=scratch_limit).contains(&scratch_peak), "resident scratch peak {scratch_peak} exceeds {scratch_limit} bytes");
    session::close(&mut session);
    drop(root);
    drop(workspace);
    host::close(&host);
}

fn smoke_strands_native() {
    let (host, _, config) = native();
    flow_ir::fallback::reset();
    let text = include_str!("../../../sketches/smoke_strands.rays");
    let sop_only = format!("{})", &text[..text.find("\n  (graph scene").unwrap()]);
    let root = root(&sop_only, "strands", config);
    let mut session = session::create(32, 256 << 20).unwrap();
    for frame in 0..4 {
        let start = Instant::now();
        let cooked = cook(&mut session, &root, frame);
        let geometry = payload::geometry(&cooked.payload).unwrap();
        let points = rdk_core::geometry::positions(&geometry);
        if frame == 3 {
            let positions = rdk_core::packed::float3::view::view(points).unwrap();
            assert!(positions.z.as_slice().iter().any(|&z| z > 0.3));
        }
        println!("native smoke strands frame {frame}: {:?}", start.elapsed());
    }
    assert!(host::stats(&host).resident_dispatches > 0);
    for (site, reason, _) in flow_ir::fallback::seen() {
        if site.starts_with("def:fluid_") || site.starts_with("def:smoke_solve/") {
            assert!(!reason.starts_with("its inputs could not be bound"), "{site}: {reason}");
        }
    }
    session::close(&mut session);
    host::close(&host);
}

fn enabled() -> bool {
    ["RAYS_BENCH", "RAYS_SLOW"].into_iter().any(|key| std::env::var(key).as_deref() == Ok("1"))
}

// Preserve completed samples even if the qualification runner times out on a later frame.
fn sample_line(line: &str) {
    println!("{line}");
    if let Some(path) = std::env::var_os("RAYS_BENCH_LOG") {
        use std::io::Write;
        let mut output = std::fs::OpenOptions::new().create(true).append(true).open(path).unwrap();
        writeln!(output, "{line}").unwrap();
    }
}

fn solver_source(solver: &str, [nx, ny, nz]: [i64; 3], sweeps: i64, tier_b: bool) -> String {
    format!(r#"(workspace solver_bench
      (defn box :context value [(k : float)]
        (let* [s (volume_shape [{nx} {ny} {nz}] [0 0 0] [1 1 1])
               n (grid_count s)]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
            :velocity (array/vec3 n [0.0 (* k 0.1) 0.0])
            :density (array/float n k) :temperature (array/float n k)
            :dye (array/vec3 n [k (* k 0.5) 0.0]) :solid (array/float n 0.0)}}))
      (graph simulation :context sop
        (sop/{solver}_solve (sop/volume_pack (box 1.0)) (sop/volume_pack (box 0.5))
          :dt 0.04 :sweeps {sweeps} :tier_b {tier_b})))"#)
}

// Smoke with vorticity confinement on a swirling seed (the uniform box above has no curl). With a bare
// max(|grad|, 1e-12) normalisation, float32 roundoff flipped N at tier B (device 1e-3 from the CPU).
fn confined_smoke_source([nx, ny, nz]: [i64; 3], tier_b: bool) -> String {
    format!(r#"(workspace solver_bench
      (defn box :context value [(k : float)]
        (let* [s (volume_shape [{nx} {ny} {nz}] [-0.5 -0.5 -0.5] [1 1 1])
               puff (fn [(p : vec3)] (max 0.0 (- 1.0 (* 2.5 (length (- p [0.0 -0.2 0.0]))))))]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
            :velocity (exact (grid_map s (fn [(p : vec3)] (* k [(* -1.0 p.z) (* 0.3 (puff p)) p.x]))))
            :density (exact (grid_map s (fn [(p : vec3)] (* k (puff p)))))
            :temperature (exact (grid_map s (fn [(p : vec3)] (* k (puff p)))))}}))
      (graph simulation :context sop
        (sop/smoke_solve (sop/volume_pack (box 1.0)) (sop/volume_pack (box 0.5))
          :dt 0.04 :buoyancy 2.0 :confinement 12.0 :sweeps 3 :tier_b {tier_b})))"#)
}

fn solver_parity(solver: &str, tier_b: bool) {
    let source = if solver == "confined" {
        confined_smoke_source([8; 3], tier_b)
    } else {
        solver_source(solver, [8; 3], 3, tier_b)
    };
    solver_parity_source(solver, tier_b, &source);
}

fn smoke_outlet_parity(tier_b: bool) {
    let source = if tier_b {
        confined_smoke_source([8; 3], true).replace(
            ":confinement 12.0",
            ":confinement 12.0 :open_top true :cooling 0.8 :dissipation 0.35 :turbulence 9.0 :turbulence_scale 0.28",
        )
    } else {
        // Put a density gradient directly under the open top of the rising box.
        solver_source("smoke", [8; 3], 3, false)
            .replace(" :solid (array/float n 0.0)", "")
            .replace(":density (array/float n k)", ":density (exact (grid_map s (fn [(p : vec3)] (* k p.y))))")
            .replace(":dt 0.04", ":dt 0.04 :open_top true :cooling 0.8 :dissipation 0.35")
    };
    solver_parity_source("smoke_outlet", tier_b, &source);
}

fn ink_limited_parity() {
    let source = solver_source("ink", [8; 3], 3, true)
        .replace(":dt 0.04", r#":dt 0.06 :dye_advection "limited" :confinement 16.0"#)
        .replace(
            ":velocity (array/vec3 n [0.0 (* k 0.1) 0.0])",
            ":velocity (exact (grid_map s (fn [(p : vec3)] [0.0 (* k (* 3.0 (sin (* p.x 6.283185307179586)))) 0.0])))",
        )
        .replace(
            ":dye (array/vec3 n [k (* k 0.5) 0.0])",
            ":dye (exact (grid_map s (fn [(p : vec3)] [(* k p.x) (* k p.y) (* k p.z)])))",
        );
    solver_parity_source("ink_limited", true, &source);
}

fn solver_parity_source(solver: &str, tier_b: bool, source: &str) {
    let (host, _, config) = native();
    let cpu = root(source, "simulation", gpu::default());
    let device = root(source, "simulation", config);
    let mut cpu_session = session::create(8, 8 << 20).unwrap();
    let mut device_session = session::create(8, 8 << 20).unwrap();
    for frame in 0..2 {
        let before = host::stats(&host);
        let want = payload::volume(&cook(&mut cpu_session, &cpu, frame).payload).unwrap();
        let got = payload::volume(&cook(&mut device_session, &device, frame).payload).unwrap();
        assert!(host::stats(&host).resident_dispatches > before.resident_dispatches);
        assert_eq!(volume::resolution(&got), volume::resolution(&want));
        for (name, expected) in volume::grids(&want) {
            let actual = volume::find(&got, name).unwrap();
            assert_eq!(actual.values.len(), expected.values.len());
            let scale = expected.values.iter().fold(1.0f64, |scale, x| scale.max(x.abs()));
            for (i, (&a, &b)) in actual.values.iter().zip(expected.values.iter()).enumerate() {
                assert!((a - b).abs() <= 1e-5 * scale, "{solver} tier_b={tier_b} frame {frame} {name}[{i}]: device {a}, CPU {b}");
            }
        }
    }
    session::close(&mut cpu_session);
    session::close(&mut device_session);
    host::close(&host);
}

// Warm steps read no payload and upload nothing. A smoke step is one submission; an ink step
// adds one for its data-dependent transport step count, a 12-byte device extent.
// Lowering the ink step (or a multigrid one) alone outlasts an ordinary debug case, so it qualifies
// with RAYS_SLOW. A warm step makes no region site: a multigrid step uses more sites than a
// first-in-first-out list of 32 held, which re-made (re-emitted) every site each step.
fn step_keeps_state_resident(solver: &str, n: i64, tier_b: bool, submissions: i64) {
    step_keeps_state_resident_extra(solver, n, tier_b, submissions, "");
}

fn step_keeps_state_resident_extra(solver: &str, n: i64, tier_b: bool, submissions: i64, extra: &str) {
    if (solver == "ink" || tier_b) && !enabled() { return; }
    let (host, queue, config) = native();
    // a multigrid smoke step with vorticity confinement, as the plume scene's, uses more than 32 sites
    let confined = if tier_b && solver == "smoke" { " :confinement 1.0" } else { "" };
    let source = solver_source(solver, [n; 3], 3, tier_b)
        .replace(" :solid (array/float n 0.0)", "")
        .replacen(&format!(":tier_b {tier_b})"), &format!(":tier_b {tier_b}{confined}{extra})"), 1);
    let started = Instant::now();
    let root = root(&source, "simulation", config);
    sample_line(&format!("{solver} lowered in {:?}", started.elapsed()));
    let mut session = session::create(8, 64 << 20).unwrap();
    let mut frames = Vec::new();
    for frame in 0..3 {
        let before = host::stats(&host);
        let timing = ogpu::gpu_timing(&queue);
        let started = Instant::now();
        let cooked = cook(&mut session, &root, frame);
        sample_line(&format!("{solver} frame {frame} cooked in {:?}", started.elapsed()));
        let volume = payload::volume(&cooked.payload).unwrap();
        let after = host::stats(&host);
        let done = ogpu::gpu_timing(&queue);
        let counters = (
            volume::device(&volume).len(),
            after.resident_dispatches - before.resident_dispatches,
            after.payload_readback_bytes - before.payload_readback_bytes,
            after.input_uploaded_bytes - before.input_uploaded_bytes,
            done.submitted_epoch - timing.submitted_epoch,
            done.host_waits - timing.host_waits,
            after.site_creations - before.site_creations,
        );
        sample_line(&format!("frame {frame}: device grids, dispatches, readback bytes, upload bytes, submissions, waits, new sites {counters:?}"));
        frames.push(counters);
    }
    session::close(&mut session);
    host::close(&host);
    let expected = submissions;
    for (frame, (grids, dispatches, readback, uploaded, submissions, waits, sites)) in frames.into_iter().enumerate() {
        assert_eq!(grids, 3, "frame {frame}");
        assert!(dispatches > 0, "frame {frame}");
        if frame > 0 {
            assert_eq!((readback, uploaded, submissions), (0, 0, expected), "{solver} frame {frame}");
            assert!(waits as i64 <= expected, "{solver} frame {frame}");
            if frame > 1 { assert_eq!(sites, 0, "{solver} tier_b={tier_b} warm frame {frame} makes no region site"); }
        }
    }
}

fn workload(solver: &str, resolution: [i64; 3], tier_b: bool) {
    if !enabled() { return; }
    let [nx, ny, nz] = resolution;
    let (host, queue, config) = native();
    let source = solver_source(solver, resolution, 40, tier_b);
    sample_line(&format!("{solver} {nx}x{ny}x{nz} tier {}, building workload", if tier_b { "B" } else { "A" }));
    let root = root(&source, "simulation", config);
    sample_line("workload ready");
    // Both constant source volumes stay cached: at 256^3 each is 9 f64 grids (1.2 GB), and a smaller
    // budget evicts them, so every step would rebuild them on the CPU.
    // RAYS_BENCH_SESSION_BYTES replays another session budget (the editor's is 256 MiB).
    let budget = std::env::var("RAYS_BENCH_SESSION_BYTES").ok().and_then(|b| b.parse().ok()).unwrap_or(4i64 << 30);
    let mut session = session::create(8, budget).unwrap();
    let probe = std::env::var("RAYS_BENCH_PROBE").as_deref() == Ok("1");
    let profile = std::env::var("RAYS_BENCH_KERNELS").as_deref() == Ok("1");
    let profile_all = std::env::var("RAYS_BENCH_KERNELS").as_deref() == Ok("all");
    let dump_dir = std::env::var_os("RAYS_BENCH_SPIRV").map(std::path::PathBuf::from);
    let mut wall_ms = Vec::new();
    let mut gpu_ms = Vec::new();
    flow_ir::fallback::reset();
    let sample_path = std::env::var_os("RAYS_BENCH_SAMPLE").map(std::path::PathBuf::from);
    let mut sampler = None;
    for frame in 0..if probe { 1 } else if profile { 4 } else { 23 } {
        if frame == 3 {
            sampler = sample_path.clone().map(sampler::start);
        }
        let before = host::stats(&host);
        let timing_before = ogpu::gpu_timing(&queue);
        let profile_frame = profile && (frame == 3 || probe) || profile_all;
        if profile_frame {
            host::start_dispatch_profile(&host);
        }
        if profile_all {
            sample_line(&format!("frame {frame}: start Unix ms {}", std::time::UNIX_EPOCH.elapsed().unwrap().as_millis()));
        }
        let cache_before = session::stats(&session);
        let started = Instant::now();
        let cooked = cook(&mut session, &root, frame);
        let cache_after = session::stats(&session);
        let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
        if submitted > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, submitted).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1_000.0;
        let timing_after = ogpu::gpu_timing(&queue);
        let time = (timing_after.gpu_seconds - timing_before.gpu_seconds) * 1_000.0;
        let after = host::stats(&host);
        assert_eq!(volume::resolution(&payload::volume(&cooked.payload).unwrap()), resolution);
        assert!(after.resident_dispatches > before.resident_dispatches && time > 0.0, "frame {frame} must execute on the device");
        sample_line(&format!("frame {frame}: wall {wall:.3} ms, GPU {time:.3} ms, {} resident dispatches, {} payload bytes, {} status reads, {} submissions, {} host waits",
            after.resident_dispatches - before.resident_dispatches,
            after.payload_readback_bytes - before.payload_readback_bytes,
            after.status_reads - before.status_reads,
            timing_after.submitted_epoch - timing_before.submitted_epoch,
            timing_after.host_waits - timing_before.host_waits));
        sample_line(&format!("frame {frame}: session cooks {}, hits {}, misses {}, evictions {}, volatile misses {}, retained payload bytes {}",
            cache_after.cooks - cache_before.cooks, cache_after.hits - cache_before.hits, cache_after.misses - cache_before.misses,
            cache_after.evictions - cache_before.evictions, cache_after.volatile_misses - cache_before.volatile_misses, cache_after.retained_payload_bytes));
        if profile_all {
            sample_line(&format!("frame {frame}: end Unix ms {}, {} new buffers, {} live retained buffers",
                std::time::UNIX_EPOCH.elapsed().unwrap().as_millis(),
                after.buffer_creations - before.buffer_creations, after.held_buffers));
        }
        if profile_frame {
            let names = host::finish_dispatch_profile(&host);
            let samples = ogpu::take_dispatch_timings(&queue);
            assert_eq!(samples.len() as i64, after.resident_dispatches - before.resident_dispatches);
            let mut regions = std::collections::BTreeMap::<_, (usize, f64)>::new();
            let mut binaries = std::collections::HashMap::new();
            for sample in samples {
                let (name, spirv) = &names[sample.tag as usize - 1];
                let shader = dump_dir.as_ref().map(|directory| {
                    use std::hash::{DefaultHasher, Hash, Hasher};
                    let mut hasher = DefaultHasher::new();
                    let (bytes, _, _) = spirv.force().unwrap();
                    bytes.hash(&mut hasher);
                    let digest = hasher.finish();
                    binaries.entry(digest).or_insert_with(|| {
                        std::fs::create_dir_all(directory).unwrap();
                        std::fs::write(directory.join(format!("{digest:016x}.spv")), &bytes).unwrap();
                    });
                    digest
                });
                let region = regions.entry((name, shader)).or_default();
                region.0 += 1;
                region.1 += sample.seconds * 1_000.0;
            }
            for ((name, shader), (count, ms)) in regions {
                let shader = shader.map_or_else(String::new, |digest| format!(" [{digest:016x}]"));
                sample_line(&format!("frame {frame}: kernel {name}{shader}, {count} dispatches, {ms:.3} GPU ms"));
            }
        }
        if frame == 0 {
            for (site, reason, count) in flow_ir::fallback::seen() {
                sample_line(&format!("{site}: {reason} ({count})"));
            }
        }
        if frame == 3 || probe {
            let recent_start = (timing_before.submitted_epoch + 1).max(timing_after.submitted_epoch - 15);
            let submission_ms: Vec<_> = (recent_start..=timing_after.submitted_epoch).map(|epoch| {
                ogpu::gpu_duration(&queue, ogpu::Receipt { epoch }).map(|seconds| seconds * 1_000.0)
            }).collect();
            let readback = |stats: &host::Stats| {
                stats.readback_bytes + stats.status_readback_bytes + stats.count_readback_bytes + stats.validation_readback_bytes
            };
            sample_line(&format!("frame {frame}: recent submission milliseconds {submission_ms:?}, {} uploaded bytes, {} total readback bytes",
                after.input_uploaded_bytes - before.input_uploaded_bytes, readback(&after) - readback(&before)));
        }
        if frame >= 1 {
            assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes, "warm frame {frame} reads no payload");
        }
        if frame >= 3 {
            wall_ms.push(wall);
            gpu_ms.push(time);
        }
    }
    if let Some(sampler) = sampler {
        sample_line(&format!("{} stack samples", sampler.finish()));
    }
    let quantiles = |mut samples: Vec<f64>| {
        samples.sort_by(f64::total_cmp);
        ((samples[9] + samples[10]) / 2.0, samples[17])
    };
    if !probe && !profile {
        sample_line(&format!("{solver} {nx}x{ny}x{nz} tier {}: 20 warm samples, wall median/p90 {:?} ms, GPU median/p90 {:?} ms",
            if tier_b { "B" } else { "A" }, quantiles(wall_ms), quantiles(gpu_ms)));
    }
    session::close(&mut session);
    host::close(&host);
}

// RAYS_BENCH_SCENE=<file.rays> [RAYS_BENCH_GRAPH=smoke] [RAYS_BENCH_FRAMES=61]: a scene's solver graph
// cooked through this bench's session, per step: the reference for the editor's `rays render` route.
// RAYS_BENCH_DIAGNOSTICS=<stride> reads grids after timing for stability diagnostics.
// RAYS_BENCH_KERNELS=1 profiles dispatches at frame 3 or RAYS_BENCH_KERNEL_FRAME.
fn scene_workload() {
    let Some(path) = std::env::var_os("RAYS_BENCH_SCENE") else { return };
    let graph = std::env::var("RAYS_BENCH_GRAPH").unwrap_or_else(|_| "smoke".to_owned());
    let frames: i64 = std::env::var("RAYS_BENCH_FRAMES").ok().and_then(|f| f.parse().ok()).unwrap_or(61);
    let profile = std::env::var("RAYS_BENCH_KERNELS").as_deref() == Ok("1");
    let profile_at: i64 = std::env::var("RAYS_BENCH_KERNEL_FRAME").ok().and_then(|f| f.parse().ok()).unwrap_or(3);
    let diagnostics = std::env::var("RAYS_BENCH_DIAGNOSTICS").ok()
        .and_then(|s| s.parse::<i64>().ok()).filter(|&stride| stride > 0);
    let (host, queue, config) = native();
    let text = std::fs::read_to_string(&path).unwrap();
    // the SOP graphs only: the scene, world and settings graphs need the editor's catalog
    let text = match text.find("\n  (graph scene") { Some(at) => format!("{})", &text[..at]), None => text };
    let root = root(&text, &graph, config);
    let mut session = session::create(8, 4 << 30).unwrap();
    for frame in 0..frames {
        let before = host::stats(&host);
        let timing = ogpu::gpu_timing(&queue);
        let profile_frame = profile && frame == profile_at;
        if profile_frame {
            host::start_dispatch_profile(&host);
        }
        let started = Instant::now();
        let output = cook(&mut session, &root, frame);
        let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
        if submitted > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, submitted).unwrap();
        }
        let after = ogpu::gpu_timing(&queue);
        sample_line(&format!("scene step {frame}: wall {:.1} ms, GPU {:.1} ms, {} submissions, {} payload bytes",
            started.elapsed().as_secs_f64() * 1e3, (after.gpu_seconds - timing.gpu_seconds) * 1e3,
            after.submitted_epoch - timing.submitted_epoch, host::stats(&host).payload_readback_bytes - before.payload_readback_bytes));
        if profile_frame {
            let names = host::finish_dispatch_profile(&host);
            let samples = ogpu::take_dispatch_timings(&queue);
            assert_eq!(samples.len() as i64, host::stats(&host).resident_dispatches - before.resident_dispatches);
            let mut regions = std::collections::BTreeMap::<_, (usize, f64)>::new();
            for sample in samples {
                let (name, _) = &names[sample.tag as usize - 1];
                let region = regions.entry(name).or_default();
                region.0 += 1;
                region.1 += sample.seconds * 1_000.0;
            }
            for (name, (count, ms)) in regions {
                sample_line(&format!("scene frame {frame}: kernel {name}, {count} dispatches, {ms:.3} GPU ms"));
            }
        }
        if diagnostics.is_some_and(|stride| frame % stride == 0) {
            let v = payload::volume(&output.payload).unwrap();
            let velocity = &volume::find(&v, "velocity").unwrap().values;
            let density = &volume::find(&v, "density").unwrap().values;
            let max_speed = velocity.chunks_exact(3).map(|p| {
                (p[0] * p[0] + p[1] * p[1] + p[2] * p[2]).sqrt()
            }).fold(0.0, f64::max);
            let nonfinite = velocity.iter().chain(density.iter()).filter(|v| !v.is_finite()).count();
            let mass = density.iter().sum::<f64>() * volume::size(&v).iter().product::<f64>() / density.len() as f64;
            let mean_residual = volume::find(&v, "pressure_residual")
                .map(|r| r.values.iter().map(|x| x.abs()).sum::<f64>() / r.values.len() as f64);
            sample_line(&format!("scene diagnostic {frame}: max speed {max_speed:e}, density mass {mass:e}, nonfinite {nonfinite}, mean pressure residual {mean_residual:?}"));
        }
    }
    session::close(&mut session);
    host::close(&host);
}

fn pressure_probe_source(resolution: u32) -> String {
    include_str!("../../../fixtures/volume/pressure_probe.rays")
        .replace("(manufactured_rhs 64)", &format!("(manufactured_rhs {resolution})"))
}

fn open_pressure_probe_source([nx, ny, nz]: [u32; 3], [sx, sy, sz]: [f64; 3]) -> String {
    format!(r#"(workspace open_pressure_probe
  (defn manufactured_rhs :context value []
    (let* [shape (volume_shape [{nx}.0 {ny}.0 {nz}.0] [0 0 0] [{sx} {sy} {sz}])
           wave (fn [(n : float) (k : float) (u : float)]
                  (* (* n (sin (/ (* k 3.141592653589793) n))) (cos (* (* k 3.141592653589793) u))))
           rhs (exact (grid_map shape (fn [(p : vec3)]
                        (let* [ux (/ p.x {sx}) uy (/ p.y {sy}) uz (/ p.z {sz})]
                          (+ (+ (wave {nx}.0 1.0 ux) (* 0.4 (wave {ny}.0 0.5 uy))) (* 0.2 (wave {nz}.0 3.0 uz)))))))]
      (assoc shape :density rhs)))
  (defnode sop/open_pressure_probe :output volume [(source : volume)]
    (let* [s0 (sop/volume_shape source)
           s {{:nx s0.nx :ny s0.ny :nz s0.nz :origin s0.origin :size s0.size}}
           rhs (sop/volume_grid source "density" :type "float")
           faces (fluid_faces_boundary s (array/float (grid_count s) 0.0) true)]
      (sop/volume_pack (state [previous (assoc s :density rhs)]
        (let* [p (fluid_box_project_pressure_boundary s faces rhs true)]
          (assoc s :density (fluid_map_cells s (fn [(c : int)]
            (fluid_residual_cell_boundary s faces rhs p c true)))))))))
  (graph simulation :context sop
    (sop/open_pressure_probe (sop/volume_pack (manufactured_rhs)))))"#)
}

fn open_pressure_projection_native([nx, ny, nz]: [u32; 3], size: [f64; 3]) {
    if !enabled() { return; }
    flow_ir::fallback::reset();
    let (host, queue, config) = native();
    let root = root(&open_pressure_probe_source([nx, ny, nz], size), "simulation", config);
    let mut session = session::create(8, 4 << 30).unwrap();
    let before = host::stats(&host);
    let timing = ogpu::gpu_timing(&queue);
    let started = Instant::now();
    let output = cook(&mut session, &root, 0);
    let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
    if submitted > ogpu::completed_epoch(&queue) {
        ogpu::complete_through(&queue, submitted).unwrap();
    }
    let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - timing.gpu_seconds) * 1_000.0;
    let wall_ms = started.elapsed().as_secs_f64() * 1_000.0;
    let launches = host::stats(&host).resident_dispatches - before.resident_dispatches;
    let volume = payload::volume(&output.payload).unwrap();
    let residual = &volume::find(&volume, "density").unwrap().values;
    let count = (nx as usize) * (ny as usize) * (nz as usize);
    assert_eq!(residual.len(), count);
    let mean = residual.iter().map(|v| v.abs()).sum::<f64>() / count as f64;
    let top_layers = 4.min(ny as usize);
    let mut top_sum = 0.0;
    let mut top_count = 0usize;
    let mut outlet_sum = 0.0;
    let mut outlet_count = 0usize;
    for z in 0..nz as usize {
        for y in (ny as usize - top_layers)..ny as usize {
            let base = (nx as usize) * (y + (ny as usize) * z);
            for x in 0..nx as usize {
                let a = residual[base + x].abs();
                top_sum += a;
                top_count += 1;
                if y + 1 == ny as usize {
                    outlet_sum += a;
                    outlet_count += 1;
                }
            }
        }
    }
    let top_mean = top_sum / top_count as f64;
    let outlet_mean = outlet_sum / outlet_count as f64;
    sample_line(&format!("{nx}x{ny}x{nz} open-top native pressure: mean |div| {mean:.9}, top1 |div| {outlet_mean:.9}, top4 |div| {top_mean:.9}, GPU {gpu_ms:.3} ms, wall {wall_ms:.3} ms, {launches} resident dispatches"));
    let fallbacks = flow_ir::fallback::seen();
    assert!(launches > 0 && gpu_ms > 0.0, "pressure must run on the GPU");
    assert!(!fallbacks.iter().any(|(site, _, _)| site.contains("fluid_relax_color") || site.contains("fluid_restrict_residual")), "{fallbacks:?}");
    assert!(mean < 0.01, "{nx}x{ny}x{nz} open-top mean absolute divergence {mean}");
    assert!(outlet_mean < 0.01, "{nx}x{ny}x{nz} open-top outlet-layer divergence {outlet_mean}");
    session::close(&mut session);
    host::close(&host);
}

fn pressure_projection_native(resolution: u32) {
    if !enabled() { return; }
    flow_ir::fallback::reset();
    let (host, queue, config) = native();
    let root = root(&pressure_probe_source(resolution), "simulation", config);
    let mut session = session::create(8, 2 << 30).unwrap();
    let before = host::stats(&host);
    let timing = ogpu::gpu_timing(&queue);
    let started = Instant::now();
    let output = cook(&mut session, &root, 0);
    let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
    if submitted > ogpu::completed_epoch(&queue) {
        ogpu::complete_through(&queue, submitted).unwrap();
    }
    let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - timing.gpu_seconds) * 1_000.0;
    let wall_ms = started.elapsed().as_secs_f64() * 1_000.0;
    let launches = host::stats(&host).resident_dispatches - before.resident_dispatches;
    let volume = payload::volume(&output.payload).unwrap();
    let residual = &volume::find(&volume, "density").unwrap().values;
    assert_eq!(residual.len(), (resolution as usize).pow(3));
    let mean = residual.iter().map(|value| value.abs()).sum::<f64>() / residual.len() as f64;
    sample_line(&format!("{resolution}^3 native pressure: mean absolute divergence {mean:.9}, GPU {gpu_ms:.3} ms, wall {wall_ms:.3} ms, {launches} resident dispatches"));
    let fallbacks = flow_ir::fallback::seen();
    assert!(launches > 0 && gpu_ms > 0.0, "pressure must run on the GPU");
    assert!(!fallbacks.iter().any(|(site, _, _)| site.contains("fluid_relax_color") || site.contains("fluid_restrict_residual")), "{fallbacks:?}");
    assert!(mean < 0.01, "{resolution}^3 mean absolute divergence {mean}");
    session::close(&mut session);
    host::close(&host);
}

fn main() {
    let mut cases: Vec<(&str, fn())> = vec![
        ("gpu_pressure_128_divergence", || pressure_projection_native(128)),
        ("gpu_pressure_256_divergence", || pressure_projection_native(256)),
        ("gpu_open_pressure_64_divergence", || open_pressure_projection_native([64, 64, 64], [1.0, 1.0, 1.0])),
        ("gpu_open_pressure_128_divergence", || open_pressure_projection_native([128, 128, 128], [1.0, 1.0, 1.0])),
        ("gpu_open_pressure_192x448x192_divergence", || open_pressure_projection_native([192, 448, 192], [2.6, 6.0667, 2.6])),
        ("gpu_open_pressure_48x116x48_divergence", || open_pressure_projection_native([48, 116, 48], [2.6, 6.2833, 2.6])),
        ("gpu_open_pressure_192x464x192_divergence", || open_pressure_projection_native([192, 464, 192], [2.6, 6.2833, 2.6])),
        ("gpu_open_pressure_192x512x192_divergence", || open_pressure_projection_native([192, 512, 192], [2.6, 6.9333, 2.6])),
        ("gpu_smoke_strands_native", smoke_strands_native),
        ("gpu_smoke_step_consumes_resident_volumes", smoke_step_consumes_resident_volumes),
        ("gpu_scene_workload", scene_workload),
        ("gpu_smoke_step_keeps_state_resident", || step_keeps_state_resident("smoke", 32, false, 1)),
        ("gpu_smoke_b_step_keeps_state_resident", || step_keeps_state_resident("smoke", 64, true, 1)),
        ("gpu_open_smoke_b_step_keeps_state_resident", || step_keeps_state_resident_extra("smoke", 64, true, 1, " :open_top true")),
        ("gpu_ink_step_keeps_state_resident", || step_keeps_state_resident("ink", 16, false, 2)),
        ("gpu_smoke_a_step_native_parity", || solver_parity("smoke", false)),
        ("gpu_smoke_b_step_native_parity", || solver_parity("smoke", true)),
        ("gpu_confined_smoke_a_step_native_parity", || solver_parity("confined", false)),
        ("gpu_confined_smoke_b_step_native_parity", || solver_parity("confined", true)),
        ("gpu_open_smoke_a_step_native_parity", || smoke_outlet_parity(false)),
        ("gpu_open_smoke_b_step_native_parity", || smoke_outlet_parity(true)),
        ("gpu_ink_limited_step_native_parity", ink_limited_parity),
        ("gpu_ink_a_step_native_parity", || solver_parity("ink", false)),
        ("gpu_ink_b_step_native_parity", || solver_parity("ink", true)),
        ("gpu_smoke_64_96_64_a", || workload("smoke", [64, 96, 64], false)),
        ("gpu_smoke_128_a", || workload("smoke", [128; 3], false)),
        ("gpu_smoke_128_b", || workload("smoke", [128; 3], true)),
        ("gpu_smoke_256_a", || workload("smoke", [256; 3], false)),
        ("gpu_smoke_256_b", || workload("smoke", [256; 3], true)),
        ("gpu_ink_128_a", || workload("ink", [128; 3], false)),
        ("gpu_ink_128_b", || workload("ink", [128; 3], true)),
        ("gpu_ink_256_a", || workload("ink", [256; 3], false)),
        ("gpu_ink_256_b", || workload("ink", [256; 3], true)),
    ];
    let vulkan = cfg!(any(windows, target_os = "linux"));
    if vulkan {
        cases.push(("gpu_smoke_scalar_storage_kernel_parity", smoke_scalar_storage_kernel_parity));
    }
    if std::env::var("RAYS_SLOW").as_deref() == Ok("1") {
        cases.push(("gpu_smoke_f32_storage_reference", || smoke_storage_precision(false)));
        if vulkan {
            cases.push(("gpu_smoke_half_storage_parity", || smoke_storage_precision(true)));
        }
    }
    common::window::run(&cases);
}
