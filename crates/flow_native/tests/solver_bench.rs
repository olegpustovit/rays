use std::sync::Arc;
use std::time::Instant;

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

fn solver_range_plan_matches_general_binding() {
    solver_plan_parity(None);
}

fn solver_plan_rerecords_after_dt_edit() {
    solver_plan_parity(Some((":dt 0.04", ":dt 0.09")));
}

fn solver_plan_rerecords_after_graph_edit() {
    solver_plan_parity(Some((
        "(sop/volume_pack (box 0.5))",
        r#"(sop/volume_with_grid (sop/volume_pack (box 0.5)) "density" (array/float 768 0.75))"#,
    )));
}

fn solver_plan_parity(edit: Option<(&str, &str)>) {
    use flow_syntax::cook_profile::{Capture, Phase};

    let (host, _, config) = native();
    let source = solver_source("smoke", [8, 12, 8], 3, true)
        .replace(" :solid (array/float n 0.0)", "")
        .replace(":dt 0.04", ":dt 0.04 :turbulence 0.2");
    let edited = edit.map(|(old, new)| {
        assert_eq!(source.matches(old).count(), 1);
        root(&source.replacen(old, new, 1), "simulation", config.clone())
    });
    let root = root(&source, "simulation", config);
    let snapshot = |volume| {
        volume::materialise(&volume).unwrap();
        volume::grids(&volume).iter()
            .map(|(name, grid)| (name.clone(), grid.values.iter().map(|value| value.to_bits()).collect::<Vec<_>>()))
            .collect::<Vec<_>>()
    };
    let run = |enabled| {
        host::use_direct_binding(&host, enabled);
        let mut session = session::create(8, 8 << 20).unwrap();
        let mut fallback = 0;
        let mut frames = Vec::new();
        let mut retained = Vec::new();
        let original_counts = host::solver_recording_counts(&host);
        let mut edit_counts = original_counts;
        for frame in 0..if edited.is_some() { 8 } else { 6 } {
            let active = edited.as_ref().filter(|_| frame >= 4).unwrap_or(&root);
            if edited.is_some() && frame == 4 { edit_counts = host::solver_recording_counts(&host); }
            let capture = Capture::start(mem_sys::local_alloc_count);
            let cooked = cook(&mut session, active, frame);
            if edited.is_some() && enabled && frame == 4 {
                assert_eq!(host::solver_recording_counts(&host), edit_counts, "an edited solver starts with a cold recording");
            }
            if frame >= 4 {
                fallback += capture.finish()[Phase::FallbackBinding as usize].entries;
            }
            let volume = payload::volume(&cooked.payload).unwrap();
            if enabled {
                // Check the published outputs after later steps have used their scratch.
                retained.push(volume);
            } else {
                frames.push(snapshot(volume));
            }
        }
        if edited.is_some() && enabled && cfg!(any(windows, target_os = "linux")) {
            assert!(edit_counts.0 > original_counts.0, "original graph must record before the edit");
            assert!(host::solver_recording_counts(&host).0 > edit_counts.0, "edited graph must record again");
        }
        frames.extend(retained.into_iter().map(snapshot));
        session::close(&mut session);
        (frames, fallback)
    };
    let (general, full_fallbacks) = run(false);
    let (planned, planned_fallbacks) = run(true);
    host::close(&host);
    assert_eq!(planned.len(), general.len());
    for (frame, (planned, general)) in planned.iter().zip(&general).enumerate() {
        assert_eq!(planned.len(), general.len());
        for ((key, planned), (reference_key, general)) in planned.iter().zip(general) {
            assert_eq!(key, reference_key, "frame {frame} grid name");
            assert_eq!(planned.len(), general.len(), "frame {frame}, grid {key} length");
            if let Some((index, (got, want))) = planned.iter().zip(general).enumerate().find(|(_, (a, b))| a != b) {
                panic!("frame {frame}, grid {key}, lane {index}: planned {} != reference {}", f64::from_bits(*got), f64::from_bits(*want));
            }
        }
    }
    assert!(full_fallbacks > 0, "general binding must exercise the fallback");
    assert_eq!(planned_fallbacks, 0, "warm frames must use the binding plan for every dispatch");
}

fn resident_volume_uses_device_budget() {
    use flow_syntax::{ty::Ty, value::Value};

    let (host, _, _) = native();
    let resolution = [8; 3];
    let count = 512;
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let grid = solver_fixture::constant_grid(resident.as_ref(), count, Ty::Float, Value::Float(1.0));
    resident.close();
    drop(scope);
    let volume = ok(volume::create_device(resolution, [0.0; 3], [1.0; 3], vec![("density".into(), grid)]));
    let root = node::build::make(node::build::args("resident-budget"), None, Arc::new(move |_, _, _| {
        Ok(node::Cooked { payload: payload::T::Volume(volume.clone()), instances: None })
    }));
    let mut session = session::create(8, 64).unwrap();
    let cooked = cook(&mut session, &root, 0);
    let again = cook(&mut session, &root, 0);
    let cached = session::stats(&session);
    let volume = payload::volume(&cooked.payload).unwrap();
    let on_device = !volume::on_host(&volume) && volume::device(&volume).len() == 1;
    let same = payload::ptr_eq(&cooked.payload, &again.payload);
    session::close(&mut session);

    let previous = mem::device_budget();
    mem::set_device_budget(64);
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let over_budget = resident.fill(&Ty::Array(Box::new(Ty::Float)), 1 << 18, &Value::Float(0.0));
    resident.close();
    drop(scope);
    mem::set_device_budget(previous);
    drop(root);
    host::close(&host);

    assert!(on_device && same);
    assert_eq!(cached.hits, 1);
    assert_eq!(cached.retained_payload_bytes, 0);
    assert_eq!(over_budget.err().expect("device allocation exceeded its ceiling").code, "E_ARRAY_MEMORY");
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
    let compact = half;
    factories.push(solver_fixture::fixture_with_storage(resident.as_ref(), "bench_seed", resolution, true, 1.0, compact));
    factories.push(solver_fixture::fixture_with_storage(resident.as_ref(), "bench_source", resolution, true, 0.5, compact));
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
    // The total allocation bound rules out a fresh dense host f64 seed or source grid.
    let grid_bytes = (ok(volume::cell_count(resolution)) * size_of::<f64>()) as u64;
    let seed_alloc = mem_sys::alloc_bytes_total();
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_seed", resolution, true, 1.0));
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_source", resolution, true, 0.5));
    resident.close();
    drop(scope);
    let seed_alloc = mem_sys::alloc_bytes_total() - seed_alloc;
    assert!(seed_alloc < grid_bytes, "device-born seed and source allocated {seed_alloc} bytes (one grid is {grid_bytes})");
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    let root = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
    let mut session = session::create(8, 8 << 20).unwrap();
    for frame in 0..2 {
        let before = host::stats(&host);
        let output = cook(&mut session, &root, frame);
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

/// Emit all successful packed candidates in compilation order. A backend can refuse a candidate
/// before code generation, so refusals are part of the snapshot.
fn lowered_shaders(programs: &[flow_ir::packed::T]) -> std::collections::BTreeMap<String, Vec<u8>> {
    use flow_shader::emit;

    assert!(!programs.is_empty(), "lowering compiled no register programs");
    let mut files = std::collections::BTreeMap::new();
    for (i, program) in programs.iter().enumerate() {
        let options = emit::Options { fast: true, tiled: true, spirv: true, ..Default::default() };
        match emit::kernel(&options, program) {
            Ok(kernel) => {
                files.insert(format!("{i:03}.metal"), kernel.source.into_bytes());
                let (spirv, _, _) = ok(kernel.spirv.force());
                files.insert(format!("{i:03}.spv"), spirv);
            }
            Err(error) => {
                files.insert(format!("{i:03}.native-refusal"), error.code.into_bytes());
            }
        }
        let (extension, shader) = match flow_web::wgsl::kernel_fast(program) {
            Ok(wgsl) => ("wgsl", wgsl.source),
            Err(error) => ("wgsl-refusal", error.code),
        };
        files.insert(format!("{i:03}.{extension}"), shader.into_bytes());
    }
    files
}

/// FNV-1a over sorted file names, lengths and emitted bytes, including backend refusals.
fn lowering_shader_hash(solver: &str, cells: [i64; 3], expected: u64) {
    let (_host, _queue, config) = native();
    let source = solver_source(solver, cells, 3, false);
    let programs = flow_ir::packed::collect_compiled(&mut || {
        let _root = root(&source, "simulation", config.clone());
    });
    let files = lowered_shaders(&programs);
    let mut hash = 0xcbf29ce484222325_u64;
    let directory = std::env::var_os("RAYS_LOWERING_DUMP").map(|path| std::path::PathBuf::from(path).join(solver));
    if let Some(directory) = &directory {
        std::fs::create_dir_all(directory).unwrap();
    }
    for (name, bytes) in files {
        if let Some(directory) = &directory {
            std::fs::write(directory.join(&name), &bytes).unwrap();
        }
        let length = (bytes.len() as u64).to_le_bytes();
        for byte in name.bytes().chain([0]).chain(length).chain(bytes) {
            hash = (hash ^ u64::from(byte)).wrapping_mul(0x100000001b3);
        }
    }
    assert_eq!(hash, expected, "{solver} lowered shader bytes");
}

// Lowering alone (parse, check, lower, root) with the phase timers. The editor pays this
// once per solver at startup.
fn lowering_profile(solver: &str, cells: [i64; 3]) {
    let (_host, _queue, config) = native();
    let source = solver_source(solver, cells, 3, false);
    let started = Instant::now();
    let clock: Arc<dyn Fn() -> f64 + Send + Sync> = Arc::new(move || started.elapsed().as_secs_f64());
    let timing = flow_syntax::phase_timer::SampleGuard::start_arc(clock);
    let _root = root(&source, "simulation", config);
    let timer = timing.finish();
    sample_line(&format!("{solver} lower_profile total {:.3}s", timer.total));
    for entry in &timer.entries {
        sample_line(&format!("{solver} lower_profile {:<32} calls {:>6} {:.3}s", entry.phase, entry.calls, entry.seconds));
    }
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

fn cpu_elapsed_ms(start: Option<u64>) -> Option<f64> {
    let end = thread_cpu_ns()?;
    Some(end.checked_sub(start?)? as f64 / 1e6)
}

fn report_cook_profile(frame: i64, totals: [flow_syntax::cook_profile::Totals; flow_syntax::cook_profile::PHASES.len()]) {
    for (phase, total) in flow_syntax::cook_profile::PHASES.into_iter().zip(totals) {
        sample_line(&format!("cook phase {frame} {phase:?}: {:.3} ms; {} allocations; {} entries",
            total.nanos as f64 / 1e6, total.allocations, total.entries));
    }
}

#[cfg(windows)]
fn thread_cpu_ns() -> Option<u64> {
    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn GetCurrentThread() -> isize;
        fn GetThreadTimes(thread: isize, created: *mut [u32; 2], exited: *mut [u32; 2],
            kernel: *mut [u32; 2], user: *mut [u32; 2]) -> i32;
    }
    let (mut created, mut exited, mut kernel, mut user) = ([0; 2], [0; 2], [0; 2], [0; 2]);
    // FILETIME is two aligned DWORDs in low-to-high order, in units of 100 ns.
    let ok = unsafe { GetThreadTimes(GetCurrentThread(), &mut created, &mut exited, &mut kernel, &mut user) };
    let ticks = |[low, high]: [u32; 2]| (u64::from(high) << 32) | u64::from(low);
    (ok != 0).then(|| (ticks(kernel) + ticks(user)) * 100)
}

#[cfg(any(target_os = "macos", target_os = "ios"))]
fn thread_cpu_ns() -> Option<u64> { mem_sys::profile::thread_cpu_time_ns().ok() }

#[cfg(not(any(windows, target_os = "macos", target_os = "ios")))]
fn thread_cpu_ns() -> Option<u64> { None }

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

fn check_solver(source: &str, factories: &[sop::edit_graph::Factory]) -> flow_check::workspace::Workspace {
    let forms = syntax::parse(source).unwrap();
    let catalog = ok(flow_sop::catalog::of_factories(flow_sop::manifest::VERSION, &[], None, factories));
    let (checked, diagnostics) = flow_sop::catalog::check_workspace(flow_sop::operators::all(), false, None, &catalog, &forms);
    checked.unwrap_or_else(|| panic!("{diagnostics:?}"))
}

fn lower_solver(checked: &flow_check::workspace::Workspace, factories: Vec<sop::edit_graph::Factory>, gpu: gpu::Config) -> node::T {
    let options = lower::Options { gpu, record: false, defer: true, ..Default::default() };
    let workspace = ok(lower::of_checked(Some(factories), options, checked));
    lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap()
}

fn sparse_solver_case(solver: &str, halo: bool, all_active: bool) {
    use context::dependencies::{self as deps, Fact};
    let (host, _, config) = native();
    let smoke = solver == "smoke";
    let nx = if all_active { 16 } else { 32 };
    let resolution = [nx, 8, 8];
    let size = resolution.map(|n| n as f64);
    let cells = (nx * 64) as usize;
    let make_volume = move |initial: bool, frame: i64| {
        let signal: Vec<f64> = (0..cells).map(|i| {
            let x = i as i64 % nx;
            let on = if initial { all_active || x < 4 }
                else { halo && ((frame == 1 && x == 12) || (frame == 2 && x == 20)) };
            if on { 1.0 } else { 0.0 }
        }).collect();
        let velocity = (0..cells).flat_map(|i| {
            [if initial && !all_active && !halo && (i as i64 % nx) < 4 { 0.1 } else { 0.0 }, 0.0, 0.0]
        }).collect();
        let mut grids = vec![("velocity".to_owned(), ok(volume::grid(3, velocity)))];
        if smoke {
            grids.push(("density".into(), ok(volume::grid(1, signal))));
            grids.push(("temperature".into(), ok(volume::grid(1, vec![0.0; cells]))));
        } else {
            let dye = signal.into_iter().flat_map(|x| [x, 0.5 * x, 0.0]).collect();
            grids.push(("dye".into(), ok(volume::grid(3, dye))));
        }
        ok(volume::create(resolution, [0.0; 3], size, grids))
    };
    let seed = Arc::new(std::sync::Mutex::new(make_volume(true, 0)));
    let factory = |name, dependency, cook: node::CookFn| {
        let args = node::build::Args { dependencies: deps::one(dependency), ..node::build::args(name) };
        let node = node::build::make(args, None, cook);
        sop::edit_graph::with_output(sop::edit_graph::factory(
            sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0, Arc::new(move |_| Ok(node.clone())),
        ), "volume")
    };
    let mut factories = lisp_sop::factories();
    factories.push(factory("bench_seed", Fact::CookState, Arc::new({
        let seed = seed.clone();
        move |_, _, _| Ok(node::Cooked { payload: payload::T::Volume(seed.lock().unwrap().clone()), instances: None })
    })));
    factories.push(factory("bench_source", Fact::Frame, Arc::new(move |_, ctx, _| {
        Ok(node::Cooked { payload: payload::T::Volume(make_volume(false, context::frame(ctx))), instances: None })
    })));
    let forces = if smoke && all_active { ":buoyancy 0.0 :confinement 1.0" }
        else if smoke { ":buoyancy 0.0" } else { ":weight 0.0" };
    let threshold = if all_active { 0.0 } else { 0.02 };
    let source = format!(r#"(workspace sparse_check (graph simulation :context sop
        (sop/{solver}_solve (sop/bench_seed) (sop/bench_source) :sweeps 1 :dt 0.1 {forces}
          :sparse_threshold {threshold:.2})))"#);
    let checked = check_solver(&source, &factories);
    let options = lower::Options { gpu: config, record: false, defer: true, ..Default::default() };
    let workspace = ok(lower::of_checked(Some(factories), options, &checked));
    let graph = &workspace.graphs[0];
    let port = flow_sop::port::Port { node: graph.root.unwrap(), path: "sparse_threshold".into() };
    let parameter = ok(flow_sop::network::parameter(&graph.network, &port));
    assert_eq!(parameter.fields[0].label, "Sparse threshold");
    assert_eq!(parameter.fields[0].default, param::Value::Float(-1.0));
    assert_eq!(parameter.fields[0].current, param::Value::Float(threshold));
    let root = lisp_sop::root(&workspace, graph).unwrap();
    let frames = if all_active { 2 } else { 3 };
    let mut sparse_session = session::create(8, 32 << 20).unwrap();
    let sparse: Vec<_> = (0..frames).map(|frame| {
        let before = host::sparse_volume_dispatches(&host);
        let got = payload::volume(&cook(&mut sparse_session, &root, frame).payload).unwrap();
        if frame > 0 {
            let expected = if smoke && all_active { 5 } else { 1 };
            assert!(host::sparse_volume_dispatches(&host) - before >= expected, "missing sparse solver kernels");
        }
        got
    }).collect();
    session::close(&mut sparse_session);

    // Re-seed each dense step with the preceding dense result. The epoch reset forces the
    // normal cold (dense) route and lets the same lowered solver do both runs.
    let mut dense_session = session::create(8, 32 << 20).unwrap();
    for (frame, got) in sparse.iter().enumerate() {
        let ctx = context::create(context::Options {
            frame: Some(frame as i64), state_epoch: Some(frame as i64 + 1), ..Default::default()
        }).unwrap();
        let before = host::sparse_volume_dispatches(&host);
        let output = ok(session::cook(&mut dense_session, None, &ctx, &root));
        assert_eq!(host::sparse_volume_dispatches(&host), before);
        let want = payload::volume(&output.payload).unwrap();
        *seed.lock().unwrap() = want.clone();
        volume::materialise(&want).unwrap();
        volume::materialise(got).unwrap();
        for (name, want) in volume::grids(&want) {
            let actual = volume::find(got, name).unwrap();
            assert_eq!(actual.values.len(), want.values.len());
            if all_active {
                assert!(want.values.iter().map(|x| x.to_bits()).eq(actual.values.iter().map(|x| x.to_bits())),
                    "{solver} frame {frame} {name} differs from dense");
            } else {
                let tolerance = if name == "velocity" { 0.07 } else { 0.01 };
                let max_error = actual.values.iter().zip(want.values.iter()).map(|(a, b)| {
                    let error = (a - b).abs();
                    if error.is_finite() { error } else { f64::INFINITY }
                }).fold(0.0, f64::max);
                assert!(max_error <= tolerance, "{name} on frame {frame}: {max_error} exceeds {tolerance}");
            }
        }
        if halo && frame == 2 {
            assert!(volume::find(got, "density").unwrap().values[20] > 0.09, "newly active halo did not receive inflow");
        }
    }
    session::close(&mut dense_session);
    host::close(&host);
}

fn sparse_plume_bench(sparse: bool) {
    if !enabled() { return; }
    let (host, queue, config) = native();
    let n = 256usize;
    let cells = n.pow(3);
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let density = solver_fixture::constant_grid(resident.as_ref(), cells as i64, Ty::Float, Value::Float(0.0));
    let velocity = solver_fixture::constant_grid(resident.as_ref(), cells as i64, Ty::Vec3, Value::Vec3(0.0, 0.0, 0.0));
    let mut bytes = vec![0u8; 4 * cells];
    // The compact 64-cell-wide plume and its halo occupy at most 10? of 32? tiles.
    for z in 96..160 {
        for y in 96..160 {
            for x in 96..160 {
                let i = x + n * (y + n * z);
                let d = [x, y, z].into_iter().map(|p| (p as f32 + 0.5 - 128.0).powi(2)).sum::<f32>();
                let q = (1.0 - d / 1024.0).max(0.0);
                bytes[4*i..4*i+4].copy_from_slice(&q.to_le_bytes());
            }
        }
    }
    let mut factories = lisp_sop::factories();
    factories.push(solver_fixture::sized_fixture(resident.as_ref(), "bench_plume_source", [n as i64; 3], [n as f64; 3], true, 0.0));
    resident.close();
    drop(scope);
    let (buffer, _, valid, unpin) = flow_gpu::run::pin(&density.handle).expect("resident plume density");
    assert!(valid());
    ogpu::write_buffer(&buffer, 0, &bytes).unwrap();
    unpin();
    drop(bytes);
    factories.push(solver_fixture::volume_factory("bench_plume_seed", [n as i64; 3], [n as f64; 3], vec![
        ("density".into(), density.clone()), ("temperature".into(), density), ("velocity".into(), velocity),
    ]));
    let sparse_arg = if sparse { ":sparse_threshold 0.02" } else { "" };
    let source = format!("(workspace sparse_bench (graph simulation :context sop
      (sop/smoke_solve (sop/bench_plume_seed) (sop/bench_plume_source)
        :sweeps 1 :dt 0.1 :buoyancy 0.1 {sparse_arg})))");
    let checked = check_solver(&source, &factories);
    let root = lower_solver(&checked, factories, config);
    let mut session = session::create(8, 2 << 30).unwrap();
    let mut gpu_samples = Vec::new();
    let mut wall_samples = Vec::new();
    // Frame zero starts the solver, and frame one first compiles the sparse variants.
    for frame in 0..12 {
        let start = Instant::now();
        let before = ogpu::gpu_timing(&queue);
        let sparse_before = host::sparse_volume_dispatches(&host);
        let made = cook(&mut session, &root, frame);
        assert_eq!(volume::resolution(&payload::volume(&made.payload).unwrap()), [n as i64; 3]);
        let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
        if submitted > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, submitted).unwrap();
        }
        let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - before.gpu_seconds) * 1000.0;
        let dispatches = host::sparse_volume_dispatches(&host) - sparse_before;
        let wall_ms = start.elapsed().as_secs_f64() * 1000.0;
        sample_line(&format!("sparse={sparse} frame={frame} GPU={gpu_ms:.3} ms wall={wall_ms:.3} ms indirect={dispatches}"));
        if frame > 0 { assert_eq!(dispatches > 0, sparse); }
        if frame >= 2 {
            gpu_samples.push(gpu_ms);
            wall_samples.push(wall_ms);
        }
    }
    gpu_samples.sort_by(f64::total_cmp);
    wall_samples.sort_by(f64::total_cmp);
    let median = |samples: &[f64]| (samples[4] + samples[5]) * 0.5;
    sample_line(&format!("sparse={sparse} 10-step median GPU={:.3} ms wall={:.3} ms",
        median(&gpu_samples), median(&wall_samples)));
    session::close(&mut session);
    host::close(&host);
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
    // Six cells still exercise a coarse level and a CFL above one with this seed.
    let source = solver_source("ink", [6; 3], 3, true)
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

/// A non-finite flux (NaN or +inf poisoned into the device velocity between frames) skips the ink step: the device copies
/// the seed and the host raises E_NONFINITE in that frame. Ink steps always evaluate, so the replayed and the evaluated run
/// agree frame by frame. Each run gets its own host: a failed cook closes its scope, which owns the inputs.
fn ink_nonfinite_flux_raises(poison: f32) {
    const FRAMES: i64 = 6;
    const POISON_AT: usize = 3;
    let run = |epoch, replay: bool| {
        let (host, _, config) = native();
        use context::dependencies::{self as deps, Fact};
        let mut factories = lisp_sop::factories();
        let size = [8, 8, 4];
        use flow_syntax::{ty::Ty, value::Value};
        let scope = host::resident_exact(&host);
        let resident = scope.executor();
        let grid = |value| solver_fixture::constant_grid(resident.as_ref(), 256, Ty::Vec3, value);
        let dye = grid(Value::Vec3(1.0, 0.5, 0.25));
        factories.push(solver_fixture::volume_factory("nonfinite_seed", size, [1.0; 3], vec![("dye".into(), dye)]));
        let flux = grid(Value::Vec3(14.0, 0.0, 0.0));
        let velocity = flux.handle.clone();
        let sources = vec![ok(volume::create_device(size, [0.0; 3], [1.0; 3], vec![("velocity".into(), flux)]))];
        resident.close();
        drop(scope);
        let name = "nonfinite_source";
        let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
        let source_node = node::build::make(args, None, Arc::new(move |_, _, _| {
            let volume = sources[0].clone();
            Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
        }));
        let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
            Arc::new(move |_| Ok(source_node.clone())));
        factories.push(sop::edit_graph::with_output(factory, "volume"));
        let source = r#"(workspace nonfinite_transport
          (defnode sop/nonfinite_probe :output volume [(seed : volume) (flow : volume)]
            (let* [s (volume_shape [8 8 4] [0 0 0] [1 1 1])
                   dye (sop/volume_grid seed "dye" :type "vec3")
                   velocity (sop/volume_grid flow "velocity" :type "vec3")
                   faces (fluid_faces s (array/float 256 0.0))
                   flux (exact (fluid_at_faces s velocity faces))]
              (sop/volume_pack (state [previous (assoc s :dye dye)]
                (assoc s :dye (ink_transport s previous.dye flux 0.05))))))
          (graph simulation :context sop (sop/nonfinite_probe (sop/nonfinite_seed) (sop/nonfinite_source))))"#;
        let checked = check_solver(source, &factories);
        let root = lower_solver(&checked, factories, config);
        if replay { flow_sop::volume_kernel::enable_replay() } else { flow_sop::volume_kernel::disable_replay() }
        let mut session = session::create(8, 24 << 20).unwrap();
        let mut frames: Vec<Result<Vec<u64>, String>> = Vec::new();
        for frame in 0..FRAMES {
            // cell 0's x velocity starts finite in every run: frame 0 restores it, the poisoned frame writes the test value
            if frame == 0 { host::poison_grid(&host, &velocity, 0, 14.0).unwrap(); }
            if frame == POISON_AT as i64 { host::poison_grid(&host, &velocity, 0, poison).unwrap(); }
            let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let outcome = match session::cook(&mut session, None, &ctx, &root) {
                Ok(output) => {
                    let volume = payload::volume(&output.payload).unwrap();
                    ok(volume::materialise(&volume));
                    Ok(volume::find(&volume, "dye").unwrap().values.iter().map(|value| value.to_bits()).collect())
                }
                Err(diagnostic) => {
                    if std::env::var_os("RAYS_FALLBACK_TRACE").is_some() { eprintln!("cook error replay={replay} frame {frame}: {} {}", diagnostic.code, diagnostic.message); }
                    Err(diagnostic.code.to_string())
                }
            };
            frames.push(outcome);
        }
        session::close(&mut session);
        let counted = host::ink_non_finite_count(&host);
        host::close(&host);
        (frames, counted)
    };
    let (replayed, counted) = run(1, true);
    let (evaluated, _) = run(2, false);
    let outcomes = |frames: &[Result<Vec<u64>, String>]| frames.iter().map(|frame| match frame { Ok(_) => "ok".to_owned(), Err(code) => code.clone() }).collect::<Vec<_>>().join(" ");
    let raised = |frames: &[Result<Vec<u64>, String>], frame: usize| matches!(&frames[frame], Err(code) if code == "E_NONFINITE");
    assert!(replayed[..POISON_AT].iter().chain(&evaluated[..POISON_AT]).all(Result::is_ok), "frames before the poison must cook: replayed [{}], evaluated [{}]", outcomes(&replayed), outcomes(&evaluated));
    assert!(raised(&evaluated, POISON_AT), "an evaluated non-finite step raises in its own frame: {:?}", evaluated[POISON_AT]);
    assert!(raised(&replayed, POISON_AT), "the replayed run raises in the same frame: {:?}", replayed[POISON_AT]);
    assert_eq!(outcomes(&replayed), outcomes(&evaluated), "replay and evaluation must agree frame by frame");
    assert!(counted > 0, "the device must count the skipped steps");
}

/// Replay must not change what a frame computes. The source is constant, so the replay key holds, while the ink
/// substep bound climbs frame by frame: an evaluated frame records a longer stream each time, and a replayed frame
/// would keep the stream it recorded. Replayed and evaluated runs must agree on dispatches and dye in every frame.
fn ink_replay_courant_ramp() {
    const FRAMES: i64 = 16;
    let (host, _, config) = native();
    use context::dependencies::{self as deps, Fact};
    let mut factories = lisp_sop::factories();
    let size = [8, 8, 4];
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let grid = |value| solver_fixture::constant_grid(resident.as_ref(), 256, Ty::Vec3, value);
    let dye = grid(Value::Vec3(1.0, 0.5, 0.25));
    factories.push(solver_fixture::volume_factory("ramp_seed", size, [1.0; 3], vec![("dye".into(), dye)]));
    let flux = grid(Value::Vec3(14.0, 0.0, 0.0));
    let sources = vec![ok(volume::create_device(size, [0.0; 3], [1.0; 3], vec![("velocity".into(), flux)]))];
    resident.close();
    drop(scope);
    let name = "ramp_source";
    let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
    let source_node = node::build::make(args, None, Arc::new(move |_, _, _| {
        let volume = sources[0].clone();
        Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
    }));
    let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
        Arc::new(move |_| Ok(source_node.clone())));
    factories.push(sop::edit_graph::with_output(factory, "volume"));
    let source = r#"(workspace ramp_transport
      (defnode sop/transport_probe :output volume [(seed : volume) (flow : volume)]
        (let* [s (volume_shape [8 8 4] [0 0 0] [1 1 1])
               dye (sop/volume_grid seed "dye" :type "vec3")
               velocity (sop/volume_grid flow "velocity" :type "vec3")
               faces (fluid_faces s (array/float 256 0.0))
               flux (exact (fluid_at_faces s velocity faces))]
          (sop/volume_pack (state [previous (assoc s :dye dye)]
            (assoc s :dye (ink_transport s previous.dye flux 0.05))))))
      (graph simulation :context sop (sop/transport_probe (sop/ramp_seed) (sop/ramp_source))))"#;
    let checked = check_solver(source, &factories);
    let root = lower_solver(&checked, factories, config);
    let run = |epoch, replay: bool| {
        if replay { flow_sop::volume_kernel::enable_replay() } else { flow_sop::volume_kernel::disable_replay() }
        let mut session = session::create(8, 24 << 20).unwrap();
        let mut frames = Vec::new();
        for frame in 0..FRAMES {
            let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let before = host::stats(&host).resident_dispatches;
            let output = ok(session::cook(&mut session, None, &ctx, &root));
            let dispatches = host::stats(&host).resident_dispatches - before;
            let volume = payload::volume(&output.payload).unwrap();
            ok(volume::materialise(&volume));
            let bits = volume::find(&volume, "dye").unwrap().values.iter().map(|value| value.to_bits()).collect::<Vec<_>>();
            frames.push((dispatches, bits));
        }
        session::close(&mut session);
        frames
    };
    let replayed = run(1, true);
    let evaluated = run(2, false);
    host::close(&host);
    for (frame, ((replay_dispatches, replay_bits), (eval_dispatches, eval_bits))) in replayed.iter().zip(&evaluated).enumerate() {
        assert_eq!(replay_dispatches, eval_dispatches, "frame {frame}: replayed and evaluated dispatch counts");
        let first = replay_bits.iter().zip(eval_bits).position(|(x, y)| x != y);
        assert!(replay_bits == eval_bits, "frame {frame}: a replayed frame changed dye: first cell {first:?} replay {:?} evaluated {:?}, {} cells differ", first.map(|i| f64::from_bits(replay_bits[i])), first.map(|i| f64::from_bits(eval_bits[i])), replay_bits.iter().zip(eval_bits).filter(|(x, y)| x != y).count());
    }
    assert_ne!(evaluated.first().map(|frame| &frame.1), evaluated.last().map(|frame| &frame.1), "the flow must move dye over the run");
}

/// The replay cache of an ink step must hold the ring's buffers: a replay writes the buffers its recording bound, and
/// returns the cached payload, so an output outside the ring would be written where the payload does not read.
/// Ink never replays by default, so this forces it to publish, replays a constant-source run and checks every cached
/// step is ring-backed.
fn ink_replay_cache_references_ring() {
    const FRAMES: i64 = 8;
    let (host, _, config) = native();
    use context::dependencies::{self as deps, Fact};
    let mut factories = lisp_sop::factories();
    let size = [8, 8, 4];
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let grid = |value| solver_fixture::constant_grid(resident.as_ref(), 256, Ty::Vec3, value);
    let dye = grid(Value::Vec3(1.0, 0.5, 0.25));
    factories.push(solver_fixture::volume_factory("ramp_seed", size, [1.0; 3], vec![("dye".into(), dye)]));
    let flux = grid(Value::Vec3(14.0, 0.0, 0.0));
    let sources = vec![ok(volume::create_device(size, [0.0; 3], [1.0; 3], vec![("velocity".into(), flux)]))];
    resident.close();
    drop(scope);
    let name = "ramp_source";
    let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
    let source_node = node::build::make(args, None, Arc::new(move |_, _, _| {
        let volume = sources[0].clone();
        Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
    }));
    let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
        Arc::new(move |_| Ok(source_node.clone())));
    factories.push(sop::edit_graph::with_output(factory, "volume"));
    let source = r#"(workspace ramp_transport
      (defnode sop/transport_probe :output volume [(seed : volume) (flow : volume)]
        (let* [s (volume_shape [8 8 4] [0 0 0] [1 1 1])
               dye (sop/volume_grid seed "dye" :type "vec3")
               velocity (sop/volume_grid flow "velocity" :type "vec3")
               faces (fluid_faces s (array/float 256 0.0))
               flux (exact (fluid_at_faces s velocity faces))]
          (sop/volume_pack (state [previous (assoc s :dye dye)]
            (assoc s :dye (ink_transport s previous.dye flux 0.05))))))
      (graph simulation :context sop (sop/transport_probe (sop/ramp_seed) (sop/ramp_source))))"#;
    let checked = check_solver(source, &factories);
    let root = lower_solver(&checked, factories, config);
    flow_sop::volume_kernel::force_ink_replay(true);
    flow_sop::volume_kernel::enable_replay();
    let mut session = session::create(8, 24 << 20).unwrap();
    for frame in 0..FRAMES {
        let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(1), ..Default::default() }).unwrap();
        ok(session::cook(&mut session, None, &ctx, &root));
    }
    let (replays, cached, off_ring) = host::ring_census(&host);
    session::close(&mut session);
    flow_sop::volume_kernel::force_ink_replay(false);
    host::close(&host);
    assert!(replays > 0 && cached > 0, "the forced ink run replayed no step ({replays} replays, {cached} cached)");
    assert_eq!(off_ring, 0, "{off_ring} of {cached} cached ink steps hold buffers outside the publication ring");
}

/// A step that exceeds the device slots is counted and retried with its exact host-counted schedule.
/// With replay enabled or disabled, the dye must agree bit for bit on every frame.
fn ink_replay_overflow_detected() {
    const FRAMES: i64 = 16;
    let (host, _, config) = native();
    use context::dependencies::{self as deps, Fact};
    let mut factories = lisp_sop::factories();
    let size = [8, 8, 4];
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let grid = |value| solver_fixture::constant_grid(resident.as_ref(), 256, Ty::Vec3, value);
    let dye = grid(Value::Vec3(1.0, 0.5, 0.25));
    factories.push(solver_fixture::volume_factory("overflow_seed", size, [1.0; 3], vec![("dye".into(), dye)]));
    let flux = grid(Value::Vec3(4000.0, 0.0, 0.0));
    let sources = vec![ok(volume::create_device(size, [0.0; 3], [1.0; 3], vec![("velocity".into(), flux)]))];
    resident.close();
    drop(scope);
    let name = "overflow_source";
    let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
    let source_node = node::build::make(args, None, Arc::new(move |_, _, _| {
        let volume = sources[0].clone();
        Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
    }));
    let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
        Arc::new(move |_| Ok(source_node.clone())));
    factories.push(sop::edit_graph::with_output(factory, "volume"));
    let source = r#"(workspace overflow_transport
      (defnode sop/overflow_probe :output volume [(seed : volume) (flow : volume)]
        (let* [s (volume_shape [8 8 4] [0 0 0] [1 1 1])
               dye (sop/volume_grid seed "dye" :type "vec3")
               velocity (sop/volume_grid flow "velocity" :type "vec3")
               faces (fluid_faces s (array/float 256 0.0))
               flux (exact (fluid_at_faces s velocity faces))]
          (sop/volume_pack (state [previous (assoc s :dye dye)]
            (assoc s :dye (ink_transport s previous.dye flux 0.05))))))
      (graph simulation :context sop (sop/overflow_probe (sop/overflow_seed) (sop/overflow_source))))"#;
    let checked = check_solver(source, &factories);
    let root = lower_solver(&checked, factories, config);
    let run = |epoch, replay: bool| {
        if replay { flow_sop::volume_kernel::enable_replay() } else { flow_sop::volume_kernel::disable_replay() }
        let mut session = session::create(8, 24 << 20).unwrap();
        let mut frames = Vec::new();
        for frame in 0..FRAMES {
            let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let before = host::stats(&host).resident_dispatches;
            let output = ok(session::cook(&mut session, None, &ctx, &root));
            let dispatches = host::stats(&host).resident_dispatches - before;
            let volume = payload::volume(&output.payload).unwrap();
            ok(volume::materialise(&volume));
            let bits = volume::find(&volume, "dye").unwrap().values.iter().map(|value| value.to_bits()).collect::<Vec<_>>();
            frames.push((dispatches, bits));
        }
        session::close(&mut session);
        frames
    };
    let overflows_before = host::ink_overflow_count(&host);
    let replayed = run(1, true);
    let counted = host::ink_overflow_count(&host) - overflows_before;
    let evaluated = run(2, false);
    host::close(&host);
    assert!(counted > 0, "steps past the substep slots must be counted by the device");
    for (frame, ((replay_dispatches, replay_bits), (eval_dispatches, eval_bits))) in replayed.iter().zip(&evaluated).enumerate() {
        assert_eq!(replay_dispatches, eval_dispatches, "frame {frame}: replayed and evaluated dispatch counts");
        assert!(replay_bits == eval_bits, "frame {frame}: a replayed frame changed dye");
    }
}

fn ink_transport_schedule_parity(limited: bool) {
    let (host, queue, config) = native();
    use context::dependencies::{self as deps, Fact};
    let mut factories = lisp_sop::factories();
    let size = [8, 8, 4];
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let grid = |value| solver_fixture::constant_grid(resident.as_ref(), 256, Ty::Vec3, value);
    let dye = grid(Value::Vec3(1.0, 0.5, 0.25));
    factories.push(solver_fixture::volume_factory("schedule_seed", size, [1.0; 3], vec![("dye".into(), dye)]));
    // Both paths start with counts 1, 3, 6. Only the donor fixture exceeds the 32 device slots.
    let overflow_speed = if limited { 26.0 } else { 100.0 };
    let sources = [0.3, 6.0, 14.0, overflow_speed].map(|speed| {
        let flux = grid(Value::Vec3(speed, 0.0, 0.0));
        ok(volume::create_device(size, [0.0; 3], [1.0; 3], vec![("velocity".into(), flux)]))
    });
    resident.close();
    drop(scope);
    let name = "schedule_source";
    let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
    let source_node = node::build::make(args, None, Arc::new(move |_, ctx, _| {
        let volume = sources[context::frame(ctx).clamp(0, 3) as usize].clone();
        Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
    }));
    let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
        Arc::new(move |_| Ok(source_node.clone())));
    factories.push(sop::edit_graph::with_output(factory, "volume"));
    let transport = if limited { "ink_transport_limited" } else { "ink_transport" };
    let source = format!(r#"(workspace scheduled_transport
      (defnode sop/transport_probe :output volume [(seed : volume) (flow : volume)]
        (let* [s (volume_shape [8 8 4] [0 0 0] [1 1 1])
               dye (sop/volume_grid seed "dye" :type "vec3")
               velocity (sop/volume_grid flow "velocity" :type "vec3")
               faces (fluid_faces s (array/float 256 0.0))
               flux (exact (fluid_at_faces s velocity faces))]
          (sop/volume_pack (state [previous (assoc s :dye dye)]
            (assoc s :dye ({transport} s previous.dye flux 0.05))))))
      (graph simulation :context sop (sop/transport_probe (sop/schedule_seed) (sop/schedule_source))))"#);
    let started = Instant::now();
    let checked = check_solver(&source, &factories);
    sample_line(&format!("ink schedule checked in {:?}", started.elapsed()));
    let root = lower_solver(&checked, factories, config);
    sample_line(&format!("ink schedule lowered in {:?}", started.elapsed()));
    let run = |epoch, reference| {
        let mut session = session::create(8, 24 << 20).unwrap();
        let mut frames = Vec::new();
        for frame in 0..4 {
            let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let before = ogpu::gpu_timing(&queue).submitted_epoch;
            let mut step = || session::cook(&mut session, None, &ctx, &root).unwrap_or_else(|d| {
                panic!("ink schedule frame {frame}, reference={reference}: {}", rays_diagnostic::to_string(&d));
            });
            let output = if reference { flow_ir::core_exec::with_ink_transport(None, step) } else { step() };
            let submissions = ogpu::gpu_timing(&queue).submitted_epoch - before;
            sample_line(&format!("ink schedule frame {frame}: {submissions} submissions, reference={reference}"));
            let volume = payload::volume(&output.payload).unwrap();
            ok(volume::materialise(&volume));
            let bits = volume::find(&volume, "dye").unwrap().values.iter().map(|value| value.to_bits()).collect::<Vec<_>>();
            frames.push((submissions, bits));
        }
        session::close(&mut session);
        frames
    };
    let reference = run(1, true);
    let actual = run(2, false);
    host::close(&host);
    let mut previous = Vec::new();
    for (frame, ((submissions, actual), (host_submissions, expected))) in actual.into_iter().zip(reference).enumerate() {
        assert_eq!(actual.len(), expected.len());
        let mismatch = actual.iter().zip(&expected).position(|(a, b)| a != b);
        assert_eq!(mismatch.map(|i| (i, f64::from_bits(actual[i]), f64::from_bits(expected[i]))), None,
            "limited={limited}, frame={frame}");
        assert!(expected.iter().any(|&value| value != 0), "the reference must transport dye");
        assert_ne!(expected, previous, "dye must change on frame {frame}");
        if frame > 0 {
            // The donor overflow spends one submission before retrying the two-submit host-counted path.
            let scheduled = if frame == 3 && !limited { 3 } else { 1 };
            assert_eq!((submissions, host_submissions), (scheduled, 2), "limited={limited}, frame={frame}");
        }
        previous = expected;
    }
}

fn ink_refined_keeps_state_resident() {
    use context::dependencies::{self as deps, Fact};
    use flow_syntax::{ty::Ty, value::Value};

    let (host, queue, config) = native();
    let budget_at_creation = mem::attributed_device();
    let mut factories = lisp_sop::factories();
    let coarse = [8, 8, 4];
    let fine = [16, 16, 8];
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let vector_grid = |size, value| solver_fixture::constant_grid(
        resident.as_ref(), ok(volume::cell_count(size)) as i64, Ty::Vec3, value,
    );
    for (name, size, field, value) in [
        ("refined_flow", coarse, "velocity", Value::Vec3(1.0, -0.5, 0.25)),
        ("refined_dye", fine, "dye", Value::Vec3(1.0, 0.5, 0.25)),
        ("refined_emission", fine, "dye", Value::Vec3(0.1, 0.2, 0.3)),
    ] {
        let grid = vector_grid(size, value);
        factories.push(solver_fixture::volume_factory(name, size, [1.0; 3], vec![(field.into(), grid)]));
    }
    let sources = [0.0, 22.0, 220.0].map(|speed| {
        let velocity = vector_grid(coarse, Value::Vec3(speed, -0.4 * speed, 0.2 * speed));
        ok(volume::create_device(coarse, [0.0; 3], [1.0; 3], vec![("velocity".into(), velocity)]))
    });
    resident.close();
    drop(scope);
    // Warm-up (frames 0..WARM) holds the maximum source speed until the ink substep bound saturates and makes
    // every source transition the checked window makes, so the window adds no variant.
    const WARM: usize = 50;
    const SOURCE_AT: [usize; 70] = [0, 0, 0, 0, 0, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 0, 0, 2, 2, 0, 0, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 0, 0, 2, 2, 1, 1, 2, 2, 0, 0, 2, 2, 1, 1, 2, 2, 0, 0];
    let name = "refined_force";
    let args = node::build::Args { dependencies: deps::one(Fact::Frame), ..node::build::args(name) };
    let source_node = node::build::make(args, None, Arc::new(move |_, ctx, _| {
        let index = SOURCE_AT[context::frame(ctx) as usize];
        let volume = sources[index].clone();
        Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
    }));
    let factory = sop::edit_graph::factory(sop::edit_graph::factory_args(name, name, &["Benchmark"]), 0,
        Arc::new(move |_| Ok(source_node.clone())));
    factories.push(sop::edit_graph::with_output(factory, "volume"));
    let source = r#"(workspace refined_ink_residency
      (graph simulation :context sop
        (sop/ink_solve_refined (sop/refined_flow) (sop/refined_dye) (sop/refined_force) (sop/refined_emission)
          :dt 0.05 :weight 0.0 :sweeps 2 :dye_advection "limited" :density_threshold 0.1 :density_transition 2.0)))"#;
    let checked = check_solver(source, &factories);
    let root = lower_solver(&checked, factories, config);
    let run = |epoch, reference, frame_count: i64| {
        let mut session = session::create(8, 24 << 20).unwrap();
        let frames: Vec<_> = (0..frame_count).map(|frame| {
            let ctx = context::create(context::Options { frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let stats = host::stats(&host);
            let timing = ogpu::gpu_timing(&queue);
            let mut step = || ok(session::cook(&mut session, None, &ctx, &root));
            let output = if reference { flow_ir::core_exec::with_ink_transport(None, step) } else { step() };
            let done = ogpu::gpu_timing(&queue);
            let submissions = done.submitted_epoch - timing.submitted_epoch;
            let waits = done.host_waits - timing.host_waits;
            let after = host::stats(&host);
            let allocations = after.buffer_creations - stats.buffer_creations;
            let dispatches = after.resident_dispatches - stats.resident_dispatches;
            assert_eq!(after.payload_readback_bytes, stats.payload_readback_bytes, "frame {frame}");
            sample_line(&format!("refined ink frame {frame}: {submissions} submissions, {waits} waits, {allocations} allocations, {dispatches} dispatches, {} held, {} arena bytes, reference={reference}", after.held_buffers, after.scratch_arena_bytes));
            let volume = payload::volume(&output.payload).unwrap();
            assert_eq!(volume::resolution(&volume), fine);
            assert_eq!(volume::device(&volume).len(), 2);
            let grids = ok(volume::materialise(&volume));
            let bits = ["dye", "density"].map(|field| {
                grids.iter().find(|(name, _)| name == field).unwrap().1.values.iter()
                    .map(|&v| { assert!(v.is_finite(), "{field}, frame {frame}"); v.to_bits() }).collect::<Vec<_>>()
            });
            (submissions, allocations, dispatches, bits, after.held_buffers, after.scratch_arena_bytes)
        }).collect();
        session::close(&mut session);
        frames
    };
    let reference = run(1, true, 7);
    let device = run(2, false, 70);
    // no explicit release: each session's close releases the solver scratch and the evaluator state it owns
    // Known gap (OPEN_ISSUES): 21 holders of the last cooks' state outlive the sessions, so the budget and the
    // held count do not return to the post-fixture values yet. The solver scratch itself is released here.
    assert_eq!(host::stats(&host).scratch_arena_bytes, 0, "the solver scratch is released with its session");
    host::close(&host);
    assert_eq!(mem::attributed_device(), budget_at_creation, "device budget returns to its baseline after teardown");
    // the warm window is a steady state: the scratch arena and the held outputs stop growing
    let warm_held = device[..WARM].iter().map(|frame| frame.4).max().unwrap_or(0);
    let window_arena = device[WARM].5;
    for (frame, (submissions, allocations, _, actual, held, arena)) in device.iter().enumerate() {
        if frame >= WARM {
            assert_eq!(*arena, window_arena, "scratch arena grows in warm frame {frame}");
            assert!(*held <= warm_held, "held outputs grow in warm frame {frame}: {held} > {warm_held}");
        }
        if let Some((_, _, _, expected, ..)) = reference.get(frame) {
            for (field, (actual, expected)) in ["dye", "density"].into_iter().zip(actual.iter().zip(expected)) {
                assert_eq!(actual.len(), expected.len());
                assert_eq!(actual.iter().zip(expected).position(|(a, b)| a != b), None, "{field}, frame {frame}");
            }
        }
        if frame >= WARM {
            assert_eq!(*allocations, 0, "warm frame {frame}");
        }
        if (1..6).contains(&frame) {
            assert_eq!(*submissions, 1, "warm frame {frame}");
        }
    }
    assert_ne!(reference[4].3[0], reference[5].3[0], "the changing source must affect dye");
    assert_ne!(reference[4].2, reference[5].2, "the host loop must take a different number of transport passes");
    assert_eq!(device[6].0, 1, "the Courant spike is clamped on the device, not retried on the host");
}

fn ink_limited_transport_native_parity() {
    let source = r#"(workspace limited_transport_probe
      (defn seed :context value []
        (let* [s (volume_shape [12 8 4] [0 0 0] [12 8 4]) n (grid_count s)
               faces (fluid_faces s (array/float n 0.0))
               velocity (array/vec3 n [0.5 -0.3 0.2])
               dye (exact (grid_map s (fn [(p : vec3)]
                     (if (< p.x 5.0) [(* 0.1 (* p.x p.y)) p.z p.y] [0 0 0]))))]
          (assoc (assoc s :dye dye) :velocity (exact (fluid_at_faces s velocity faces)))))
      (defnode sop/transport_probe :output volume [(source : volume)]
        (let* [s (sop/volume_shape source)
               dye (sop/volume_grid source "dye" :type "vec3")
               flux (sop/volume_grid source "velocity" :type "vec3")]
          (sop/volume_pack (state [previous (assoc s :dye dye)]
            (assoc s :dye (ink_transport_limited s previous.dye flux 1.0))))))
      (graph simulation :context sop (sop/transport_probe (sop/volume_pack (seed)))))"#;
    solver_parity_source("ink_limited_transport", false, source);
}

fn refined_ink_native_parity(mode: &str) {
    let source = r#"(workspace refined_advection
      (defn flow :context sop [(speed : float)]
        (let* [s (volume_shape [3 3 3] [0 0 0] [1 1 1])]
          (sop/volume_pack (assoc s :velocity (array/vec3 27 [0.0 speed 0.0])))))
      (defn dye :context sop [(amount : float)]
        (let* [s (volume_shape [6 6 6] [0 0 0] [1 1 1])
               color (exact (grid_map s (fn [(p : vec3)] (if (< p.y 0.5) [amount 0.0 (* 0.2 amount)] [0 0 0]))))]
          (sop/volume_pack (assoc s :dye color))))
      (graph simulation :context sop
        (sop/ink_solve_refined (flow -0.5) (dye 0.4) (flow -0.3) (dye 0.6)
          :dt 0.05 :weight 0.45 :sweeps 2 :dye_advection "donor")))"#;
    let source = source.replace(":dye_advection \"donor\"", &format!(":dye_advection \"{mode}\""));
    solver_parity_source(mode, false, &source);
}

fn refined_ink_donor_native_parity() {
    refined_ink_native_parity("donor");
}

fn refined_ink_maccormack_native_parity() {
    refined_ink_native_parity("maccormack");
}

fn refined_ink_detail_native_parity() {
    let source = r#"(workspace refined_detail
      (defn flow :context sop [(speed : float)]
        (let* [s (volume_shape [3 3 3] [0 0 0] [1 1 1])]
          (sop/volume_pack (assoc s :velocity (exact (grid_map s (fn [(p : vec3)] (* speed [(- p.y 0.5) (- 0.5 p.x) 0.0]))))))))
      (defn dye :context sop [(amount : float)]
        (let* [s (volume_shape [6 6 6] [0 0 0] [1 1 1])
               color (exact (grid_map s (fn [(p : vec3)] (if (< p.y 0.5) [amount 0.0 (* 0.2 amount)] [0 0 0]))))]
          (sop/volume_pack (assoc s :dye color))))
      (graph simulation :context sop
        (sop/ink_solve_refined (flow -0.5) (dye 0.4) (flow -0.3) (dye 0.6)
          :dt 0.05 :weight 0.45 :sweeps 2  :dye_advection "limited" :detail_strength 0.4 :detail_scale 4.0 :detail_seed 31)))"#;
    solver_parity_source("refined_ink_detail", false, source);
}

/// Test-only probe. Set RAYS_TEST_FORCE_PARITY_FAIL=1 to panic after GPU close in
/// solver_parity_source, verifying a mismatch cannot hang cargo-t on device Drop.
fn force_parity_armed_from(value: Option<&str>) -> bool {
    value == Some("1")
}

fn force_parity_armed() -> bool {
    force_parity_armed_from(std::env::var("RAYS_TEST_FORCE_PARITY_FAIL").ok().as_deref())
}

fn force_parity_probe_contract() {
    assert!(!force_parity_armed_from(None));
    assert!(!force_parity_armed_from(Some("0")));
    assert!(force_parity_armed_from(Some("1")));
}

// Both reference and device cooks use the same typed solver graph.
// Switch the resident executor between cooks so checking and lowering are shared.
struct ParityBackend {
    native: Arc<dyn gpu::Backend>,
    enabled: std::sync::atomic::AtomicBool,
}

impl gpu::Backend for ParityBackend {
    fn residency_with_resolver(&self, fast: bool, resolve: Option<flow_ir::core_exec::ResolveFn>) -> Option<Box<dyn gpu::Residency>> {
        if self.enabled.load(std::sync::atomic::Ordering::Relaxed) {
            self.native.residency_with_resolver(fast, resolve)
        } else {
            None
        }
    }

    fn prepare(&self, fast: bool, packed: &flow_ir::flow_ir::Packed) -> Result<Arc<dyn gpu::Kernel>, rays_diagnostic::Diagnostic> {
        self.native.prepare(fast, packed)
    }
}

fn solver_parity_source(solver: &str, tier_b: bool, source: &str) {
    use std::sync::atomic::{AtomicBool, Ordering};
    let (host, _, mut config) = native();
    let backend = Arc::new(ParityBackend { native: config.backend.take().unwrap(), enabled: AtomicBool::new(false) });
    config.backend = Some(backend.clone());
    let simulation = root(source, "simulation", config);
    let mut cpu_session = session::create(8, 8 << 20).unwrap();
    let before = host::stats(&host).resident_dispatches;
    let reference = [0, 1].map(|frame| payload::volume(&cook(&mut cpu_session, &simulation, frame).payload).unwrap());
    assert_eq!(host::stats(&host).resident_dispatches, before);
    assert!(reference.iter().all(|v| volume::device(v).is_empty()));
    session::close(&mut cpu_session);

    backend.enabled.store(true, Ordering::Relaxed);
    let mut device_session = session::create(8, 8 << 20).unwrap();
    let mut frames = Vec::new();
    for (frame, want) in [0, 1].into_iter().zip(reference) {
        let before = host::stats(&host).resident_dispatches;
        let got = payload::volume(&cook(&mut device_session, &simulation, frame).payload).unwrap();
        volume::materialise(&want).unwrap();
        volume::materialise(&got).unwrap();
        frames.push((frame, want, got, host::stats(&host).resident_dispatches > before));
    }
    session::close(&mut device_session);
    host::close(&host);
    assert_parity(solver, tier_b, frames);
}

fn assert_parity(solver: &str, tier_b: bool, frames: Vec<(i64, volume::T, volume::T, bool)>) {
    // Test-only probe: RAYS_TEST_FORCE_PARITY_FAIL=1 panics after GPU close so a mismatch
    // cannot hang cargo-t on device Drop. See force_parity_probe_panics_when_armed.
    if force_parity_armed() {
        panic!("forced parity mismatch");
    }
    for (frame, want, got, dispatches) in frames {
        assert!(dispatches);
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
    let root = if solver == "ink" {
        let sketch = include_str!("../../../sketches/ink_drop.rays");
        let (solver_graph, _) = sketch.split_once("\n  (graph scene").expect("ink sketch solver graph");
        root(&format!("{solver_graph})"), "ink", config)
    } else {
        root(&source, "simulation", config)
    };
    sample_line(&format!("{solver} lowered in {:?}", started.elapsed()));
    let mut session = session::create(8, 64 << 20).unwrap();
    let mut frames = Vec::new();
    for frame in 0..6 {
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
            after.buffer_creations - before.buffer_creations,
        );
        sample_line(&format!("frame {frame}: device grids, dispatches, readback bytes, upload bytes, submissions, waits, new sites, new buffers {counters:?}"));
        frames.push(counters);
    }
    session::close(&mut session);
    host::close(&host);
    let expected = submissions;
    for (frame, (grids, dispatches, readback, uploaded, submissions, waits, sites, buffers)) in frames.into_iter().enumerate() {
        assert_eq!(grids, 3, "frame {frame}");
        assert!(dispatches > 0, "frame {frame}");
        if frame > 0 {
            assert_eq!((readback, uploaded, submissions), (0, 0, expected), "{solver} frame {frame}");
            // Output validation still settles the submitted step on the host.
            assert!(waits as i64 <= expected, "{solver} frame {frame}");
            if frame > 1 { assert_eq!(sites, 0, "{solver} tier_b={tier_b} warm frame {frame} makes no region site"); }
            if frame >= 4 { assert_eq!(buffers, 0, "{solver} tier_b={tier_b} warm frame {frame} allocates device buffers"); }
        }
    }
}

fn workload(solver: &str, resolution: [i64; 3], tier_b: bool) {
    workload_with_mask(solver, resolution, tier_b, false);
}

fn workload_with_mask(solver: &str, resolution: [i64; 3], tier_b: bool, explicit_mask: bool) {
    solver_workload(solver, resolution, tier_b, explicit_mask, false);
}

/// Tracer: every evaluated 8^3 smoke step must match the one before it (`volume_kernel::replay_drift`).
fn gpu_smoke_8_replay_drift_free() {
    flow_sop::volume_kernel::enable_replay_check();
    step_keeps_state_resident("smoke", 8, false, 1);
    assert!(flow_sop::volume_kernel::replay_checks() > 0, "the drift check compared no consecutive steps");
}

/// Regression: a reader holding a published frame keeps its slot, so replays never write it, and the held
/// grids stay bit-exact while later frames replay into the other slots.
fn solver_replay_leaves_a_held_payload_bit_exact() {
    flow_sop::volume_kernel::enable_replay();
    let (host, _, config) = native();
    let source = solver_source("smoke", [8, 12, 8], 3, true)
        .replace(" :solid (array/float n 0.0)", "")
        .replace(":dt 0.04", ":dt 0.04 :turbulence 0.2");
    let root = root(&source, "simulation", config);
    let bits = |volume: &volume::T| {
        volume::materialise(volume).unwrap();
        volume::grids(volume).iter()
            .map(|(name, grid)| (name.clone(), grid.values.iter().map(|value| value.to_bits()).collect::<Vec<_>>()))
            .collect::<Vec<_>>()
    };
    let mut session = session::create(8, 8 << 20).unwrap();
    let mut held = None;
    for frame in 0..10 {
        let cooked = cook(&mut session, &root, frame);
        let volume = payload::volume(&cooked.payload).unwrap().clone();
        if frame == 2 {
            let expected = bits(&volume);
            held = Some((volume, expected));
        }
    }
    let (volume, expected) = held.expect("frame 2 is held");
    assert_eq!(bits(&volume), expected, "a reader's frame changed while later frames replayed");
    assert!(host::solver_recording_counts(&host).1 > 0, "later frames must replay into the free slots");
    session::close(&mut session);
    host::close(&host);
}

fn solver_workload(solver: &str, resolution: [i64; 3], tier_b: bool, explicit_mask: bool, warm_budget: bool) {
    if !warm_budget && !enabled() { return; }
    let [nx, ny, nz] = resolution;
    let (host, queue, config) = native();
    sample_line(&format!("{solver} {nx}x{ny}x{nz} tier {}, building workload", if tier_b { "B" } else { "A" }));
    use flow_syntax::{ty::Ty, value::Value};
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let cells = ok(volume::cell_count(resolution)) as i64;
    let grid = |ty, value| solver_fixture::constant_grid(resident.as_ref(), cells, ty, value);
    let fixture = |name, k: f64| {
        let mut grids = vec![
            ("velocity".into(), grid(Ty::Vec3, Value::Vec3(0.0, k * 0.1, 0.0))),
        ];
        if explicit_mask && name == "bench_seed" {
            grids.push(("solid".into(), grid(Ty::Float, Value::Float(0.0))));
        }
        if solver == "smoke" {
            let scalar = grid(Ty::Float, Value::Float(k));
            grids.push(("density".into(), scalar.clone()));
            grids.push(("temperature".into(), scalar));
        } else {
            grids.push(("dye".into(), grid(Ty::Vec3, Value::Vec3(k, k * 0.5, 0.0))));
        }
        solver_fixture::volume_factory(name, resolution, [1.0; 3], grids)
    };
    let mut factories = lisp_sop::factories();
    factories.push(fixture("bench_seed", 1.0));
    factories.push(fixture("bench_source", 0.5));
    resident.close();
    drop(scope);
    let transport = if solver == "ink" && std::env::var_os("RAYS_BENCH_LIMITED").is_some() {
        r#":dye_advection "limited""#
    } else { "" };
    let source = format!(r#"(workspace solver_bench
        (graph simulation :context sop
            (sop/{solver}_solve (sop/bench_seed) (sop/bench_source)
              :dt 0.04 :sweeps 40 :tier_b {tier_b} {transport})))"#);
    let checked = check_solver(&source, &factories);
    let root = lower_solver(&checked, factories, config);
    sample_line("workload ready");
    // Both constant source volumes stay cached across steps.
    // RAYS_BENCH_SESSION_BYTES replays another session budget (the editor's is 256 MiB).
    let budget = std::env::var("RAYS_BENCH_SESSION_BYTES").ok().and_then(|b| b.parse().ok()).unwrap_or(4i64 << 30);
    let mut session = session::create(8, budget).unwrap();
    let probe = std::env::var("RAYS_BENCH_PROBE").as_deref() == Ok("1");
    let profile = std::env::var("RAYS_BENCH_KERNELS").as_deref() == Ok("1");
    let profile_all = std::env::var("RAYS_BENCH_KERNELS").as_deref() == Ok("all");
    let dump_dir = std::env::var_os("RAYS_BENCH_SPIRV").map(std::path::PathBuf::from);
    // RAYS_BENCH_WARM=<file>: record a backtrace per allocation made by frame 4's cook and write them to <file>.
    let warm_path = std::env::var_os("RAYS_BENCH_WARM");
    let mut wall_ms = Vec::new();
    let mut gpu_ms = Vec::new();
    flow_ir::fallback::reset();
    let sample_path = std::env::var_os("RAYS_BENCH_SAMPLE").map(std::path::PathBuf::from);
    let mut sampler = None;
    let capture_sites = std::env::var_os("RAYS_BENCH_HOST_SITES").is_some();
    let capture_phases = capture_sites || std::env::var_os("RAYS_BENCH_HOST_PHASES").is_some();
    for frame in 0..if warm_budget { 6 } else if probe { 1 } else if profile { 4 } else { 23 } {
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
        let cpu_start = thread_cpu_ns();
        let ctx = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
        mem_sys::local_reset();
        let capture = ((capture_phases || warm_budget) && frame >= 4).then(|| flow_syntax::cook_profile::Capture::start_with_sites(mem_sys::local_alloc_count, capture_sites && frame == 4));
        let alloc_count = mem_sys::local_alloc_count();
        let alloc_bytes = mem_sys::alloc_bytes_total();
        let started = Instant::now();
        let warm = (frame == 4 && warm_path.is_some()).then(mem_sys::warm_scope);
        let cooked = ok(session::cook(&mut session, None, &ctx, &root));
        drop(warm);
        let cook_elapsed = started.elapsed();
        let cooked_ms = cook_elapsed.as_secs_f64() * 1e3;
        let allocations = mem_sys::local_alloc_count() - alloc_count;
        let bytes = mem_sys::alloc_bytes_total() - alloc_bytes;
        let cpu_ms = cpu_elapsed_ms(cpu_start);
        let profile = capture.map(flow_syntax::cook_profile::Capture::finish_with_sites);
        if let (4, Some(path)) = (frame, &warm_path) {
            std::fs::write(path, mem_sys::take_reports().join("\n====\n")).unwrap();
        }
        let cache_after = session::stats(&session);
        let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
        if submitted > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, submitted).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1_000.0;
        let timing_after = ogpu::gpu_timing(&queue);
        let time = (timing_after.gpu_seconds - timing_before.gpu_seconds) * 1_000.0;
        let after = host::stats(&host);
        if frame >= 4 && resolution == [128; 3] {
            let host_transport = std::env::var_os("RAYS_INK_HOST_TRANSPORT").is_some();
            let expected = if solver == "ink" && host_transport { 2 } else { 1 };
            assert_eq!(timing_after.submitted_epoch - timing_before.submitted_epoch, expected,
                "{solver} benchmark frame {frame}, explicit mask {explicit_mask}");
        }
        if let Some((totals, sites)) = profile {
            report_cook_profile(frame, totals);
            for site in sites {
                let phases = flow_syntax::cook_profile::PHASES.into_iter().zip(site.phases)
                    .filter(|(_, entry)| entry.allocations != 0)
                    .map(|(phase, entry)| format!("{phase:?}={}", entry.allocations))
                    .collect::<Vec<_>>().join(" ");
                sample_line(&format!("cook site {frame} {} {phases}", site.name));
            }
            if warm_budget {
                use flow_syntax::cook_profile::Phase;
                let wait = std::time::Duration::from_nanos(totals[Phase::DeviceWait as usize].nanos);
                let prep = cook_elapsed.saturating_sub(wait);
                assert!(
                    allocations == 0 && prep < std::time::Duration::from_millis(1),
                    "{solver} tier_b={tier_b} frame {frame}: {allocations} Rust allocations, {prep:?} CPU preparation"
                );
            }
        }
        sample_line(&format!("host step {frame}: cook {cooked_ms:.3} ms; cook CPU {cpu_ms:?} ms; {allocations} thread allocations; {bytes} process bytes; (recordings, replays) {:?}", host::solver_recording_counts(&host)));
        sample_line(&format!("frame {frame}: {} scratch arena bytes", after.scratch_arena_bytes));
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
    // The warm-budget run has six frames and asserts frame 4 directly; the 20-sample report needs the full run.
    if !probe && !profile && !warm_budget {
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
        let cpu_start = thread_cpu_ns();
        let started = Instant::now();
        mem_sys::local_reset();
        let alloc_count = mem_sys::local_alloc_count();
        let alloc_bytes = mem_sys::alloc_bytes_total();
        let output = cook(&mut session, &root, frame);
        let cooked_ms = started.elapsed().as_secs_f64() * 1e3;
        let allocations = mem_sys::local_alloc_count() - alloc_count;
        let bytes = mem_sys::alloc_bytes_total() - alloc_bytes;
        let cpu_ms = cpu_elapsed_ms(cpu_start);
        let submitted = ogpu::gpu_timing(&queue).submitted_epoch;
        if submitted > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, submitted).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1e3;
        let after = ogpu::gpu_timing(&queue);
        sample_line(&format!("host step {frame}: cook {cooked_ms:.3} ms; cook CPU {cpu_ms:?} ms; {allocations} thread allocations; {bytes} process bytes; (recordings, replays) {:?}", host::solver_recording_counts(&host)));
        sample_line(&format!("scene step {frame}: wall {wall:.3} ms, GPU {:.3} ms, {} submissions, {} host waits, {} payload bytes",
            (after.gpu_seconds - timing.gpu_seconds) * 1e3,
            after.submitted_epoch - timing.submitted_epoch, after.host_waits - timing.host_waits,
            host::stats(&host).payload_readback_bytes - before.payload_readback_bytes));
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

// The RHS is separable. Precompute its three one-dimensional waves so the 256^3
// case measures the native pressure solve without millions of fixture trig calls.
fn pressure_rhs_fixture(resolution: u32) -> sop::edit_graph::Factory {
    use sop::edit_graph as edit;
    let cells = resolution as usize;
    let n = f64::from(resolution);
    let wave = |frequency: f64, weight: f64| {
        let angle = frequency * std::f64::consts::PI;
        let amplitude = n * (angle / n).sin();
        (0..cells).map(|i| weight * (amplitude * (angle * ((i as f64 + 0.5) / n)).cos())).collect::<Vec<_>>()
    };
    let (x, y, z) = (wave(1.0, 1.0), wave(2.0, 0.4), wave(3.0, 0.2));
    let mut rhs = Vec::with_capacity(cells.pow(3));
    for z in z {
        for &y in &y {
            rhs.extend(x.iter().map(|x| (x + y) + z));
        }
    }
    let density = ok(volume::grid(1, rhs));
    let volume = ok(volume::create([i64::from(resolution); 3], [0.0; 3], [1.0; 3], vec![("density".into(), density)]));
    let name = "pressure_rhs_fixture";
    let node = node::build::make(node::build::args(name), None, Arc::new(move |_, _, _| {
        Ok(node::Cooked { payload: payload::T::Volume(volume.clone()), instances: None })
    }));
    edit::with_output(edit::factory(edit::factory_args(name, name, &["Benchmark"]), 0, Arc::new(move |_| Ok(node.clone()))), "volume")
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
    let source = include_str!("../../../fixtures/volume/pressure_probe.rays")
        .replace("(sop/volume_pack (manufactured_rhs 64))", "(sop/pressure_rhs_fixture)");
    let mut factories = lisp_sop::factories();
    factories.push(pressure_rhs_fixture(resolution));
    let forms = syntax::parse(&source).unwrap();
    let options = lower::Options { gpu: config, ..Default::default() };
    let workspace = ok(lower::workspace(Some(factories), vec![], options, &forms));
    let root = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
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

fn volume_from_resident_points(weighted: bool) {
    if !common::gpu() { return; }
    let (host, _, config) = native();
    let source = r#"(workspace bins
      (graph points :context sop
        (sop/mesh :points (exact (map (fn [(i : int)]
                     [(+ (+ (float (int/mod i 4)) 0.25) t) 0.5 0.5])
                    (array/range 4096 :type int)))
          :vertex_points (array/int 0) :primitive_offsets (array/int 1 0) :kinds (array/int 0)))
      (graph bins :context sop
        (sop/volume_from_points (ref points) :resolution [4 2 1] :origin [0 0 0] :size [4 2 1])))"#;
    let weighted_source;
    let source = if weighted {
        weighted_source = source.replace("(ref points) :resolution", r#"
          (sop/with_attr (ref points) :dye
            (exact (map (fn [(i : int)]
                           [(float (int/mod i 3)) t 1.0])
                         (array/range 4096 :type int))) :type vec3)
          :attribute "dye" :resolution"#);
        &weighted_source
    } else {
        source
    };
    let forms = flow_syntax::syntax::parse(source).unwrap();
    let root = |gpu| {
        let lowered = flow_sop::lower::workspace(None, vec![], flow_sop::lower::Options {
            gpu, defer: true, record: false, ..Default::default()
        }, &forms).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let graph = lowered.graphs.iter().find(|g| g.name == "bins").unwrap();
        flow_sop::lisp_sop::root(&lowered, graph).unwrap()
    };
    let device = root(config);
    let reference = root(flow_ir::flow_ir::gpu::default());
    let points = node::inputs(&device).pop().expect("point bins have a geometry input");
    let mut device_session = sop::session::create(4, 8 << 20).unwrap();
    let mut cpu_session = sop::session::create(4, 8 << 20).unwrap();
    for frame in [0, 1] {
        let frame = sop::context::create(sop::context::Options { frame: Some(frame), time: Some(frame as f64 * 0.25), ..Default::default() }).unwrap();
        let cook = |session, root| {
            let cooked = sop::session::cook(session, None, &frame, root)
                .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
            sop::payload::volume(&cooked.payload).unwrap()
        };
        sop::session::cook(&mut device_session, None, &frame, &points)
            .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let before = flow_gpu::host::stats(&host);
        let actual = cook(&mut device_session, &device);
        assert_eq!(sop::volume::device(&actual).len(), 1);
        let after = flow_gpu::host::stats(&host);
        assert_eq!(
            (after.readback_bytes, after.status_readback_bytes, after.count_readback_bytes, after.validation_readback_bytes),
            (before.readback_bytes, before.status_readback_bytes, before.count_readback_bytes, before.validation_readback_bytes),
        );
        let expected = cook(&mut cpu_session, &reference);
        sop::volume::materialise(&actual).unwrap();
        assert_eq!(sop::volume::find(&actual, "density").unwrap().values.as_slice(),
                   sop::volume::find(&expected, "density").unwrap().values.as_slice());
    }
    sop::session::close(&mut device_session);
    sop::session::close(&mut cpu_session);
    flow_gpu::host::close(&host);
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
        ("resident_volume_uses_device_budget", resident_volume_uses_device_budget),
        ("solver_range_plan_matches_general_binding", solver_range_plan_matches_general_binding),
        ("solver_plan_rerecords_after_dt_edit", solver_plan_rerecords_after_dt_edit),
        ("solver_plan_rerecords_after_graph_edit", solver_plan_rerecords_after_graph_edit),
        ("gpu_lowering_profile_smoke", || lowering_profile("smoke", [32; 3])),
        ("gpu_lowering_profile_ink", || lowering_profile("ink", [16; 3])),
        ("gpu_lowering_shader_hash_smoke", || lowering_shader_hash("smoke", [32; 3], 0xdafab733b103b4be)),
        ("gpu_lowering_shader_hash_ink", || lowering_shader_hash("ink", [16; 3], 0x23e241c3ff159e79)),
        ("gpu_smoke_step_keeps_state_resident", || step_keeps_state_resident("smoke", 32, false, 1)),
        ("gpu_smoke_8_replay_drift_free", gpu_smoke_8_replay_drift_free),
        ("gpu_smoke_replay_held_payload_bit_exact", solver_replay_leaves_a_held_payload_bit_exact),
        ("gpu_smoke_128_step_keeps_state_resident", || solver_workload("smoke", [128; 3], false, false, true)),
        ("gpu_smoke_b_step_keeps_state_resident", || step_keeps_state_resident("smoke", 64, true, 1)),
        ("gpu_open_smoke_b_step_keeps_state_resident", || step_keeps_state_resident_extra("smoke", 64, true, 1, " :open_top true")),
        ("gpu_ink_step_keeps_state_resident", || step_keeps_state_resident("ink", 32, true, 1)),
        ("gpu_ink_donor_schedule_parity", || ink_transport_schedule_parity(false)),
        ("gpu_ink_limited_schedule_parity", || ink_transport_schedule_parity(true)),
        ("gpu_ink_refined_keeps_state_resident", ink_refined_keeps_state_resident),
        ("gpu_smoke_a_step_native_parity", || solver_parity("smoke", false)),
        ("gpu_smoke_b_step_native_parity", || solver_parity("smoke", true)),
        ("gpu_confined_smoke_a_step_native_parity", || solver_parity("confined", false)),
        ("gpu_confined_smoke_b_step_native_parity", || solver_parity("confined", true)),
        ("gpu_open_smoke_a_step_native_parity", || smoke_outlet_parity(false)),
        ("gpu_open_smoke_b_step_native_parity", || smoke_outlet_parity(true)),
        ("gpu_ink_limited_step_native_parity", ink_limited_parity),
        ("sparse_smoke_all_active", || sparse_solver_case("smoke", false, true)),
        ("sparse_ink_all_active", || sparse_solver_case("ink", false, true)),
        ("sparse_smoke_plume", || sparse_solver_case("smoke", false, false)),
        ("sparse_smoke_new_halo_inflow", || sparse_solver_case("smoke", true, false)),
        ("plume_256_dense", || sparse_plume_bench(false)),
        ("plume_256_sparse", || sparse_plume_bench(true)),
        ("volume_from_resident_points", || volume_from_resident_points(false)),
        ("volume_from_resident_points_weighted", || volume_from_resident_points(true)),
        ("gpu_ink_limited_transport_native_parity", ink_limited_transport_native_parity),
        ("gpu_refined_ink_donor_native_parity", refined_ink_donor_native_parity),
        ("gpu_refined_ink_maccormack_native_parity", refined_ink_maccormack_native_parity),
        ("gpu_refined_ink_detail_native_parity", refined_ink_detail_native_parity),
        ("force_parity_probe_contract", force_parity_probe_contract),
        ("gpu_ink_a_step_native_parity", || solver_parity("ink", false)),
        ("gpu_ink_b_step_native_parity", || solver_parity("ink", true)),
        ("gpu_smoke_64_96_64_a", || workload("smoke", [64, 96, 64], false)),
        ("gpu_smoke_128_a", || workload("smoke", [128; 3], false)),
        ("gpu_smoke_128_b", || workload("smoke", [128; 3], true)),
        ("gpu_smoke_256_a", || workload("smoke", [256; 3], false)),
        ("gpu_smoke_256_b", || workload("smoke", [256; 3], true)),
        ("gpu_ink_128_a", || workload("ink", [128; 3], false)),
        ("gpu_ink_128_explicit_mask", || workload_with_mask("ink", [128; 3], false, true)),
        ("gpu_smoke_128_explicit_mask", || workload_with_mask("smoke", [128; 3], false, true)),
        ("gpu_ink_128_b", || workload("ink", [128; 3], true)),
        ("gpu_ink_256_a", || workload("ink", [256; 3], false)),
        // Regression: evaluated, frame 14 retries its Courant schedule on the host and frame 15 binds what it published.
        ("gpu_ink_256_a_evaluated", || { flow_sop::volume_kernel::disable_replay(); workload("ink", [256; 3], false) }),
        ("ink_replay_courant_ramp", ink_replay_courant_ramp),
        ("ink_replay_cache_references_ring", ink_replay_cache_references_ring),
        ("ink_replay_overflow_detected", ink_replay_overflow_detected),
        ("ink_nonfinite_flux_nan_raises", || ink_nonfinite_flux_raises(f32::NAN)),
        ("ink_nonfinite_flux_inf_raises", || ink_nonfinite_flux_raises(f32::INFINITY)),
        ("gpu_ink_256_b", || workload("ink", [256; 3], true)),
    ];
    cases.push(("gpu_smoke_scalar_storage_kernel_parity", smoke_scalar_storage_kernel_parity));
    if std::env::var("RAYS_SLOW").as_deref() == Ok("1") {
        cases.push(("gpu_smoke_f32_storage_reference", || smoke_storage_precision(false)));
        cases.push(("gpu_smoke_half_storage_parity", || smoke_storage_precision(true)));
    }
    common::window::run(&cases);
}
