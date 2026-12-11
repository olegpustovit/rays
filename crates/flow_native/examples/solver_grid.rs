//! Measure one closed-box multigrid step on the native GPU.
//! cargo run -p flow_native --example solver_grid -- smoke 256 256 256
//! Solver names: smoke, smoke-half, smoke-half-box, ink (donor cell), or ink-limited.
//! smoke-half-box uses default confinement and Tier A.
//! RAYS_BENCH_TIMING_ONLY=1 omits the untimed final-grid readback.
//! RAYS_BENCH_FRAMES measures successive cold and warm solver steps.
//! RAYS_BENCH_BUFFER_LEDGER includes startup memory and queue counters.
//! RAYS_BENCH_DISPATCH_PROFILE reports the longest dispatches per step.
//! RAYS_BENCH_BUFFER_LEDGER logs resident buffer IDs, sites, widths and capacities to stderr.

use std::process::ExitCode;
use std::sync::Arc;
use std::time::Instant;

use flow_gpu::host;
use flow_ir::flow_ir::gpu::{self, Residency};
use flow_sop::{lisp_sop, lower};
use ogpu_core::backend as ogpu;
use renderer::renderer;
use sop::{context, payload, session, volume};

#[path = "../tests/common/mod.rs"]
mod common;
#[path = "../tests/common/solver_fixture.rs"]
mod solver_fixture;

fn ok<T>(result: Result<T, rays_diagnostic::Diagnostic>) -> T {
    result.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}

fn main() -> ExitCode {
    let [case, x, y, z]: [String; 4] = std::env::args().skip(1).collect::<Vec<_>>().try_into()
        .expect("usage: solver_grid <smoke|smoke-half|smoke-half-box|ink|ink-limited> <nx> <ny> <nz>");
    let resolution = [x, y, z].map(|arg| arg.parse::<i64>().expect("integer resolution"));
    let frames: i64 = std::env::var("RAYS_BENCH_FRAMES").map_or(1, |arg| arg.parse().expect("integer frame count"));
    assert!(frames > 0);
    let [nx, ny, nz] = resolution;
    let half = matches!(case.as_str(), "smoke-half" | "smoke-half-box");
    let tier_b = case != "smoke-half-box";
    let (solver, extra, expected) = match case.as_str() {
        "smoke" => ("smoke", ":confinement 1.0", 1.02),
        "smoke-half" => ("smoke", ":confinement 1.0 :storage :half", 1.02),
        "smoke-half-box" => ("smoke", ":storage :half", 1.02),
        "ink" => ("ink", "", 1.53),
        "ink-limited" => ("ink", r#":dye_advection "limited""#, 1.53),
        _ => panic!("unknown solver {case}"),
    };
    assert!(common::gpu(), "the benchmark needs a native GPU");
    let lease = common::lease();
    let device = renderer::gpu_device(&lease);
    let queue = renderer::gpu_queue(&lease);
    let working_set = ogpu::recommended_working_set(&device);
    if ogpu::capabilities(&device).unified_memory {
        mem::set_budget_from(mem::Source::Machine, mem::machine_budget(working_set));
    } else {
        mem::set_budget_from(mem::Source::Machine, mem::machine_budget(0));
        mem::set_device_budget_from(mem::Source::Machine, working_set);
        mem::charge(&mem::plan_in(mem::Pool::Device, "gpu.driver"), ogpu::allocated_size(&device));
    }
    let host = host::create(&|| 0.0, &lease);
    let config = gpu::Config {
        backend: Some(Arc::from(host::backend(&host))), fast: true,
        policy: gpu::Policy::Qualification, ..gpu::default()
    };
    println!("{case} {nx}x{ny}x{nz}, building workload");
    let ledger = std::env::var_os("RAYS_BENCH_BUFFER_LEDGER").is_some();
    let resources = |phase| {
        if ledger {
            println!("phase {phase}: device {} bytes, private footprint {} bytes",
                ogpu::allocated_size(&device), mem_sys::phys_footprint().unwrap_or(0));
        }
    };
    resources("device ready");
    let mut factories = lisp_sop::factories();
    resources("factories ready");
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    let fixture = |name, k| {
        if half { solver_fixture::fixture_with_storage(resident.as_ref(), name, resolution, true, k, true) }
        else { solver_fixture::fixture(resident.as_ref(), name, resolution, solver == "smoke", k) }
    };
    factories.push(fixture("bench_seed", 1.0));
    resources("seed filled");
    factories.push(fixture("bench_source", 0.5));
    resident.close();
    drop(scope);
    resources("source filled");
    let source = format!(r#"(workspace grid_bench
      (graph simulation :context sop
        (sop/{solver}_solve (sop/bench_seed) (sop/bench_source)
          :dt 0.04 :sweeps 40 :tier_b {tier_b} {extra})))"#);
    let forms = flow_syntax::syntax::parse(&source).unwrap();
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    resources("workspace lowered");
    println!("workload ready, host budget {} bytes, device budget {} bytes", mem::budget(), mem::device_budget());
    let root = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
    let mut session = session::create(8, 4_i64 << 30).unwrap();
    let timing_only = std::env::var_os("RAYS_BENCH_TIMING_ONLY").is_some();
    println!("before stepping: device {} bytes, footprint {} bytes", ogpu::allocated_size(&device), mem_sys::phys_footprint().unwrap_or(0));
    let profile = std::env::var_os("RAYS_BENCH_DISPATCH_PROFILE").is_some();
    let mut status = ExitCode::SUCCESS;
    for frame in 0..frames {
        if ledger { eprintln!("resident-frame\t{frame}"); }
        let context = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
        let before = ogpu::gpu_timing(&queue);
        let stats = host::stats(&host);
        if profile { host::start_dispatch_profile(&host); }
        let started = Instant::now();
        let output = match session::cook(&mut session, None, &context, &root) {
            Ok(output) => output,
            Err(error) => {
                eprintln!("step {frame}: {}", rays_diagnostic::to_string(&error));
                if ledger {
                    eprintln!("step {frame}: device allocated {}, attributed {}, budget {} bytes",
                        ogpu::allocated_size(&device), mem::attributed_device(), mem::device_budget());
                    let report = mem::report_with(mem::ReportOptions { walk: false, ..Default::default() });
                    for owner in report.owners.iter().filter(|owner| owner.pool == mem::Pool::Device && owner.bytes > 0) {
                        eprintln!("device-owner\t{}\t{}\t{}", owner.name, owner.bytes, owner.peak);
                    }
                }
                status = ExitCode::FAILURE;
                break;
            }
        };
        let epoch = ogpu::gpu_timing(&queue).submitted_epoch;
        if epoch > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, epoch).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1000.0;
        let after = host::stats(&host);
        assert_eq!(after.payload_readback_bytes, stats.payload_readback_bytes, "solver step read fixture data back to the host");
        let timing = ogpu::gpu_timing(&queue);
        let gpu_ms = (timing.gpu_seconds - before.gpu_seconds) * 1000.0;
        let memory = ogpu::allocated_size(&device);
        let footprint = mem_sys::phys_footprint().unwrap_or(0);
        let dispatches = after.resident_dispatches - stats.resident_dispatches;
        println!("step {frame}: GPU {gpu_ms:.3} ms, wall {wall:.3} ms, {dispatches} resident dispatches, device {memory} bytes, footprint {footprint} bytes");
        if ledger {
            println!("step {frame}: {} pipeline compiles, {} buffer creations, {} submits, {} queue waits",
                after.pipeline_compilations - stats.pipeline_compilations,
                after.buffer_creations - stats.buffer_creations,
                timing.submitted_epoch - before.submitted_epoch,
                timing.host_waits - before.host_waits);
        }
        if profile {
            let names = host::finish_dispatch_profile(&host);
            let mut timings = ogpu::take_dispatch_timings(&queue);
            let sum = timings.iter().map(|sample| sample.seconds).sum::<f64>() * 1000.0;
            println!("step {frame}: {} profiled dispatches, {sum:.3} ms total dispatch time", timings.len());
            timings.sort_by(|a, b| b.seconds.total_cmp(&a.seconds));
            for sample in timings.iter().take(5) {
                let (name, _) = &names[sample.tag as usize - 1];
                println!("step {frame}: dispatch {name}, GPU {:.3} ms", sample.seconds * 1000.0);
            }
        }
        assert!(gpu_ms > 0.0 && dispatches > 0);
        let volume = ok(payload::volume(&output.payload));
        assert_eq!(volume::resolution(&volume), resolution);
        assert_eq!(volume::device(&volume).len(), 3);
        let validate = !timing_only && frame + 1 == frames;
        let mut density_stats = None;
        for (name, grid) in volume::device(&volume) {
            let narrow = half && grid.components == 1;
            if !validate && !narrow { continue; }
            let pin = if narrow { flow_gpu::run::pin_half } else { flow_gpu::run::pin };
            let (buffer, len, _, unpin) = pin(&grid.handle).expect("retained grid format");
            assert_eq!(len as usize, volume::cell_count(resolution).unwrap());
            if narrow {
                let bytes = (len * 2 + 3) & !3;
                let capacity = if bytes >= 1 << 20 { flow_gpu::run::size_class(bytes) } else { bytes };
                assert_eq!(ogpu::buffer_size(&buffer), capacity);
            }
            if !validate {
                unpin();
                continue;
            }
            let words = len * grid.components as i64;
            let stride = if narrow { 2 } else { 4 };
            let mut stats = (f64::INFINITY, f64::NEG_INFINITY, 0.0);
            let block = 1 << 20;
            for start in (0..words).step_by(block) {
                let count = (words - start).min(block as i64);
                let read_bytes = (count * stride + 3) & !3;
                let data = ogpu::read_buffer(&buffer, start * stride, read_bytes).unwrap();
                for word in data.chunks_exact(stride as usize).take(count as usize) {
                    let v = if narrow {
                        flow_syntax::value::binary16_to_float(u16::from_le_bytes(word.try_into().unwrap()))
                    } else {
                        f64::from(f32::from_le_bytes(word.try_into().unwrap()))
                    };
                    assert!(v.is_finite(), "nonfinite {name}");
                    if name == "density" {
                        stats = (stats.0.min(v), stats.1.max(v), stats.2 + v);
                    }
                }
            }
            unpin();
            if name == "density" { density_stats = Some((stats.0, stats.1, stats.2 / words as f64)); }
        }
        if !validate { continue; }
        let (lo, hi, mean) = density_stats.expect("density grid");
        println!("all grids finite, density mean {mean:.6}, range [{lo:.6}, {hi:.6}]");
        let rate = if solver == "smoke" { 0.02 } else { 0.03 };
        let increment = (frames - 1) as f64 * rate;
        let tolerance = if half { frames as f64 * 0.0006 } else { 1e-4 };
        assert!(lo >= 0.0 && hi < 2.0 + increment && (mean - (expected + increment)).abs() <= tolerance);
    }
    for (site, reason, count) in flow_ir::fallback::seen() {
        eprintln!("{site}: {reason} ({count})");
    }
    session::close(&mut session);
    drop(root);
    drop(workspace);
    host::close(&host);
    drop(host);
    common::release_keepalive();
    status
}
