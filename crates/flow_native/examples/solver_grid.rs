//! Measure cold and warm closed-box multigrid steps on the native GPU.
//! cargo run -p flow_native --example solver_grid -- smoke 256 256 256
//! Solver names: smoke, smoke-half, smoke-half-box (Tier A), ink, or ink-limited.
//! For a showcase, use solver_grid scene <file.rays> <sop-graph> <frames>.
//! RAYS_BENCH_TIMING_ONLY=1 omits the untimed dense readback and defaults to one synthetic step.
//! RAYS_BENCH_FRAMES sets the number of synthetic steps.
//! RAYS_BENCH_BUFFER_LEDGER records memory, buffer and queue counters.
//! RAYS_BENCH_DISPATCH_PROFILE reports the longest dispatches per step.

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
        .expect("usage: solver_grid <smoke|smoke-half|smoke-half-box|ink|ink-limited> <nx> <ny> <nz> or scene <file.rays> <sop-graph> <frames>");
    let timing_only = std::env::var_os("RAYS_BENCH_TIMING_ONLY").is_some();
    let half = matches!(case.as_str(), "smoke-half" | "smoke-half-box");
    let tier_b = case != "smoke-half-box";
    let mut factories = lisp_sop::factories();
    let (source, graph, frames, uniform) = if case == "scene" {
        let text = std::fs::read_to_string(&x).expect("read showcase");
        let source = match text.split_once("\n  (graph scene") {
            Some((sop, _)) => format!("{sop})"),
            None => text,
        };
        (source, y.as_str(), z.parse::<i64>().expect("integer frame count"), None)
    } else {
        let resolution = [x.as_str(), y.as_str(), z.as_str()].map(|arg| arg.parse::<i64>().expect("integer resolution"));
        let (solver, extra, initial, added) = match case.as_str() {
            "smoke" => ("smoke", ":confinement 1.0", 1.0, 0.02),
            "smoke-half" => ("smoke", ":confinement 1.0 :storage :half", 1.0, 0.02),
            "smoke-half-box" => ("smoke", ":storage :half", 1.0, 0.02),
            "ink" => ("ink", "", 1.5, 0.03),
            "ink-limited" => ("ink", r#":dye_advection "limited""#, 1.5, 0.03),
            _ => panic!("unknown solver {case}"),
        };
        let frames = std::env::var("RAYS_BENCH_FRAMES")
            .map_or(if timing_only { 1 } else { 9 }, |arg| arg.parse().expect("integer frame count"));
        let source = format!(r#"(workspace grid_bench
          (graph simulation :context sop
            (sop/{solver}_solve (sop/bench_seed) (sop/bench_source)
              :dt 0.04 :sweeps 40 :tier_b {tier_b} {extra})))"#);
        (source, "simulation", frames, Some((resolution, solver == "smoke", initial + added * frames as f64)))
    };
    assert!(frames > 0);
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
    println!("{case} {x} {y} {z}, building workload");
    let ledger = std::env::var_os("RAYS_BENCH_BUFFER_LEDGER").is_some();
    let resources = |phase| {
        if ledger {
            println!("phase {phase}: device {} bytes, private footprint {} bytes",
                ogpu::allocated_size(&device), mem_sys::phys_footprint().unwrap_or(0));
        }
    };
    resources("device ready");
    if let Some((resolution, smoke, _)) = uniform {
        let scope = host::resident_exact(&host);
        let resident = scope.executor();
        let fixture = |name, k| {
            // On Metal use f32 fixtures so the authored half solver reports its typed refusal.
            let compact = half && ogpu_core::impl_::backend().is_ok_and(|name| name == "vulkan");
            if compact {
                solver_fixture::fixture_with_storage(resident.as_ref(), name, resolution, smoke, k, true)
            } else {
                solver_fixture::fixture(resident.as_ref(), name, resolution, smoke, k)
            }
        };
        factories.push(fixture("bench_seed", 1.0));
        resources("seed filled");
        factories.push(fixture("bench_source", 0.5));
        resident.close();
        drop(scope);
        resources("source filled");
    }
    let forms = flow_syntax::syntax::parse(&source).unwrap();
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    println!("workload ready, host budget {} bytes, device budget {} bytes", mem::budget(), mem::device_budget());
    let graph = workspace.graphs.iter().find(|g| g.name == graph).expect("solver graph");
    let root = lisp_sop::root(&workspace, graph).unwrap();
    let mut session = session::create(8, 4_i64 << 30).unwrap();
    println!("before stepping: device {} bytes, footprint {} bytes", ogpu::allocated_size(&device), mem_sys::phys_footprint().unwrap_or(0));
    let profile = std::env::var_os("RAYS_BENCH_DISPATCH_PROFILE").is_some();
    let mut status = ExitCode::SUCCESS;
    let mut output = None;
    for frame in 0..frames {
        drop(output.take());
        if ledger { eprintln!("resident-frame\t{frame}"); }
        let context = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
        let before = ogpu::gpu_timing(&queue);
        let stats = host::stats(&host);
        if profile { host::start_dispatch_profile(&host); }
        let started = Instant::now();
        let cooked = match session::cook(&mut session, None, &context, &root) {
            Ok(cooked) => cooked,
            Err(error) => {
                eprintln!("step {frame}: {}", rays_diagnostic::to_string(&error));
                status = ExitCode::FAILURE;
                break;
            }
        };
        let epoch = ogpu::gpu_timing(&queue).submitted_epoch;
        if epoch > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, epoch).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1000.0;
        let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - before.gpu_seconds) * 1000.0;
        let after = host::stats(&host);
        if uniform.is_some() {
            assert_eq!(after.payload_readback_bytes, stats.payload_readback_bytes, "solver step read fixture data back to the host");
        }
        let dispatches = after.resident_dispatches - stats.resident_dispatches;
        let memory = ogpu::allocated_size(&device);
        let footprint = mem_sys::phys_footprint().unwrap_or(0);
        println!("frame {frame}: GPU {gpu_ms:.3} ms, wall {wall:.3} ms, {dispatches} resident dispatches, {} submissions, {} new buffers, device {memory} bytes, footprint {footprint} bytes",
            epoch - before.submitted_epoch, after.buffer_creations - stats.buffer_creations);
        if ledger {
            println!("frame {frame}: {} pipeline compiles, {} queue waits",
                after.pipeline_compilations - stats.pipeline_compilations, ogpu::gpu_timing(&queue).host_waits - before.host_waits);
        }
        if profile {
            let names = host::finish_dispatch_profile(&host);
            let mut timings = ogpu::take_dispatch_timings(&queue);
            let sum = timings.iter().map(|sample| sample.seconds).sum::<f64>() * 1000.0;
            println!("frame {frame}: {} profiled dispatches, {sum:.3} ms total dispatch time", timings.len());
            timings.sort_by(|a, b| b.seconds.total_cmp(&a.seconds));
            for sample in timings.iter().take(5) {
                let (name, _) = &names[sample.tag as usize - 1];
                println!("frame {frame}: dispatch {name}, GPU {:.3} ms", sample.seconds * 1000.0);
            }
        }
        assert!(gpu_ms > 0.0 && dispatches > 0);
        if half {
            let volume = ok(payload::volume(&cooked.payload));
            for (_, grid) in volume::device(&volume).iter().filter(|(_, grid)| grid.components == 1) {
                let (buffer, len, _, unpin) = flow_gpu::run::pin_half(&grid.handle).expect("retained binary16 grid");
                let bytes = (len * 2 + 3) & !3;
                let capacity = if bytes >= 1 << 20 { flow_gpu::run::size_class(bytes) } else { bytes };
                assert_eq!(ogpu::buffer_size(&buffer), capacity);
                unpin();
            }
        }
        output = Some(cooked);
    }
    let memory = ogpu::allocated_size(&device);
    let footprint = mem_sys::phys_footprint().unwrap_or(0);
    println!("device {memory} bytes, footprint {footprint} bytes");
    for (site, reason, count) in flow_ir::fallback::seen() {
        eprintln!("{site}: {reason} ({count})");
    }
    if let Some(output) = output {
        let volume = ok(payload::volume(&output.payload));
        let resolution = volume::resolution(&volume);
        assert!(!volume::device(&volume).is_empty());
        if let Some((expected_resolution, _, _)) = uniform {
            assert_eq!(resolution, expected_resolution);
            assert_eq!(volume::device(&volume).len(), 3);
        }
        if !timing_only {
            if let Some((_, smoke, expected_mean)) = uniform {
                let mut density_stats = None;
                for (name, grid) in volume::device(&volume) {
                    let narrow = half && grid.components == 1;
                    let pin = if narrow { flow_gpu::run::pin_half } else { flow_gpu::run::pin };
                    let (buffer, len, _, unpin) = pin(&grid.handle).expect("retained grid format");
                    assert_eq!(len as usize, volume::cell_count(resolution).unwrap());
                    if narrow {
                        let bytes = (len * 2 + 3) & !3;
                        let capacity = if bytes >= 1 << 20 { flow_gpu::run::size_class(bytes) } else { bytes };
                        assert_eq!(ogpu::buffer_size(&buffer), capacity);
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
                let (lo, hi, mean) = density_stats.expect("density grid");
                println!("all grids finite, density mean {mean:.6}, range [{lo:.6}, {hi:.6}]");
                let rate = if smoke { 0.02 } else { 0.03 };
                let upper = 2.0 + (frames - 1) as f64 * rate;
                let tolerance = if half { frames as f64 * 0.0006 } else { 1e-4 };
                assert!(lo >= 0.0 && hi < upper && (mean - expected_mean).abs() <= tolerance);
            } else {
                for (name, grid) in ok(volume::materialise(&volume)) {
                    assert!(grid.values.iter().all(|v| v.is_finite()), "nonfinite {name}");
                }
                let density = &volume::find(&volume, "density").unwrap().values;
                let [nx, ny, nz] = resolution.map(|n| n as usize);
                let mut mirror_error = 0.0f64;
                for (i, &v) in density.iter().enumerate() {
                    let x = i % nx;
                    let z = i / (nx * ny);
                    let reflected_x = i - x + (nx - 1 - x);
                    let reflected_z = i % (nx * ny) + (nz - 1 - z) * nx * ny;
                    mirror_error = mirror_error.max((v - density[reflected_x]).abs()).max((v - density[reflected_z]).abs());
                }
                println!("frame {} peak reflected density error {mirror_error:e}", frames - 1);
            }
        }
    }
    session::close(&mut session);
    drop(root);
    drop(workspace);
    host::close(&host);
    drop(host);
    common::release_keepalive();
    status
}
