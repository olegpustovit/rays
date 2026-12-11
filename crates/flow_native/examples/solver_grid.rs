//! Measure one closed-box multigrid step on the native GPU.
//! cargo run -p flow_native --example solver_grid -- smoke 256 256 256
//! Solver names: smoke, ink (donor cell), or ink-limited.
//! RAYS_BENCH_TIMING_ONLY=1 omits the untimed dense readback for large grids.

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

fn main() {
    let [case, x, y, z]: [String; 4] = std::env::args().skip(1).collect::<Vec<_>>().try_into()
        .expect("usage: solver_grid <smoke|ink|ink-limited> <nx> <ny> <nz>");
    let resolution = [x, y, z].map(|arg| arg.parse::<i64>().expect("integer resolution"));
    let [nx, ny, nz] = resolution;
    let (solver, extra, expected) = match case.as_str() {
        "smoke" => ("smoke", ":confinement 1.0", 1.02),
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
    let mut factories = lisp_sop::factories();
    let scope = host::resident_exact(&host);
    let resident = scope.executor();
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_seed", resolution, solver == "smoke", 1.0));
    factories.push(solver_fixture::fixture(resident.as_ref(), "bench_source", resolution, solver == "smoke", 0.5));
    resident.close();
    drop(scope);
    let source = format!(r#"(workspace grid_bench
      (graph simulation :context sop
        (sop/{solver}_solve (sop/bench_seed) (sop/bench_source)
          :dt 0.04 :sweeps 40 :tier_b true {extra})))"#);
    let forms = flow_syntax::syntax::parse(&source).unwrap();
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    println!("workload ready, host budget {} bytes, device budget {} bytes", mem::budget(), mem::device_budget());
    let root = lisp_sop::root(&workspace, &workspace.graphs[0]).unwrap();
    let mut session = session::create(8, 4_i64 << 30).unwrap();
    let context = context::create(context::Options { frame: Some(0), ..Default::default() }).unwrap();
    let before = ogpu::gpu_timing(&queue);
    let readback = host::stats(&host).payload_readback_bytes;
    let started = Instant::now();
    let output = ok(session::cook(&mut session, None, &context, &root));
    let epoch = ogpu::gpu_timing(&queue).submitted_epoch;
    if epoch > ogpu::completed_epoch(&queue) {
        ogpu::complete_through(&queue, epoch).unwrap();
    }
    assert_eq!(host::stats(&host).payload_readback_bytes, readback, "solver step read fixture data back to the host");
    let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - before.gpu_seconds) * 1000.0;
    let memory = ogpu::allocated_size(&device);
    let footprint = mem_sys::phys_footprint().unwrap_or(0);
    let dispatches = host::stats(&host).resident_dispatches;
    println!("step: GPU {gpu_ms:.3} ms, wall {:.3} ms, {dispatches} resident dispatches, device {memory} bytes, footprint {footprint} bytes", started.elapsed().as_secs_f64() * 1000.0);
    for (site, reason, count) in flow_ir::fallback::seen() {
        eprintln!("{site}: {reason} ({count})");
    }
    assert!(gpu_ms > 0.0 && dispatches > 0);
    let volume = ok(payload::volume(&output.payload));
    assert_eq!(volume::resolution(&volume), resolution);
    assert_eq!(volume::device(&volume).len(), 3);
    if std::env::var_os("RAYS_BENCH_TIMING_ONLY").is_none() {
        for (name, grid) in ok(volume::materialise(&volume)) {
            assert!(grid.values.iter().all(|v| v.is_finite()), "nonfinite {name}");
        }
        let density = &volume::find(&volume, "density").unwrap().values;
        let (lo, hi, sum) = density.iter().fold((f64::INFINITY, f64::NEG_INFINITY, 0.0), |(lo, hi, sum), &v| (lo.min(v), hi.max(v), sum + v));
        let mean = sum / density.len() as f64;
        println!("all grids finite, density mean {mean:.6}, range [{lo:.6}, {hi:.6}]");
        assert!(lo >= 0.0 && hi < 2.0 && (mean - expected).abs() <= 1e-4);
    }
    session::close(&mut session);
    drop(volume);
    drop(output);
    drop(root);
    drop(workspace);
    host::close(&host);
    drop(host);
    common::release_keepalive();
}
