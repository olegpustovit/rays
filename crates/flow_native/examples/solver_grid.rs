//! Measure cold and warm closed-box multigrid steps on the native GPU.
//! cargo run -p flow_native --example solver_grid -- smoke 256 256 256
//! Solver names: smoke, ink (donor cell), or ink-limited.
//! For a showcase, use solver_grid scene <file.rays> <sop-graph> <frames>.

use std::sync::Arc;
use std::time::Instant;

use flow_gpu::host;
use flow_ir::flow_ir::gpu;
use flow_sop::{lisp_sop, lower};
use ogpu_core::backend as ogpu;
use renderer::renderer;
use sop::node::{self, build};
use sop::{context, edit_graph, payload, session, volume};

#[path = "../tests/common/mod.rs"]
mod common;

fn ok<T>(result: Result<T, rays_diagnostic::Diagnostic>) -> T {
    result.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}

fn fixture(name: &str, resolution: [i64; 3], smoke: bool, k: f64) -> edit_graph::Factory {
    let n = ok(volume::cell_count(resolution));
    let mut grids = vec![("velocity".to_owned(), ok(volume::grid(3, [0.0, k * 0.1, 0.0].repeat(n))))];
    if smoke {
        for field in ["density", "temperature"] {
            grids.push((field.to_owned(), ok(volume::grid(1, vec![k; n]))));
        }
    } else {
        grids.push(("dye".to_owned(), ok(volume::grid(3, [k, k * 0.5, 0.0].repeat(n)))));
    }
    let payload = payload::T::Volume(ok(volume::create(resolution, [0.0; 3], [1.0; 3], grids)));
    let node = build::make(build::args(name), None, Arc::new(move |_, _, _| {
        Ok(node::Cooked { payload: payload.clone(), instances: None })
    }));
    let args = edit_graph::factory_args(name, name, &["Benchmark"]);
    edit_graph::with_output(edit_graph::factory(args, 0, Arc::new(move |_| Ok(node.clone()))), "volume")
}

fn main() {
    let [case, x, y, z]: [String; 4] = std::env::args().skip(1).collect::<Vec<_>>().try_into()
        .expect("usage: solver_grid <smoke|ink|ink-limited> <nx> <ny> <nz> or scene <file.rays> <sop-graph> <frames>");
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
            "ink" => ("ink", "", 1.5, 0.03),
            "ink-limited" => ("ink", r#":dye_advection "limited""#, 1.5, 0.03),
            _ => panic!("unknown solver {case}"),
        };
        factories.push(fixture("bench_seed", resolution, solver == "smoke", 1.0));
        factories.push(fixture("bench_source", resolution, solver == "smoke", 0.5));
        let frames = 9;
        let source = format!(r#"(workspace grid_bench
          (graph simulation :context sop
            (sop/{solver}_solve (sop/bench_seed) (sop/bench_source)
              :dt 0.04 :sweeps 40 :tier_b true {extra})))"#);
        (source, "simulation", frames, Some((resolution, initial + added * frames as f64)))
    };
    assert!(frames > 0);
    assert!(common::gpu(), "the benchmark needs a native GPU");
    let lease = common::lease();
    let device = renderer::gpu_device(&lease);
    let queue = renderer::gpu_queue(&lease);
    let host = host::create(&|| 0.0, &lease);
    let config = gpu::Config {
        backend: Some(Arc::from(host::backend(&host))), fast: true,
        policy: gpu::Policy::Qualification, ..gpu::default()
    };
    println!("{case} {x} {y} {z}, building workload");
    let forms = flow_syntax::syntax::parse(&source).unwrap();
    let workspace = ok(lower::workspace(Some(factories), vec![], lower::Options { gpu: config, ..Default::default() }, &forms));
    println!("workload ready");
    let graph = workspace.graphs.iter().find(|g| g.name == graph).expect("solver graph");
    let root = lisp_sop::root(&workspace, graph).unwrap();
    let mut session = session::create(8, 4_i64 << 30).unwrap();
    let mut output = None;
    for frame in 0..frames {
        drop(output.take());
        let context = context::create(context::Options { frame: Some(frame), ..Default::default() }).unwrap();
        let before = ogpu::gpu_timing(&queue);
        let stats = host::stats(&host);
        let started = Instant::now();
        let cooked = ok(session::cook(&mut session, None, &context, &root));
        let epoch = ogpu::gpu_timing(&queue).submitted_epoch;
        if epoch > ogpu::completed_epoch(&queue) {
            ogpu::complete_through(&queue, epoch).unwrap();
        }
        let wall = started.elapsed().as_secs_f64() * 1000.0;
        let gpu_ms = (ogpu::gpu_timing(&queue).gpu_seconds - before.gpu_seconds) * 1000.0;
        let after = host::stats(&host);
        let dispatches = after.resident_dispatches - stats.resident_dispatches;
        println!("frame {frame}: GPU {gpu_ms:.3} ms, wall {wall:.3} ms, {dispatches} resident dispatches, {} submissions, {} new buffers",
            epoch - before.submitted_epoch, after.buffer_creations - stats.buffer_creations);
        assert!(gpu_ms > 0.0 && dispatches > 0);
        output = Some(cooked);
    }
    let memory = ogpu::allocated_size(&device);
    let footprint = mem_sys::phys_footprint().unwrap_or(0);
    println!("device {memory} bytes, footprint {footprint} bytes");
    for (site, reason, count) in flow_ir::fallback::seen() {
        eprintln!("{site}: {reason} ({count})");
    }
    let output = output.unwrap();
    let volume = ok(payload::volume(&output.payload));
    let resolution = volume::resolution(&volume);
    assert!(!volume::device(&volume).is_empty());
    for (name, grid) in ok(volume::materialise(&volume)) {
        assert!(grid.values.iter().all(|v| v.is_finite()), "nonfinite {name}");
    }
    let density = &volume::find(&volume, "density").unwrap().values;
    let (lo, hi, sum) = density.iter().fold((f64::INFINITY, f64::NEG_INFINITY, 0.0), |(lo, hi, sum), &v| (lo.min(v), hi.max(v), sum + v));
    let mean = sum / density.len() as f64;
    println!("all grids finite, density mean {mean:.6}, range [{lo:.6}, {hi:.6}]");
    if let Some((expected_resolution, expected_mean)) = uniform {
        assert_eq!(resolution, expected_resolution);
        assert_eq!(volume::device(&volume).len(), 3);
        assert!(lo >= 0.0 && hi < 2.0 && (mean - expected_mean).abs() <= 1e-4);
    } else {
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
    session::close(&mut session);
    host::close(&host);
}
