//! V9 showcase sketches: strand graphs bend around volumes; ink_drop/plume solvers cook on the CPU.
use flow_sop::{lisp_sop, lower};
use flow_syntax::syntax;
use rdk_core::{geometry, packed::float3::view};
use sop::{context, payload, session, volume};

// Positions as x then y then z columns.
// frames cooks frames 0..frames in one session: sop/smoke_solve takes one step per new frame.
fn strands(sketch: &str, domains: i64, frames: i64) -> Vec<f64> {
    let path = format!("{}/../../sketches/{sketch}", env!("CARGO_MANIFEST_DIR"));
    // The SOP checker knows no scene/world/settings operators: keep the file up to its scene graph.
    let text = std::fs::read_to_string(path).unwrap();
    let sop_only = format!("{})", &text[..text.find("\n  (graph scene").expect("scene graph")]);
    let forms = syntax::parse(&sop_only).unwrap();
    let compiled = lower::workspace(None, vec![], lower::Options::default(), &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    let graph = compiled.graphs.iter().find(|g| g.name == "strands").expect("strands graph");
    let root = lisp_sop::root(&compiled, graph).unwrap();
    let mut s = session::create(32, 256 << 20).unwrap();
    let mut out = None;
    for frame in 0..frames {
        let cx = context::create(context::Options { domains: Some(domains), frame: Some(frame), ..Default::default() }).unwrap();
        out = Some(session::cook(&mut s, None, &cx, &root).unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e))));
    }
    let out = out.expect("at least one frame");
    session::close(&mut s);
    let v = view::view(geometry::positions(&payload::geometry(&out.payload).unwrap())).unwrap();
    [v.x.as_slice(), v.y.as_slice(), v.z.as_slice()].concat()
}

fn lifted(p: &[f64]) -> f64 {
    p[p.len() / 3 * 2..].iter().copied().fold(f64::MIN, f64::max)
}

// Force a 2^3 CPU box so the device-less interpreter stays inside the 5 s budget.
fn tiny_solver_source(sketch: &str) -> String {
    let path = format!("{}/../../sketches/{sketch}", env!("CARGO_MANIFEST_DIR"));
    let text = std::fs::read_to_string(path).unwrap();
    let sop_only = format!("{})", &text[..text.find("\n  (graph scene").expect("scene graph")]);
    sop_only
        .replace("res [nx ny nz]", "res [2.0 2.0 2.0]")
        .replace("(sweeps : int 8)", "(sweeps : int 2)")
        .replace(":tier_b true", ":tier_b false")
        // Keep the plume source cheap on the CPU interpreter.
        .replace(
            "(let* [w (jet p)
                                         swirl (noise3 (* p 2.8) :seed 17 :octaves 2)]
                                    [(* w (* 0.55 swirl)) (* w 2.1) (* w (* 0.35 (- 0.5 swirl)))])",
            "[0.0 (* (jet p) 2.1) 0.0]",
        )
}

fn cook_volume_frames(sketch: &str, graph_name: &str, domains: i64, frames: i64) -> Vec<volume::T> {
    let forms = syntax::parse(&tiny_solver_source(sketch)).unwrap();
    let compiled = lower::workspace(None, vec![], lower::Options::default(), &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    let graph = compiled.graphs.iter().find(|g| g.name == graph_name).unwrap_or_else(|| panic!("{graph_name} graph"));
    let root = lisp_sop::root(&compiled, graph).unwrap();
    let mut s = session::create(16, 32 << 20).unwrap();
    let mut out = Vec::with_capacity(frames as usize);
    for frame in 0..frames {
        let cx = context::create(context::Options { domains: Some(domains), frame: Some(frame), ..Default::default() }).unwrap();
        let cooked = session::cook(&mut s, None, &cx, &root).unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
        out.push(payload::volume(&cooked.payload).unwrap_or_else(|e| panic!("{}", rays_diagnostic::error_to_string(&e))));
    }
    session::close(&mut s);
    out
}

fn density_mass_and_com_y(v: &volume::T) -> (f64, f64) {
    let d = &volume::find(v, "density").expect("density").values;
    let [nx, ny, nz] = volume::resolution(v);
    assert_eq!([nx, ny, nz], [2, 2, 2], "CPU regression must cook the tiny grid");
    let mut mass = 0.0;
    let mut moment = 0.0;
    for k in 0..nz {
        for j in 0..ny {
            for i in 0..nx {
                let cell = i + nx * (j + ny * k);
                let w = d[cell as usize];
                mass += w;
                let p = volume::position(v, cell);
                moment += w * p[1];
            }
        }
    }
    (mass, if mass > 0.0 { moment / mass } else { 0.0 })
}

fn volume_bits(v: &volume::T, names: &[&str]) -> Vec<u64> {
    names.iter().flat_map(|name| {
        volume::find(v, name).expect(name).values.iter().map(|x| x.to_bits())
    }).collect()
}

#[test]
fn figure_strands_bend_around_the_form_identically_across_domains() {
    let one = strands("figure_strands.rays", 1, 1);
    let eight = strands("figure_strands.rays", 8, 1);
    assert!(one.iter().zip(&eight).all(|(a, b)| a.to_bits() == b.to_bits()) && one.len() == eight.len());
    assert!(lifted(&one) > 0.3, "zmax {}", lifted(&one));
}

#[test]
fn smoke_strands_bend_through_the_plume() {
    // Four frames are four solver steps and keep the case inside the 5 s budget.
    let z = lifted(&strands("smoke_strands.rays", 8, 4));
    assert!(z > 0.3, "zmax {z}");
}

#[test]
fn ink_drop_sinks_conserves_mass_and_matches_across_domains() {
    let one = cook_volume_frames("ink_drop.rays", "ink", 1, 2);
    let eight = cook_volume_frames("ink_drop.rays", "ink", 8, 2);
    assert_eq!(volume_bits(&one[1], &["density", "dye", "velocity"]), volume_bits(&eight[1], &["density", "dye", "velocity"]));
    let (m0, y0) = density_mass_and_com_y(&one[0]);
    let (m1, y1) = density_mass_and_com_y(&one[1]);
    assert!(m0 > 1e-6 && (m1 - m0).abs() / m0 < 1e-5, "mass {m0} -> {m1}");
    assert!(y1 < y0 - 1e-4, "dye did not sink: y {y0} -> {y1}");
    let d0 = &volume::find(&one[0], "density").unwrap().values;
    let d1 = &volume::find(&one[1], "density").unwrap().values;
    let active = |d: &[f64]| d.iter().filter(|&&x| x > 1e-6).count();
    let peak = |d: &[f64]| d.iter().copied().fold(0.0_f64, f64::max);
    assert!(active(d1) >= active(d0) || peak(d1) + 1e-9 < peak(d0), "dye did not spread");
}

#[test]
fn plume_rises_and_matches_across_domains() {
    let one = cook_volume_frames("plume.rays", "smoke", 1, 2);
    let eight = cook_volume_frames("plume.rays", "smoke", 8, 2);
    assert_eq!(volume_bits(&one[1], &["density", "temperature", "velocity"]), volume_bits(&eight[1], &["density", "temperature", "velocity"]));
    let (_, y0) = density_mass_and_com_y(&one[0]);
    let (_, y1) = density_mass_and_com_y(&one[1]);
    assert!(y1 > y0 + 1e-4, "plume did not rise: y {y0} -> {y1}");
}
