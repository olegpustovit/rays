//! V9 showcase sketches: strand graphs bend around volumes; ink_drop/plume solvers cook on the CPU.
use flow_sop::{lisp_sop, lower};
use flow_syntax::syntax;
use rdk_core::{geometry, packed::float3::view};
use sop::{context, payload, session, volume};

// Positions as x then y then z columns.
// frames cooks frames 0..frames in one session: sop/smoke_solve takes one step per new frame.
fn strands_source(sketch: &str, res: Option<[i64; 3]>) -> String {
    let path = format!("{}/../../sketches/{sketch}", env!("CARGO_MANIFEST_DIR"));
    // The SOP checker knows no scene/world/settings operators: keep the file up to its scene graph.
    let text = std::fs::read_to_string(path).unwrap();
    let mut sop_only = format!("{})", &text[..text.find("\n  (graph scene").expect("scene graph")]);
    if let Some([nx, ny, nz]) = res {
        // Keep strand count/segments low so two resolutions stay under the 5 s case cap.
        // Scale the guide resample with the solver grid: a density-gradient bend would grow as 1/dx.
        let [gx, gy, gz] = [nx + 2, ny + 4, nz + 2];
        sop_only = sop_only
            .replace("(nx : float 12.0) (ny : float 16.0) (nz : float 12.0)", &format!("(nx : float {nx}.0) (ny : float {ny}.0) (nz : float {nz}.0)"))
            .replace("(volume_shape [16.0 24.0 16.0]", &format!("(volume_shape [{gx}.0 {gy}.0 {gz}.0]"))
            .replace("(count : int 180) (segments : int 140)", "(count : int 24) (segments : int 16)")
            .replace("(sweeps : int 6)", "(sweeps : int 2)")
            .replace(":tier_b true", ":tier_b false");
    }
    sop_only
}

fn strands_from(source: &str, domains: i64, frames: i64) -> Vec<f64> {
    let forms = syntax::parse(source).unwrap();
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

fn strands(sketch: &str, domains: i64, frames: i64) -> Vec<f64> {
    strands_from(&strands_source(sketch, None), domains, frames)
}

fn strands_at_res(sketch: &str, res: [i64; 3], domains: i64, frames: i64) -> Vec<f64> {
    strands_from(&strands_source(sketch, Some(res)), domains, frames)
}

fn lifted(p: &[f64]) -> f64 {
    p[p.len() / 3 * 2..].iter().copied().fold(f64::MIN, f64::max)
}

// Shrink the solver grid to the smallest odd-X/Z box whose centre cell hits the final emitter/drop,
// so CPU regressions exercise the real sketch features inside the 5 s cap.
fn tiny_solver_source(sketch: &str, [nx, ny, nz]: [i64; 3]) -> String {
    let path = format!("{}/../../sketches/{sketch}", env!("CARGO_MANIFEST_DIR"));
    let text = std::fs::read_to_string(path).unwrap();
    let sop_only = format!("{})", &text[..text.find("\n  (graph scene").expect("scene graph")]);
    sop_only
        .replace("res [nx ny nz]", &format!("res [{nx}.0 {ny}.0 {nz}.0]"))
        .replace("(sweeps : int 8)", "(sweeps : int 2)")
        .replace(":tier_b true", ":tier_b false")
}

// Lower and compile once, then cook both domain counts from fresh state epochs for sequential/parallel parity.
fn cook_volume_pair(sketch: &str, graph_name: &str, res: [i64; 3], frames: i64) -> (Vec<volume::T>, Vec<volume::T>) {
    let forms = syntax::parse(&tiny_solver_source(sketch, res)).unwrap();
    let compiled = lower::workspace(None, vec![], lower::Options::default(), &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    let graph = compiled.graphs.iter().find(|g| g.name == graph_name).unwrap_or_else(|| panic!("{graph_name} graph"));
    let root = lisp_sop::root(&compiled, graph).unwrap();
    let run = |domains, epoch| {
        let mut s = session::create(16, 32 << 20).unwrap();
        let mut out = Vec::with_capacity(frames as usize);
        for frame in 0..frames {
            let cx = context::create(context::Options {
                domains: Some(domains),
                frame: Some(frame),
                state_epoch: Some(epoch),
                ..Default::default()
            }).unwrap();
            let cooked = session::cook(&mut s, None, &cx, &root).unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
            out.push(payload::volume(&cooked.payload).unwrap_or_else(|e| panic!("{}", rays_diagnostic::error_to_string(&e))));
        }
        session::close(&mut s);
        out
    };
    (run(1, 0), run(8, 1))
}

fn density_mass_and_com_y(v: &volume::T, expected_res: [i64; 3]) -> (f64, f64) {
    let d = &volume::find(v, "density").expect("density").values;
    let [nx, ny, nz] = volume::resolution(v);
    assert_eq!([nx, ny, nz], expected_res, "CPU regression must cook the tiny grid");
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

fn strand_lateral_span(p: &[f64]) -> f64 {
    let n = p.len() / 3;
    let xs = &p[..n];
    xs.iter().copied().fold(f64::MIN, f64::max) - xs.iter().copied().fold(f64::MAX, f64::min)
}

#[test]
fn smoke_strands_bend_is_resolution_consistent() {
    // Guide deflection is density/velocity based (no raw 1/dx gradient). Halving the solver
    // grid must not roughly double the lateral span the way a gradient-scaled bend would.
    let coarse = strands_at_res("smoke_strands.rays", [6, 8, 6], 8, 2);
    let fine = strands_at_res("smoke_strands.rays", [12, 16, 12], 8, 2);
    let span_c = strand_lateral_span(&coarse);
    let span_f = strand_lateral_span(&fine);
    assert!(span_c > 0.05 && span_f > 0.05, "spans {span_c} {span_f}");
    let ratio = span_f / span_c;
    assert!((0.5..2.0).contains(&ratio), "bend scaled with resolution: coarse {span_c} fine {span_f} ratio {ratio}");
}

#[test]
fn ink_drop_sinks_conserves_mass_and_matches_across_domains() {
    let res = [3, 5, 3];
    let (one, eight) = cook_volume_pair("ink_drop.rays", "ink", res, 2);
    assert_eq!(volume_bits(&one[1], &["density", "dye", "velocity"]), volume_bits(&eight[1], &["density", "dye", "velocity"]));
    let (m0, y0) = density_mass_and_com_y(&one[0], res);
    let (m1, y1) = density_mass_and_com_y(&one[1], res);
    assert!(m0 > 1e-6 && (m1 - m0).abs() / m0 < 1e-5, "mass {m0} -> {m1}");
    assert!(y1 < y0 - 1e-4, "dye did not sink: y {y0} -> {y1}");
    let d0 = &volume::find(&one[0], "density").unwrap().values;
    let d1 = &volume::find(&one[1], "density").unwrap().values;
    let active = |d: &[f64]| d.iter().filter(|&&x| x > 1e-6).count();
    let peak = |d: &[f64]| d.iter().copied().fold(0.0_f64, f64::max);
    assert!(active(d1) >= active(d0) || peak(d1) + 1e-9 < peak(d0), "dye did not spread");
}

#[test]
fn ink_hero_jet_feeds_the_sinking_drop() {
    let res = [10, 16, 10];
    let (one, eight) = cook_volume_pair("ink_plume.rays", "ink", res, 2);
    assert_eq!(
        volume_bits(&one[1], &["density", "dye"]),
        volume_bits(&eight[1], &["density", "dye"]),
    );
    let (m0, _) = density_mass_and_com_y(&one[0], res);
    let (m1, _) = density_mass_and_com_y(&one[1], res);
    assert!(m0 > 1e-6 && m1 > m0 + 1e-6, "jet did not feed dye: mass {m0} -> {m1}");
    let below_jet = |state: &volume::T| {
        volume::find(state, "density").unwrap().values.iter().enumerate()
            .filter(|(cell, _)| volume::position(state, *cell as i64)[1] < 0.5)
            .map(|(_, density)| density)
            .sum::<f64>()
    };
    assert!(below_jet(&one[1]) > below_jet(&one[0]), "dye did not advect below the drop");
}

#[test]
fn ink_dark_injects_a_thin_ribbon() {
    // Sample both the initial sheets and the first timed release at cell centers.
    let res = [12, 10, 14];
    let (one, eight) = cook_volume_pair("ink_dark.rays", "ink", res, 2);
    assert_eq!(
        volume_bits(&one[1], &["density", "dye"]),
        volume_bits(&eight[1], &["density", "dye"]),
    );
    let dye_mass = |v| volume::find(v, "dye").unwrap().values.iter().sum::<f64>();
    let m0 = dye_mass(&one[0]);
    let m1 = dye_mass(&one[1]);
    assert!(m0 > 0.0 && m1 > m0, "source mass {m0} -> {m1}");
    let dye = &volume::find(&one[0], "dye").unwrap().values;
    let mut lo = [f64::INFINITY; 3];
    let mut hi = [f64::NEG_INFINITY; 3];
    for (i, color) in dye.chunks_exact(3).enumerate() {
        if color[2] > 0.0 {
            let p = volume::position(&one[0], i as i64);
            for axis in 0..3 {
                lo[axis] = lo[axis].min(p[axis]);
                hi[axis] = hi[axis].max(p[axis]);
            }
        }
    }
    assert!(hi[0] - lo[0] > hi[2] - lo[2], "ribbon bounds {lo:?} to {hi:?}");
}

#[test]
fn plume_rises_and_matches_across_domains() {
    let res = [3, 7, 3];
    let (one, eight) = cook_volume_pair("plume.rays", "smoke", res, 2);
    assert_eq!(volume_bits(&one[1], &["density", "temperature", "velocity"]), volume_bits(&eight[1], &["density", "temperature", "velocity"]));
    let (m0, y0) = density_mass_and_com_y(&one[0], res);
    let (m1, y1) = density_mass_and_com_y(&one[1], res);
    assert!(m0 > 1e-6 && m1 > 1e-6, "empty plume: mass {m0} -> {m1}");
    assert!(y1 > y0 + 1e-4, "plume did not rise: y {y0} -> {y1}");
}
