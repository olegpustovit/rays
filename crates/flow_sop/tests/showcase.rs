//! V9 showcase sketches: their strand graphs cook on the CPU, bend around the volume, and agree across domains.
use flow_sop::{lisp_sop, lower};
use flow_syntax::syntax;
use rdk_core::{geometry, packed::float3::view};
use sop::{context, payload, session};

// Positions as x then y then z columns.
fn strands(sketch: &str, domains: i64, edit: (&str, &str)) -> Vec<f64> {
    let path = format!("{}/../../sketches/{sketch}", env!("CARGO_MANIFEST_DIR"));
    // The SOP checker knows no scene/world/settings operators: keep the file up to its scene graph.
    let text = std::fs::read_to_string(path).unwrap();
    assert!(text.contains(edit.0));
    let text = text.replace(edit.0, edit.1);
    let sop_only = format!("{})", &text[..text.find("\n  (graph scene").expect("scene graph")]);
    let forms = syntax::parse(&sop_only).unwrap();
    let compiled = lower::workspace(None, vec![], lower::Options::default(), &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    let graph = compiled.graphs.iter().find(|g| g.name == "strands").expect("strands graph");
    let root = lisp_sop::root(&compiled, graph).unwrap();
    let mut s = session::create(32, 256 << 20).unwrap();
    let cx = context::create(context::Options { domains: Some(domains), ..Default::default() }).unwrap();
    let out = session::cook(&mut s, None, &cx, &root).unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    session::close(&mut s);
    let v = view::view(geometry::positions(&payload::geometry(&out.payload).unwrap())).unwrap();
    [v.x.as_slice(), v.y.as_slice(), v.z.as_slice()].concat()
}

// The curtain starts flat at z = 0 (tube radius only); the form must lift it well forward.
fn lifted(p: &[f64]) -> f64 {
    p[p.len() / 3 * 2..].iter().copied().fold(f64::MIN, f64::max)
}

#[test]
fn figure_strands_bend_around_the_form_identically_across_domains() {
    let one = strands("figure_strands.rays", 1, ("", ""));
    let eight = strands("figure_strands.rays", 8, ("", ""));
    assert!(one.iter().zip(&eight).all(|(a, b)| a.to_bits() == b.to_bits()) && one.len() == eight.len());
    assert!(lifted(&one) > 0.3, "zmax {}", lifted(&one));
}

#[test]
fn smoke_strands_bend_through_the_plume() {
    // Four solver steps instead of the sketch's ten keep the case inside the 5 s budget.
    let z = lifted(&strands("smoke_strands.rays", 8, ("(steps : int 10)", "(steps : int 4)")));
    assert!(z > 0.3, "zmax {z}");
}
