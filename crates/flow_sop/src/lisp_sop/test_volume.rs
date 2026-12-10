//! Volume sampling (crates/flow_sop/nodes/volume.rays) through the real lowering: a baked linear field
//! samples to its analytic value, borders clamp, and one and eight domains give the same bytes.
use super::support::*;
use crate::lower;
use rdk_core::packed::float3;

const FIXTURES: &str = include_str!("../../../../fixtures/volume/volumes.rays");

fn probe(body: &str) -> Vec<(f64, f64, f64)> {
    let source = format!("(workspace volume_probe {FIXTURES}\n(graph probe :context sop {body}))");
    let (_, root) = lower_text(lower::Options::default(), &source);
    let one = cook_once(1, &root);
    let eight = cook_once(8, &root);
    assert_eq!(geometry_bytes(&one), geometry_bytes(&eight), "one and eight domains differ");
    let p = rdk_core::geometry::positions(&one);
    (0..float3::length(p)).map(|i| float3::get(p, i).unwrap()).collect()
}

fn cloud(points: &str) -> String {
    format!("(sop/mesh :points {points} :vertex_points (array/int 0) :primitive_offsets (array/int 1 0) :kinds (array/int 0 0))")
}

#[test]
fn baked_linear_field_samples_exactly_and_equal_across_domains() {
    // 4099 probes spread through the box between the outer cell centres (where trilinear is exact for a
    // linear field), each [sample - analytic, x, gradient.x].
    let body = format!("(let* [v (volume_fixture_ramp [5 4 6])
       probes (exact (map (fn [(i : int)]
         (let* [f (float i) fract (fn [(x : float)] (- x (float (floor x))))]
           (+ [-0.8 -0.3125 0.5] (* [(fract (* f 0.6180339887)) (fract (* f 0.7548776662)) (fract (* f 0.5698402910))] [1.6 1.125 2.5]))))
         (array/range 4099 :type int)))]
    {})", cloud("(exact (map (fn [(p : vec3)] (let* [g (volume_gradient v v.density p)] [(- (volume_sample v v.density p) (volume_fixture_ramp_field p)) p.x g.x])) probes))"));
    let rows = probe(&body);
    assert_eq!(rows.len(), 4099);
    for (error, _, _) in &rows {
        assert!(error.abs() <= 1e-12, "sample off the analytic value by {error}");
    }
    // A cell or more inside the outer centres (x cells are 0.4 wide) the central difference is the slope 2.
    let interior: Vec<_> = rows.iter().filter(|r| r.1.abs() <= 0.4).collect();
    assert!(interior.len() > 1000);
    for (_, x, slope) in interior {
        assert!((slope - 2.0).abs() <= 1e-12, "gradient.x {slope} at x {x}");
    }
}

#[test]
fn borders_clamp_and_grids_read_by_cell() {
    // Cell centres, a position past each corner, a stencil read and the vec3 grid.
    let rows = probe(&cloud("(let* [v (volume_fixture_ramp [5 4 6])]
      (exact (map (fn [(i : int)]
        (case i
          0 [(volume_sample v v.density [-5.0 -5.0 -5.0]) (grid_cell v v.density 0 0 0) 0.0]
          1 [(volume_sample v v.density [9.0 9.0 9.0]) (grid_cell v v.density 4 3 5) 0.0]
          2 [(grid_neighbour v v.density 0 -1 0 0) (grid_neighbour v v.density 0 1 0 0) (grid_cell v v.density 1 0 0)]
          3 (volume_sample_vec3 v v.velocity [0.1 0.2 0.3])
          :else [(volume_sample v v.density (grid_position v 37)) (array/nth v.density 37) (float (grid_count v))]))
        (array/range 5 :type int))))"));
    assert_eq!(rows[0].0, rows[0].1);
    assert_eq!(rows[1].0, rows[1].1);
    assert_eq!(rows[2].0, rows[0].1);
    assert_eq!(rows[2].1, rows[2].2);
    assert_eq!(rows[3], (1.0, 0.5, -0.25));
    assert!((rows[4].0 - rows[4].1).abs() <= 1e-12);
    assert_eq!(rows[4].2, 120.0);
}

#[test]
fn sphere_fixture_is_inside_at_the_centre() {
    let rows = probe(&cloud("(let* [v (volume_fixture_sphere [16 16 16])]
      (exact (map (fn [(p : vec3)] [(volume_sample v v.density p) (volume_sample v v.sdf p) 0.0])
        (array/vec3 2 [0.0 0.0 0.0]))))"));
    assert_eq!(rows[0].0, 1.0);
    // the eight cells around the centre all sit 0.0625 * sqrt(3) from it
    assert!((rows[0].1 - (0.0625 * 3f64.sqrt() - 0.6)).abs() <= 1e-12, "{}", rows[0].1);
}

#[test]
fn lisp_fixtures_equal_the_rust_payload_fixtures_bit_for_bit() {
    // fixtures/volume/volumes.rays and sop::volume::{ramp, sphere} are one definition in two languages
    let rows = probe(&cloud("(let* [r (volume_fixture_ramp [5 4 6]) s (volume_fixture_sphere [6 7 8])]
      (exact (map (fn [(i : int)]
        [(array/nth r.density (int/mod i 120)) (array/nth s.sdf i) (array/nth s.density i)])
        (array/range 336 :type int))))"));
    let ramp = sop::volume::ramp([5, 4, 6]).unwrap();
    let sphere = sop::volume::sphere([6, 7, 8]).unwrap();
    let grid = |v: &sop::volume::T, name: &str| sop::volume::find(v, name).unwrap().values.clone();
    let (density, sdf, inside) = (grid(&ramp, "density"), grid(&sphere, "sdf"), grid(&sphere, "density"));
    for (i, (a, b, c)) in rows.iter().enumerate() {
        assert_eq!((a.to_bits(), b.to_bits(), c.to_bits()), (density[i % 120].to_bits(), sdf[i].to_bits(), inside[i].to_bits()), "cell {i}");
    }
}

#[test]
fn documented_helpers_are_library_definitions_and_their_examples_check() {
    let defined: Vec<String> = flow_sop_catalog::catalog::sources().unwrap().iter()
        .filter(|form| matches!(flow_syntax::syntax::head(form), Some("defn" | "defmacro")))
        .filter_map(|form| { let name = form.child(form.children()[1]); match name.node { flow_syntax::syntax::Node::Sym(n) => Some(name.name(n).to_owned()), _ => None } }).collect();
    for entry in crate::volume_doc::entries() {
        assert!(defined.contains(&entry.name), "{} is not a library definition", entry.name);
        assert!(entry.signature.starts_with(&format!("({} ", entry.name)) && entry.example.contains(&entry.name));
        let source = format!("(workspace doc_example (graph probe :context sop (let* [x {}] {})))", entry.example, cloud("(array/vec3 1 [0 0 0])"));
        lower_text(lower::Options::default(), &source);
    }
}
