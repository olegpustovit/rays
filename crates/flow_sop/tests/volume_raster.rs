//! V7 CPU gates. The catalog is explicit until V1 registers the two factories globally.
use flow_sop::{lisp_sop, lower};
use flow_syntax::{syntax, value::Value};
use rdk_core::geometry;
use rdk_geom::surface_index;
use sop::{context, edit_graph, node, payload, session, volume, volume_raster_nodes};

fn lower_call(body: &str) -> node::T {
    let mut factories = sop::nodes::factories();
    for factory in [
        volume_raster_nodes::volume_from_geometry(),
        volume_raster_nodes::volume_from_points(),
    ] {
        if !factories
            .iter()
            .any(|f| edit_graph::factory_key(f) == edit_graph::factory_key(&factory))
        {
            factories.push(factory);
        }
    }
    let forms = syntax::parse(&format!("(workspace v7 (graph g :context sop {body}))")).unwrap();
    let compiled = lower::workspace(Some(factories), vec![], lower::Options::default(), &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    lisp_sop::root(&compiled, &compiled.graphs[0]).unwrap()
}

fn cook(root: &node::T, domains: i64) -> payload::T {
    let mut s = session::create(32, 32 << 20).unwrap();
    let cx = context::create(context::Options {
        domains: Some(domains),
        ..Default::default()
    })
    .unwrap();
    let out = session::cook(&mut s, None, &cx, root).unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    session::close(&mut s);
    out.payload
}

fn within_cell(from: &geometry::T, to: &geometry::T, cell: f64) {
    let index = surface_index::create(None, None, None, None, None, to).unwrap();
    let mut d2 = vec![0.0; geometry::point_count(from) as usize];
    assert!(!d2.is_empty());
    surface_index::closest_distances_many_into(
        None,
        None,
        1024,
        &index,
        geometry::positions(from),
        f64::INFINITY,
        &mut d2,
    )
    .unwrap();
    let worst = d2.into_iter().fold(0.0, f64::max).sqrt();
    assert!(worst <= cell, "worst vertex distance {worst}, cell width {cell}");
}

#[test]
fn volume_from_geometry_sphere_inside_count_and_iso_surface_round_trip() {
    let sphere = "(sop/uv_sphere :segments 96 :rings 48)";
    let density = lower_call(&format!("(sop/volume_from_geometry {sphere} :resolution [40 42 44])"));
    let density = payload::volume(&cook(&density, 1)).unwrap();
    let density_grid = volume::find(&density, "density").unwrap();
    let cell_volume: f64 = volume::size(&density)
        .into_iter()
        .zip(volume::resolution(&density))
        .map(|(s, n)| s / n as f64)
        .product();
    assert!(density_grid.values.iter().all(|&d| d == 0.0 || d == 1.0));
    let actual = density_grid.values.iter().filter(|&&d| d == 1.0).count() as f64;
    let expected = 4.0 * std::f64::consts::PI / (3.0 * cell_volume);
    assert!(
        (actual / expected - 1.0).abs() <= 0.01,
        "inside: {actual}, analytic: {expected}"
    );

    let sdf = lower_call(&format!(
        r#"(sop/volume_from_geometry {sphere} :resolution [26 28 30] :mode "SDF")"#
    ));
    let (one, eight) = (
        payload::volume(&cook(&sdf, 1)).unwrap(),
        payload::volume(&cook(&sdf, 8)).unwrap(),
    );
    let field = &volume::find(&one, "sdf").unwrap().values;
    assert!(
        field
            .iter()
            .zip(volume::find(&eight, "sdf").unwrap().values.iter())
            .all(|(a, b)| a.to_bits() == b.to_bits())
    );
    assert!(volume::sample(&one, "sdf", [0.0; 3]).unwrap() < -0.8);
    assert!(volume::sample(&one, "sdf", volume::origin(&one)).unwrap() > 0.0);

    // Sample the cooked SDF on the extractor's lattice via V0's CPU reference. No payload bridge needed.
    let vec3 = |a: [f64; 3]| {
        format!(
            "[{} {} {}]",
            lisp_sop::float(a[0]),
            lisp_sop::float(a[1]),
            lisp_sop::float(a[2])
        )
    };
    let (origin, size) = (volume::origin(&one), volume::size(&one));
    let max = std::array::from_fn(|i| origin[i] + size[i]);
    let step = std::array::from_fn::<_, 3, _>(|i| (max[i] - origin[i]) / 20.0);
    let samples = (0..21 * 21 * 21)
        .map(|i| {
            let ijk = [i % 21, i / 21 % 21, i / (21 * 21)];
            let point = std::array::from_fn(|a| (ijk[a] as f64).mul_add(step[a], origin[a]));
            volume::sample(&one, "sdf", point).unwrap()
        })
        .collect();
    let forms = syntax::parse(&format!(
        r#"(workspace round_trip (graph g :context sop [(grid : (array float) (array/float 0))]
      (let* [origin {} step {}]
        (sop/iso_surface :field (fn [(p : vec3)]
            (let* [q (/ (- p origin) step)
                   i (floor (+ q.x 0.5)) j (floor (+ q.y 0.5)) k (floor (+ q.z 0.5))]
              (array/nth grid (int/add i (int/mul 21 (int/add j (int/mul 21 k)))))))
          :resolution [20 20 20] :min {} :max {}))))"#,
        vec3(origin),
        vec3(step),
        vec3(origin),
        vec3(max)
    ))
    .unwrap();
    let options = lower::Options {
        inputs: Some(vec![(
            "g".into(),
            vec![("grid".into(), Value::Floats(1, std::sync::Arc::new(samples)))],
        )]),
        ..Default::default()
    };
    let extraction = lower::workspace(None, vec![], options, &forms)
        .unwrap_or_else(|e| panic!("{}", rays_diagnostic::to_string(&e)));
    let root = lisp_sop::root(&extraction, &extraction.graphs[0]).unwrap();
    let extracted = payload::geometry(&cook(&root, 8)).unwrap();
    let original = payload::geometry(&cook(&lisp_sop::node(&[], sphere), 1)).unwrap();
    let cell = size
        .into_iter()
        .zip(volume::resolution(&one))
        .map(|(s, n)| s / n as f64)
        .fold(f64::INFINITY, f64::min);
    within_cell(&original, &extracted, cell);
    within_cell(&extracted, &original, cell);
}

#[test]
fn volume_from_points_gathers_in_input_order_and_clips_half_open_bounds() {
    let root = lower_call(
        r#"
      (let* [points (sop/curve (list [0 0 0] [0.25 0 0] [0.5 0 0] [1 0 0] [2 0 0] [-0.5 0 0]))
             dye (map (fn [(i : int)] (case i 0 [1e16 3 2] 1 [-1e16 4 2] 2 [1 5 2] :else [7 9 2])) (array/range 6 :type int))]
        (sop/volume_from_points (sop/with_attr points :dye dye :type vec3)
          :resolution [2 1 1] :origin [0 0 0] :size [2 1 1] :attribute "dye" :grid "dye"))"#,
    );
    for domains in [1, 8] {
        let v = payload::volume(&cook(&root, domains)).unwrap();
        let grid = volume::find(&v, "dye").unwrap();
        assert_eq!(grid.components, 3);
        assert_eq!(grid.values.as_slice(), &[1.0, 12.0, 6.0, 7.0, 9.0, 2.0]);
    }
    let count = lower_call(
        "(sop/volume_from_points (sop/line :points 2) :resolution [1 1 1] :origin [-2 -2 -2] :size [4 4 4])",
    );
    let count = payload::volume(&cook(&count, 1)).unwrap();
    assert_eq!(volume::find(&count, "density").unwrap().values.as_slice(), &[2.0]);
}
