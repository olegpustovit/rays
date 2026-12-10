//! V1 volume bridge and SOP node regressions through lisp_sop.
use super::support::*;
use crate::lisp_sop;
use sop::payload;
use sop::volume;

const FIXTURES: &str = include_str!("../../../../fixtures/volume/volumes.rays");

fn cook_payload(domains: i64, n: &sop::node::T) -> payload::T {
    let mut session = new_session(64, 64 * 1024 * 1024);
    let out = sop::session::cook(&mut session, None, &context(domains, 257), n)
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::error_to_string(&d)));
    sop::session::close(&mut session);
    out.payload
}

fn cook_volume(domains: i64, n: &sop::node::T) -> volume::T {
    payload::volume(&cook_payload(domains, n))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::error_to_string(&d)))
}

fn cook_image(domains: i64, n: &sop::node::T) -> sop::image::T {
    payload::image(&cook_payload(domains, n))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::error_to_string(&d)))
}

#[test]
fn volume_bridge_round_trips_fixture_and_shares_unchanged_grids() {
    let source = format!(
        r#"(workspace bridge {FIXTURES}
          (graph g :context sop
            (let* [v0 (sop/volume_pack (volume_fixture_ramp [5 4 6]))
                   s (sop/volume_shape v0)
                   d (sop/volume_grid v0 "density" :type "float")
                   vel (sop/volume_grid v0 "velocity" :type "vec3")
                   scaled (exact (map (fn [(x : float)] (* x 2.0)) d))
                   v1 (sop/volume_with_grid v0 "density" scaled)]
              v1)))"#
    );
    let node = lisp_sop::workspace_node(&[], &source);
    let v1 = cook_volume(1, &node);
    let v8 = cook_volume(8, &node);
    assert_eq!(volume::resolution(&v1), [5, 4, 6]);
    assert_eq!(volume::origin(&v1), [-1.0, -0.5, 0.25]);
    assert_eq!(volume::size(&v1), [2.0, 1.5, 3.0]);
    let expected = volume::ramp([5, 4, 6]).unwrap();
    let d1 = &volume::find(&v1, "density").unwrap().values;
    let d8 = &volume::find(&v8, "density").unwrap().values;
    let d_exp = &volume::find(&expected, "density").unwrap().values;
    assert_eq!(d1.len(), 120);
    for i in 0..120 {
        assert_eq!(d1[i].to_bits(), d8[i].to_bits(), "cell {i} differs across domains");
        assert_eq!(d1[i].to_bits(), (d_exp[i] * 2.0).to_bits(), "cell {i}");
    }
    let vel = &volume::find(&v1, "velocity").unwrap().values;
    assert_eq!(vel.len(), 360);
    assert_eq!(&vel[0..3], &[1.0, 0.5, -0.25]);
}

#[test]
fn volume_with_grid_shares_unchanged_grid_data_ids() {
    let source = format!(
        r#"(workspace shared_ids {FIXTURES}
          (graph base :context sop (sop/volume_pack (volume_fixture_ramp [4 4 4])))
          (graph updated :context sop
            (let* [v (ref base)
                   d (sop/volume_grid v "density" :type "float")]
              (sop/volume_with_grid v "density" (exact (map (fn [(x : float)] (+ x 1.0)) d))))))"#
    );
    let lowered = crate::lower::workspace(None, Vec::new(), crate::lower::Options::default(), &parse(&source))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let base_g = lowered.graphs.iter().find(|g| g.name == "base").unwrap();
    let upd_g = lowered.graphs.iter().find(|g| g.name == "updated").unwrap();
    let base_n = sop::edit_graph::compile_node(&base_g.network.geometry, base_g.root.unwrap()).unwrap();
    let upd_n = sop::edit_graph::compile_node(&upd_g.network.geometry, upd_g.root.unwrap()).unwrap();
    let mut session = new_session(64, 64 * 1024 * 1024);
    let ctx = context(1, 257);
    let v_base = payload::volume(&sop::session::cook(&mut session, None, &ctx, &base_n).unwrap().payload).unwrap();
    let v_upd = payload::volume(&sop::session::cook(&mut session, None, &ctx, &upd_n).unwrap().payload).unwrap();
    sop::session::close(&mut session);
    let c_base = volume::payload_components(&v_base);
    let c_upd = volume::payload_components(&v_upd);
    assert_ne!(c_base[0].0, c_upd[0].0, "rewritten density gets a fresh data_id");
    assert_eq!(c_base[1], c_upd[1], "unchanged velocity shares its data_id and byte count");
}

#[test]
fn volume_metadata_and_slice_image_bridge_work() {
    let source = format!(
        r#"(workspace meta_img {FIXTURES}
          (graph slice :context sop
            (let* [v (sop/volume_pack (volume_fixture_sphere [4 4 4]))
                   has_d (sop/volume_has_grid v "density")
                   ty_d (sop/volume_grid_type v "density")
                   names (sop/volume_grid_names v)
                   ok (if (and has_d (and (equal? ty_d "float") (int/eq (array/count names) 2))) 1.0 0.0)
                   pixels (array/vec4 4 [ok 0.5 0.25 1.0])]
              (sop/volume_slice_image 2 2 pixels))))"#
    );
    let node = lisp_sop::workspace_node(&[], &source);
    let img = cook_image(1, &node);
    assert_eq!((sop::image::width(&img), sop::image::height(&img)), (2, 2));
    let rgba8 = sop::image::rgba8(&img).unwrap();
    assert_eq!(&rgba8[0..4], &[255, 128, 64, 255]);
}

#[test]
fn sop_volume_bakes_field_and_matches_across_domains() {
    let node = lisp_sop::node(
        &[],
        r#"(sop/volume :field (fn [(p : vec3)] (+ (* 2.0 p.x) (- (* 0.5 p.z) p.y)))
                       :grid "density"
                       :resolution [5 4 6]
                       :min [-1.0 -0.5 0.25]
                       :max [1.0 1.0 3.25])"#,
    );
    let v1 = cook_volume(1, &node);
    let v8 = cook_volume(8, &node);
    assert_eq!(volume::resolution(&v1), [5, 4, 6]);
    assert_eq!(volume::origin(&v1), [-1.0, -0.5, 0.25]);
    assert_eq!(volume::size(&v1), [2.0, 1.5, 3.0]);
    let g1 = &volume::find(&v1, "density").unwrap().values;
    let g8 = &volume::find(&v8, "density").unwrap().values;
    assert_eq!(g1.len(), 120);
    for i in 0..120 {
        assert_eq!(g1[i].to_bits(), g8[i].to_bits());
        let p = volume::position(&v1, i as i64);
        let analytic = 2.0 * p[0] + (0.5 * p[2] - p[1]);
        assert!((g1[i] - analytic).abs() <= 1e-12, "cell {i}: {} vs {analytic}", g1[i]);
    }
}

#[test]
fn sop_volume_map_transforms_grid_and_preserves_other_grids() {
    let source = format!(
        r#"(workspace w {FIXTURES}
          (graph g :context sop
            (let* [v (sop/volume_pack (volume_fixture_ramp [4 4 4]))]
              (sop/volume_map v :function (fn [(p : vec3) (d : float)] (+ (* d 0.5) p.x)) :grid "density"))))"#
    );
    let node = lisp_sop::workspace_node(&[], &source);
    let v1 = cook_volume(1, &node);
    let v8 = cook_volume(8, &node);
    let base = volume::ramp([4, 4, 4]).unwrap();
    let d_base = &volume::find(&base, "density").unwrap().values;
    let d1 = &volume::find(&v1, "density").unwrap().values;
    let d8 = &volume::find(&v8, "density").unwrap().values;
    assert!(volume::find(&v1, "velocity").is_some(), "unchanged velocity grid preserved");
    for i in 0..64 {
        assert_eq!(d1[i].to_bits(), d8[i].to_bits());
        let p = volume::position(&base, i as i64);
        let expected = d_base[i] * 0.5 + p[0];
        assert!((d1[i] - expected).abs() <= 1e-12, "cell {i}");
    }
}

#[test]
fn sop_volume_mix_covers_add_max_min_blend_and_sdf_csg() {
    let make = |mode: &str| {
        lisp_sop::node(
            &[],
            &format!(
                r#"(let* [a (sop/volume :field (fn [(p : vec3)] 2.0) :resolution [3 3 3])
                          b (sop/volume :field (fn [(p : vec3)] 6.0) :resolution [3 3 3])]
                     (sop/volume_mix a b :mode "{mode}" :blend 0.25))"#
            ),
        )
    };
    for (mode, expected) in [
        ("add", 8.0),
        ("max", 6.0),
        ("min", 2.0),
        ("blend", 3.0),
        ("union", 2.0),
        ("intersect", 6.0),
        ("subtract", 2.0),
    ] {
        let v = cook_volume(1, &make(mode));
        let vals = &volume::find(&v, "density").unwrap().values;
        assert!(vals.iter().all(|x| (*x - expected).abs() <= 1e-12), "mode {mode}: got {}", vals[0]);
    }
}

#[test]
fn sop_volume_resample_preserves_linear_field_and_pads_outside_bounds() {
    let node = lisp_sop::node(
        &[],
        r#"(let* [v (sop/volume :field (fn [(p : vec3)] (+ p.x (* 2.0 p.y))) :resolution [4 4 4] :min [-1 -1 -1] :max [1 1 1])]
             (sop/volume_resample v :resolution [8 6 4]))"#,
    );
    let v = cook_volume(1, &node);
    assert_eq!(volume::resolution(&v), [8, 6, 4]);
    let vals = &volume::find(&v, "density").unwrap().values;
    // Check an interior cell where source trilinear is exact for a linear field.
    let idx = (3 + 8 * (2 + 6 * 2)) as usize;
    let p = volume::position(&v, idx as i64);
    assert!((vals[idx] - (p[0] + 2.0 * p[1])).abs() <= 1e-12);

    // Padding outside bounds fills with pad_value.
    let padded = lisp_sop::node(
        &[],
        r#"(let* [v (sop/volume :field (fn [(p : vec3)] 1.0) :resolution [2 2 2] :min [-1 -1 -1] :max [1 1 1])]
             (sop/volume_resample v :resolution [4 4 4] :override_bounds true :min [-2 -2 -2] :max [2 2 2] :pad true :pad_value -3.0))"#,
    );
    let vp = cook_volume(1, &padded);
    let pvals = &volume::find(&vp, "density").unwrap().values;
    assert_eq!(pvals[0], -3.0, "corner outside source box gets pad_value");
    let center_idx = 1 + 4 * (1 + 4 * 1);
    assert_eq!(pvals[center_idx], 1.0, "cell inside source box keeps source value");
}

#[test]
fn sop_volume_slice_extracts_axis_image() {
    let node = lisp_sop::node(
        &[],
        r#"(let* [v (sop/volume :field (fn [(p : vec3)] (+ 0.5 (* 0.5 p.x))) :resolution [4 3 2] :min [-1 -1 -1] :max [1 1 1])]
             (sop/volume_slice v :grid "density" :axis "z" :index 1 :min_value 0.0 :max_value 1.0))"#,
    );
    let img1 = cook_image(1, &node);
    let img8 = cook_image(8, &node);
    assert_eq!((sop::image::width(&img1), sop::image::height(&img1)), (4, 3));
    let b1 = sop::image::rgba8(&img1).unwrap();
    let b8 = sop::image::rgba8(&img8).unwrap();
    assert_eq!(b1, b8);
    // Row increases in x: pixel 0 has x = -0.75 -> 0.125 (~32), pixel 3 has x = 0.75 -> 0.875 (~223)
    assert!(b1[0] < b1[12] && b1[3] == 255 && b1[15] == 255);

    // X-axis slice has dimensions ny x nz = 3 x 2
    let x_node = lisp_sop::node(
        &[],
        r#"(let* [v (sop/volume :field (fn [(p : vec3)] 0.5) :resolution [4 3 2])]
             (sop/volume_slice v :grid "density" :axis "x" :index 0))"#,
    );
    let img_x = cook_image(1, &x_node);
    assert_eq!((sop::image::width(&img_x), sop::image::height(&img_x)), (3, 2));
}
