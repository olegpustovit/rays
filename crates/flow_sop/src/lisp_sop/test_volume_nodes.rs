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
