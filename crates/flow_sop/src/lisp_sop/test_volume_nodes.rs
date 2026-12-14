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
fn analytic_box_residual_matches_explicit_face_grid() {
    let node = lisp_sop::workspace_node(&[], r#"(workspace box_residual
      (graph g :context sop
        (let* [s (volume_shape [3 5 2] [0 0 0] [1 2 3])
               coarse (fluid_coarsen s)
               solid (array/float (grid_count s) 0.0)
               rhs (grid_map s (fn [(p : vec3)] (- p.y p.z)))
               pressure (grid_map s (fn [(p : vec3)] (* p.x p.y)))
               delta (fn [(outlet : bool)]
                 (let* [faces (fluid_faces_boundary s solid outlet)]
                   (map (fn [(a : float) (b : float)] (- a b))
                     (fluid_restrict_residual_boundary s coarse faces rhs pressure outlet)
                     (fluid_restrict_residual_boundary s coarse (array/vec3 0) rhs pressure outlet))))]
          (sop/volume_pack (assoc (assoc coarse :closed (exact (delta false))) :open (exact (delta true)))))))"#);
    let output = cook_volume(1, &node);
    for boundary in ["closed", "open"] {
        assert_eq!(volume::find(&output, boundary).unwrap().values.as_slice(), &[0.0; 15]);
    }
}

fn assert_dense_solver_rejects_oversized_index_grid(solver: &str) {
    let source = format!(
        "(workspace index_limit
           (defn oversized_volume :context value [] (volume_shape [2048 2048 1024] [0 0 0] [1 1 1]))
           (graph g :context sop
             (let* [v (sop/volume_pack (oversized_volume))]
               (sop/{solver}_solve v v))))"
    );
    let root = lisp_sop::workspace_node(&[], &source);
    let mut session = new_session(64, 64 * 1024 * 1024);
    let error = match sop::session::cook(&mut session, None, &context(1, 257), &root) {
        Err(error) => error,
        Ok(_) => panic!("{solver} accepted an oversized grid"),
    };
    sop::session::close(&mut session);
    assert_eq!(error.code, "E_GPU_INDEX_RANGE", "{solver}: {error:?}");
}

#[test]
fn smoke_rejects_oversized_index_grid_before_reading_grids() {
    assert_dense_solver_rejects_oversized_index_grid("smoke");
}

#[test]
fn ink_rejects_oversized_index_grid_before_reading_grids() {
    assert_dense_solver_rejects_oversized_index_grid("ink");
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
fn volume_flow_map_keeps_density_and_resamples_displacements_exactly() {
    let source = r#"(workspace flow_map
      (graph g :context sop
        (let* [shape (volume_shape [23 21 19] [0 0 0] [1 1 1])
               density (sop/volume_pack (assoc shape :density (exact (grid_map shape (fn [(p : vec3)] p.x)))))
               coarse (volume_shape [2 3 4] [0 0 0] [1 1 1])
               flow (sop/volume_pack (assoc coarse :velocity (array/vec3 (grid_count coarse) [2.0 -1.0 0.0])))]
          (sop/volume_flow_map density flow :cycle 0.5))))"#;
    let node = lisp_sop::workspace_node(&[], source);
    let seq = cook_volume(1, &node);
    let par = cook_volume(8, &node);
    assert_eq!(volume::resolution(&seq), [23, 21, 19]);
    for name in ["density", "flow_map"] {
        let a = &volume::find(&seq, name).unwrap().values;
        let b = &volume::find(&par, name).unwrap().values;
        assert!(a.iter().zip(b.iter()).all(|(a, b)| a.to_bits() == b.to_bits()));
    }
    for (i, &density) in volume::find(&seq, "density").unwrap().values.iter().enumerate() {
        assert_eq!(density, volume::position(&seq, i as i64)[0]);
    }
    assert!(volume::find(&seq, "flow_map").unwrap().values.chunks_exact(3).all(|offset| offset == [1., -0.5, 0.]));
    let static_source = source.replace("[2.0 -1.0 0.0]", "[0.0 0.0 0.0]");
    let still = cook_volume(1, &lisp_sop::workspace_node(&[], &static_source));
    assert!(volume::find(&still, "flow_map").unwrap().values.iter().all(|&component| component == 0.));
    assert_eq!(volume::find(&still, "density").unwrap().values, volume::find(&seq, "density").unwrap().values);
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

#[test]
fn sop_attribute_from_volume_samples_float_and_vec3_grids_onto_points() {
    let source = format!(
        r#"(workspace afv {FIXTURES}
          (graph g :context sop
            (let* [vol (sop/volume_pack (volume_fixture_ramp [5 4 6]))
                   pts (sop/line :origin [-0.4 -0.2 0.8] :direction [0.8 0.6 1.4] :length 1.0 :points 9)
                   with_d (sop/attribute_from_volume pts vol :grid "density")
                   with_v (sop/attribute_from_volume with_d vol :grid "velocity" :attribute "v")]
              with_v)))"#
    );
    let node = lisp_sop::workspace_node(&[], &source);
    let g1 = cook_once(1, &node);
    let g8 = cook_once(8, &node);
    assert_eq!(geometry_bytes(&g1), geometry_bytes(&g8));
    let pos = rdk_core::geometry::positions(&g1);
    let d_attr = rdk_core::geometry::find_attribute(rdk_core::attribute::Owner::Point, "density", &g1).expect("density");
    let v_attr = rdk_core::geometry::find_attribute(rdk_core::attribute::Owner::Point, "v", &g1).expect("v");
    let rdk_core::attribute::Storage::Float(ds) = rdk_core::attribute::storage(&d_attr).unwrap() else { panic!("float") };
    let rdk_core::attribute::Storage::Float3(vs) = rdk_core::attribute::storage(&v_attr).unwrap() else { panic!("vec3") };
    assert_eq!(ds.len(), 9);
    for i in 0..9 {
        let (x, y, z) = rdk_core::packed::float3::get(pos, i).unwrap();
        let expected_d = volume::ramp_field([x, y, z]);
        assert!((ds[i as usize] - expected_d).abs() <= 1e-12, "point {i}: {} vs {expected_d}", ds[i as usize]);
        let (vx, vy, vz) = rdk_core::packed::float3::get(&vs, i).unwrap();
        assert_eq!((vx, vy, vz), (1.0, 0.5, -0.25));
    }
}

#[test]
fn sop_volume_advect_points_moves_by_exact_velocity_times_time() {
    // V1 gate: points moved through a constant velocity move by exactly velocity * time.
    for steps in [1, 4] {
        let source = format!(
            r#"(workspace advect {FIXTURES}
              (graph g :context sop
                (let* [vol (sop/volume_pack (volume_fixture_ramp [4 4 4]))
                       pts (sop/line :origin [-0.5 -0.25 0.5] :direction [1.0 0.5 1.0] :length 1.0 :points 7)]
                  (sop/volume_advect_points pts vol :grid "velocity" :time 0.4 :steps {steps}))))"#
        );
        let node = lisp_sop::workspace_node(&[], &source);
        let g1 = cook_once(1, &node);
        let g8 = cook_once(8, &node);
        assert_eq!(geometry_bytes(&g1), geometry_bytes(&g8));
        let base_node = lisp_sop::node(&[], r#"(sop/line :origin [-0.5 -0.25 0.5] :direction [1.0 0.5 1.0] :length 1.0 :points 7)"#);
        let base = cook_once(1, &base_node);
        let p0 = rdk_core::geometry::positions(&base);
        let p1 = rdk_core::geometry::positions(&g1);
        let (vx, vy, vz) = (1.0_f64, 0.5_f64, -0.25_f64);
        let dt = 0.4_f64;
        for i in 0..7 {
            let (x0, y0, z0) = rdk_core::packed::float3::get(p0, i).unwrap();
            let (x1, y1, z1) = rdk_core::packed::float3::get(p1, i).unwrap();
            assert!((x1 - (x0 + vx * dt)).abs() <= 1e-12, "steps={steps} pt {i} x: {x1} vs {}", x0 + vx * dt);
            assert!((y1 - (y0 + vy * dt)).abs() <= 1e-12, "steps={steps} pt {i} y: {y1} vs {}", y0 + vy * dt);
            assert!((z1 - (z0 + vz * dt)).abs() <= 1e-12, "steps={steps} pt {i} z: {z1} vs {}", z0 + vz * dt);
        }
    }
}

#[test]
fn sop_iso_surface_accepts_volume_grid_directly_and_via_volume_field() {
    let direct_src = format!(
        r#"(workspace iso_direct {FIXTURES}
          (graph g :context sop
            (let* [vol (sop/volume_pack (volume_fixture_sphere [12 12 12]))]
              (sop/iso_surface vol :grid "sdf" :resolution [10 10 10] :min [-1 -1 -1] :max [1 1 1] :iso 0.0))))"#
    );
    let field_src = format!(
        r#"(workspace iso_field {FIXTURES}
          (graph g :context sop
            (let* [vol (sop/volume_pack (volume_fixture_sphere [12 12 12]))
                   vs (sop/volume_shape vol)
                   vg (sop/volume_grid vol "sdf" :type "float")]
              (sop/iso_surface :field (fn [(p : vec3)] (volume_sample vs vg p)) :resolution [10 10 10] :min [-1 -1 -1] :max [1 1 1] :iso 0.0))))"#
    );
    let g_direct = cook_once(1, &lisp_sop::workspace_node(&[], &direct_src));
    let g_direct_8 = cook_once(8, &lisp_sop::workspace_node(&[], &direct_src));
    let g_field = cook_once(1, &lisp_sop::workspace_node(&[], &field_src));
    assert_eq!(geometry_bytes(&g_direct), geometry_bytes(&g_direct_8));
    assert_eq!(geometry_bytes(&g_direct), geometry_bytes(&g_field), "direct volume input matches volume_field");
    let prims = rdk_core::geometry::primitive_count(&g_direct);
    assert!(prims > 50, "expected sphere isosurface triangles, got {prims}");
    let pos = rdk_core::geometry::positions(&g_direct);
    for i in 0..rdk_core::packed::float3::length(pos) {
        let (x, y, z) = rdk_core::packed::float3::get(pos, i).unwrap();
        let r = (x * x + y * y + z * z).sqrt();
        assert!((r - 0.6).abs() < 0.12, "vertex {i} radius {r} far from 0.6");
    }
}

fn grid_bits(v: &volume::T, grids: &[&str]) -> Vec<u64> {
    grids.iter().flat_map(|g| volume::find(v, g).unwrap_or_else(|| panic!("grid {g}")).values.iter().map(|x| x.to_bits())).collect()
}

fn solve_nodes_match_direct_steps(solver: &str, grids: &[&str], seed: &str, knobs: &str, args: &str, reference_only: bool) {
    // A small box with a swirling seed and a source that changes each frame.
    let mut source = String::from(r#"(workspace solve_nodes
      (defn seed_box :context value []
        (let* [s (volume_shape [2 2 2] [0 0 0] [1 1 1])
               vel (exact (grid_map s (fn [(p : vec3)] [(- p.y 0.5) (- 0.5 p.x) (* 0.25 p.z)])))
               warm (exact (grid_map s (fn [(p : vec3)] (if (< p.y 0.5) 1.0 0.0))))]
          {:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size :velocity vel :density warm :temperature warm
           :dye (exact (grid_map s (fn [(p : vec3)] [p.x p.y p.z])))}))
      (defn rate_box :context value [(rate : float)]
        (let* [s (volume_shape [2 2 2] [0 0 0] [1 1 1])]
          {:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
           :velocity (exact (grid_map s (fn [(p : vec3)] [0.0 (* rate p.x) 0.0])))
           :density (exact (grid_map s (fn [(p : vec3)] (if (< p.x 0.5) (* 2.0 rate) 0.0))))
           :temperature (exact (grid_map s (fn [(p : vec3)] (if (< p.x 0.5) rate 0.0))))
           :dye (exact (grid_map s (fn [(p : vec3)] (if (< p.z 0.5) [rate 0.0 0.0] [0.0 0.0 0.0]))))}))
      (defnode sop/test_rate :output volume []
        (sop/volume_pack (rate_box (if (< (abs (- (sop/context_frame) 1.0)) 0.5) 2.0 1.0))))
      "#);
    if !reference_only {
        source.push_str(&format!(r#"
      (graph simulation :context sop
        (sop/{solver}_solve (sop/volume_pack (seed_box)) (sop/test_rate) :dt 0.05 {knobs} :sweeps 3))"#));
    }
    let direct = reference_only || solver == "ink";
    if direct {
        let reference_grids = grids.iter()
            .map(|name| format!(":{name} result.field.{name} :first_{name} result.previous.{name}"))
            .collect::<Vec<_>>().join(" ");
        source.push_str(&format!(r#"
      (graph reference :context sop
        (let* [b (seed_box)
               v {{:nx b.nx :ny b.ny :nz b.nz :origin b.origin :size b.size :velocity b.velocity {seed}}}
               solid (exact (grid_map b (fn [(p : vec3)] 0.0)))
               result (iterate 2 {{:previous v :field v :rate 1.0}}
                 (fn [prev] {{:previous prev.field
                              :field (exact ({solver}_solve prev.field (rate_box prev.rate) solid {args}))
                              :rate (+ prev.rate 1.0)}}))]
          (sop/volume_pack {{:nx b.nx :ny b.ny :nz b.nz :origin b.origin :size b.size {reference_grids}}})))"#));
    }
    source.push(')');
    let workspace = crate::lower::workspace(None, Vec::new(), crate::lower::Options::default(), &parse(&source))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));

    let compile = |graph: &str| {
        let g = workspace.graphs.iter().find(|g| g.name == graph).unwrap();
        assert!(g.network.states.is_empty());
        sop::edit_graph::compile_node(&g.network.geometry, g.root.unwrap()).unwrap()
    };
    // The smoke reference and the stateful node lower separately to fit the case cap.
    // Both compare the same exact f64 bits, in velocity, density, temperature order.
    let smoke_frames = || {
        let bits: Vec<u64> = include_str!("smoke_direct_steps.txt").split_whitespace()
            .map(|v| u64::from_str_radix(v, 16).unwrap()).collect();
        assert_eq!(bits.len(), 80);
        (bits[..40].to_vec(), bits[40..].to_vec())
    };
    let (first, second) = if direct {
        let reference = cook_volume(1, &compile("reference"));
        let first_names: Vec<_> = grids.iter().map(|name| format!("first_{name}")).collect();
        (grid_bits(&reference, &first_names.iter().map(String::as_str).collect::<Vec<_>>()), grid_bits(&reference, grids))
    } else {
        smoke_frames()
    };
    assert_ne!(first, second, "{solver} must evolve");
    if reference_only {
        assert_eq!((first, second), smoke_frames());
        return;
    }
    // Fast case: domains=1 covers step/advance/cache. Full domain-parity matrix is RAYS_SLOW
    // (same asserts as origin/dev); showcase plume/ink also lock domain equality within 5 s.
    let pairs: &[(i64, i64)] = if std::env::var("RAYS_SLOW").as_deref() == Ok("1") {
        &[(1, 0), (8, 2)]
    } else {
        &[(1, 0)]
    };
    for &(domains, generation) in pairs {
        let node = compile("simulation");
        let mut session = new_session(64, 64 * 1024 * 1024);
        for (frame, epoch, expected, steps) in [(0, 0, &first, 1), (1, 0, &second, 1), (1, 0, &second, 0),
            (2, 1, &first, 1), (0, 1, &first, 1)] {
            let context = sop::context::create(sop::context::Options { domains: Some(domains), frame: Some(frame),
                state_epoch: Some(generation + epoch), ..Default::default() }).unwrap();
            let out = sop::session::cook(&mut session, None, &context, &node)
                .unwrap_or_else(|d| panic!("{}", rays_diagnostic::error_to_string(&d)));
            assert_eq!(crate::volume_kernel::take_state_steps(), steps, "{solver}, frame {frame}, epoch {epoch}, domains {domains}");
            assert_eq!(&grid_bits(&payload::volume(&out.payload).unwrap(), grids), expected,
                "{solver}, frame {frame}, epoch {epoch}, domains {domains}");
        }
        sop::session::close(&mut session);
    }
}

#[test]
fn volume_pack_steps_the_full_state_when_publishing_a_field() {
    let source = r#"(workspace projected_state
      (defnode sop/project_state :output volume [(source : volume)]
        (let* [shape (sop/volume_shape source)
               initial (assoc shape :density (sop/volume_grid source "density" :type "float"))
               current (state [previous {:volume initial :rate 1.0}]
                         {:volume (assoc previous.volume :density
                                    (map (fn [(x : float)] (+ x previous.rate)) previous.volume.density))
                          :rate (+ previous.rate 1.0)})]
          (sop/volume_pack (exact (assoc current.volume :temperature
                                   (map (fn [(x : float)] (+ x current.rate)) current.volume.density))))))
      (graph simulation :context sop
        (sop/project_state (sop/volume_pack
            (assoc (volume_shape [2 2 2] [0 0 0] [1 1 1]) :density (array/float 8 0.0))))))"#;
    for domains in [1, 8] {
        let node = lisp_sop::workspace_node(&[], source);
        let mut session = new_session(8, 1 << 20);
        for (frame, epoch, expected) in [(0, 0, 1.0f64), (1, 0, 3.0), (1, 0, 3.0), (0, 1, 1.0)] {
            let context = sop::context::create(sop::context::Options { domains: Some(domains),
                frame: Some(frame), state_epoch: Some(epoch), ..Default::default() }).unwrap();
            let result = sop::session::cook(&mut session, None, &context, &node)
                .unwrap_or_else(|d| panic!("{}", rays_diagnostic::error_to_string(&d)));
            let volume = payload::volume(&result.payload).unwrap();
            assert_eq!(grid_bits(&volume, &["density"]), vec![expected.to_bits(); 8]);
            let rate = if frame == 1 { 3. } else { 2. };
            assert_eq!(grid_bits(&volume, &["temperature"]), vec![(expected + rate).to_bits(); 8]);
        }
        sop::session::close(&mut session);
    }
}

fn cpu_smoke_step([nx, ny, nz]: [i64; 3], sweeps: i64) -> (f64, volume::T) {
    flow_ir::fallback::reset();
    let source = format!(r#"(workspace cpu_plume
      (defn box :context value [(k : float)]
        (let* [s (volume_shape [{nx} {ny} {nz}] [-1.3 -1.45 -1.3] [2.6 3.0 2.6])
               puff (fn [(p : vec3)] (max 0.0 (- 1.0 (* 2.5 (length (- p [0.0 -1.0 0.0]))))))]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
           :velocity (exact (grid_map s (fn [(p : vec3)] (* k [0.0 (puff p) 0.0]))))
           :density (exact (grid_map s (fn [(p : vec3)] (* k (puff p)))))
           :temperature (exact (grid_map s (fn [(p : vec3)] (* k (puff p)))))}}))
      (graph simulation :context sop
        (sop/smoke_solve (sop/volume_pack (box 1.0)) (sop/volume_pack (box 0.5))
          :dt 0.04 :buoyancy 2.0 :confinement 0.0 :sweeps {sweeps} :tier_b false)))"#);
    let node = lisp_sop::workspace_node(&[], &source);
    let started = std::time::Instant::now();
    let volume = cook_volume(1, &node);
    let ms = started.elapsed().as_secs_f64() * 1e3;
    let interpreted: Vec<_> = flow_ir::fallback::seen().into_iter()
        .filter(|(site, _, _)| site.contains("_solve") || site.contains("smoke"))
        .collect();
    assert!(interpreted.is_empty(), "{nx}x{ny}x{nz} CPU smoke step fell back to the interpreter: {interpreted:?}");
    assert!(volume::find(&volume, "density").is_some());
    (ms, volume)
}

/// Sketch plume resolution must cook on the CPU through core_exec (RTX cpu_state), not the walker.
#[test]
fn smoke_solve_cpu_step_at_sketch_resolution_stays_under_budget() {
    let (ms, _) = cpu_smoke_step([12, 16, 12], 2);
    eprintln!("12x16x12 CPU smoke_solve step: {ms:.1} ms");
    assert!(ms < 5000.0, "12x16x12 CPU step took {ms:.1} ms");
}

#[test]
fn smoke_solve_cpu_step_at_32_cubed_reports_timing() {
    // Lowering+cook wall can exceed 5 s under machine load; step itself is sub-second on a quiet host.
    if std::env::var("RAYS_SLOW").as_deref() != Ok("1") { return; }
    let (ms, _) = cpu_smoke_step([32, 32, 32], 2);
    eprintln!("32^3 CPU smoke_solve step: {ms:.1} ms");
    assert!(ms < 5000.0, "32^3 CPU step took {ms:.1} ms");
}

#[test]
fn smoke_solve_node_matches_direct_steps() {
    solve_nodes_match_direct_steps("smoke", &["velocity", "density", "temperature"],
        ":density b.density :temperature b.temperature", ":buoyancy 2.0 :confinement 0.5", "0.05 2.0 0.5 3 false", false);
}

#[test]
fn smoke_direct_steps_reference() {
    solve_nodes_match_direct_steps("smoke", &["velocity", "density", "temperature"],
        ":density b.density :temperature b.temperature", ":buoyancy 2.0 :confinement 0.5", "0.05 2.0 0.5 3 false", true);
}

#[test]
fn ink_solve_node_matches_direct_steps() {
    solve_nodes_match_direct_steps("ink", &["velocity", "dye", "density"],
        ":dye b.dye :density (exact (map (fn [(d : vec3)] (dot d [1.0 1.0 1.0])) b.dye))", ":weight 1.5", "0.05 1.5 3 false", false);
}

#[test]
fn volume_from_geometry_and_points_are_global_catalog_volume_nodes() {
    // V7's native factories, through the global catalog into V1's bridge ops.
    let source = r#"(workspace v7_global
      (graph counted :context sop
        (let* [v (sop/volume_from_points (sop/line :points 2) :resolution [1 1 1] :origin [-2 -2 -2] :size [4 4 4])
               d (sop/volume_grid v "density" :type "float")]
          (sop/volume_with_grid v "twice" (exact (map (fn [(x : float)] (* 2.0 x)) d)))))
      (graph inside :context sop
        (let* [v (sop/volume_from_geometry (sop/box) :resolution [4 4 4])
               d (sop/volume_grid v "density" :type "float")]
          (sop/volume_with_grid v "outside" (exact (map (fn [(x : float)] (- 1.0 x)) d))))))"#;
    let lowered = crate::lower::workspace(None, Vec::new(), crate::lower::Options::default(), &parse(source))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let cook = |graph: &str, domains: i64| {
        let g = lowered.graphs.iter().find(|g| g.name == graph).unwrap();
        cook_volume(domains, &sop::edit_graph::compile_node(&g.network.geometry, g.root.unwrap()).unwrap())
    };
    for domains in [1, 8] {
        let counted = cook("counted", domains);
        assert_eq!(volume::find(&counted, "density").unwrap().values.as_slice(), &[2.0]);
        assert_eq!(volume::find(&counted, "twice").unwrap().values.as_slice(), &[4.0]);
        let inside = cook("inside", domains);
        let d = &volume::find(&inside, "density").unwrap().values;
        let o = &volume::find(&inside, "outside").unwrap().values;
        assert!(d.iter().any(|&x| x == 1.0) && d.iter().zip(o.iter()).all(|(a, b)| (*a == 0.0 || *a == 1.0) && a + b == 1.0));
    }
}

// Operators passed bare as functions ((map + a b)) have no packed helper: the multigrid and ink mass
// repair paths fell back to the budgeted interpreter, which a 12x16x12 sketch plume exceeded.
fn assert_tier_b_solver_step_lowers_to_kernels(solver: &str, advection: &str, options: &str) {
    let source = format!(r#"(workspace tier_b
      (defn box :context value [(k : float)]
        (let* [s (volume_shape [3 3 3] [0 0 0] [1 1 1])]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
           :velocity (exact (grid_map s (fn [(p : vec3)] [(* k (- p.y 0.5)) (* k p.x) 0.0])))
           :density (exact (grid_map s (fn [(p : vec3)] (* k p.y))))
           :temperature (exact (grid_map s (fn [(p : vec3)] (* k p.x))))
           :dye (exact (grid_map s (fn [(p : vec3)] [(* k p.x) p.y 0.0])))}}))
      (graph g :context sop
        (sop/{solver}_solve (sop/volume_pack (box 1.0)) (sop/volume_pack (box 0.5)) :dt 0.05 :sweeps 2 :tier_b true  :advection "{advection}" {options})))"#);
    flow_ir::fallback::reset();
    cook_volume(1, &lisp_sop::workspace_node(&[], &source));
    let interpreted: Vec<_> = flow_ir::fallback::seen().into_iter().filter(|(site, _, _)| site.contains("_solve")).collect();
    assert!(interpreted.is_empty(), "{solver}: {interpreted:?}");
}

#[test]
fn tier_b_smoke_linear_step_lowers_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels("smoke", "linear", "");
}

#[test]
fn tier_b_smoke_cubic_step_lowers_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels("smoke", "cubic", "");
}

#[test]
fn tier_b_ink_linear_step_lowers_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels("ink", "linear", "");
}

#[test]
fn tier_b_ink_cubic_step_lowers_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels("ink", "cubic", "");
}

#[test]
fn tier_b_smoke_outlet_and_turbulence_lower_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels(
        "smoke", "linear", ":open_top true :cooling 0.8 :dissipation 0.35 :turbulence 9.0 :turbulence_scale 0.28",
    );
}

#[test]
fn tier_b_ink_limited_dye_and_confinement_lower_to_kernels() {
    assert_tier_b_solver_step_lowers_to_kernels("ink", "linear", ":confinement 16.0 :dye_advection \"limited\"");
}

#[test]
fn ink_particle_sheet_conserves_each_parent_dye() {
    let source = r#"(workspace ink_sheet
      (graph ink :context sop
        (let* [shape (volume_shape [2 1 1] [0 0 0] [2 1 1])
               dye (exact (map (fn [(i : int)]
                        (if (int/eq i 0) [1 2 4] [3 1 2])) (array/range 2 :type int)))
               positions (exact (map (fn [(i : int)]
                              (if (int/eq i 0) [0.25 0.25 0.25] [1.75 0.75 0.75]))
                            (array/range 2 :type int)))
               state_volume (sop/volume_pack (assoc (assoc (assoc shape :dye dye)
                              :position positions) :mass (array/vec3 2 [2 5 1])))]
          (sop/ink_particle_sheet state_volume :nx 4 :size [2 1 1] :detail 0.25 :gain GAIN))))"#;
    let mut previous_response = 0.0;
    for gain in ["1.0", "2.0", "3.0"] {
        let node = lisp_sop::workspace_node(&[], &source.replace("GAIN", gain));
        let sequential = cook_volume(1, &node);
        let parallel = cook_volume(8, &node);
        let values = &volume::find(&sequential, "dye").unwrap().values;
        assert_eq!(values, &volume::find(&parallel, "dye").unwrap().values);
        let mut totals = [[0.0; 3]; 2];
        for (i, dye) in values.chunks_exact(3).enumerate() {
            assert!(dye.iter().all(|&channel| channel >= 0.0));
            for (total, &channel) in totals[(i % 4) / 2].iter_mut().zip(dye) {
                *total += channel;
            }
        }
        for (actual, expected) in totals.into_iter().zip([[8., 16., 32.], [24., 8., 16.]]) {
            assert!(actual.into_iter().zip(expected).all(|(a, b)| (a - b).abs() < 1e-12));
        }
        let response = (values[0] - values[3]).abs();
        assert!(response > previous_response, "gain {gain} must increase within-cell detail");
        previous_response = response;
    }

    let pure = lisp_sop::workspace_node(&[], &source.replace("GAIN", "1.0 :pure true"));
    let volume = cook_volume(8, &pure);
    let dye = &volume::find(&volume, "dye").unwrap().values;
    let mut total = [0.0; 3];
    for cell in dye.chunks_exact(3) {
        for (sum, &channel) in total.iter_mut().zip(cell) {
            *sum += channel;
        }
    }
    assert_eq!(total, [32.0, 80.0, 16.0]);
    assert!(dye.chunks_exact(3).filter(|cell| cell[0] > 0.0).count() > 2);
}

#[test]
fn ink_particles_preserve_three_dyes_and_repeat_seeded_steps() {
    let node = lisp_sop::workspace_node(&[], r#"(workspace particles
      (graph ink :context sop
        (let* [shape (volume_shape [1 1 1] [0 0 0] [1 1 1])
               flow (sop/volume_pack (assoc shape :velocity (array/vec3 1 [0.125 0 0])))
               rate (sop/volume_pack (assoc shape :dye (array/vec3 1 [1 2 4])))
               particles (sop/ink_particles flow rate :dt 0.125 :emit 16 :history 2 :seed 5)]
          (sop/ink_particle_volume particles :origin [0 0 0] :size [2 2 2] :resolution [16 8 8]))))"#);
    let run = |domains| {
        let mut session = new_session(8, 1 << 20);
        let mut frames = Vec::new();
        for frame in 0..3 {
            let ctx = sop::context::create(sop::context::Options {
                domains: Some(domains), grain: Some(1), frame: Some(frame), ..Default::default()
            }).unwrap();
            let cooked = sop::session::cook(&mut session, None, &ctx, &node)
                .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
            let v = payload::volume(&cooked.payload).unwrap();
            let dye = volume::find(&v, "dye").unwrap().values.clone();
            let density = volume::find(&v, "density").unwrap().values.clone();
            let mut integrated = [0.0; 3];
            for (dyes, &rho) in dye.chunks_exact(3).zip(density.iter()) {
                assert_eq!(rho, dyes.iter().sum::<f64>());
                for (total, &d) in integrated.iter_mut().zip(dyes) {
                    *total += d / 128.0;
                }
            }
            let births = if frame == 0 { 1.0 } else { 2.0 };
            assert_eq!(integrated, [0.125, 0.25, 0.5].map(|d| d * births));
            frames.push(dye);
        }
        sop::session::close(&mut session);
        assert_ne!(frames[1], frames[2]);
        frames
    };
    assert_eq!(run(1), run(8));
}

#[test]
fn refined_ink_node_projects_and_cooks_both_output_grids() {
    let source = r#"(workspace refined_ink
      (defn seed_flow :context value []
        (let* [s (volume_shape [1 1 1] [0 0 0] [1 1 1])]
          (assoc s :velocity (array/vec3 1 [0 0 0]))))
      (defn seed_dye :context value [(amount : float)]
        (let* [s (volume_shape [2 2 2] [0 0 0] [1 1 1])]
          (assoc s :dye (array/vec3 8 [amount 0.0 0.0]))))
      (graph dye :context sop
        (sop/ink_solve_refined (sop/volume_pack (seed_flow)) (sop/volume_pack (seed_dye 2.0))
          (sop/volume_pack (seed_flow)) (sop/volume_pack (seed_dye 4.0))
          :dt 0.25 :sweeps 2 :dye_advection "limited" :confinement 1.0 :viscosity 0.005
          :density_threshold 2.5 :density_transition 2.0 :flow_cycle 0.25
          :detail_strength 0.35 :detail_scale 3.0 :detail_seed 7))
      (graph flow :context sop
        (sop/ink_solve_refined (sop/volume_pack (seed_flow)) (sop/volume_pack (seed_dye 2.0))
          (sop/volume_pack (seed_flow)) (sop/volume_pack (seed_dye 4.0))
          :dt 0.25 :sweeps 2 :show_velocity true)))"#;
    let lowered = crate::lower::workspace(None, Vec::new(), crate::lower::Options::default(), &parse(source))
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    for graph in &lowered.graphs {
        let node = sop::edit_graph::compile_node(&graph.network.geometry, graph.root.unwrap()).unwrap();
        for domains in [1, 8] {
            let mut session = new_session(8, 1 << 20);
            for (frame, epoch, density) in [(0, 0, 3.0), (1, 0, 4.0), (1, 0, 4.0), (0, 1, 3.0)] {
                let ctx = sop::context::create(sop::context::Options {
                    domains: Some(domains), frame: Some(frame), state_epoch: Some(epoch),
                    ..Default::default()
                }).unwrap();
                let result = sop::session::cook(&mut session, None, &ctx, &node)
                    .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
                let output = payload::volume(&result.payload).unwrap();
                if graph.name == "flow" {
                    assert_eq!(volume::find(&output, "velocity").unwrap().values.as_slice(), &[0.0; 3]);
                } else {
                    let u = (density - 2.5) / 2.0;
                    assert_eq!(volume::find(&output, "density").unwrap().values.as_slice(), &[u * u * (3.0 - 2.0 * u); 8]);
                    assert!(volume::find(&output, "dye").unwrap().values.chunks_exact(3).all(|d| d == [density, 0.0, 0.0]));
                    assert_eq!(volume::find(&output, "flow_map").unwrap().values.as_slice(), &[0.0; 24]);
                }
            }
            sop::session::close(&mut session);
        }
    }
}

#[test]
fn refined_ink_detail_keeps_closed_faces_and_zero_divergence() {
    let source = r#"(workspace detail_flux
      (graph detail :context sop
        (let* [v (volume_shape [4 4 4] [0 0 0] [1 2 3])
               d (volume_shape [8 8 8] [0 0 0] [1 2 3])
               base (array/vec3 64 [0.0 0.0 0.0])
               spin (exact (grid_map v (fn [(p : vec3)] (+ 0.2 (* p.x p.y)))))
               flux (fn [(strength : float) (seed : int)]
                      (ink_refine_flux_with_detail v d base spin {:strength strength :scale 4.0 :seed seed}))
               a (flux 0.5 31)
               b (flux 0.5 32)
               off (flux 0.0 31)]
          (sop/volume_pack (exact (assoc (assoc (assoc (assoc d :a a) :b b) :off off)
                                  :divergence (fluid_divergence d a)))))))"#;
    let node = lisp_sop::workspace_node(&[], source);
    let output = cook_volume(1, &node);
    let parallel = cook_volume(8, &node);
    let values = |output: &volume::T, key| volume::find(output, key).unwrap().values.clone();
    let a = values(&output, "a");
    assert_eq!(a, values(&parallel, "a"));
    assert_ne!(a, values(&output, "b"));
    assert!(a.iter().any(|&v| v.abs() > 1e-3));
    assert!(values(&output, "off").iter().all(|&v| v == 0.0));
    assert!(values(&output, "divergence").iter().all(|&v| v.abs() < 1e-12));
    for (i, face) in a.chunks_exact(3).enumerate() {
        for (axis, coordinate) in [i % 8, i / 8 % 8, i / 64].into_iter().enumerate() {
            if coordinate == 7 {
                assert_eq!(face[axis], 0.0);
            }
        }
    }
}
