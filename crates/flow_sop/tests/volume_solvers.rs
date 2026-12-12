use flow_sop::lisp_sop::workspace_node_result;
use rdk_core::packed::float3;
use sop::{context, payload, session};

// The solver sources (crates/flow_sop/solvers) are in the embedded node library.

fn probe_node(body: &str) -> sop::node::T {
    let source = format!(
        "(workspace solver_probe
           (defnode sop/solver_probe [(scale : float 1.0)]
             (sop/mesh :points (exact {body}) :vertex_points (array/int 0)
               :primitive_offsets (array/int 1 0) :kinds (array/int 0 0)))
           (graph probe :context sop (sop/solver_probe)))"
    );
    workspace_node_result(&[], &source).expect("check and lower solver workspace")
}

fn probe_at(domains: i64, body: &str) -> Vec<(f64, f64, f64)> {
    cook_probe(&probe_node(body), domains)
}

fn cook_probe(root: &sop::node::T, domains: i64) -> Vec<(f64, f64, f64)> {
    let cook = |domains| {
        let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
        let context = context::create(context::Options {
            domains: Some(domains),
            grain: Some(64),
            ..Default::default()
        })
        .unwrap();
        let output = session::cook(&mut session, None, &context, root)
            .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let geometry = payload::geometry(&output.payload).unwrap();
        let p = rdk_core::geometry::positions(&geometry);
        let result: Vec<_> = (0..float3::length(p))
            .map(|i| float3::get(p, i).unwrap())
            .collect();
        session::close(&mut session);
        result
    };
    cook(domains)
}

fn probe(body: &str) -> Vec<(f64, f64, f64)> {
    let root = probe_node(body);
    let one = cook_probe(&root, 1);
    let bits = |rows: &[(f64, f64, f64)]| {
        rows.iter()
            .map(|&(x, y, z)| (x.to_bits(), y.to_bits(), z.to_bits()))
            .collect::<Vec<_>>()
    };
    assert_eq!(bits(&one), bits(&cook_probe(&root, 8)));
    one
}

#[test]
fn red_black_projects_a_rectangular_box_with_a_solid_wall() {
    let rows = probe(
        "(let* [s (volume_shape [7 5 4] [0 0 0] [2 3 4])
       solid (grid_map s (fn [(p : vec3)] (if (and (> p.x 0.85) (< p.x 1.15)) 1.0 0.0)))
       faces (fluid_faces s solid)
       velocity (grid_map s (fn [(p : vec3)] (* scale [(* p.x p.y) (* p.y p.z) (- p.x p.z)])))
       flux (fluid_at_faces s velocity faces)
       projected (fluid_project s faces flux 240)
       before (fluid_divergence s flux) after (fluid_divergence s projected)]
      (fluid_map_cells s (fn [(i : int)]
        [(abs (array/nth before i)) (abs (array/nth after i))
         (length (* (array/nth projected i) (- [1 1 1] (array/nth faces i))))])))",
    );
    let mean = |i| {
        rows.iter()
            .map(|&(a, b, _)| if i == 0 { a } else { b })
            .sum::<f64>()
            / rows.len() as f64
    };
    assert!(
        mean(0) > 1.0 && mean(1) < 0.01,
        "divergence {} -> {}",
        mean(0),
        mean(1)
    );
    assert!(rows.iter().all(|&(_, _, leak)| leak == 0.0));
}

fn assert_smoke_outlet(tier_b: bool) {
    let rows = probe(&format!(
        "(let* [s (volume_shape [2 6 2] [0 0 0] [1 1.5 1]) n (grid_count s)
                solid (array/float n 0.0)
                column (fn [(p : vec3)] (if (< (length [(- p.x 0.25) 0 (- p.z 0.25)]) 0.3) 1.0 0.0))
                density (grid_map s (fn [(p : vec3)] (if (> p.y 1.25) (column p) 0.0)))
                velocity (grid_map s (fn [(p : vec3)] [0 (* scale (column p)) 0]))
                faces (fluid_faces_boundary s solid true)
                flux (fluid_at_faces s velocity faces)
                rhs (fluid_divergence s flux)
                pressure (fluid_step_pressure_boundary s false faces rhs 256 {tier_b} true)
                projected (fluid_subtract_pressure_boundary s faces flux pressure true)
                centred (fluid_project_centres_with_mask_boundary s faces velocity pressure false true)
                divergence (fluid_divergence s projected)
                advanced (fluid_transport_finish_boundary float fluid_sample_float 0.0
                           s density centred solid false 0.5 {tier_b} false true
                           (fn [(c : int) (d : float)] d))]
           (fluid_map_cells s (fn [(c : int)]
             [(array/nth density c) (array/nth advanced c) (abs (array/nth divergence c))])))"
    ));
    let (before, after, divergence) =
        rows.iter().fold((0., 0., 0.), |(a, b, d), &(x, y, z)| {
            (a + x, b + y, d + z)
        });
    assert!(before > 0.0 && after < before * 0.75, "mass {before} -> {after}");
    let mean = divergence / rows.len() as f64;
    assert!(mean < 0.01, "mean divergence {mean}");
}

#[test]
fn smoke_outlet_lets_a_rising_puff_escape_red_black() {
    assert_smoke_outlet(false);
}

#[test]
fn smoke_outlet_lets_a_rising_puff_escape_multigrid() {
    assert_smoke_outlet(true);
}

#[test]
fn multigrid_open_top_reaches_the_divergence_bound_at_small_grid() {
    // 16x24x16 (3 coarsening levels -> 2x3x2) with both an open-top outflow velocity field
    // (nonzero vertical flux out the top) and a multi-mode manufactured RHS.
    let rows = probe(
        "(let* [s (volume_shape [16 24 16] [0 0 0] [1.0 1.5 1.0]) n (grid_count s)
                solid (array/float n 0.0)
                faces (fluid_faces_boundary s solid true)
                velocity (grid_map s (fn [(p : vec3)]
                  (let* [dx (- p.x 0.5) dz (- p.z 0.5)
                         r2 (* 6.0 (+ (* dx dx) (* dz dz)))
                         jet (* scale (exp (- 0.0 r2)))]
                    [(* 0.4 (* (sin (* 6.283185307179586 p.y)) (* dx jet)))
                     (* jet (+ 0.5 (* 1.5 (sin (* 1.5707963267948966 (/ p.y 1.5))))))
                     (* 0.4 (* (cos (* 4.1887902047863905 p.y)) (* dz jet)))])))
                flux (fluid_at_faces s velocity faces)
                rhs (fluid_velocity_divergence_with_mask_boundary s velocity faces false true)
                p (fluid_box_project_pressure_boundary s faces rhs true)
                projected (fluid_subtract_pressure_boundary s faces flux p true)
                div (fluid_divergence s projected)
                centred (fluid_project_centres_with_mask_boundary s faces velocity p false true)
                expected (fluid_at_centres s projected)]
           (fluid_map_cells s (fn [(c : int)]
             (let* [r (fluid_residual_cell_boundary s faces rhs p c true)
                    d (array/nth div c)
                    a (array/nth centred c) b (array/nth expected c)
                    cmatch (+ (abs (- a.x b.x)) (+ (abs (- a.y b.y)) (abs (- a.z b.z))))]
               [(abs d) (abs (- d r)) cmatch]))))",
    );
    let (nx, ny, nz) = (16usize, 24usize, 16usize);
    let mean = rows.iter().map(|&(d, _, _)| d).sum::<f64>() / rows.len() as f64;
    let mut top_sum = 0.0;
    let mut top_count = 0usize;
    for z in 0..nz {
        for y in (ny - 2)..ny {
            for x in 0..nx {
                top_sum += rows[x + nx * (y + ny * z)].0;
                top_count += 1;
            }
        }
    }
    let top_mean = top_sum / top_count as f64;
    let max_res_err = rows.iter().map(|&(_, e, _)| e).fold(0.0, f64::max);
    let max_centre_err = rows.iter().map(|&(_, _, c)| c).fold(0.0, f64::max);
    println!("16x24x16 open-top CPU: mean |div|={mean:.6}, top2 |div|={top_mean:.6}, max |div-res|={max_res_err:.3e}, max centre err={max_centre_err:.3e}");
    assert!(max_res_err < 1e-11, "divergence vs residual mismatch {max_res_err}");
    assert_eq!(max_centre_err, 0.0, "fused centre projection differs from face average: {max_centre_err}");
    assert!(mean < 0.01, "16x24x16 open-top mean absolute divergence {mean}");
    assert!(top_mean < 0.01, "16x24x16 open-top near-outlet divergence {top_mean}");
}

#[test]
fn red_black_open_top_projects_a_masked_box_with_consistent_face_dirichlet() {
    let rows = probe(
        "(let* [s (volume_shape [6 5 4] [0 0 0] [1.2 1.0 0.8]) n (grid_count s)
                solid (grid_map s (fn [(p : vec3)] (if (and (< p.y 0.4) (and (> p.x 0.4) (< p.x 0.8))) 1.0 0.0)))
                faces (fluid_faces_boundary s solid true)
                velocity (grid_map s (fn [(p : vec3)]
                  [(* 0.3 (* scale (- p.x 0.6))) (* scale (+ 0.5 p.y)) (* 0.2 (- p.z 0.4))]))
                flux (fluid_at_faces s velocity faces)
                rhs (fluid_divergence s flux)
                p (fluid_step_pressure_boundary s true faces rhs 320 false true)
                projected (fluid_subtract_pressure_boundary s faces flux p true)
                div (fluid_divergence s projected)
                centred (fluid_project_centres_with_mask_boundary s faces velocity p true true)
                expected (fluid_at_centres s projected)]
           (fluid_map_cells s (fn [(c : int)]
             (let* [r (fluid_residual_cell_boundary s faces rhs p c true)
                    d (array/nth div c)
                    a (array/nth centred c) b (array/nth expected c)
                    cmatch (+ (abs (- a.x b.x)) (+ (abs (- a.y b.y)) (abs (- a.z b.z))))]
               [(abs d) (abs (- d r)) cmatch]))))",
    );
    let mean = rows.iter().map(|&(d, _, _)| d).sum::<f64>() / rows.len() as f64;
    let max_res_err = rows.iter().map(|&(_, e, _)| e).fold(0.0, f64::max);
    let max_centre_err = rows.iter().map(|&(_, _, c)| c).fold(0.0, f64::max);
    assert!(max_res_err < 1e-11, "masked open-top divergence vs residual {max_res_err}");
    assert_eq!(max_centre_err, 0.0, "masked open-top centre mismatch {max_centre_err}");
    assert!(mean < 0.01, "masked open-top mean absolute divergence {mean}");
}

#[test]
fn smoke_decay_is_exponential_in_elapsed_time() {
    let rows = probe(
        "(let* [s (volume_shape [2 2 2] [0 0 0] [1 1 1]) n (grid_count s)
                scalar (array/float n scale) zero (array/float n 0.0)
                velocity (array/vec3 n [0 0 0])
                seed (assoc (assoc (assoc s :velocity velocity) :temperature scalar) :density scalar)
                source {:velocity velocity :density zero :temperature zero}
                step (fn [v (dt : float)]
                       (smoke_solve_step v source zero dt 0.0 0.0 2 false false false 2.0 1.0 0.0 1.0 0.0))
                whole (step seed 0.5) halves (step (step seed 0.25) 0.25)]
           (fluid_map_cells s (fn [(c : int)]
             [(array/nth whole.density c) (array/nth whole.temperature c)
              (+ (abs (- (array/nth whole.density c) (array/nth halves.density c)))
                 (abs (- (array/nth whole.temperature c) (array/nth halves.temperature c))))])))",
    );
    for (density, temperature, difference) in rows {
        assert!((density - (-0.5_f64).exp()).abs() < 1e-12);
        assert!((temperature - (-1.0_f64).exp()).abs() < 1e-12);
        assert!(difference < 1e-12);
    }
}

#[test]
fn smoke_turbulence_evolves_and_is_zero_in_empty_air() {
    let rows = probe(
        "(let* [s (volume_shape [8 4 4] [0 0 0] [2 1 1])]
           (grid_map s (fn [(p : vec3)]
             (let* [a (smoke_turbulence p 0.3 0.0 scale)
                    b (smoke_turbulence p 0.3 0.1 scale)
                    empty (smoke_turbulence p 0.3 0.1 0.0)]
               [(length a) (length (- a b)) (length empty)]))))",
    );
    assert!(rows.iter().any(|&(a, _, _)| a > 0.1));
    assert!(rows.iter().any(|&(_, change, _)| change > 0.1));
    assert!(rows.iter().all(|&(_, _, empty)| empty == 0.0));
}

#[test]
fn closed_box_retains_each_dye_channel_under_buoyancy() {
    let rows = probe(
        "(let* [s (volume_shape [5 5 3] [0 0 0] [1 1 1]) n (grid_count s)
       dye (grid_map s (fn [(p : vec3)] (if (> p.y 0.6) [p.x p.y p.z] [0 0 0])))
       zero (array/vec3 n [0 0 0]) solid (array/float n 0.0)
       seed (assoc (assoc s :velocity zero) :dye dye)
       step (ink_solve seed {:velocity zero :dye zero} solid 0.12 (* scale 5.0) 40 false)]
      (fluid_map_cells s (fn [(i : int)]
        (- (array/nth step.dye i) (array/nth dye i)))))",
    );
    let mass_error = rows
        .iter()
        .fold([0.0; 3], |a, &(x, y, z)| [a[0] + x, a[1] + y, a[2] + z]);
    assert!(
        mass_error.iter().all(|m| m.abs() < 1e-10),
        "mass error {mass_error:?}"
    );
    assert!(
        rows.iter().any(|&(x, _, _)| x.abs() > 0.01),
        "dye did not move"
    );
}

#[test]
fn limited_ink_flux_keeps_each_channel_positive_and_conservative() {
    let rows = probe("(let* [s (volume_shape [12 2 3] [0 0 0] [12 2 3]) n (grid_count s)
                   pulse (grid_map s (fn [(p : vec3)]
                           (let* [q (* scale (max 0.0 (- 1.0 (* 0.35 (abs (- p.x 5.0))))))]
                             [q (* 0.5 q) (* q q)])))
                   faces (fluid_faces s (array/float n 0.0))
                   velocity (array/vec3 n [0.8 0.0 0.0])
                   flux (fluid_at_faces s velocity faces)
                   donor (ink_transport s pulse flux 0.8)
                   limited (ink_transport_limited s pulse flux 0.8)]
              (map (fn [(i : int)]
                (if (< i n)
                  (- (array/nth pulse i) (array/nth limited i))
                  (let* [c (int/sub i n) a (array/nth donor c) b (array/nth limited c)]
                    [(dot a a) (dot b b) (min b.x (min b.y b.z))])))
                (array/range (int/mul n 2) :type int)))");
    let (delta, quality) = rows.split_at(rows.len() / 2);
    let mass = delta.iter().fold([0.0; 3], |a, &(x, y, z)| {
        [a[0] + x, a[1] + y, a[2] + z]
    });
    assert!(mass.iter().all(|m| m.abs() < 1e-12), "mass error {mass:?}");
    let (donor, limited) = quality
        .iter()
        .fold((0., 0.), |(a, b), &(x, y, _)| (a + x, b + y));
    assert!(limited > donor, "dye variance {donor} -> {limited}");
    assert!(quality.iter().all(|&(_, _, q)| q >= -1e-14));
}

#[test]
fn limited_ink_rk2_transports_a_mixed_xy_gradient() {
    let rows = probe(
        "(let* [s (volume_shape [10 10 1] [0 0 0] [10 10 1]) n (grid_count s)
                seed (grid_map s (fn [(p : vec3)] (* (* scale (* p.x p.y)) [1 2 3])))
                faces (fluid_faces s (array/float n 0.0))
                velocity (array/vec3 n [0.2 -0.3 0.0])
                flux (fluid_at_faces s velocity faces)
                dye (ink_transport_limited s seed flux 1.0)]
          (array/vec3 1 (array/nth dye (grid_index s 5 5 0))))",
    );
    let (a, b, c) = rows[0];
    let expected = (5.5 - 0.2) * (5.5 + 0.3);
    assert!((a - expected).abs() < 1e-12 && (b - 2.0 * expected).abs() < 1e-12
        && (c - 3.0 * expected).abs() < 1e-12, "dye {rows:?}");
}

#[test]
fn ink_donor_caps_preserve_mass_at_a_courant_number_above_one_half() {
    // At a total Courant number of 1.8 this takes two 0.9 substeps. The dye
    // ramp permits a reconstructed face value beyond the donor's cap.
    let rows = probe(
        "(let* [s (volume_shape [12 2 3] [0 0 0] [12 2 3]) n (grid_count s)
                seed (grid_map s (fn [(p : vec3)]
                        (let* [q (* scale (max 0.0 (- 1.0 (* 0.9 (abs (- p.x 5.25))))))]
                          [q (* 0.5 q) (* q q)])))
                faces (fluid_faces s (array/float n 0.0))
                velocity (array/vec3 n [1.0 0.0 0.0])
                flux (fluid_at_faces s velocity faces)
                dye (ink_transport_limited s seed flux 1.8)]
           (map (fn [(a : vec3) (b : vec3)] [(dot a [1 1 1]) (dot b [1 1 1])
                  (min b.x (min b.y b.z))]) seed dye))",
    );
    let (before, after) = rows.iter().fold((0., 0.), |(a, b), &(x, y, _)| (a + x, b + y));
    assert!((before - after).abs() < 1e-12, "mass {before} -> {after}");
    assert!(rows.iter().all(|&(_, _, q)| q >= -1e-14));
}

#[test]
fn one_vcycle_beats_forty_jacobi_sweeps_on_a_low_frequency_mode() {
    let rows = probe(
        "(let* [s (volume_shape [16 4 4] [0 0 0] [16 4 4]) n (grid_count s)
         faces (fluid_faces s (array/float n 0.0))
         rhs (grid_map s (fn [(p : vec3)] (* scale (cos (* p.x 0.19634954084936207)))))
         jacobi (fluid_jacobi s faces rhs (array/float n 0.0) 40)
         multigrid (fluid_vcycle s faces rhs)
         a (fluid_residual s faces rhs jacobi) b (fluid_residual s faces rhs multigrid)]
      (fluid_map_cells s (fn [(i : int)] [(array/nth a i) (array/nth b i) 0.0])))",
    );
    let (a, b) = rows
        .iter()
        .fold((0.0, 0.0), |(a, b), &(x, y, _)| (a + x * x, b + y * y));
    assert!(b < a, "sum of squared residuals: V-cycle {b}, Jacobi {a}");
}

#[test]
fn adaptive_multigrid_cycle_improves_on_the_fixed_jacobi_cycle() {
    let rows = probe(
        "(let* [s (volume_shape [32 4 4] [0 0 0] [32 4 4])
                m (volume_shape [16 2 2] s.origin s.size)
                c (volume_shape [8 1 1] s.origin s.size)
                zeros (fn [shape] (array/float (grid_count shape) 0.0))
                faces (fluid_faces s (zeros s))
                mf (fluid_faces m (zeros m)) cf (fluid_faces c (zeros c))
                rhs (grid_map s (fn [(p : vec3)] (* scale (cos (* p.x 0.09817477042468103)))))
                pre (fluid_jacobi s faces rhs (zeros s) 3)
                mr (fluid_transfer s m (fluid_residual s faces rhs pre))
                mp (fluid_jacobi m mf mr (zeros m) 3)
                cr (fluid_transfer m c (fluid_residual m mf mr mp))
                cp (fluid_jacobi c cf cr (zeros c) 40)
                prolong (fn [fine coarse (p : (array float)) (correction : (array float))]
                          (map (fn [(a : float) (b : float)] (+ a b)) p (fluid_transfer coarse fine correction)))
                mid (fluid_jacobi m mf mr (prolong m c mp cp) 3)
                old (fluid_jacobi s faces rhs (prolong s m pre mid) 3)
                new (fluid_vcycle s faces rhs)
                a (fluid_residual s faces rhs old) b (fluid_residual s faces rhs new)]
          (fluid_map_cells s (fn [(i : int)] [(array/nth a i) (array/nth b i) 0.0])))",
    );
    let (old, new) = rows.iter().fold((0.0, 0.0), |(a, b), &(x, y, _)| {
        (a + x * x, b + y * y)
    });
    assert!(new < old, "sum of squared residuals: adaptive {new}, fixed {old}");
}

#[test]
fn adaptive_cycle_accepts_frame_dependent_pressure_inputs() {
    let root = probe_node(
        "(let* [s (volume_shape [8 2 1] [0 0 0] [8 2 1])
                n (grid_count s)
                faces (fluid_faces s (array/float n 0.0))
                gain (+ scale (sop/context_frame))
                rhs (grid_map s (fn [(p : vec3)] (* gain (- p.x 4.0))))
                pressure (fluid_vcycle s faces rhs)]
          (array/vec3 1 [(array/nth pressure 0) 0.0 0.0]))",
    );
    let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
    let mut sample = |frame| {
        let ctx = context::create(context::Options {
            frame: Some(frame),
            domains: Some(1),
            ..Default::default()
        }).unwrap();
        let result = session::cook(&mut session, None, &ctx, &root)
            .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let geometry = payload::geometry(&result.payload).unwrap();
        float3::get(rdk_core::geometry::positions(&geometry), 0).unwrap().0
    };
    let first = sample(0);
    assert_ne!(first, 0.0);
    assert_eq!(sample(1), 2.0 * first);
    session::close(&mut session);
}

#[test]
fn solver_linear_samples_match_public_boundary_behavior() {
    let rows = probe(
        "(let* [s (volume_shape [3 2 2] [0 0 0] [3 2 2])
                g (grid_map s (fn [(p : vec3)] (* scale (+ p.x (* p.y p.z)))))
                positions (array/vec3 1 [1.25 -1.0 4.0])
                invalid (volume_sample s g [1.0 0.0 Infinity])]
           (map (fn [(p : vec3)]
                  [(fluid_sample_float s g p) (volume_sample s g p)
                   (if (= invalid invalid) 0.0 1.0)]) positions))",
    );
    let (a, b, invalid) = rows[0];
    assert_eq!(a.to_bits(), b.to_bits());
    assert_eq!(invalid, 1.0);
}

#[test]
fn multigrid_reduces_closed_box_face_divergence_below_the_bound() {
    let rows = probe(
        "(let* [s (volume_shape [16 4 4] [0 0 0] [16 4 4])
                solid (array/float (grid_count s) 0.0)
                faces (fluid_faces s solid)
                velocity (grid_map s (fn [(p : vec3)] [(* scale (sin (* p.x 0.19634954084936207))) 0.0 0.0]))
                flux (fluid_at_faces s velocity faces)
                before (fluid_divergence s flux)
                after (fluid_divergence s (fluid_project_step s false faces flux 40 true))]
           (map (fn [(a : float) (b : float)] [(abs a) (abs b) 0.0]) before after))",
    );
    let (before, after) = rows.iter().fold((0.0, 0.0), |(a, b), &(x, y, _)| (a + x, b + y));
    let before = before / rows.len() as f64;
    let after = after / rows.len() as f64;
    assert!(before > 0.05 && after < 0.01, "mean absolute divergence {before} -> {after}");
}

#[test]
fn closed_box_projection_preserves_ink_reflections() {
    let rows = probe(
        "(let* [s (volume_shape [12 8 8] [-6 -4 -4] [12 8 8])
                solid (array/float (grid_count s) 0.0)
                faces (fluid_faces s solid)
                velocity (grid_map s (fn [(p : vec3)]
                           [0.0 (* scale (max 0.0 (- 1.0 (* 0.2 (length (- p [0 1 0])))))) 0.0]))
                flux (fluid_at_faces s velocity faces)
                projected (fluid_project_step s false faces flux 8 true)
                centres (fluid_at_centres s projected)]
          (fluid_map_cells s (fn [(i : int)]
            (let* [x (int/mod i s.nx) row (int/div i s.nx)
                   y (int/mod row s.ny) z (int/div row s.ny)
                   a (array/nth centres i)
                   b (array/nth centres (grid_index s (int/sub 11 x) y z))
                   c (array/nth centres (grid_index s x y (int/sub 7 z)))]
              [(length (- a (* b [-1 1 1]))) (length (- a (* c [1 1 -1]))) (length a)]))))",
    );
    let (error, speed) = rows.iter().fold((0.0f64, 0.0f64), |(error, speed), &(x, z, v)| {
        (error.max(x).max(z), speed.max(v))
    });
    println!("peak reflected velocity error {error:e}, peak speed {speed:e}");
    assert!(speed > 0.1 && error < 1e-10, "peak reflected velocity error {error:e}, peak speed {speed:e}");
}

#[test]
fn fused_centred_projection_matches_projected_faces() {
    let rows = probe(
        "(let* [s (volume_shape [5 3 2] [0 0 0] [2 3 4])
                solid (grid_map s (fn [(p : vec3)] (if (> p.x 1.4) 1.0 0.0)))
                faces (fluid_faces s solid)
                velocity (grid_map s (fn [(p : vec3)] [(* scale (* p.x p.y)) p.z (- p.x p.z)]))
                flux (fluid_at_faces s velocity faces)
                p (grid_map s (fn [(pos : vec3)] (* pos.x (* pos.y pos.z))))
                expected (fluid_at_centres s (fluid_subtract_pressure s faces flux p))
                fused (fluid_project_centres s faces velocity p)
                divergence (fluid_velocity_divergence s velocity faces)
                reference (fluid_divergence s flux)]
           (map (fn [(i : int)]
                  (let* [cell (int/div i 4) axis (int/mod i 4)
                         a (array/nth fused cell) b (array/nth expected cell)]
                    (case axis
                      0 [a.x b.x 0.0]
                      1 [a.y b.y 0.0]
                      2 [a.z b.z 0.0]
                      :else [(array/nth divergence cell) (array/nth reference cell) 0.0])))
                (array/range (int/mul 4 (grid_count s)) :type int)))",
    );
    assert!(rows.iter().all(|&(actual, expected, _)| actual.to_bits() == expected.to_bits()));
}

#[test]
fn smoke_emits_and_maccormack_clamps_a_translated_step() {
    let rows = probe(
        "(let* [s (volume_shape [8 4 4] [0 0 0] [1 1 1]) n (grid_count s)
         q (grid_map s (fn [(p : vec3)] (if (> p.x 0.5) 1.0 0.0)))
         wind (array/vec3 n [(* scale 0.5) 0 0]) zero (array/float n 0.0)
         seed (assoc (assoc (assoc s :density zero) :temperature zero) :velocity wind)
         emitted (smoke_solve seed {:velocity wind :density q :temperature q} zero 0.1 0.2 0.1 16 true)
         adv (fluid_advect s q wind zero false 0.1 true)]
      (fluid_map_cells s (fn [(i : int)]
        [(array/nth adv i) (array/nth emitted.density i) (array/nth q i)])))",
    );
    for (advected, density, source) in &rows {
        assert!((0.0..=1.0).contains(advected));
        assert_eq!(*density, 0.1 * source);
    }
    assert!(rows.iter().any(|&(advected, _, source)| advected != source));
}

#[test]
fn long_backtraces_stop_at_a_thin_wall_even_with_a_fluid_endpoint() {
    let rows = probe(
        "(let* [s (volume_shape [8 4 2] [0 0 0] [8 4 2]) n (grid_count s)
         wall (grid_map s (fn [(p : vec3)] (if (and (> p.x 3.0) (< p.x 4.0)) 1.0 0.0)))
         q (grid_map s (fn [(p : vec3)] (if (> p.x 4.0) 9.0 1.0)))
         g (map (fn [(d : float)] [d (* d 2.0) d]) q)
         wind (array/vec3 n [scale 0.125 0.0625])
         scalar (fluid_advect s q wind wall true 4.0 false)
         vector (fluid_advect_vec3 s g wind wall true 4.0 true)
         open (fluid_advect s q wind wall false 4.0 false)]
      (fluid_map_cells s (fn [(i : int)]
        (let* [v (array/nth vector i)] [(array/nth scalar i) v.y (array/nth open i)]))))",
    );
    // Cell (6, 1, 1) traces to (2.5, 1, 1.25), in fluid across the wall.
    let (scalar, vector_y, unmasked) = rows[8 * 4 + 8 + 6];
    assert_eq!((scalar, vector_y, unmasked), (9.0, 18.0, 1.0));
    // No scalar or vector result survives inside the solid column.
    assert!(
        rows.iter()
            .skip(3)
            .step_by(8)
            .all(|&(q, y, _)| q == 0.0 && y == 0.0)
    );
}

#[test]
fn fused_linear_transport_matches_the_staged_linear_correction() {
    let rows = probe(
        "(let* [s (volume_shape [8 4 2] [0 0 0] [8 4 2]) n (grid_count s)
                solid (array/float n 0.0)
                v (grid_map s (fn [(p : vec3)] [(* scale 0.35) (* 0.1 p.x) 0.0]))
                q (grid_map s (fn [(p : vec3)] (if (> p.x 4.0) [1.0 p.y 0.0] [0.0 0.0 -2.0])))
                staged (fluid_transport_staged vec3 fluid_sample_vec3 [0.0 0.0 0.0]
                          s q v solid false 0.4 true false (fn [(i : int) (a : vec3)] a))
                fused (fluid_transport vec3 fluid_sample_vec3 [0.0 0.0 0.0]
                         s q v solid false 0.4 true false)]
           (map (fn [(i : int)]
                  (let* [cell (int/div i 3) axis (int/mod i 3)
                         a (array/nth fused cell) b (array/nth staged cell)]
                    (case axis 0 [a.x b.x 0.0] 1 [a.y b.y 0.0] :else [a.z b.z 0.0])))
                (array/range (int/mul 3 n) :type int)))",
    );
    assert!(rows.iter().all(|&(actual, expected, _)| actual.to_bits() == expected.to_bits()));
}

#[test]
fn velocity_maccormack_corrects_and_limits_each_component() {
    let rows = probe(
        "(let* [s (volume_shape [8 1 1] [0 0 0] [8 1 1]) n (grid_count s)
         v (grid_map s (fn [(p : vec3)] (if (> p.x 4.0) [1 0 -2] [0 1 0])))
         wind (array/vec3 n [(* scale 0.4) 0 0]) solid (array/float n 0.0)]
      (fluid_advect_vec3 s v wind solid false 1.0 true))",
    );
    // At x = 4.5, the cubic forward sample is 0.624 and the reverse sample is 0.83584.
    let (x, y, z) = rows[4];
    assert!(
        (x - 0.70608).abs() < 1e-12 && (y - 0.29392).abs() < 1e-12 && (z + 1.41216).abs() < 1e-12
    );
    assert!(rows.iter().all(|&(x, y, z)| (0.0..=1.0).contains(&x)
        && (0.0..=1.0).contains(&y)
        && (-2.0..=0.0).contains(&z)));
}

#[test]
fn ink_viscosity_damps_shear_and_preserves_uniform_velocity() {
    let rows = probe(
        "(let* [s (volume_shape [4 1 1] [0 0 0] [4 1 1])
         velocity (grid_map s (fn [(p : vec3)] [(if (< p.x 2.0) scale (- 0.0 scale)) 0.75 0.0]))]
       (ink_diffuse_velocity s velocity 0.25))",
    );
    assert!(rows.iter().all(|&(x, y, z)| x.abs() < 1.0 && (y - 0.75).abs() < 1e-12 && z == 0.0));
    assert!(rows[0].0 > rows[1].0 && rows[1].0 > 0.0);
    assert!(rows.iter().map(|row| row.0).sum::<f64>().abs() < 1e-12);
}

#[test]
fn limited_refined_flux_preserves_divergence_and_dye_mass() {
    let rows = probe(
        "(let* [s (volume_shape [2 2 1] [0 0 0] [2 2 1])
         d (volume_shape [4 6 2] s.origin s.size)
         faces (map (fn [(i : int)]
                  (case i 0 [1 -1 0] 1 [0 1 0] 2 [-1 0 0] :else [0 0 0]))
                  (array/range 4 :type int))
         flux (ink_refine_flux s d faces)
         div (fluid_divergence d flux)
         dye (grid_map d (fn [(p : vec3)] (if (< p.x 1.0) [scale p.y p.z] [0 0 0])))
         next (ink_transport_limited d dye flux 0.4)]
       (map (fn [(i : int)]
         (let* [a (array/nth dye i) b (array/nth next i)]
           [(array/nth div i) (- b.x a.x) (min b.x (min b.y b.z))]))
         (array/range (grid_count d) :type int)))",
    );
    assert!(rows.iter().all(|&(div, _, min)| div.abs() < 1e-12 && min >= -1e-12));
    assert!(rows.iter().any(|&(_, delta, _)| delta.abs() > 0.01));
    assert!(rows.iter().map(|&(_, delta, _)| delta).sum::<f64>().abs() < 1e-12);
}

#[test]
fn refined_ink_restricts_buoyancy_and_conserves_each_channel() {
    let rows = probe(
        "(let* [s (volume_shape [2 2 1] [0 0 0] [2 2 1])
         d (volume_shape [4 6 4] s.origin s.size) n (grid_count d)
         dye (grid_map d (fn [(p : vec3)]
               [(if (> p.x 1.0) (* scale p.y) 0.0) p.z (* p.x p.y)]))
         zero (array/vec3 (grid_count s) [0 0 0])
         fine (assoc d :dye dye) flow (assoc s :velocity zero)
         coarse (array/nth (ink_restrict_dye s fine) 3)
         source {:velocity zero :dye (array/vec3 n [0 0 0])}
         step (ink_refined_solve flow fine source 0.16 2.0 24 false)
         stats (fn [(i : int)]
                 (if (< i n)
                   (- (array/nth step.volume.dye i) (array/nth dye i))
                   [(length (array/nth step.flow.velocity 1))
                    (- coarse.y 0.5)
                    (- coarse.z 2.25)]))]
       (map stats (array/range (int/add n 1) :type int)))",
    );
    let (stats, delta) = rows.split_last().unwrap();
    assert!(stats.0 > 0.01, "dye buoyancy did not drive coarse flow");
    assert!(
        stats.1.abs() < 1e-12 && stats.2.abs() < 1e-12,
        "block average {stats:?}"
    );
    assert!(
        delta.iter().any(|&(x, _, _)| x.abs() > 0.01),
        "dye did not move"
    );
    let error = delta
        .iter()
        .fold([0.0; 3], |a, &(x, y, z)| [a[0] + x, a[1] + y, a[2] + z]);
    assert!(
        error.iter().all(|v| v.abs() < 1e-10),
        "mass error {error:?}"
    );
}

#[test]
fn refined_ink_budget_and_large_grid_need_no_large_arrays() {
    let rows = probe(
        "(let* [v (volume_shape [256 256 256] [0 0 0] [1 1 1])
         d (volume_shape [512 512 512] v.origin v.size)
         one (ink_half_budget v d (int scale)) rgb (ink_half_budget v d 3)]
      (map (fn [(i : int)]
             (case i
               0 [(float one.velocity_bytes) (float one.dye_bytes) (float one.total_bytes)]
               1 [(float rgb.velocity_bytes) (float rgb.dye_bytes) (float rgb.total_bytes)]
               :else [(float (ink_index_grid d)) 0.0 0.0]))
           (array/range 3 :type int)))",
    );
    assert_eq!(rows[0], (335_544_320.0, 536_870_912.0, 872_415_232.0));
    assert_eq!(rows[1], (335_544_320.0, 1_610_612_736.0, 1_946_157_056.0));
    assert_eq!(rows[2], (134_217_728.0, 0.0, 0.0));
}

#[test]
fn fluid_active_tiles_keep_corner_halos_and_partial_bricks() {
    let rows = probe(
        "(let* [s (volume_shape [25 17 9] [0 0 0] [25 17 9])
         n (grid_count s)
         signal (fluid_map_cells s (fn [(i : int)]
                   (if (int/eq i (int/sub n 1)) scale 0.125)))
         velocity (fluid_map_cells s (fn [(i : int)]
                     (if (int/eq i 0) [0 0.5 0] [0 0 0])))
         sparse (fluid_active_tiles s signal velocity 0.125)
         all (fluid_active_tiles s (array/float n scale) velocity 0.125)
         none (fluid_active_tiles s signal velocity 2.0)]
       (array/concat
         (array/vec3 1 [(float (array/count sparse)) (float (array/count all)) (float (array/count none))])
         (map (fn [(id : int)] [(float id) 0.0 0.0]) (array/concat sparse all))))",
    );
    assert_eq!(rows[0], (16.0, 24.0, 0.0));
    let ids: Vec<_> = rows[1..].iter().map(|row| row.0 as i64).collect();
    assert_eq!(&ids[..16], &[0, 1, 4, 5, 6, 7, 10, 11, 12, 13, 16, 17, 18, 19, 22, 23]);
    assert_eq!(&ids[16..], &(0..24).collect::<Vec<_>>());
}

#[test]
fn refined_ink_direct_step_rejects_negative_time() {
    let root = probe_node(
        "(let* [v (volume_shape [1 1 1] [0 0 0] [1 1 1])
         d (volume_shape [2 2 2] v.origin v.size)
         velocity (array/vec3 1 [0 0 0]) dye (array/vec3 8 [1 0 0])
         step (ink_refined_solve (assoc v :velocity velocity) (assoc d :dye dye)
                {:velocity velocity :dye dye} (- 0.0 scale) 1.0 2 false)]
      step.volume.dye)",
    );
    let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
    let context = context::create(context::Options::default()).unwrap();
    let result = session::cook(&mut session, None, &context, &root);
    session::close(&mut session);
    assert_eq!(result.err().expect("negative dt must be refused").code, "E_PARAM");
}

#[test]
fn refined_ink_refuses_a_grid_above_packed_vec3_addressing() {
    let root = probe_node(
        "(let* [v (volume_shape [1024 1024 1024] [0 0 0] [1 1 1])
         d (volume_shape [2048 2048 2048] v.origin v.size)
         empty (array/vec3 0) source {:velocity empty :dye empty}
         step (ink_refined_solve (assoc v :velocity empty) (assoc d :dye empty)
                source 0.1 1.0 16 false)]
      (array/vec3 1 [(float step.volume.nx) 0.0 0.0]))",
    );
    let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
    let context = context::create(context::Options::default()).unwrap();
    let Err(error) = session::cook(&mut session, None, &context, &root) else {
        panic!("expected a typed index refusal before constructing the grids");
    };
    session::close(&mut session);
    assert_eq!(error.code, "E_GPU_INDEX_RANGE");
}

#[test]
fn ink_particles_advect_then_gather_cells_in_particle_order() {
    let rows = probe(
        "(let* [s (volume_shape [4 2 1] [0 0 0] [4 2 1])
         v (volume_shape [2 2 1] s.origin s.size)
         flow (assoc v :velocity (array/vec3 (grid_count v) [scale 0 0]))
         ids (array/range 6 :type int)
         points (map (fn [(i : int)]
                  (case i 0 [1.7 0.5 0.5] 1 [0.25 0.5 0.5] 2 [1.5 0.5 0.5]
                          3 [1.8 0.5 0.5] 4 [4 0.5 0.5] :else [3.75 0.5 0.5])) ids)
         mass (map (fn [(i : int)]
                (case i 0 [1e16 2 1] 1 [5 3 1] 2 [1 4 3] 3 [1 8 2] 4 [7 1 5] :else [9 1 4])) ids)
         step (ink_particles_step flow s points mass 0.5)
         empty (array/vec3 0)]
      (array/concat (exact step.points)
        (array/concat (exact step.volume.dye) (exact (ink_bin_particles s empty empty)))))",
    );
    let (positions, grids) = rows.split_at(6);
    assert_eq!(positions[1], (0.75, 0.5, 0.5));
    assert_eq!(positions[2], (2.0, 0.5, 0.5));
    assert_eq!(positions[5], (4.0, 0.5, 0.5));
    let (dye, empty) = grids.split_at(8);
    assert_eq!(
        dye,
        &[
            (5.0, 3.0, 1.0),
            (0.0, 0.0, 0.0),
            (1e16, 14.0, 6.0),
            (16.0, 2.0, 9.0),
            (0.0, 0.0, 0.0),
            (0.0, 0.0, 0.0),
            (0.0, 0.0, 0.0),
            (0.0, 0.0, 0.0),
        ]
    );
    assert_eq!(empty, &[(0.0, 0.0, 0.0); 8]);
}

#[test]
fn sparse_ink_matches_dense_across_an_inactive_and_partial_edge_brick() {
    let rows = probe(
        "(let* [s (volume_shape [10 4 2] [0 0 0] [10 4 2]) n (grid_count s)
         dense (grid_map s (fn [(p : vec3)] (if (> p.x 8.0) [(* scale p.x) p.y p.z] [0 0 0])))
         sparse (ink_pack_sparse_dye s dense)
         queried (ink_sparse_dye_at s sparse (array/range n :type int))
         stats [(float (array/count sparse.active)) (float (array/nth sparse.active 0))
                (length (array/nth sparse.tiles 511))]]
      (array/concat (array/vec3 1 stats) (array/concat (exact queried) (exact dense))))",
    );
    let (&stats, fields) = rows.split_first().unwrap();
    assert_eq!(stats, (1.0, 1.0, 0.0));
    let (sparse, dense) = fields.split_at(fields.len() / 2);
    assert_eq!(sparse, dense);
    assert_eq!(dense.len(), 80);
}


#[test]
fn symmetric_ink_drop_stays_symmetric_over_four_steps() {
    let rows = probe_at(8, "(let* [s (volume_shape [8 12 8] [0 0 0] [1 1.5 1])
         n (grid_count s) zero (array/float n 0.0) empty (array/vec3 n [0 0 0])
         drop (fn [(p : vec3)] (max 0.0 (- 1.0 (* 3.0 (length (- p [0.5 1.0 0.5]))))))
         dye (grid_map s (fn [(p : vec3)] (* (drop p) [0.2 0.5 0.9])))
         velocity (grid_map s (fn [(p : vec3)] [0.0 (* -1.6 (drop p)) 0.0]))
         seed (assoc (assoc s :velocity velocity) :dye dye)
         source {:velocity empty :dye empty}
         result (iterate 4 {:volume seed :error 0.0} (fn [st]
           (let* [v (ink_solve_step st.volume source zero 0.06 2.4 8 true false 0.0 true)
                  errors (fluid_map_cells s (fn [(c : int)]
                    (let* [x (int/mod c s.nx) row (int/div c s.nx)
                           y (int/mod row s.ny) z (int/div row s.ny)
                           mx (grid_index s (int/sub 7 x) y z)
                           mz (grid_index s x y (int/sub 7 z))
                           q (array/nth v.dye c) w (array/nth v.velocity c)
                           dx (length (- q (array/nth v.dye mx)))
                           dz (length (- q (array/nth v.dye mz)))
                           vx (length (- w (* [-1 1 1] (array/nth v.velocity mx))))
                           vz (length (- w (* [1 1 -1] (array/nth v.velocity mz))))]
                      (max (max dx dz) (max vx vz)))))]
             {:volume v :error (reduce (fn [(a : float) (b : float)] (max a b)) st.error (exact errors))})))]
       (array/vec3 1 [result.error 0.0 0.0]))");
    let peak = rows[0].0;
    assert!(peak <= 1e-5, "peak reflected dye or velocity error over four steps: {peak}");
}

#[test]
fn smoke_cpu_step_timing() {
    if std::env::var("RAYS_BENCH").as_deref() != Ok("1") {
        return;
    }
    let size: u32 = std::env::var("RAYS_BENCH_SIZE").unwrap_or_else(|_| "64".into()).parse().unwrap();
    let body = format!(
        "(let* [s (volume_shape [{size} {size} {size}] [0 0 0] [1 1 1])
                n (grid_count s) zero (array/float n 0.0)
                gain (+ scale (* 0.01 (sop/context_frame)))
                drift (grid_map s (fn [(p : vec3)] [(* gain (- p.y 0.5)) (- 0.5 p.x) 0.0]))
                plume (grid_map s (fn [(p : vec3)] (if (< p.y 0.25) (* gain p.x) 0.0)))
                seed (assoc (assoc (assoc s :velocity drift) :density plume) :temperature plume)
                source {{:velocity (array/vec3 n [0 0 0]) :density plume :temperature plume}}
                step (smoke_solve seed source zero 0.025 0.2 0.1 40 true)]
            (array/vec3 1 [(array/nth step.density (int/div {size} 2))
                           (array/nth step.temperature (int/div {size} 2)) 0.0]))"
    );
    let root = probe_node(&body);
    let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
    let mut run = |frame| {
        let ctx = context::create(context::Options {
            frame: Some(frame),
            domains: Some(8),
            ..Default::default()
        }).unwrap();
        let start = std::time::Instant::now();
        let result = session::cook(&mut session, None, &ctx, &root)
            .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let elapsed = start.elapsed().as_secs_f64() * 1_000.0;
        let geometry = payload::geometry(&result.payload).unwrap();
        let point = float3::get(rdk_core::geometry::positions(&geometry), 0).unwrap();
        (elapsed, point.0.to_bits())
    };
    let (_, mut previous) = run(0);
    let mut samples = Vec::new();
    for frame in 1..=20 {
        let (elapsed, value) = run(frame);
        assert_ne!(value, previous, "the smoke step must see a fresh input");
        samples.push(elapsed);
        previous = value;
    }
    session::close(&mut session);
    samples.sort_by(f64::total_cmp);
    let median = (samples[9] + samples[10]) / 2.0;
    println!("CPU smoke {size}ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¾ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¾ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¾ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¾ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¾ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¾ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¾ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¾Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â¦ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â³, 8 domains, 20 cooks: median {median:.3} ms, p90 {:.3} ms", samples[17]);
}

fn pressure_probe_source(resolution: u32) -> String {
    include_str!("../../../fixtures/volume/pressure_probe.rays")
        .replace("(manufactured_rhs 64)", &format!("(manufactured_rhs {resolution})"))
}

#[test]
fn multigrid_reaches_the_divergence_bound_at_64_cubed() {
    let source = pressure_probe_source(64);
    let root = workspace_node_result(&[], &source).expect("lower large-grid pressure test");
    let mut session = session::create(8, 64 << 20).unwrap();
    let ctx = context::create(context::Options { domains: Some(8), ..Default::default() }).unwrap();
    let result = session::cook(&mut session, None, &ctx, &root)
        .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let volume = payload::volume(&result.payload).unwrap();
    let residual = &sop::volume::find(&volume, "density").unwrap().values;
    assert_eq!(residual.len(), 64usize.pow(3));
    let mean = residual.iter().map(|value| value.abs()).sum::<f64>() / residual.len() as f64;
    assert!(mean < 0.01, "64^3 mean absolute divergence {mean}");
    println!("64^3 CPU mean absolute divergence {mean}");
    session::close(&mut session);
}

fn vortex_confinement(cells: u32) -> (f64, f64) {
    // A z-aligned Gaussian vortex column with a core of three cells, centred on a cell corner.
    // In cell units the field is the same on both grids; only the cell size differs.
    let rows = probe(&format!(
        "(let* [s (volume_shape [{cells} {cells} {cells}] [0 0 0] [1 1 1]) r0 (/ 3.0 {cells}.0)
         v (grid_map s (fn [(p : vec3)]
             (let* [d (- p [0.5 0.5 0.5]) q (/ (+ (* d.x d.x) (* d.y d.y)) (* r0 r0))
                    w (/ (* scale (exp (- 0.0 q))) r0)]
               [(* -1.0 (* d.y w)) (* d.x w) 0.0])))
         f (fluid_confine s v 1.0)]
      (fluid_map_cells s (fn [(i : int)]
        [(length (- (array/nth f i) (array/nth v i))) (length (array/nth v i)) 0.0])))"
    ));
    let max = |k: usize| rows.iter().map(|r| if k == 0 { r.0 } else { r.1 }).fold(0.0, f64::max);
    (max(0), max(1))
}

#[test]
fn confinement_gain_is_resolution_consistent_on_a_grid_scale_vortex() {
    // f = eps * dx * (N x curl): a vortex resolved by the same number of cells gets the same
    // per-step velocity change at 16^3 and 32^3. Without the dx factor the 32^3 change doubles.
    let (coarse, coarse_speed) = vortex_confinement(16);
    let (fine, fine_speed) = vortex_confinement(32);
    assert!((coarse_speed - fine_speed).abs() <= 1e-12 * coarse_speed, "speeds {coarse_speed} {fine_speed}");
    assert!(coarse > 0.01 * coarse_speed, "confinement changed nothing: {coarse}");
    assert!((fine / coarse - 1.0).abs() < 1e-6, "confinement change 16^3 {coarse}, 32^3 {fine}");
}

#[test]
fn confined_smoke_stays_finite_and_bounded_at_high_cfl() {
    // A coarse but fine-celled (dx = 1/64) box at dt 0.06: the plume moves several cells per step
    // and the old confinement gain dt * eps / dx (here 110) blew the state up within a few steps
    // (|v| 5.3e4 after three steps). Tier A keeps the case inside the 5 s budget (most of it is fixed cost).
    let steps = 3;
    let (dt, buoyancy, heat) = (0.06, 3.6, 4.5);
    let rows = probe_at(8, &format!(
        "(let* [s (volume_shape [8 8 8] [0 0 0] [0.125 0.125 0.125]) n (grid_count s)
         puff (grid_map s (fn [(p : vec3)] (max 0.0 (- 1.0 (* 20.0 (length (- p [0.0625 0.03 0.0625])))))))
         swirl (grid_map s (fn [(p : vec3)] [(* 0.3 (sin (* 97.0 p.y))) 0.0 (* 0.3 (cos (* 89.0 p.x)))]))
         zero (array/float n 0.0)
         seed (assoc (assoc (assoc s :velocity swirl) :density puff) :temperature puff)
         src {{:velocity (array/vec3 n [0 0 0]) :density puff :temperature (map (fn [(q : float)] (* {heat} q)) puff)}}
         end (iterate {steps} seed (fn [v] (smoke_solve v src zero {dt} {buoyancy} (* scale 28.8) 8 false)))]
      (fluid_map_cells s (fn [(i : int)]
        [(length (array/nth end.velocity i)) (array/nth end.density i) (array/nth end.temperature i)])))"
    ));
    assert!(rows.iter().all(|&(v, d, t)| v.is_finite() && d.is_finite() && t.is_finite()));
    // Buoyancy can add at most dt * buoyancy * max temperature per step; allow confinement to double it.
    let impulse: f64 = (0..steps).map(|k| dt * buoyancy * (1.0 + heat * dt * (k + 1) as f64)).sum();
    let fastest = rows.iter().map(|r| r.0).fold(0.0, f64::max);
    assert!(fastest > 0.1 && fastest < 0.3 + 2.0 * impulse, "fastest {fastest}, buoyancy impulse {impulse}");
}


// Dye weight is the Boussinesq coefficient: a dye blob sinks along -Y only when weight is positive.
// Zero velocity and no ambient term isolate the buoyancy force from transport. One probe per case
// keeps each under the 5 s budget.
const DYE_WEIGHT_BODY: &str = "(let* [s (volume_shape [6 8 6] [0 0 0] [1 1.5 1])
     n (grid_count s) zero (array/float n 0.0) empty (array/vec3 n [0 0 0])
     drop (fn [(p : vec3)] (max 0.0 (- 1.0 (* 3.0 (length (- p [0.5 0.9 0.5]))))))
     dye (grid_map s (fn [(p : vec3)] (* (drop p) [0.2 0.5 0.9])))
     seed (assoc (assoc s :velocity empty) :dye dye)
     source {:velocity empty :dye empty}
     mass (fn [(v : {:nx int :ny int :nz int :origin vec3 :size vec3 :velocity (array vec3) :dye (array vec3)})]
       (reduce (fn [(a : float) (b : float)] (+ a b)) 0.0
         (exact (fluid_map_cells v (fn [(c : int)] (dot (array/nth v.dye c) [1.0 1.0 1.0]))))))
     moment (fn [(v : {:nx int :ny int :nz int :origin vec3 :size vec3 :velocity (array vec3) :dye (array vec3)})]
       (reduce (fn [(a : float) (b : float)] (+ a b)) 0.0
         (exact (fluid_map_cells v (fn [(c : int)] (let* [p (grid_position v c)] (* (dot (array/nth v.dye c) [1.0 1.0 1.0]) p.y)))))))
     result (iterate 4 seed (fn [st] (ink_solve_step st source zero 0.06 WEIGHT 8 true false 0.0 true)))
     m0 (mass seed) m1 (mass result)
     cy0 (/ (moment seed) m0) cy1 (/ (moment result) m1)]
  (array/vec3 1 [(- cy1 cy0) (/ (- m1 m0) m0) 0.0]))";

fn dye_weight_probe(weight: &str) -> (f64, f64) {
    let rows = probe_at(8, &DYE_WEIGHT_BODY.replace("WEIGHT", weight));
    (rows[0].0, rows[0].1)
}

#[test]
fn ink_positive_dye_weight_sinks_the_blob_and_conserves_mass() {
    let (sink, dm) = dye_weight_probe("1.0");
    assert!(dm.abs() < 1e-5, "positive weight changed mass by relative {dm}");
    assert!(sink < -1e-3, "positive weight did not sink the blob: centroid dy {sink}");
}

#[test]
fn ink_zero_dye_weight_leaves_the_blob_in_place() {
    let (still, dm) = dye_weight_probe("0.0");
    assert!(dm.abs() < 1e-5, "zero weight changed mass by relative {dm}");
    assert!(still.abs() < 1e-9, "zero weight moved the blob: centroid dy {still}");
}
