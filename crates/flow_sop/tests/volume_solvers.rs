use flow_sop::lisp_sop::workspace_node_result;
use rdk_core::packed::float3;
use sop::{context, payload, session};

const FLUID: &str = include_str!("../solvers/fluid.rays");
const SMOKE: &str = include_str!("../solvers/smoke.rays");
const INK: &str = include_str!("../solvers/ink.rays");

fn probe(body: &str) -> Vec<(f64, f64, f64)> {
    let source = format!(
        "(workspace solver_probe {FLUID} {SMOKE} {INK}
           (defnode sop/solver_probe [(scale : float 1.0)]
             (sop/mesh :points (exact {body}) :vertex_points (array/int 0)
               :primitive_offsets (array/int 1 0) :kinds (array/int 0 0)))
           (graph probe :context sop (sop/solver_probe)))"
    );
    let root = workspace_node_result(&[], &source).expect("check and lower solver workspace");
    let cook = |domains| {
        let mut session = session::create(64, 64 * 1024 * 1024).unwrap();
        let context = context::create(context::Options {
            domains: Some(domains),
            grain: Some(64),
            ..Default::default()
        })
        .unwrap();
        let output = session::cook(&mut session, None, &context, &root)
            .unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        let geometry = payload::geometry(&output.payload).unwrap();
        let p = rdk_core::geometry::positions(&geometry);
        let result: Vec<_> = (0..float3::length(p))
            .map(|i| float3::get(p, i).unwrap())
            .collect();
        session::close(&mut session);
        result
    };
    let one = cook(1);
    let bits = |rows: &[(f64, f64, f64)]| {
        rows.iter()
            .map(|&(x, y, z)| (x.to_bits(), y.to_bits(), z.to_bits()))
            .collect::<Vec<_>>()
    };
    assert_eq!(bits(&one), bits(&cook(8)));
    one
}

#[test]
fn jacobi_projects_a_rectangular_box_with_a_solid_wall() {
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
fn smoke_emits_and_maccormack_clamps_a_translated_step() {
    let rows = probe(
        "(let* [s (volume_shape [8 4 4] [0 0 0] [1 1 1]) n (grid_count s)
         q (grid_map s (fn [(p : vec3)] (if (> p.x 0.5) 1.0 0.0)))
         wind (array/vec3 n [(* scale 0.5) 0 0]) zero (array/float n 0.0)
         seed (assoc (assoc (assoc s :density zero) :temperature zero) :velocity wind)
         emitted (smoke_solve seed {:velocity wind :density q :temperature q} zero 0.1 0.2 0.1 16 true)
         adv (fluid_maccormack s q wind 0.1)]
      (fluid_map_cells s (fn [(i : int)]
        [(array/nth adv i) (array/nth emitted.density i) (array/nth q i)])))",
    );
    for (advected, density, source) in &rows {
        assert!((0.0..=1.0).contains(advected));
        assert_eq!(*density, 0.1 * source);
    }
    assert!(rows.iter().any(|&(advected, _, source)| advected != source));
}
