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

/// The stencil finding (docs/fleet-volume.md): a six-neighbour map over a 64^3 float grid held in `state`, run
/// through the real executor with a device that computes on the CPU and counts what crosses. Without a GPU this
/// pins the executor's side: the step goes to the device, the previous grid arrives there as the device's own
/// placeholder (never read back), and the result stays held. Whether flow_gpu then binds that placeholder as the
/// gather table is its host's side (`bound_table_of`), which needs a device to run.
mod stencil {
    use flow_ir::{core_exec as c, packed, test_support as tp};
    use flow_syntax::value::Value;
    use rays_diagnostic::Diagnostic;
    use std::sync::{Arc, Mutex};

    /// One frame's device scope. The shared store owns each placeholder so its allocation cannot be recycled
    /// while registered. `thaws` counts host reads of a kept state through its registered reader.
    #[derive(Default)]
    struct Cpu {
        held: Arc<Mutex<Vec<(Arc<Vec<f64>>, Value)>>>,
        thaws: Arc<Mutex<usize>>,
        invokes: Mutex<Vec<(usize, usize)>>,
        reads: Mutex<usize>,
    }

    impl Cpu {
        fn actual(&self, v: &Value) -> Option<Value> {
            let Value::Floats(1, data) = v else { return None };
            self.held.lock().unwrap().iter().find(|(h, _)| Arc::ptr_eq(h, data)).map(|(_, a)| a.clone())
        }
        fn hold(&self, actual: Value) -> Value {
            let data = Arc::new(vec![-999.0]);
            self.held.lock().unwrap().push((data.clone(), actual));
            Value::Floats(1, data)
        }
    }

    impl c::Resident for Cpu {
        fn invoke(&self, region: &c::Packed, args: &[Value], _locals: &[Value], live: &input::Frame) -> Result<Option<Value>, Diagnostic> {
            let held = args.iter().filter(|a| self.actual(a).is_some()).count();
            let host = args.iter().filter(|a| matches!(a, Value::Floats(_, x) if x.len() > 1)).count();
            self.invokes.lock().unwrap().push((held, host));
            let args: Vec<Value> = args.iter().map(|a| self.actual(a).unwrap_or_else(|| a.clone())).collect();
            let bound = packed::host::bind_arguments(region, &args, None)?;
            let forced = packed::force(&bound, live, &packed::ForceOptions { strict: true, ..Default::default() })?;
            Ok(Some(self.hold(forced)))
        }
        fn finish(&self, v: &Value) -> Result<Value, Diagnostic> {
            Ok(match self.actual(v) { Some(a) => { *self.reads.lock().unwrap() += 1; a } None => v.clone() })
        }
        fn keep(&self, v: &Value) -> Result<Option<Value>, Diagnostic> {
            let Some(actual) = self.actual(v) else { return Ok(None) };
            let thaws = self.thaws.clone();
            flow_eval::device::add(v, Arc::new(move || { *thaws.lock().unwrap() += 1; actual.clone() }))?;
            Ok(Some(v.clone()))
        }
        fn count(&self, v: &Value) -> Result<Option<i64>, Diagnostic> {
            Ok(self.actual(v).map(|a| flow_syntax::value::array_length(&a).unwrap() as i64))
        }
    }

    const STEP: &str = "(state [prev (exact (map (fn [(i : int)] (float (int/mod (int/mul i 7919) 101))) (array/range 262144 :type int)))]
      (map (fn [(i : int)]
        (let* [x (int/mod i 64) y (int/mod (int/div i 64) 64) z (int/div i 4096)
               at (fn [(a : int) (b : int) (c : int)]
                    (array/nth prev (int/add (min (max a 0) 63) (int/mul 64 (int/add (min (max b 0) 63) (int/mul 64 (min (max c 0) 63)))))))]
          (/ (+ (+ (+ (at (int/sub x 1) y z) (at (int/add x 1) y z)) (+ (at x (int/sub y 1) z) (at x (int/add y 1) z)))
                (+ (at x y (int/sub z 1)) (at x y (int/add z 1))))
             6.0)))
        (array/range 262144 :type int)))";

    fn frame(n: i64) -> input::Frame { input::Frame { frame: n, tick: n, ..input::at_time(n as f64 / 60.) } }

    #[test]
    fn mock_retains_the_allocation_while_its_identity_is_registered() {
        let cpu = Cpu::default();
        let Value::Floats(_, data) = cpu.hold(Value::Floats(1, Arc::new(vec![1.0, 2.0]))) else { unreachable!() };
        let allocation = Arc::downgrade(&data);
        drop(data);
        assert!(allocation.upgrade().is_some(), "mock identity outlives its placeholder allocation");
    }

    #[test]
    fn a_stencil_step_over_a_state_grid_stays_held_between_frames() {
        let value = tp::composition_value(STEP);
        let (root, program) = tp::composition_core(&value);
        let prepared = tp::prepare(&program);
        let (device_state, cpu_state) = (flow_eval::create_state(), flow_eval::create_state());
        let (store, thaws) = (Arc::new(Mutex::new(Vec::new())), Arc::new(Mutex::new(0)));
        for n in 0..4 {
            let live = frame(n);
            let cpu = Arc::new(Cpu { held: store.clone(), thaws: thaws.clone(), ..Default::default() });
            tp::ok(flow_eval::residual::bind_live(root, &live, Some(&device_state)));
            let held = tp::ok(c::execute(&prepared, &live, &c::Options { root: Some(root), strict: true, resident: Some(cpu.clone()), ..Default::default() }));
            assert!(flow_eval::device::held_by_device(&held), "frame {n}: the step's grid left the device");
            let invokes = cpu.invokes.lock().unwrap().clone();
            assert!(!invokes.is_empty(), "frame {n}: the stencil step never reached the device");
            if n > 0 {
                // the previous grid is a device placeholder in the stencil kernel's arguments, no host array
                assert!(invokes.iter().all(|(held, host)| *held >= 1 && *host == 0), "frame {n}: {invokes:?}");
            }
            assert_eq!((*cpu.reads.lock().unwrap(), *thaws.lock().unwrap()), (0, 0), "frame {n}: an array was read back");
            tp::ok(flow_eval::residual::bind_live(root, &live, Some(&cpu_state)));
            let reference = tp::ok(c::execute(&prepared, &live, &c::Options { root: Some(root), strict: true, ..Default::default() }));
            assert_eq!(flow_eval::device::thaw(&held), reference, "frame {n}: device and CPU differ");
            *thaws.lock().unwrap() = 0;
        }
    }
}
