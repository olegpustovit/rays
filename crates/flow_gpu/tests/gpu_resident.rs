//! Native source map for  (the runner half is gpu_run.rs):
//! 474â€“587 -> resident_fold (all six calls at 888â€“901, unchanged capacities/levels);
//! 589â€“668 -> resident_value; 670â€“725 -> resident_history;
//! 727â€“801 -> counted; 803â€“874 -> compaction; 876â€“966 -> host_counters.
//! The owner-only wrong-domain Host.stats call is excluded by Host's checked !Send type;
//! no owner handles are migrated. All remaining source runtime assertions run on native OGPU.
use crate::common;
use common::{test_program as tp, Observe, Seen};
use flow_gpu::{host, pipelines, run};
use flow_ir::{core_draw, core_exec as c, core_ir, core_lower, packed::host as phost};
use flow_shader::emit;
use flow_syntax::value::{ResidualId, Value};
use ogpu_core::{backend as b, types::{BufferDescriptor, BufferUsage}};
use scene_command::marks::{Entry, Kind, PairAttr};
use std::sync::{Arc, atomic::{AtomicUsize, Ordering}};

// A future accidental Send implementation makes inference ambiguous (the native owner may not move).
const _: fn() = || {
    trait AmbiguousIfSend<A> { fn check() {} }
    impl<T: ?Sized> AmbiguousIfSend<()> for T {}
    struct Invalid;
    impl<T: ?Sized + Send> AmbiguousIfSend<Invalid> for T {}
    let _ = <host::T as AmbiguousIfSend<_>>::check;
};

fn start() -> Option<renderer::renderer::Gpu> {
    if !common::gpu() { return None; }
    let gpu = common::lease();
    if !b::capabilities(&renderer::renderer::gpu_device(&gpu)).compute_pipeline {
        println!("SKIP: backend lacks Compute_pipeline");
        return None;
    }
    Some(gpu)
}
fn draw_program(body: &str) -> (core_ir::Program, Option<ResidualId>) {
    let ws = tp::check_workspace(&format!("(workspace w (graph g :context draw {body}))"));
    let evaluation = tp::ok(flow_eval::r#static(&ws, false, None));
    let value = &evaluation.results.iter().find(|(name, _)| name == "g").expect("graph g").1;
    core_draw::lower(None, &evaluation.plan, value).expect("draw lowering")
}
fn prepare(p: &core_ir::Program) -> c::Prepared {
    c::prepare(p, false, true, &Default::default(), false)
}
fn points(prepared: &c::Prepared, root: Option<ResidualId>, resident: Option<Arc<dyn c::Resident>>, t: f64) -> (i64, Vec<f64>) {
    let buffers = c::Buffers::create();
    let mut live = input::at_time(t);
    live.size = (200, 100);
    let table = tp::ok(c::draw(prepared, &live, (200, 100), &buffers, &c::DrawOptions { root, resident, ..Default::default() }));
    match table.as_slice() {
        [Entry::MarkSet { kind: Kind::Point { position: PairAttr::Buffer(position), .. }, count }] => {
            let values = buffers.find(position.id).expect("point buffer");
            (*count, values[..(*count * 3) as usize].to_vec())
        }
        _ => panic!("resident fold: one point set expected: {table:?}"),
    }
}
fn array(v: &Value) -> &[f64] {
    match v {
        Value::Floats(1..=4, a) => a,
        _ => panic!("float array expected"),
    }
}

fn fold_case(gpu: &renderer::renderer::Gpu, n: i64, levels: i64, keep: &str, slot: &str, range: &str) {
    let body = format!("(let* [p (fold [b (map (fn [i] [(+ i (floor t)) (* i 2) 0]) (array/range {n}))] [d (range {levels})] (let* [kept (filter (fn [i] {keep}) (array/range (array/count b)))] (map (fn [i] (let* [q (array/nth b (int (array/nth kept {slot}))) ] [(+ q.x (+ 1 (floor t))) q.y 0])) (array/range {range}))))] (draw/points p))");
    let (program, root) = draw_program(&body);
    let expected = points(&prepare(&program), root, None, 0.0);
    let h = host::create(&|| 0.0, gpu);
    let base = host::resident(false, true, &h);
    let capacity = base.clone();
    let ran = Arc::new(AtomicUsize::new(0));
    let calls = ran.clone();
    let resident: Arc<dyn c::Resident> = Arc::new(Observe { base, one_by_one: true, seen: Box::new(move |seen| {
        let Seen::Invoke(Some(v)) = seen else { return };
        calls.fetch_add(1, Ordering::Relaxed);
        let block = match v {
            Value::IntArray(a) => a.len(),
            Value::Floats(1..=4, a) => a.len(),
            _ => usize::MAX,
        };
        assert!(block <= 4, "resident fold: a placeholder's block has its capacity");
        assert!(capacity.capacity(v).is_some(), "resident fold: a placeholder has no capacity");
    }) });
    let actual = points(&prepare(&program), root, Some(resident), 0.0);
    assert!(ran.load(Ordering::Relaxed) > 0, "resident fold: no region ran on the device");
    assert!(mem::bytes(&mem::plan_in(mem::Pool::Device, "flow_gpu.resident")) > 0, "resident fold: its kept buffers have no owner");
    assert_eq!(actual, expected, "resident fold: device points differ from CPU");
    let (bad_program, bad_root) = draw_program("(let* [p (fold [b (map (fn [i] [i (* i 2) 0]) (array/range 9000))] [d (range 2)] (map (fn [i] [(float (int/div (int i) (int/sub (frame/index) (frame/index)))) 0 0]) (array/range (array/count b))))] (draw/points p))");
    let mut live = input::at_time(0.0);
    live.size = (200, 100);
    let bad = c::draw(&prepare(&bad_program), &live, (200, 100), &c::Buffers::create(), &c::DrawOptions {
        root: bad_root, resident: Some(host::resident(false, true, &h)), ..Default::default()
    }).expect_err("resident fold must report integer division status");
    assert!(bad.code == "E_RANGE" && bad.message == "Integer division by zero.");
    let display = tp::fixtures(None, 4096).remove(0).1;
    let inputs = tp::ok(phost::prepare(&display, &phost::PrepareOptions { fast: true, ..Default::default() }, &input::at_time(1.0)));
    let backend = host::backend(&h);
    let kernels: Vec<_> = (0..2).map(|_| tp::ok(backend.prepare(true, &display))).collect();
    for _ in 0..4 {
        for kernel in &kernels { tp::ok(kernel.run(&inputs)); }
        assert_eq!(points(&prepare(&program), root, Some(host::resident(false, true, &h)), 0.0), expected,
            "resident fold: a later draw's device points differ from CPU");
    }
    println!("resident fold over {range}: {} device regions draw the CPU's {} points", ran.load(Ordering::Relaxed), expected.0);
    host::close(&h);
}
fn resident_submissions_keep_independent_verdicts() {
    let Some(lease) = start() else { return };
    let host = host::create(&|| 0.0, &lease);
    let code = tp::compile("(map (fn [(x : int)] (if (> t 0.) (float (int/div x (int/sub (frame/index) (frame/index)))) (float x))) (array/range 1024 :type int))");
    let backend = host::backend(&host);
    let scope = || backend.residency_with_resolver(true, Some(Arc::new(|v| Ok(v.clone())))).unwrap();
    let workspace = tp::check_workspace("(workspace w (graph g :context value (state [n 0] (+ n 1))))");
    let evaluated = tp::ok(flow_eval::r#static(&workspace, false, None));
    let state_value = &evaluated.results.iter().find(|(name, _)| name == "g").unwrap().1;
    let state = flow_eval::create_state();
    let advance = |frame| {
        let mut live = input::at_time(0.0);
        live.frame = frame;
        live.tick = frame;
        flow_eval::force(state_value, &live, Some(&state))
    };
    assert_eq!(advance(0).unwrap(), Value::Int(1));

    let first = scope();
    let bad = first.executor();
    let journal = tp::ok(flow_eval::transaction_pending(&state, &mut || {
        assert_eq!(advance(1)?, Value::Int(2));
        let grid = bad.invoke(&code, &[], &[], &input::at_time(1.0))?.expect("first device dispatch");
        // A scalar extent submits the first commands without consuming their kernel verdict.
        bad.extent(&grid)?;
        Ok(())
    }));

    let second = scope();
    let good = second.executor();
    tp::ok(good.invoke(&code, &[], &[], &input::at_time(0.0))).expect("second device dispatch");
    let good_verdict = good.settle();
    let queue = renderer::renderer::gpu_queue(&lease);
    let waits = b::gpu_timing(&queue).host_waits;
    let bad_verdict = first.poll_verdict();
    assert_eq!(b::gpu_timing(&queue).host_waits, waits);
    assert_eq!(bad.settle().unwrap_err().code, "E_RANGE");
    good.close();
    bad.close();
    let runner_count = host::stats(&host).site_creations;
    host::close(&host);

    assert_eq!(runner_count, 1, "both scopes must use the same runner");
    assert!(good_verdict.is_ok());
    let error = bad_verdict.expect_err("the second submission overwrote the first verdict");
    drop(journal);
    assert_eq!(advance(2).unwrap(), Value::Int(2));
    assert_eq!((error.code.as_str(), error.message.as_str()), ("E_RANGE", "Integer division by zero."));
}

fn resident_close_retires_at_completion_without_waiting() {
    let Some(lease) = start() else { return };
    let host = host::create(&|| 0.0, &lease);
    let queue = renderer::renderer::gpu_queue(&lease);
    let code = tp::compile("(map (fn [(x : int)] (+ (float x) t)) (array/range 65536 :type int))");
    let backend = host::backend(&host);
    let scope = || backend.residency_with_resolver(true, Some(Arc::new(|v| Ok(v.clone())))).unwrap();
    let before = b::gpu_timing(&queue);
    let abandoned = scope();
    let resident = abandoned.executor();
    tp::ok(resident.invoke(&code, &[], &[], &input::at_time(10.0))).expect("first device dispatch");
    resident.close();
    let after = b::gpu_timing(&queue);
    assert_eq!(after.submitted_epoch, before.submitted_epoch + 1);
    assert_eq!(after.host_waits, before.host_waits, "scope close must not wait for outstanding work");

    b::complete_through(&queue, after.submitted_epoch).unwrap();
    let buffers = host::stats(&host).buffer_creations;
    let following = scope();
    let resident = following.executor();
    let result = tp::ok(resident.invoke(&code, &[], &[], &input::at_time(2.0))).expect("next device dispatch");
    assert_eq!(tp::ok(resident.nth(&result, 1000)), Some(Value::Float(1002.0)));
    resident.close();
    assert_eq!(host::stats(&host).buffer_creations, buffers, "completed scratch must be recycled");
    host::close(&host);
}

fn resident_fold() {
    let Some(gpu) = start() else { return };
    let keep = "(>= (int/mod (int i) 3) 1)";
    for (n, levels, predicate, slot, range) in [
        (9000, 3, keep, "(int i)", "(array/count kept)"),
        (9000, 3, keep, "(int i)", "(+ (* (array/count kept) 1) 0)"),
        (400_000, 3, keep, "(int i)", "(array/count kept)"),
        (9000, 6, "(= (int/mod (int i) 3) 1)", "(int/div (int i) 3)", "(* (array/count kept) 3)"),
        (9000, 3, keep, "(int i)", "(int/div (array/count kept) 2)"),
        (9000, 3, "(< (int i) 0)", "(int i)", "(array/count kept)"),
    ] { fold_case(&gpu, n, levels, predicate, slot, range); }
}

/// Sibling maps of one count run as one multi-output dispatch (`invoke_all`); a host reading int
/// arrays as uint32 needs every int output written as uint32, not only the first (here the second,
/// after a vec3). Before the fix the int output read back as f32 bit patterns.
fn resident_sibling_ints() {
    use flow_syntax::ty::Ty;
    let Some(gpu) = start() else { return };
    let positions = tp::compile("(map (fn [x] [(+ x 1.0) t 0]) (array/range 300))");
    let tripled = tp::compile("(map (fn [x] (int/mul (int (+ x t)) 3)) (array/range 300))");
    let merged = flow_ir::core_fuse::merge(&[positions, tripled.clone()]).expect("sibling regions merge");
    let live = input::at_time(1.0);
    let expected = tp::ok(phost::reference(&tripled, &live, None, None, None));
    let h = host::create(&|| 0.0, &gpu);
    for uint32 in [false, true] {
        let r = host::resident(uint32, true, &h);
        let tys = [Ty::Array(Box::new(Ty::Vec3)), Ty::Array(Box::new(Ty::Int))];
        let Some(Value::List(made)) = tp::ok(r.invoke_all(&merged, &tys, &[], &[], &live)) else { panic!("sibling dispatch declined") };
        assert_eq!(tp::ok(r.finish(&made[1])), expected, "sibling int output (uint32 {uint32})");
        r.close();
    }
    host::close(&h);
}
fn resident_history() {
    let Some(gpu) = start() else { return };
    let (program, root) = draw_program("(let* [p (fold [b (map (fn [i] [i (* i 2) 0]) (array/range 2000))] [d (range 3)] (let* [kept (filter (fn [i] (< (int/mod (int i) 8) (int t))) (array/range (array/count b)))] (map (fn [i] (let* [q (array/nth b (int (array/nth kept (int/div (int i) 2))))] [(+ q.x d) (+ q.y (mod i 2)) 0])) (array/range (* (array/count kept) 2)))))] (draw/points p))");
    let h = host::create(&|| 0.0, &gpu);
    let prepared = prepare(&program);
    let cuts = Arc::new(AtomicUsize::new(0));
    for t in [1.0, 6.0, 6.0, 2.0, 0.0, 1.0, 7.0, 8.0, 3.0, 8.0] {
        let expected = points(&prepare(&program), root, None, t);
        let cuts = cuts.clone();
        let resident: Arc<dyn c::Resident> = Arc::new(Observe { base: host::resident(false, true, &h), one_by_one: false, seen: Box::new(move |seen| {
            if let Seen::Finish(_, result) = seen {
                if result.as_ref().is_err_and(c::is_resident_overflow) { cuts.fetch_add(1, Ordering::Relaxed); }
            }
        }) });
        assert_eq!(points(&prepared, root, Some(resident), t), expected, "resident history at t={t}");
    }
    assert!(cuts.load(Ordering::Relaxed) > 0, "resident history: no draw outgrew its slots");
    host::close(&h);
}

// A device-mapped head has an exact length even though it still owns a count cell.
fn resident_unfold() {
    let Some(gpu) = start() else { return };
    let h = host::create(&|| 0.0, &gpu);
    let value = tp::composition_value(r#"(let* [
      starts (map (fn [(i : int)] [(float i) t 0.0]) (array/range 1025 :type int))
      trail (iterate 4 {:head starts :points starts}
        (fn [(walk : {:head (array vec3) :points (array vec3)})]
          (let* [previous walk.head
                 head (map (fn [(p : vec3)] (+ p [0.0 1.0 0.5])) previous)]
            {:head head :points (array/concat walk.points head)})))
      history trail.points] history)"#);
    let (_, program) = tp::composition_core(&value);
    let prepared = tp::prepare(&program);
    for t in [0.0, 1.0, 2.0] {
        let live = input::at_time(t);
        let expected = tp::ok(c::execute(&prepared, &live, &c::Options { strict: true, ..Default::default() }));
        let ran = Arc::new(AtomicUsize::new(0));
        let calls = ran.clone();
        let resident: Arc<dyn c::Resident> = Arc::new(Observe { base: host::resident(false, true, &h), one_by_one: false, seen: Box::new(move |seen| {
            if let Seen::Unfold(Some(_)) = seen { calls.fetch_add(1, Ordering::Relaxed); }
        }) });
        let actual = tp::ok(c::execute(&prepared, &live, &c::Options { strict: true, resident: Some(resident.clone()), ..Default::default() }));
        assert_eq!(tp::ok(c::host_value(&*resident, &actual)), expected);
        resident.close();
        assert_eq!(ran.load(Ordering::Relaxed), 1,
            "an exact device-mapped head must unfold");
    }
    host::close(&h);
}

fn resident_state() {
    let Some(gpu) = start() else { return };
    let h = host::create(&|| 0.0, &gpu);
    let value = tp::composition_value(r#"(state [previous (exact (array/vec3 262144 [0.0 0.0 0.0]))]
        (map (fn [(p : vec3)] (+ p [1.0 0.5 0.25])) previous))"#);
    let (root, program) = tp::composition_core(&value);
    let prepared = tp::prepare(&program);
    let state = flow_eval::create_state();
    let owner = mem::plan_in(mem::Pool::Device, "flow_gpu.held");
    let before = owner.bytes();
    let mut last = Value::NoGeo;
    for frame in 0..32 {
        let live = input::Frame { frame, tick: frame, ..input::at_time(frame as f64 / 60.) };
        tp::ok(flow_eval::residual::bind_live(root, &live, Some(&state)));
        let resident = host::resident(false, true, &h);
        last = tp::ok(c::execute(&prepared, &live, &c::Options { root: Some(root), strict: true, resident: Some(resident.clone()), ..Default::default() }));
        assert!(flow_eval::device::held_by_device(&last));
        resident.close();
        assert_eq!(host::stats(&h).payload_readback_bytes, 0, "state read back at frame {frame}");
        assert!(owner.bytes() - before <= 6 * run::size_class(262144 * 3 * 4), "old state buffers retained at frame {frame}: {} bytes", owner.bytes() - before);
    }
    let materialised = flow_eval::device::thaw(&last);
    assert_eq!(array(&materialised).len(), 262144 * 3);
    assert!(array(&materialised).chunks_exact(3).all(|p| p == [32.0, 16.0, 8.0]));
    // CPU placement can peek this frame's device result or advance the next frame.
    for frame in [31, 32] {
        let live = input::Frame { frame, tick: frame, ..input::at_time(frame as f64 / 60.) };
        tp::ok(flow_eval::residual::bind_live(root, &live, Some(&state)));
        let cpu = tp::ok(c::execute(&prepared, &live, &c::Options { root: Some(root), strict: true, ..Default::default() }));
        assert_eq!(array(&cpu).len(), 262144 * 3);
        let step = (frame + 1) as f64;
        assert!(array(&cpu).chunks_exact(3).all(|p| p == [step, step * 0.5, step * 0.25]));
    }
    host::close(&h);
}

// Two successive gathers exercise both scope-local and cross-frame grid residency.
const STENCIL: &str = include_str!("stencil.rays");

fn stencil_frame(n: i64) -> input::Frame {
    input::Frame { frame: n, tick: n, ..input::at_time(n as f64 / 60.) }
}

fn resident_range_past_float32_limit() {
    let Some(gpu) = start() else { return };
    let host = host::create(&|| 0.0, &gpu);
    let resident = host::resident(true, true, &host);
    let count = (1 << 24) + 257;
    let program = tp::compile(&format!(
        "(map (fn [(i : int)] (float (int/mod (int/add i (frame/index)) 4093))) (array/range {count} :type int))"
    ));
    let live = stencil_frame(1);
    let ty = flow_syntax::ty::Ty::Array(Box::new(flow_syntax::ty::Ty::Float));
    let before = host::stats(&host).resident_dispatches;
    let device = tp::ok(resident.invoke_all(&program, &[ty], &[], &[], &live)).expect("large range must stay on the GPU");
    let Value::List(outputs) = device else { panic!("expected one output") };
    let output = tp::ok(resident.finish(&outputs[0]));
    let values = array(&output);
    assert_eq!(values.len(), count);
    for (index, &v) in values.iter().enumerate() {
        assert_eq!(v, ((index + 1) % 4093) as f64, "cell {index}");
    }
    assert_eq!(host::stats(&host).resident_dispatches - before, 1);
    resident.close();
    host::close(&host);
}

fn resident_state_stencil() {
    let Some(gpu) = start() else { return };
    let h = host::create(&|| 0.0, &gpu);
    let (root, program) = tp::composition_core(&tp::composition_value(STENCIL));
    let prepared = tp::prepare(&program);
    let (state, cpu_state) = (flow_eval::create_state(), flow_eval::create_state());
    let mut published = Vec::new();
    for frame in 0..4 {
        let live = stencil_frame(frame);
        tp::ok(flow_eval::residual::bind_live(root, &live, Some(&state)));
        let resident: Arc<dyn c::Resident> = Arc::new(Observe {
            base: host::resident(true, true, &h),
            one_by_one: false,
            seen: Box::new(move |seen| {
                if let Seen::Keep(elapsed) = seen {
                    println!("64Â³ stencil frame {frame}, state keep: {elapsed:?}");
                }
            }),
        });
        let before = host::stats(&h);
        let start = std::time::Instant::now();
        let last = tp::ok(c::execute(&prepared, &live, &c::Options {
            root: Some(root), strict: true, resident: Some(resident.clone()), ..Default::default()
        }));
        let elapsed = start.elapsed();
        assert!(flow_eval::device::held_by_device(&last), "frame {frame}: stencil state left the device");
        resident.close();
        let after = host::stats(&h);
        assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes, "frame {frame}: grid read back");
        let dispatches = after.resident_dispatches - before.resident_dispatches;
        // The exact integer-seeded map is also a region on the first frame.
        assert!((2..=2 + i64::from(frame == 0)).contains(&dispatches), "frame {frame}: {dispatches} dispatches");
        println!("64Â³ stencil frame {frame}, two sweeps including keep: {elapsed:?}");
        published.push(last);
    }
    for (frame, held) in published.into_iter().enumerate() {
        let live = stencil_frame(frame as i64);
        tp::ok(flow_eval::residual::bind_live(root, &live, Some(&cpu_state)));
        let expected = tp::ok(c::execute(&prepared, &live, &c::Options { root: Some(root), strict: true, ..Default::default() }));
        let actual = flow_eval::device::thaw(&held);
        assert_eq!(array(&actual).len(), array(&expected).len());
        // The fixture's seed has max |g| = 100. Averaging cannot increase it.
        for (i, (&a, &b)) in array(&actual).iter().zip(array(&expected)).enumerate() {
            assert!((a - b).abs() <= 1e-5 * 100.0, "frame {frame}, cell {i}: device {a}, CPU {b}");
        }
    }
    host::close(&h);
}

fn volume_state_snapshot_keeps_its_gpu_buffer() {
    let Some(gpu) = start() else { return };
    let host = host::create(&|| 0.0, &gpu);
    let backend = host::backend(&host);
    let scope = || backend.residency_with_resolver(true, Some(Arc::new(|value| Ok(value.clone())))).unwrap();
    let first = scope();
    let ty = flow_syntax::ty::Ty::Array(Box::new(flow_syntax::ty::Ty::Vec3));
    let resident = first.executor();
    let seed = tp::ok(resident.fill(&ty, 513, &Value::Vec3(1., -2., 3.))).unwrap();
    let value = tp::ok(resident.keep(&seed)).unwrap();
    resident.close();
    let first_snapshot = flow_eval::device::thaw(&value);
    let second_snapshot = flow_eval::device::thaw(&value);
    assert!(same_identity(&first_snapshot, &second_snapshot));
    assert_eq!(array(&first_snapshot), [1., -2., 3.].repeat(513));

    let next = scope();
    let resident = next.executor();
    // Keeping another value reaps released buffers before trying to bind the prior step.
    let other = tp::ok(resident.fill(&ty, 513, &Value::Vec3(0., 0., 0.))).unwrap();
    let _kept = tp::ok(resident.keep(&other)).unwrap();
    assert_eq!(resident.capacity(&value), Some(513));
    assert_eq!(resident.capacity(&first_snapshot), Some(513));
    resident.close();
    host::close(&host);
    assert!(same_identity(&first_snapshot, &flow_eval::device::thaw(&value)));
}

fn warm_volume_state_reuses_device_buffers() {
    let Some(gpu) = start() else { return };
    let host = host::create(&|| 0.0, &gpu);
    let backend = host::backend(&host);
    let ty = flow_syntax::ty::Ty::Array(Box::new(flow_syntax::ty::Ty::Vec3));
    let mut previous = None;
    for frame in 0..6 {
        let before = host::stats(&host).buffer_creations;
        let scope = backend.residency_with_resolver(true, Some(Arc::new(|value| Ok(value.clone())))).unwrap();
        let resident = scope.executor();
        let scratch = tp::ok(resident.fill(&ty, 257, &Value::Vec3(1., 2., 3.))).unwrap();
        let state = tp::ok(resident.fill(&ty, 513, &Value::Vec3(frame as f64, 0., 0.))).unwrap();
        let kept = tp::ok(resident.keep(&state)).unwrap();
        if let Some(value) = &previous {
            assert_eq!(resident.capacity(value), Some(513));
        }
        assert_eq!(resident.capacity(&scratch), Some(257));
        resident.close();
        if frame >= 4 {
            assert_eq!(host::stats(&host).buffer_creations - before, 0, "frame {frame}");
        }
        previous = Some(kept);
    }
    host::close(&host);
}

fn same_identity(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::IntArray(a), Value::IntArray(b)) => Arc::ptr_eq(a, b),
        (Value::Floats(aw @ 1..=4, a), Value::Floats(bw, b)) if aw == bw => Arc::ptr_eq(a, b),
        _ => a == b,
    }
}
fn resident_value() {
    let Some(gpu) = start() else { return };
    let ws = tp::check_workspace(r#"(workspace w (graph g :context value
      (let* [tested (if (>= t 0.)
        (let* [mask (map (fn [(i : int)] (if (< (int/mod i 8) 5) 1 0))
                       (array/range (int t) :type int))
               kept (array/compact mask)
               points (map (fn [(i : int)] [(float i) 2.0 0.0]) kept)]
          {:points points :indices kept :count (array/count kept)})
        {:points (array/vec3 0) :indices (array/int 0) :count 0})] 0.)))"#);
    let evaluation = tp::ok(flow_eval::r#static(&ws, true, None));
    let records = &evaluation.records.iter().find(|(path, _)| path == &["g".to_owned(), "tested".to_owned()]).expect("tested record").1;
    let value = &records[0].1;
    let program = core_lower::lower(None, None, true, None, None, tp::residual(value)).expect("record lowering");
    let prepared = tp::prepare(&program);
    let h = host::create(&|| 0.0, &gpu);
    for count in [9000, 5001, 0, 16385, 1025] {
        for uint32 in [false, true] {
            let r = host::resident(uint32, true, &h);
            let before = host::stats(&h);
            let invoked = Arc::new(AtomicUsize::new(0));
            let reads = Arc::new(AtomicUsize::new(0));
            let calls = invoked.clone();
            let read_calls = reads.clone();
            let resident: Arc<dyn c::Resident> = Arc::new(Observe { base: r, one_by_one: true, seen: Box::new(move |seen| match seen {
                Seen::Invoke(Some(_)) => { calls.fetch_add(1, Ordering::Relaxed); }
                Seen::Finish(value, Ok(actual)) if !same_identity(actual, value) => { read_calls.fetch_add(1, Ordering::Relaxed); }
                _ => {}
            }) });
            let live = input::at_time(count as f64);
            let result = tp::ok(c::execute(&prepared, &live, &c::Options { strict: true, resident: Some(resident.clone()), ..Default::default() }));
            if count >= 256 {
                assert!(invoked.load(Ordering::Relaxed) >= 2);
                assert_eq!(reads.load(Ordering::Relaxed), 0);
            }
            let published = host::stats(&h);
            assert_eq!(published.payload_readback_bytes, before.payload_readback_bytes);
            if count >= 256 { assert!(published.count_readback_bytes > before.count_readback_bytes); }
            let materialised = tp::ok(c::host_value(&*resident, &result));
            assert_eq!(materialised, tp::ok(flow_eval::host::force_reference(value, &live, None, None, None)));
            let read = host::stats(&h);
            if count >= 256 { assert!(read.payload_readback_bytes > published.payload_readback_bytes); }
            assert_eq!(read.readback_bytes, read.payload_readback_bytes + read.bounds_readback_bytes);
            assert_eq!(read.status_readback_bytes, 4 * read.status_reads);
            resident.close();
        }
    }
    host::close(&h);
}

fn show2_weighted_birth_compaction_stays_resident() {
    let Some(gpu) = start() else { return };
    let prelude = include_str!("../../flow_sop/nodes/volume_ink_particles.rays");
    let hash_and_jitter = prelude.split_once("(defn ink_particle_position_step").unwrap().0;
    let sketch = include_str!("../../../sketches/heavy_ink_particle_show2.rays");
    let birth_picker = sketch.split_once("(defn ink2_birth_cell").unwrap().1
        .split_once("(graph particles").unwrap().0;
    let birth_bindings = sketch.split_once("mask (exact (map").unwrap().1
        .split_once("start (int/mul emit").unwrap().0;
    let source = format!(r#"(workspace weighted_births
      {hash_and_jitter}
      (defn ink2_birth_cell{birth_picker}
      (graph g :context value
        (let* [tested (if (>= t 0.)
          (let* [particle_seed 29317 frame (frame/index)
                 salt (int/add particle_seed (int/mul frame 103687))
                 cells (array/range 4096 :type int)
                 dye (exact (map (fn [(i : int)]
                         (cond (int/eq (int/mod i 4) 1) [2.0 0.0 0.0]
                               (int/eq (int/mod i 4) 2) [0.5 0.0 0.0]
                               :else [0.0 0.0 0.0])) cells))
                 emit 256 births (array/range emit :type int)
                 mask (exact (map{birth_bindings}
                 invalid (array/compact (exact (map (fn [(i : int)]
                             (if (or (int/lt i 0) (int/eq (int/mod i 4) 0)) 1
                               (if (int/eq (int/mod i 4) 3) 1 0))) fresh)))]
            {{:accepted count :invalid (array/count invalid) :fresh fresh}})
          {{:accepted 0 :invalid 0 :fresh (array/int 0)}})] 0.0)))"#);
    let workspace = tp::check_workspace(&source);
    let evaluation = tp::ok(flow_eval::r#static(&workspace, true, None));
    let records = &evaluation.records.iter().find(|(path, _)| path == &["g", "tested"]).unwrap().1;
    let value = &records[0].1;
    let program = core_lower::lower(None, None, true, None, None, tp::residual(value)).unwrap();
    let prepared = tp::prepare(&program);
    let live = tp::live_frame(1.0, 7);
    let Value::Record(expected) = tp::ok(flow_eval::host::force_reference(value, &live, None, None, None)) else {
        panic!("expected a birth record");
    };
    assert!(matches!(expected.get_str("accepted"), Some(Value::Int(n)) if *n > 1024 && *n < 2048));

    let h = host::create(&|| 0.0, &gpu);
    use flow_ir::flow_ir::gpu::Residency;
    let scope = host::resident_exact(&h);
    let resident = scope.executor();
    let options = c::Options { strict: true, resident: Some(resident.clone()), ..Default::default() };
    let Value::Record(actual) = tp::ok(c::execute(&prepared, &live, &options)) else {
        panic!("expected resident births");
    };
    assert_eq!(actual.get_str("accepted"), expected.get_str("accepted"));
    assert_eq!(actual.get_str("invalid"), Some(&Value::Int(0)));
    assert_eq!(resident.capacity(actual.get_str("fresh").unwrap()), Some(256));
    let stats = host::stats(&h);
    assert!(stats.resident_dispatches > 0);
    assert_eq!(stats.payload_readback_bytes, 0);
    resident.close();
    host::close(&h);
}

fn buffer(device: &b::Device, bytes: i64) -> b::Buffer {
    b::create_buffer(device, BufferDescriptor {
        label: Some("resident oracle".into()), size: bytes.max(4),
        usage: vec![BufferUsage::Storage, BufferUsage::CopySrc, BufferUsage::CopyDst],
    }, None).expect("native buffer")
}
fn counted() {
    let Some(gpu) = start() else { return };
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0.0, &device);
    let program = tp::fixtures(None, 4096).remove(0).1;
    let values = tp::ok(phost::prepare(&program, &phost::PrepareOptions { fast: true, ..Default::default() }, &input::at_time(1.0)));
    let kernel = tp::ok(emit::kernel(&emit::Options { fast: true, ..Default::default() }, &program));
    let runner = run::create(None, &gpu, &pipes, &kernel);
    let full = tp::ok(run::dispatch(&runner, &Default::default(), None, None, &values));
    let width = run::width(&full);
    let expected = tp::ok(run::readback(&full, None));
    for (count, mul, div) in [(0,1,1), (1,1,1), (255,1,1), (256,1,1), (257,1,1), (4096,1,1), (9999,1,1), (100,3,1), (171,3,2), (513,1,2)] {
        let n = values.count.min(count * mul / div);
        let out = buffer(&device, values.count * width * 4);
        let record = buffer(&device, 24);
        let cell = buffer(&device, 4);
        b::write_buffer(&out, 0, &vec![0xff; (values.count * width * 4) as usize]).expect("garbage output");
        b::write_buffer(&record, 0, &[7; 24]).expect("garbage count record");
        b::write_buffer(&cell, 0, &(count as u32).to_le_bytes()).expect("count cell");
        let commands = b::begin_commands(&queue).expect("commands");
        tp::ok(run::dispatch(&runner, &run::Options { commands: Some(commands.clone()), count: Some((cell.clone(), mul, div)), into: Some((out.clone(), record.clone())), ..Default::default() }, None, None, &values));
        let receipt = b::commit(&commands).expect("commit");
        b::complete_through(&queue, receipt.epoch).expect("complete");
        let words = b::read_buffer(&record, 0, 24).expect("count record");
        let words: Vec<i64> = words.chunks_exact(4).map(|w| u32::from_le_bytes(w.try_into().unwrap()) as i64).collect();
        assert_eq!(words, [n, 6*n, 1, 0, 0, 0], "counted {count} * {mul} / {div}");
        let actual = tp::ok(run::read_floats(&queue, &out, 0, values.count * width));
        assert_eq!(&actual[..(n * width) as usize], &array(&expected)[..(n * width) as usize]);
        for b in [&out, &record, &cell] { b::destroy_buffer(b).expect("destroy"); }
    }
    run::close(&runner, false);
    pipelines::close(&pipes);
}
fn compaction() {
    let Some(gpu) = start() else { return };
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0.0, &device);
    for n in [0i64, 1, 1023, 1024, 1025, 300_000] {
        for mode in 0..4 {
            let count_in = match mode { 1 => Some(n * 5 / 6), 3 => Some(n / 2), _ => None };
            let mask: Vec<f32> = (0..n).map(|i| {
                let keep = match mode { 2 => true, 3 => false, _ => (((i as u64 * 2654435761) >> 13) & 7) < 3 };
                if keep { 1.0 } else { 0.0 }
            }).collect();
            let m = buffer(&device, 4*n);
            let kept = buffer(&device, 4*n);
            let total = buffer(&device, 4);
            let cell = buffer(&device, 4);
            let blocks = buffer(&device, run::compact_blocks(n));
            let groups = buffer(&device, 12);
            let mut bytes = vec![0; (4*n).max(4) as usize];
            for (word, value) in bytes.chunks_exact_mut(4).zip(&mask) { word.copy_from_slice(&value.to_le_bytes()); }
            b::write_buffer(&m, 0, &bytes).expect("mask");
            let count = count_in.unwrap_or(n);
            b::write_buffer(&cell, 0, &(count as u32).to_le_bytes()).expect("count");
            let commands = b::begin_commands(&queue).expect("commands");
            tp::ok(run::compact(false, None, &commands, &pipes, &m, n, count_in.map(|_| &cell), &kept, &total, &blocks, &groups));
            let receipt = b::commit(&commands).expect("commit");
            b::complete_through(&queue, receipt.epoch).expect("complete");
            let expected: Vec<f64> = (0..count).filter(|i| mask[*i as usize] != 0.0).map(|i| i as f64).collect();
            let word = b::read_buffer(&total, 0, 4).expect("total");
            assert_eq!(u32::from_le_bytes(word.try_into().unwrap()) as usize, expected.len(), "compaction n={n} mode={mode}");
            let kept_bytes = b::read_buffer(&kept, 0, (4*expected.len()).max(4) as i64).expect("kept");
            let actual: Vec<f64> = kept_bytes.chunks_exact(4).take(expected.len()).map(|word| f32::from_le_bytes(word.try_into().unwrap()) as f64).collect();
            assert_eq!(actual, expected, "compaction n={n} mode={mode}");
            for b in [&m, &kept, &total, &cell, &blocks, &groups] { b::destroy_buffer(b).expect("destroy"); }
        }
    }
    pipelines::close(&pipes);
}

/// A mark set's borrow neither waits for the kernel nor reads its status; a later borrow settles it
/// once the queue has passed it.
fn shown_borrow_settles_late() {
    let Some(gpu) = start() else { return };
    let h = host::create(&|| 0.0, &gpu);
    let program = tp::fixtures(None, 1024).remove(0).1;
    let inputs = tp::ok(phost::prepare(&program, &Default::default(), &input::at_time(1.0)));
    let kernel = tp::ok(host::backend(&h).prepare(false, &program));
    let value = tp::ok(kernel.run(&inputs));
    let before = host::stats(&h).status_reads;
    assert!(tp::ok(host::output_shown(&h, &value)).is_some());
    assert_eq!(host::stats(&h).status_reads, before);
    // the waiting borrow completes the queue; later shown borrows find the status settled
    assert!(tp::ok(host::output(&h, &value)).is_some());
    let settled = host::stats(&h).status_reads;
    assert!(tp::ok(host::output_shown(&h, &value)).is_some());
    assert!(tp::ok(host::output_shown(&h, &value)).is_some());
    assert_eq!(host::stats(&h).status_reads, settled);
    drop(kernel);
    host::close(&h);
}

fn host_counters() {
    let Some(gpu) = start() else { return };
    drop(gpu);
    common::release_keepalive();
    let baseline = ogpu_core::impl_::live_handles().expect("native handles");
    {
        let Some(gpu) = start() else { return };
        let h = host::create(&|| 0.0, &gpu);
        let program = tp::fixtures(None, 1024).remove(0).1;
        let inputs = tp::ok(phost::prepare(&program, &Default::default(), &input::at_time(1.0)));
        let backend = host::backend(&h);
        let first = tp::ok(backend.prepare(false, &program));
        let value = tp::ok(first.run(&inputs));
        tp::ok(first.readback(&value));
        assert!(tp::ok(host::output(&h, &value)).is_some());
        let initial = host::stats(&h);
        assert_eq!((initial.runners_created, initial.runners_released, initial.status_reads), (1, 0, 1));
        // a dropped kernel releases its runner at once (a region prepared again every frame would
        // otherwise leave 64 dead producers with their buffers)
        drop(tp::ok(backend.prepare(false, &program)));
        let dropped = host::stats(&h);
        assert_eq!((dropped.runners_created, dropped.runners_released), (2, 1));
        // 64 live kernels evict the first one's runner
        let mut live = Vec::new();
        for _ in 0..64 {
            let kernel = tp::ok(backend.prepare(false, &program));
            tp::ok(kernel.run(&inputs));
            live.push(kernel);
        }
        let evicted = host::stats(&h);
        assert!(evicted.runners_created >= 65);
        assert_eq!(evicted.runners_released, evicted.runners_created - 64);
        // The program and its shared device-generated float range each compile once.
        assert_eq!((evicted.pipeline_compilations, evicted.status_reads), (2, 65));
        assert_eq!(evicted.buffer_creations, 65 * initial.buffer_creations);
        assert_eq!(evicted.input_uploads, 65 * initial.input_uploads);
        assert_eq!(evicted.input_uploaded_bytes, 65 * initial.input_uploaded_bytes);
        assert_eq!(evicted.readback_bytes, initial.readback_bytes);
        assert_eq!(initial.readback_bytes, 4096);
        assert!(tp::ok(host::output(&h, &value)).is_none());
        tp::ok(first.run(&inputs));
        let renewed = host::stats(&h);
        assert_eq!(renewed.runners_created, evicted.runners_created + 1);
        assert_eq!(renewed.runners_released, evicted.runners_released + 1);
        assert_eq!(renewed.status_reads, 66);
        host::close(&h);
        host::close(&h);
        let closed = host::stats(&h);
        assert_eq!(closed.runners_created, renewed.runners_created);
        assert_eq!(closed.runners_released, closed.runners_created);
        assert_eq!((closed.pipeline_compilations, closed.pipeline_releases), (2, 2));
        assert_eq!(closed.status_reads, renewed.status_reads);
        assert_eq!(closed.readback_bytes, initial.readback_bytes);
        assert_eq!(closed.buffer_creations, renewed.buffer_creations);
        assert_eq!(closed.input_uploads, renewed.input_uploads);
        assert_eq!(closed.input_uploaded_bytes, renewed.input_uploaded_bytes);
    }
    common::release_keepalive();
    assert_eq!(ogpu_core::impl_::live_handles().expect("native handles"), baseline);
}
fn resident_scenarios() {
    let Some(gpu) = start() else { return };
    drop(gpu);
    common::release_keepalive();
    let baseline = ogpu_core::impl_::live_handles().expect("native handles");
    resident_fold();
    resident_sibling_ints();
    resident_history();
    resident_value();
    counted();
    compaction();
    host_counters();
    shown_borrow_settles_late();
    common::release_keepalive();
    assert_eq!(ogpu_core::impl_::live_handles().expect("native handles"), baseline);
}
pub const CASES: &[(&str, fn())] = &[("show2_weighted_birth_compaction_stays_resident", show2_weighted_birth_compaction_stays_resident), ("resident_close_retires_at_completion_without_waiting", resident_close_retires_at_completion_without_waiting), ("resident_submissions_keep_independent_verdicts", resident_submissions_keep_independent_verdicts), ("resident_state", resident_state), ("resident_state_stencil", resident_state_stencil), ("resident_range_past_float32_limit", resident_range_past_float32_limit), ("volume_state_snapshot_keeps_its_gpu_buffer", volume_state_snapshot_keeps_its_gpu_buffer), ("warm_volume_state_reuses_device_buffers", warm_volume_state_reuses_device_buffers), ("resident_unfold", resident_unfold), ("resident_scenarios", resident_scenarios)];
