//! Device-selected Courant transport. The packed cell shader is the same Lisp update
//! in either schedule. The device chooses its timestep and enables only the needed passes.

use super::*;
use std::sync::atomic::Ordering::Relaxed;

// Every step records these slots. A step that needs more is retried on the host with its exact count (no clamp:
// a clamped donor transport leaves its CFL bound and blows up).
pub(super) const MAX_SUBSTEPS: u32 = 32;
const DISPATCH_BYTES: i64 = 12;

pub(super) struct Transport {
    extent: Buffer,
    spacing: [f64; 3],
    dt: f64,
    cap: u32,
    history: core_exec::InkSubsteps,
    /// the device's substep-overflow counter for this solver (the schedule kernel increments it on a clamp)
    last: InkCounter,
    /// the flux's non-finite flag: ink_flux_check writes it every step, after it is zeroed
    flux_bad: Buffer,
    /// the flux, one vec3 a cell
    flux: Buffer,
    parameters: Buffer,
    correction: Buffer,
    arguments: Buffer,
    seed: Buffer,
    scratch: Buffer,
    predicted: Option<Buffer>,
}

// Find the last float32 rate for which the old float64 calculation takes at most
// this many steps. Comparing against it on the GPU preserves both CFL boundaries.
fn rate_limit(dt: f64, limited: bool, count: u32) -> f32 {
    let (mut low, mut high) = (0, f32::MAX.to_bits());
    while low < high {
        let middle = low + (high - low).div_ceil(2);
        let courant = dt * f64::from(f32::from_bits(middle));
        let scaled = if limited { courant / 0.95 } else { courant };
        if scaled <= f64::from(count) && (!limited || count > 1 || courant <= 0.5) {
            low = middle;
        } else {
            high = middle - 1;
        }
    }
    f32::from_bits(low)
}

impl Scope {
    pub(super) fn ink_transport_plan(&self, rates: &Value, dye: &Value, flux: &Value, spacing: [f64; 3], dt: f64, limited: bool, history: core_exec::InkSubsteps) -> Result<Option<Value>, Diagnostic> {
        if self.s.borrow().ink_schedule_result.is_some() || self.s.borrow().ink_transport.is_some() || !self.live_ok()
            || !dt.is_finite() || dt < 0.0 || spacing.iter().any(|h| !h.is_finite() || *h <= 0.0)
        {
            return Ok(None);
        }
        let (Some(rates), Some(seed), Some(flux)) = (self.find(rates), self.find(dye), self.find(flux)) else { return Ok(None) };
        let n = rates.length;
        if !rates.known || !seed.known || n <= 0 || n * 3 >= 1 << 30 || seed.length != n || rates.kind != 1 || seed.kind != 3 || rates.half.get() || !flux.known || flux.length != n || flux.kind != 3 || flux.half.get() {
            return Ok(None);
        }
        let slot = self.half_slot();
        let scratch = |bytes| -> Result<Buffer, Diagnostic> {
            let p = self.alloc_with_trim(&slot, bytes, true, false)?;
            let buffer = p.0.clone();
            slot.spent.borrow_mut().push(p);
            Ok(buffer)
        };
        let parameter_storage = self.alloc(&slot, 32)?;
        let parameters = parameter_storage.0.clone();
        let params = self.placeholder(false, true, i64::MAX, None, &slot, &Ty::Array(Box::new(Ty::Vec4)), parameter_storage, None, 2);
        let correction = scratch(32)?;
        let flux_bad = scratch(12)?;
        // Reserve once for every possible warm bound, including an increase after a replay.
        let arguments = scratch(DISPATCH_BYTES * (3 + 2 * i64::from(MAX_SUBSTEPS)))?;
        // The recording always covers every substep slot; the device clamps the count to them.
        let cap = MAX_SUBSTEPS;
        let last = self.t.ink_last(&history)?;
        let original_storage = self.alloc_with_trim(&slot, n * 12, true, false)?;
        let alternate = original_storage.0.clone();
        let original = self.placeholder(false, true, i64::MAX, None, &slot, &Ty::Array(Box::new(Ty::Vec3)), original_storage, None, n);
        let predicted = if limited { Some(scratch(n * 12)?) } else { None };
        let extent = self.encode_extent(&rates.buffer.0, n)?;
        let mut state = self.s.borrow_mut();
        state.ink_transport = Some(Transport { extent, spacing, dt, cap, history, last, parameters, correction, arguments, seed: seed.buffer.0.clone(), flux: flux.buffer.0.clone(), flux_bad, scratch: alternate, predicted });
        Ok(Some(Value::Record(vec![("params".into(), params), ("original".into(), original)].into())))
    }

    pub(super) fn check_ink_transport(&self) -> Result<(), Diagnostic> {
        let (result, pending, counter) = {
            let state = self.s.borrow();
            (state.ink_schedule_result.clone(), state.ink_transport.is_some(), state.ink_last.clone())
        };
        if let Some((result, history)) = result {
            let count = self.read_count(&result)?;
            let (_, skipped) = match &counter { Some(counter) => self.t.note_ink_overflows(counter), None => (0, 0) };
            if std::env::var_os("RAYS_INK_SUBSTEPS").is_some() {
                eprintln!("ink-courant: {count} substeps");
            }
            self.s.borrow_mut().ink_schedule_result = None;
            if skipped != 0 {
                // a non-finite rate or flux: the device copied the seed, so the step kept its input dye. Not a retry.
                return Err(value::fail("E_NONFINITE", "Ink transport read a non-finite rate or flux; that step kept its input dye."));
            }
            // count 0 without a skip is a step needing more substeps than the slots: the host retries it exactly
            history.store(if count == 0 { core_exec::INK_SUBSTEPS_OVERFLOW } else { count as u32 }, Relaxed);
        } else if pending {
            // A declined packed kernel cannot evaluate with unwritten device parameters.
            self.s.borrow_mut().ink_transport = None;
            return Err(value::fail(core_exec::INK_TRANSPORT_RETRY, "Retry ink transport with its host-counted Courant schedule."));
        }
        Ok(())
    }
}

impl Transport {
    pub(super) fn uses(&self, tables: &[Option<(Buffer, i64)>]) -> bool {
        tables.iter().flatten().any(|(b, _)| same_buffer(b, &self.parameters))
    }

    pub(super) fn encode(
        &self, scope: &Scope, runner: &run::T, opts: &Options, input: &run::Bound<'_>,
        tables: &[Option<(Buffer, i64)>], values: &phost::Inputs,
    ) -> Result<i64, Diagnostic> {
        let Some((output, cell)) = &opts.into else { unreachable!("transport uses resident outputs") };
        let n = values.count;
        let index = |wanted| tables.iter().position(|bound| bound.as_ref().is_some_and(|(buffer, _)| same_buffer(buffer, wanted)));
        let (Some(g), Some(params)) = (index(&self.seed), index(&self.parameters)) else {
            return Err(value::fail("E_GPU", "Ink transport needs its seed and Courant plan on the device."));
        };
        let original = index(&self.scratch);
        if self.predicted.is_some() && original.is_none() {
            return Err(value::fail("E_GPU", "Limited ink transport needs its RK2 start field."));
        }
        let encoder = opts.encoder.as_ref().expect("transport uses the solver encoder");
        let tiles = opts.sparse_tiles.as_ref().map(|(_, arguments)| arguments);
        let (x, y, z) = run::dispatch_grid(n);
        let dense = [((x + run::GROUP - 1) / run::GROUP) as u32, y as u32, z as u32];
        let (copy_x, copy_y, copy_z) = run::dispatch_grid(n * 3);
        let copy = [((copy_x + run::GROUP - 1) / run::GROUP) as u32, copy_y as u32, copy_z as u32];
        let mut config = vec![self.cap, u32::from(tiles.is_some()), dense[0], dense[1], dense[2], copy[0], copy[1], copy[2]];
        for count in 1..=self.cap {
            let step = self.dt / f64::from(count);
            config.push(rate_limit(self.dt, self.predicted.is_some(), count).to_bits());
            config.extend(self.spacing.map(|h| ((step / h) as f32).to_bits()));
            config.push((step as f32).to_bits());
        }
        let bytes: Vec<u8> = config.into_iter().flat_map(u32::to_le_bytes).collect();
        // The flux check: zero the flag, then mark any non-finite flux component (classified by bits, so fast-math cannot fold it).
        run::encode_float_fill(encoder, &scope.t.0.pipelines, &self.flux_bad, 1, &[0.0; 3])?;
        let words = n * 3;
        let (fx, fy, fz) = run::dispatch_grid(words);
        let check_bytes: Vec<u8> = [words as u32, fx as u32].into_iter().flat_map(u32::to_le_bytes).collect();
        let check = pipelines::get(&scope.t.0.pipelines, kernels::ink_flux_check())?;
        gpu_r(b::set_pipeline(encoder, &check.pipeline))?;
        gpu_r(b::set_bytes(encoder, 1, &check_bytes))?;
        gpu_r(b::set_buffer(encoder, 0, &self.flux))?;
        gpu_r(b::set_buffer(encoder, 2, &self.flux_bad))?;
        gpu_r(b::dispatch_threads(encoder, (fx, fy, fz), (run::GROUP, 1, 1)))?;
        let compiled = pipelines::get(&scope.t.0.pipelines, kernels::ink_schedule())?;
        gpu_r(b::set_pipeline(encoder, &compiled.pipeline))?;
        gpu_r(b::set_bytes(encoder, 1, &bytes))?;
        for (binding, buffer) in [(0, &self.extent), (2, &self.parameters), (3, &self.correction), (4, &self.arguments), (5, tiles.unwrap_or(&self.extent)), (6, &self.last.buffer), (7, &self.flux_bad)] {
            gpu_r(b::set_buffer(encoder, binding, buffer))?;
        }
        gpu_r(b::dispatch_threads(encoder, (1, 1, 1), (1, 1, 1)))?;
        scope.s.borrow_mut().ink_schedule_result = Some((self.arguments.clone(), self.history.clone()));
        scope.s.borrow_mut().ink_last = Some(self.last.clone());
        if opts.sparse_tiles.is_some() {
            for buffer in [&self.scratch, output].into_iter().chain(self.predicted.iter()) {
                run::encode_float_fill(encoder, &scope.t.0.pipelines, buffer, n, &[0.0; 3])?;
            }
        }
        let mut opts = opts.clone();
        let mut bindings = tables.to_vec();
        let mut dispatches = 0;
        let mut dispatch = |substep: u32, stage: i64, old: &Buffer, source: &Buffer, target: &Buffer, correction: bool| {
            bindings[g] = Some((source.clone(), n * 3));
            if let Some(original) = original {
                bindings[original] = Some((old.clone(), n * 3));
            }
            bindings[params] = Some((if correction { self.correction.clone() } else { self.parameters.clone() }, 8));
            opts.into = Some((target.clone(), cell.clone()));
            opts.indirect = Some((self.arguments.clone(), DISPATCH_BYTES * (3 + i64::from(substep) * 2 + stage)));
            run::dispatch(runner, &opts, *input, Some(&|slot| bindings.get(slot as usize).cloned().flatten()), values)?;
            opts.reset_status = Some(false);
            dispatches += 1;
            Ok::<(), Diagnostic>(())
        };
        let ping = [output, &self.scratch];
        for i in 0..self.cap {
            let old = if i == 0 { &self.seed } else { ping[(i as usize - 1) % 2] };
            let next = ping[i as usize % 2];
            let source = if let Some(predicted) = &self.predicted {
                dispatch(i, 0, old, old, predicted, false)?;
                predicted
            } else {
                old
            };
            let correct = self.predicted.is_some();
            dispatch(i, 1, old, source, next, correct)?;
        }
        // An odd schedule ends in the published field. Even schedules copy its alternate once.
        let compiled = pipelines::get(&scope.t.0.pipelines, kernels::copy())?;
        let mut bound = [0; 12];
        run::put_i32(&mut bound, 0, (n * 3) as i32);
        gpu_r(b::set_pipeline(encoder, &compiled.pipeline))?;
        gpu_r(b::set_buffer(encoder, 0, &self.scratch))?;
        gpu_r(b::set_buffer(encoder, 1, output))?;
        gpu_r(b::set_bytes(encoder, 2, &bound))?;
        gpu_r(b::dispatch_threadgroups_indirect(encoder, &self.arguments, DISPATCH_BYTES, (run::GROUP, 1, 1)))?;
        // The seed copy: a skipped step's output is its input dye (the substeps dispatched nothing).
        gpu_r(b::set_buffer(encoder, 0, &self.seed))?;
        gpu_r(b::set_buffer(encoder, 1, output))?;
        gpu_r(b::set_bytes(encoder, 2, &bound))?;
        gpu_r(b::dispatch_threadgroups_indirect(encoder, &self.arguments, DISPATCH_BYTES * 2, (run::GROUP, 1, 1)))?;
        Ok(dispatches + 1)
    }
}
