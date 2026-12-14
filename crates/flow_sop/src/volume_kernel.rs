//! Bridge between cooked `Payload::Volume` values and Lisp volume records / packed grid arrays
//! (specification/volume.md sections 2, 3 and 7).
use std::fmt::Write as _;
use std::sync::{Arc, Mutex};

use flow_eval as E;
use flow_ir::flow_ir::{executor, gpu, Sink};
use flow_syntax::symbol::Symbol;
use flow_syntax::ty;
use flow_syntax::value::{self as V, Value};
use rays_diagnostic::Diagnostic;
use rays_math::text_array::TextArray;
use rdk_ops::volume_raster::{self, GridBox};
use sop::context;
use sop::node::{self, build, CookMode, Cooked};
use sop::payload;
use sop::volume;

use crate::attribute_kernel::{self as ak, GeometryLookup};
use crate::lisp_node as ln;

pub type VolumeLookup = Arc<dyn Fn(i64) -> Option<volume::T> + Send + Sync>;

pub fn lookup(payloads: &[payload::T], sources: &[i64]) -> VolumeLookup {
    let payloads = Arc::new(payloads.to_vec());
    let sources = sources.to_vec();
    Arc::new(move |id| sources.iter().position(|s| *s == id).and_then(|i| payload::volume(&payloads[i]).ok()))
}

pub fn geometry_lookup(payloads: &[payload::T], sources: &[i64]) -> GeometryLookup {
    let payloads = Arc::new(payloads.to_vec());
    let sources = sources.to_vec();
    Arc::new(move |id| sources.iter().position(|s| *s == id).and_then(|i| payload::geometry(&payloads[i]).ok()))
}

pub fn volume_id(value: &Value) -> Option<i64> {
    match value {
        Value::Deferred(t, id) if ty::is_volume(t) => Some(*id),
        _ => None,
    }
}

fn text_of(value: &Value) -> Option<String> {
    match value {
        Value::Text(bytes) => std::str::from_utf8(bytes).ok().map(str::to_owned),
        _ => None,
    }
}

fn err<R>(code: &str, message: &str) -> Result<R, Diagnostic> {
    Err(V::fail(code, message))
}

fn not_cooked<R>() -> Result<R, Diagnostic> {
    err("E_DATA_SOURCE", "A volume source was not cooked before evaluation.")
}

fn grid_request(volumes: &VolumeLookup, args: &V::Record) -> Result<(volume::T, String, usize), Diagnostic> {
    let (Some(id), Some(name)) = (args.get_str("volume").and_then(volume_id), args.get_str("grid").and_then(text_of)) else {
        return err("E_VOLUME", "sop/volume_grid needs a volume and grid name.");
    };
    let Some(v) = volumes(id) else { return not_cooked() };
    let want = match args.get_str("type").and_then(text_of).as_deref() {
        None | Some("float") => 1,
        Some("vec3") => 3,
        Some(other) => return err("E_VOLUME", &format!("Volume grid type must be float or vec3, not {other}.")),
    };
    Ok((v, name, want))
}

/// Bind an unread solver grid as a packed kernel table without materializing the volume.
pub(crate) fn resident_grid(volumes: &VolumeLookup, value: &Value) -> Option<(Value, i64)> {
    let (Value::Struct(g) | Value::Source(g)) = value else { return None };
    if g.name != "sop/volume_grid" { return None; }
    let (v, name, want) = grid_request(volumes, &g.fields).ok()?;
    if volume::on_host(&v) { return None; }
    let (_, grid) = volume::device(&v).iter().find(|(n, grid)| n == &name && grid.components == want)?;
    let held = Value::Floats(want, grid.handle.clone());
    E::device::held_by_device(&held).then_some((held, volume::cells(&v)))
}

/// Resolve volume read sources (`sop/volume_shape`, `sop/volume_grid`, `sop/volume_has_grid`,
/// `sop/volume_grid_type`, `sop/volume_grid_names`, and `$core/cooked` volume handles).
/// Returns `None` for values that are not volume sources so the caller falls through.
pub fn resolve(volumes: &VolumeLookup, value: &Value) -> Option<Result<Value, Diagnostic>> {
    match value {
        Value::Source(g) if g.name == "sop/volume_shape" => {
            let args = &g.fields;
            let Some(id) = args.get_str("volume").and_then(volume_id) else {
                return Some(err("E_VOLUME", "sop/volume_shape needs a cooked volume."));
            };
            let Some(component) = args.get_str("component").and_then(text_of) else {
                return Some(err("E_VOLUME", "sop/volume_shape needs a shape component."));
            };
            let v = match volumes(id) { Some(v) => v, None => return Some(not_cooked()) };
            let r = volume::resolution(&v);
            let o = volume::origin(&v);
            let s = volume::size(&v);
            Some(match component.as_str() {
                "nx" => Ok(Value::Int(r[0])),
                "ny" => Ok(Value::Int(r[1])),
                "nz" => Ok(Value::Int(r[2])),
                "origin" => Ok(Value::Vec3(o[0], o[1], o[2])),
                "size" => Ok(Value::Vec3(s[0], s[1], s[2])),
                _ => err("E_VOLUME", &format!("Unknown volume shape component {component}.")),
            })
        }
        Value::Struct(g) | Value::Source(g) if g.name == "sop/volume_grid" => {
            let (v, name, want) = match grid_request(volumes, &g.fields) {
                Ok(request) => request,
                Err(diagnostic) => return Some(Err(diagnostic)),
            };
            let Some(grid) = volume::find(&v, &name) else {
                return Some(err("E_VOLUME", &format!("Volume has no grid {name:?}.")));
            };
            if grid.components != want {
                let actual = if grid.components == 1 { "float" } else { "vec3" };
                let expected = if want == 1 { "float" } else { "vec3" };
                return Some(err("E_VOLUME", &format!("Volume grid {name:?} has type {actual}; requested {expected}.")));
            }
            Some(Ok(Value::Floats(grid.components, grid.values.clone())))
        }
        Value::Source(g) if g.name == "sop/volume_has_grid" => {
            let args = &g.fields;
            let (Some(id), Some(name)) = (args.get_str("volume").and_then(volume_id), args.get_str("grid").and_then(text_of)) else {
                return Some(err("E_VOLUME", "sop/volume_has_grid needs a volume and grid name."));
            };
            let v = match volumes(id) { Some(v) => v, None => return Some(not_cooked()) };
            let requested = args.get_str("type").and_then(text_of);
            let found = volume::grid_types(&v).iter().any(|(n, components)| n == &name && match requested.as_deref() {
                None => true,
                Some("float") => *components == 1,
                Some("vec3") => *components == 3,
                Some(_) => false,
            });
            Some(Ok(Value::Bool(found)))
        }
        Value::Source(g) if g.name == "sop/volume_grid_type" => {
            let args = &g.fields;
            let (Some(id), Some(name)) = (args.get_str("volume").and_then(volume_id), args.get_str("grid").and_then(text_of)) else {
                return Some(err("E_VOLUME", "sop/volume_grid_type needs a volume and grid name."));
            };
            let v = match volumes(id) { Some(v) => v, None => return Some(not_cooked()) };
            let label = match volume::grid_types(&v).iter().find(|(n, _)| n == &name) {
                Some((_, 1)) => "float",
                Some((_, 3)) => "vec3",
                _ => "",
            };
            Some(Ok(Value::Text(label.as_bytes().into())))
        }
        Value::Source(g) if g.name == "sop/volume_grid_names" => {
            let args = &g.fields;
            let Some(id) = args.get_str("volume").and_then(volume_id) else {
                return Some(err("E_VOLUME", "sop/volume_grid_names needs a cooked volume."));
            };
            let v = match volumes(id) { Some(v) => v, None => return Some(not_cooked()) };
            let names: Vec<Vec<u8>> = volume::grid_types(&v).iter().map(|(n, _)| n.as_bytes().to_vec()).collect();
            Some(Ok(Value::TextArray(Arc::new(TextArray::from(names)))))
        }
        Value::Source(g) if g.name == "$core/cooked" && ty::is_volume(&g.ty) && g.fields.len() == 1 && g.fields[0].0 == "id" => {
            match &g.fields[0].1 {
                Value::Int(id) if volumes(*id).is_some() => Some(Ok(Value::Deferred(g.ty.clone(), *id))),
                Value::Int(_) => Some(not_cooked()),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Package the non-handle arguments of a `Lowering::Volume` op into one record value so `executor`
/// forces them in one pass.
pub fn data(args: &[(Symbol, Value)]) -> Value {
    let fields: Vec<(Symbol, Value)> = args
        .iter()
        .filter(|(_, v)| !matches!(v, Value::Deferred(t, _) if ty::is_cooked(t)))
        .cloned()
        .collect();
    Value::Record(fields.into())
}

pub fn op_key(operation: &str) -> &'static str {
    match operation {
        "sop/volume_pack" => "flow.volume_pack",
        "sop/volume_with_grid" => "flow.volume_with_grid",
        "sop/volume_slice_image" => "flow.volume_slice_image",
        _ => "flow.volume",
    }
}

pub fn op_label(operation: &str) -> &'static str {
    match operation {
        "sop/volume_pack" => "Pack volume",
        "sop/volume_with_grid" => "Write volume grid",
        "sop/volume_slice_image" => "Volume slice image",
        _ => "Volume",
    }
}

fn record_box(fields: &V::Record) -> Result<GridBox, Diagnostic> {
    let int_field = |name: &str| -> Result<i64, Diagnostic> {
        match fields.get_str(name) {
            Some(Value::Int(n)) => Ok(*n),
            _ => err("E_VOLUME", &format!("Volume record needs integer :{name}.")),
        }
    };
    let vec3_field = |name: &str| -> Result<[f64; 3], Diagnostic> {
        match fields.get_str(name) {
            Some(Value::Vec3(x, y, z)) => Ok([*x, *y, *z]),
            _ => err("E_VOLUME", &format!("Volume record needs vec3 :{name}.")),
        }
    };
    Ok(GridBox {
        resolution: [int_field("nx")?, int_field("ny")?, int_field("nz")?],
        origin: vec3_field("origin")?,
        size: vec3_field("size")?,
    })
}

fn pack_record(fields: &V::Record) -> Result<volume::T, Diagnostic> {
    let GridBox { resolution, origin, size } = record_box(fields)?;
    let on_device = fields.iter().any(|(_, val)| E::device::held_by_device(val));
    if on_device {
        let cells = volume::cell_count(resolution)?;
        let mut grids = Vec::new();
        for (name, val) in fields.iter() {
            if matches!(name.as_str(), "nx" | "ny" | "nz" | "origin" | "size") {
                continue;
            }
            let (components, handle) = match val {
                Value::Floats(components @ (1 | 3), xs) => (*components, xs.clone()),
                _ => return err("E_VOLUME", &format!("Volume grid {name} must be (array float) or (array vec3).")),
            };
            if !E::device::held_by_device(val) && handle.len() != cells * components {
                return err("E_VOLUME", &format!("Volume grid {name} must hold {components} values per cell."));
            }
            let held = val.clone();
            let read: Arc<dyn Fn() -> Result<Arc<Vec<f64>>, Diagnostic> + Send + Sync> = Arc::new(move || match E::device::try_thaw(&held)? {
                Value::Floats(_, xs) => Ok(xs),
                _ => err("E_VOLUME", "A device volume grid did not read back as a float array."),
            });
            grids.push((name.as_str().to_owned(), volume::device_grid(components, handle, read)?));
        }
        return volume::create_device(resolution, origin, size, grids);
    }
    let mut grids = Vec::new();
    for (name, val) in fields.iter() {
        if matches!(name.as_str(), "nx" | "ny" | "nz" | "origin" | "size") {
            continue;
        }
        let grid = match val {
            Value::Floats(components @ (1 | 3), xs) => volume::grid_shared(*components, xs.clone())?,
            _ => return err("E_VOLUME", &format!("Volume grid {name} must be (array float) or (array vec3).")),
        };
        grids.push((name.as_str().to_owned(), grid));
    }
    volume::create(resolution, origin, size, grids)
}

pub(crate) fn point_binner(gpu: gpu::Config) -> sop::volume_raster_nodes::DevicePointBinner {
    Arc::new(move |geometry, bounds, attribute, name| {
        let Some(points) = ak::resident_vec3(geometry, "P") else { return Ok(None) };
        let weights = if attribute.is_empty() {
            None
        } else {
            let Some(weights) = ak::resident_point_weights(geometry, attribute) else { return Ok(None) };
            Some(weights)
        };
        if matches!(name, "nx" | "ny" | "nz" | "origin" | "size") {
            return Ok(None);
        }
        bin_point_grid(&gpu, bounds, &Value::Floats(3, points),
                       rdk_core::geometry::point_count(geometry), weights.as_ref(), name)
    })
}

fn bin_point_grid(
    gpu: &gpu::Config, bounds: GridBox, points: &Value, count: i64, weights: Option<&Value>, name: &str,
) -> Result<Option<volume::T>, Diagnostic> {
    let [nx, ny, nz] = bounds.resolution;
    if bounds.resolution.iter().any(|&n| u32::try_from(n).is_err()) {
        return Ok(None);
    }
    let grid = gpu::PointBinGrid {
        resolution: [nx as u32, ny as u32, nz as u32],
        origin: bounds.origin.map(|x| x as f32),
        size: bounds.size.map(|x| x as f32),
    };
    let Some(scope) = gpu.backend.as_ref().and_then(|b| b.residency(true)) else { return Ok(None) };
    let executor = scope.executor();
    let result = (|| {
        let Some(values) = scope.point_bins(grid, points, count, weights)? else { return Ok(None) };
        let Some(held) = executor.keep(&values)?.filter(E::device::held_by_device) else { return Ok(None) };
        let vec3 = |[x, y, z]: [f64; 3]| Value::Vec3(x, y, z);
        let fields = vec![
            ("nx".into(), Value::Int(nx)), ("ny".into(), Value::Int(ny)), ("nz".into(), Value::Int(nz)),
            ("origin".into(), vec3(bounds.origin)), ("size".into(), vec3(bounds.size)), (name.into(), held),
        ];
        pack_record(&fields.into()).map(Some)
    })();
    executor.close();
    result
}

fn bin_dye(
    fields: &V::Record, count: i64, scalar: bool, gpu: Option<&gpu::Config>, ctx: &context::T,
) -> Result<volume::T, Diagnostic> {
    let bounds = record_box(fields)?;
    let Some(points @ Value::Floats(3, _)) = fields.get_str("position") else {
        return err("E_VOLUME", "Particle bins need a position vec3 array.");
    };

    let (name, ty, components) = if scalar { ("density", "float", 1) } else { ("dye", "vec3", 3) };
    let Some(weights @ Value::Floats(width, _)) = fields.get_str(name) else {
        return err("E_VOLUME", "Particle bins need dye vec3 or density float weights.");
    };
    if *width != components {
        return err("E_VOLUME", "Particle bin weights have the wrong number of components.");
    }
    if let Some(gpu) = gpu
        && let Some(binned) = bin_point_grid(gpu, bounds, points, count, Some(weights), name)?
    {
        return Ok(binned);
    }
    let points = E::device::try_thaw(points)?;
    let weights = E::device::try_thaw(weights)?;
    let empty = Value::IntArray(Arc::new(vec![]));
    let mesh = crate::topology_kernel::mesh(&[
        ("points".into(), points), ("vertex_points".into(), empty.clone()),
        ("primitive_offsets".into(), Value::IntArray(Arc::new(vec![0]))), ("kinds".into(), empty),
    ])?;
    if rdk_core::geometry::point_count(&mesh) != count {
        return err("E_VOLUME", "Particle bin count does not match the positions array.");
    }
    let weighted = ak::write(context::grain(ctx), rdk_core::attribute::Owner::Point, ty, name, &weights, &mesh)?;
    let (components, values) = volume_raster::from_points(&weighted, bounds, name, Some(context::cancel_token(ctx)))
        .map_err(|error| sop::support::structured_rdk_error(&error))?;
    volume::create(bounds.resolution, bounds.origin, bounds.size, vec![(name.into(), volume::grid(components, values)?)])
}
fn with_grid(base: &volume::T, name: &str, values: &Value) -> Result<volume::T, Diagnostic> {
    let new_grid = match values {
        Value::Floats(1, xs) => volume::grid(1, (**xs).clone())?,
        Value::Floats(3, xs) => volume::grid(3, (**xs).clone())?,
        _ => return err("E_VOLUME", "sop/volume_with_grid values must be (array float) or (array vec3)."),
    };
    // Share every unchanged grid's Arc and data_id so session / pool accounting charges them once.
    let mut grids: Vec<(String, volume::Grid)> = volume::grids(base).to_vec();
    if let Some((_, existing)) = grids.iter_mut().find(|(n, _)| n == name) {
        *existing = new_grid;
    } else {
        grids.push((name.to_owned(), new_grid));
    }
    volume::create(volume::resolution(base), volume::origin(base), volume::size(base), grids)
}

pub fn cook_op(
    operation: &str,
    args: &[(Symbol, Value)],
    forced: &V::Record,
    volumes: &VolumeLookup,
    ctx: &context::T,
    gpu: Option<&gpu::Config>,
) -> Result<Cooked, Diagnostic> {
    match operation {
        "sop/volume_pack" => match forced.get_str("record") {
            Some(Value::Record(fields)) => Ok(Cooked { payload: payload::T::Volume(pack_record(fields)?), instances: None }),
            _ => err("E_VOLUME", "sop/volume_pack needs a volume record."),
        },
        "sop/volume_bin_dye" => match (forced.get_str("record"), forced.get_str("count")) {
            (Some(Value::Record(fields)), Some(Value::Int(count))) => {
                let scalar = matches!(forced.get_str("scalar"), Some(Value::Bool(true)));
                Ok(Cooked { payload: payload::T::Volume(bin_dye(fields, *count, scalar, gpu, ctx)?), instances: None })
            }
            _ => err("E_VOLUME", "Particle bins need a volume shape, position and weight arrays and a point count."),
        },
        "sop/volume_with_grid" => {
            let Some(id) = args.iter().find(|(k, _)| k == "volume").and_then(|(_, v)| volume_id(v)) else {
                return err("E_VOLUME", "sop/volume_with_grid needs a volume.");
            };
            let base = volumes(id).ok_or_else(|| V::fail("E_DATA_SOURCE", "Volume input was not cooked."))?;
            let Some(name) = forced.get_str("grid").and_then(text_of) else {
                return err("E_VOLUME", "sop/volume_with_grid needs a grid name.");
            };
            let Some(values) = forced.get_str("values") else {
                return err("E_VOLUME", "sop/volume_with_grid needs grid values.");
            };
            Ok(Cooked { payload: payload::T::Volume(with_grid(&base, &name, values)?), instances: None })
        }
        "sop/volume_slice_image" => {
            let Some(Value::Int(width)) = forced.get_str("width") else {
                return err("E_IMAGE", "sop/volume_slice_image needs an integer width.");
            };
            let Some(Value::Int(height)) = forced.get_str("height") else {
                return err("E_IMAGE", "sop/volume_slice_image needs an integer height.");
            };
            let Some(Value::Floats(4, rgba)) = forced.get_str("rgba") else {
                return err("E_IMAGE", "sop/volume_slice_image needs a vec4 pixel array.");
            };
            let img = sop::image::of_vec4(ctx, *width, *height, rgba)?;
            Ok(Cooked { payload: payload::T::Image(img), instances: None })
        }
        _ => err("E_VOLUME", &format!("Unknown volume operator {operation}.")),
    }
}

/// A volume record whose array fields stay on the device: each is kept past the scope as a placeholder
/// with a lazy host reader (`flow_eval::device`); arrays the device does not hold are read as usual.

fn resident_record(resident: &dyn flow_ir::core_exec::Resident, value: &Value) -> Result<Value, Diagnostic> {
    Ok(match value {
        Value::Record(fields) => {
            let kept = fields.iter().map(|(name, field)| Ok((*name, resident_record(resident, field)?)));
            Value::Record(kept.collect::<Result<Vec<_>, Diagnostic>>()?.into())
        }
        Value::Floats(1 | 3, _) => match resident.keep(value)? {
            Some(placeholder) if E::device::held_by_device(&placeholder) => placeholder,
            _ => resident.finish(value)?,
        },
        other => flow_ir::core_exec::host_value(resident, other)?,
    })
}

static NEXT_SOLVER_REVISION: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

fn solver_revision() -> u64 {
    NEXT_SOLVER_REVISION.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// What the ring keeps for a step it may replay: the payload the step published and the state writes it made.
/// `owner` and `revision` name the solver node and its graph and input version, so only that solver replays it.
struct ReplayEntry {
    payload: payload::T,
    writes: E::StepWrites,
    owner: u64,
    revision: u64,
}

impl flow_ir::flow_ir::gpu::Replay for ReplayEntry {
    /// Idle when no reader holds the published volume: its payload is the only strong reference to it.
    fn idle(&self) -> bool {
        matches!(&self.payload, payload::T::Volume(volume) if volume::holders(volume) == 1)
    }
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
}

/// Replay is on by default; `RAYS_SOLVER_REPLAY=0` is the off switch. The integer cases in `source_atlas` fail with it
/// on or off (they fail on the base too, see OPEN_ISSUES.md).
/// 0 follows the environment, 1 forces replay on, 2 off.
static REPLAY_FORCED: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

/// Turns replay on for this process (the solver benchmark's replay cases).
pub fn enable_replay() {
    REPLAY_FORCED.store(1, std::sync::atomic::Ordering::Relaxed);
}

/// Turns replay off for this process (the solver benchmark's evaluated cases).
pub fn disable_replay() {
    REPLAY_FORCED.store(2, std::sync::atomic::Ordering::Relaxed);
}

/// Set by `force_ink_replay`: ink steps publish their replay entries too.
static INK_REPLAY_FORCED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Test support: publish ink steps for replay as well. Ink never replays otherwise (its substep count is not recorded),
/// so a test of the replay cache must force it, and must switch it back off.
#[doc(hidden)]
pub fn force_ink_replay(on: bool) {
    INK_REPLAY_FORCED.store(on, std::sync::atomic::Ordering::Relaxed);
}

fn replay_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    match REPLAY_FORCED.load(std::sync::atomic::Ordering::Relaxed) {
        1 => true,
        2 => false,
        _ => *ON.get_or_init(|| !std::env::var_os("RAYS_SOLVER_REPLAY").is_some_and(|value| value == "0")),
    }
}

/// Replays the solver's last step from the ring when this node's cached entry for the next slot pair fits: the
/// frame after the last one, the same revision and a clean state. Installs the entry's writes in place and
/// returns its payload, with no evaluation and no scope.
fn replay_step(cooked: &mut CookState, gpu: &gpu::Config, frame: i64) -> Result<Option<Cooked>, Diagnostic> {
    if cooked.last.as_ref().map(|(previous, _)| previous + 1) != Some(frame) || !E::replay_clean(&cooked.state) {
        return Ok(None);
    }
    let Some(backend) = gpu.backend.as_ref() else { return Ok(None) };
    let (owner, revision) = (cooked.owner, cooked.revision);
    let accept = |found: &dyn flow_ir::flow_ir::gpu::Replay| {
        found.as_any().downcast_ref::<ReplayEntry>().is_some_and(|entry| entry.owner == owner && entry.revision == revision)
    };
    let Some(found) = backend.solver_replay(&accept) else { return Ok(None) };
    let Some(entry) = found.as_any().downcast_ref::<ReplayEntry>() else { return Ok(None) };
    let _install = flow_syntax::cook_profile::enter(flow_syntax::cook_profile::Phase::Publish);
    E::transaction(&cooked.state, &mut || {
        E::replay_writes(&cooked.state, &entry.writes, frame);
        Ok(())
    })?;
    let payload = entry.payload.clone();
    check_replay(cooked, frame, &payload)?;
    cooked.last = Some((frame, payload.clone()));
    Ok(Some(Cooked { payload, instances: None }))
}

/// The drift check: compares this evaluated or replayed step with the previous one (`RAYS_SOLVER_REPLAY_CHECK`).
fn check_replay(cooked: &mut CookState, frame: i64, payload: &payload::T) -> Result<(), Diagnostic> {
    if !replay_check() { return Ok(()); }
    let next = replay_frame(&cooked.state, payload);
    if let Some(previous) = cooked.replay.as_ref() {
        REPLAY_CHECKS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        if let Some(drift) = replay_drift(previous, &next) {
            return Err(V::fail("E_SOLVER_REPLAY_DRIFT", &format!("solver replay drift at frame {frame}: {drift}")));
        }
    }
    cooked.replay = Some(next);
    Ok(())
}

/// What a warm replay of one evaluated step must reproduce: the state plane after the step and the
/// published grids' component counts and lengths.
struct ReplayFrame {
    state: E::StateWitness,
    published: Vec<(String, usize, usize)>,
}

/// Opt-in parity check: `RAYS_SOLVER_REPLAY_CHECK=1` captures each evaluated step and compares it with the previous one.
static REPLAY_CHECK_FORCED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Turns the drift check on for this process (the solver benchmark's tracer case).
static REPLAY_CHECKS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// Steps compared by the drift check so far (a tracer run must compare at least one pair).
pub fn replay_checks() -> usize {
    REPLAY_CHECKS.load(std::sync::atomic::Ordering::Relaxed)
}

pub fn enable_replay_check() {
    REPLAY_CHECK_FORCED.store(true, std::sync::atomic::Ordering::Relaxed);
}

fn replay_check() -> bool {
    if REPLAY_CHECK_FORCED.load(std::sync::atomic::Ordering::Relaxed) { return true; }
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("RAYS_SOLVER_REPLAY_CHECK").is_some())
}

fn replay_frame(state: &E::State, payload: &payload::T) -> ReplayFrame {
    let published = match payload {
        payload::T::Volume(volume) => volume::device(volume).iter()
            .map(|(name, grid)| (name.clone(), grid.components, grid.handle.len())).collect(),
        _ => Vec::new(),
    };
    ReplayFrame { state: E::state_witness(state), published }
}

/// The first field where two consecutive evaluated steps disagree. A new source or a frame gap starts
/// a new sequence, so it is not compared.
fn replay_drift(previous: &ReplayFrame, next: &ReplayFrame) -> Option<String> {
    let (a, b) = (&previous.state, &next.state);
    if a.frame.map(|frame| frame + 1) != b.frame || a.source != b.source { return None; }
    if a.entries.len() != b.entries.len() {
        return Some(format!("entry count {} -> {}", a.entries.len(), b.entries.len()));
    }
    if a.pending != b.pending { return Some(format!("pending writes {} -> {}", a.pending, b.pending)); }
    for (index, ((key_a, kind_a), (key_b, kind_b))) in a.entries.iter().zip(&b.entries).enumerate() {
        if key_a != key_b { return Some(format!("entry {index} key {key_a} became {key_b}")); }
        if kind_a != kind_b { return Some(format!("entry {index} {key_a} changed value kind")); }
    }
    if a.host.is_some() != b.host.is_some() { return Some("host plane appeared or vanished".to_owned()); }
    if previous.published != next.published {
        return Some(format!("published grids {:?} -> {:?}", previous.published, next.published));
    }
    None
}

struct CookState {
    state: E::State,
    revision: u64,
    inputs: Vec<i64>,
    epoch: i64,
    ink_substeps: flow_ir::core_exec::InkSubsteps,
    last: Option<(i64, payload::T)>,
    replay: Option<ReplayFrame>,
    /// Names this solver node in the ring's cached entries.
    owner: u64,
}

#[cfg(test)]
thread_local! { static STATE_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) }; }

#[cfg(test)]
pub(crate) fn take_state_steps() -> usize { STATE_STEPS.replace(0) }

/// Build a cooked SOP node for `sop/volume_pack`, `sop/volume_with_grid`, or `sop/volume_slice_image`.
#[allow(clippy::too_many_arguments)]
pub fn node(
    operation: &str,
    args: &[(Symbol, Value)],
    sources: &[i64],
    inputs: &[node::T],
    state: Option<&E::State>,
    elems: Option<&[(Symbol, Value)]>,
    gpu: &gpu::Config,
    cooked_state: bool,
    reference: bool,
    strict: bool,
    approx: &flow_check::workspace::Paths,
    key_prefix: &str,
) -> Result<node::T, Diagnostic> {
    let data_val = data(args);
    let program = ak::prepare(None, strict, Some(approx.clone()), Some(Sink::SopInput), sources, inputs, &data_val)?;
    let mut parameters = format!("{key_prefix};{operation};");
    parameters.push_str(&String::from_utf8_lossy(&V::key_of(&|r| r.0, &data_val)));
    if let Some(st) = state {
        write!(parameters, "{}", E::state_stamp(st)).unwrap();
    }
    if let Some(el) = elems {
        parameters.push_str(&String::from_utf8_lossy(&V::key_of(&|r| r.0, &Value::Record(el.to_vec().into()))));
    }
    let threshold = args.iter().find(|(name, _)| *name == "sparse_threshold").map(|(_, v)| v.clone());
    let threshold_program = match &threshold {
        Some(value) if !matches!(value, Value::Float(_) | Value::Int(_)) =>
            Some(ak::prepare(None, strict, Some(approx.clone()), Some(Sink::SopInput), sources, inputs, value)?),
        _ => None,
    };
    let op_owned = operation.to_owned();
    let args_owned = args.to_vec();
    let sources_owned = sources.to_vec();
    let state_owned = state.cloned();
    let cooked = cooked_state.then(|| Mutex::new(CookState {
        state: E::create_state(), revision: solver_revision(), inputs: Vec::with_capacity(inputs.len()),
        epoch: 0, ink_substeps: Default::default(), last: None, replay: None, owner: solver_revision(),
    }));
    let gpu = gpu.clone();
    let elems_owned = elems.map(|e| e.to_vec());
    let mut deps = ak::dependencies(&data_val);
    if cooked.is_some() {
        use context::dependencies as d;
        deps = d::union(deps, d::union(d::one(d::Fact::Frame), d::one(d::Fact::CookState)));
    }
    Ok(build::make(
        build::Args {
            label: Some(op_label(operation).to_owned()),
            parameters: parameters.into_bytes(),
            cook_mode: CookMode::Generator,
            dependencies: deps,
            inputs: inputs.to_vec(),
            ..build::args(op_key(operation))
        },
        None,
        Arc::new(move |_node_id, ctx, payloads| {
            if context::cancelled(ctx) {
                return err("E_CANCELLED", "Volume kernel cancelled.");
            }
            let mut active = cooked.as_ref().map(|state| state.lock().unwrap_or_else(std::sync::PoisonError::into_inner));
            let epoch = context::state_epoch(ctx);
            let frame = context::frame(ctx);
            if let Some(state) = &mut active {
                let input_ids = payloads.iter().map(payload::data_id);
                let changed = !state.inputs.iter().copied().eq(input_ids.clone());
                let reset = epoch != state.epoch || state.last.as_ref().is_some_and(|(previous, _)| frame < *previous);
                let discontinuity = state.last.as_ref().is_some_and(|(previous, _)| frame > previous.saturating_add(1));
                if reset {
                    E::reset_state(&state.state, true);
                    state.epoch = epoch;
                    state.ink_substeps = Default::default();
                    state.last = None;
                }
                if reset || discontinuity || changed {
                    state.revision = solver_revision();
                    state.inputs.clear();
                    state.inputs.extend(input_ids);
                }
                if let Some((_, payload)) = state.last.as_ref().filter(|(previous, _)| frame == *previous) {
                    if !changed {
                        return Ok(Cooked { payload: payload.clone(), instances: None });
                    }
                    state.last = None;
                }
            }
            if let Some(cooked) = active.as_mut() {
                // Steps that ran ink transport were never published, so this finds nothing for them (they always evaluate).
                if let Some(hit) = replay_step(cooked, &gpu, frame)? {
                    return Ok(hit);
                }
            }
            let vols = lookup(payloads, &sources_owned);
            let geos = geometry_lookup(payloads, &sources_owned);
            let resolve: flow_ir::core_exec::ResolveFn = {
                let (vols, geos, ctx_c) = (vols.clone(), geos.clone(), ctx.clone());
                ln::resolver(Arc::new(move |v: &Value| {
                    resolve(&vols, v).unwrap_or_else(|| ak::resolve(Some(&ctx_c), &geos, v))
                }))
            };
            let mut options = executor::ForceOptions {
                resident: None,
                state: state_owned.clone(),
                elems: elems_owned.clone(),
                resolve: Some(resolve),
                reference,
                strict,
            };
            let force = |options: &executor::ForceOptions| {
                let cancel = context::cancel_token(ctx).clone();
                let mut forced = Err(V::fail("E_CANCELLED", "Volume kernel cancelled."));
                E::with_interrupt(Arc::new(move || rdk_core::cancel::is_cancelled(&cancel)), &mut || {
                    let _phase = flow_syntax::cook_profile::enter(flow_syntax::cook_profile::Phase::Evaluation);
                    forced = executor::force(&program, options, context::input(ctx));
                });
                let value = forced?;
                let _phase = flow_syntax::cook_profile::enter(flow_syntax::cook_profile::Phase::Publish);
                // A packed volume keeps its grids where the step left them (read to the host only when a
                // CPU consumer asks); anything else is packed from its host copy while the state keeps
                // its executor-owned grids.
                let value = match &options.resident {
                    Some(resident) if matches!(op_owned.as_str(), "sop/volume_pack" | "sop/volume_bin_dye") =>
                        resident_record(resident.as_ref(), &value)?,
                    Some(resident) => flow_ir::core_exec::host_value(resident.as_ref(), &value)?,
                    None => value,
                };
                match value {
                    Value::Record(fields) => cook_op(&op_owned, &args_owned, &fields, &vols, ctx, options.resident.as_ref().map(|_| &gpu)),
                    _ => err("E_VOLUME", "Volume kernel data must be a record."),
                }
            };
            let revision = active.as_ref().map(|state| state.revision);
            let base_resolve = options.resolve.clone().expect("volume resolver");
            let new_scope = |options: &mut executor::ForceOptions| {
                options.resolve = Some(base_resolve.clone());
                options.resident = None;
                if !gpu.fast || reference || (!cooked_state && !matches!(op_owned.as_str(), "sop/volume_pack" | "sop/volume_bin_dye")) { return None; }
                let fallback = base_resolve.clone();
                let vols = vols.clone();
                let resolve: flow_ir::core_exec::ResolveFn = Arc::new(move |value| {
                    match resident_grid(&vols, value) {
                        Some((held, _)) => Ok(held),
                        None => fallback(value),
                    }
                });
                let scope = gpu.backend.as_ref()?.residency_with_resolver(true, Some(resolve.clone()))?;
                if let Some(revision) = revision { scope.solver_revision(revision); }
                options.resolve = Some(resolve);
                Some(scope)
            };
            let Some(mut cooked) = active else {
                let scope = new_scope(&mut options);
                options.resident = scope.as_ref().map(|s| s.executor().clone());
                let result = force(&options);
                if let Some(scope) = scope { scope.executor().close(); }
                return result;
            };
            let mut scope = new_scope(&mut options);
            // Keep the previous post-step grids available to classify again on a retry.
            let mut sparse_tiles = None;
            if let (Some(scope), Some((_, payload::T::Volume(previous)))) = (&scope, &cooked.last) {
                let evaluated = match &threshold_program {
                    Some(program) => match executor::force(program, &options, context::input(ctx)) {
                        Ok(value) => Some(value),
                        Err(error) => { scope.executor().close(); return Err(error); }
                    },
                    None => threshold.clone(),
                };
                let threshold = match evaluated {
                    Some(Value::Float(value)) => value,
                    Some(Value::Int(value)) => value as f64,
                    _ => -1.0,
                };
                if threshold.is_finite() && threshold >= 0.0 {
                    let threshold = threshold.min(f64::from(f32::MAX)) as f32;
                    let device_grid = |name| volume::device(previous).iter().find(|(key, _)| key == name)
                        .map(|(_, grid)| Value::Floats(grid.components, grid.handle.clone()));
                    if let (Some(density), Some(velocity)) = (device_grid("dye").or_else(|| device_grid("density")), device_grid("velocity")) {
                        sparse_tiles = Some((volume::resolution(previous).map(|n| n as u32), density, velocity, threshold));
                    }
                }
            }
            let attach_tiles = |scope: &Option<Box<dyn gpu::Residency>>| -> Result<(), Diagnostic> {
                if let (Some(scope), Some((resolution, density, velocity, threshold))) = (scope, &sparse_tiles) {
                    if let Err(error) = scope.volume_tiles(*resolution, density, velocity, *threshold) {
                        scope.executor().close();
                        return Err(error);
                    }
                }
                Ok(())
            };
            attach_tiles(&scope)?;
            cooked.last = None;
            options.state = Some(cooked.state.clone());
            let step = |options: &executor::ForceOptions, history: Option<flow_ir::core_exec::InkSubsteps>| {
                flow_ir::core_exec::with_ink_transport(history.clone(), || E::transaction(&cooked.state, &mut || {
                    #[cfg(test)]
                    STATE_STEPS.set(STATE_STEPS.get() + 1);
                    let result = force(options);
                    if let Some(history) = &history {
                        use std::sync::atomic::Ordering::Relaxed;
                        if history.load(Relaxed) == flow_ir::core_exec::INK_SUBSTEPS_OVERFLOW {
                            history.store(0, Relaxed);
                            return Err(V::fail(flow_ir::core_exec::INK_TRANSPORT_RETRY, "Retry ink transport with its host-counted Courant schedule."));
                        }
                    }
                    result
                }))
            };
            options.resident = scope.as_ref().map(|s| s.executor().clone());
            let plans_before = flow_ir::core_exec::ink_plans();
            let mut result = step(&options, Some(cooked.ink_substeps.clone()));
            if result.as_ref().is_err_and(|d| d.code == flow_ir::core_exec::INK_TRANSPORT_RETRY) {
                // ponytail: replay out-of-range Courant steps with the host count in a fresh scope.
                if let Some(first) = scope.take() { first.executor().close(); }
                scope = new_scope(&mut options);
                // The host-counted schedule is another program: a fresh revision keeps the device step's scratch layout
                // (ranges sized for its intermediates) from backing outputs this step publishes.
                if let Some(retry) = &scope { retry.solver_revision(solver_revision()); }
                attach_tiles(&scope)?;
                options.resident = scope.as_ref().map(|s| s.executor().clone());
                result = step(&options, None);
            }
            let ink_step = flow_ir::core_exec::ink_plans() != plans_before;
            if let (Some(scope), Ok(step)) = (&scope, &result) {
                if replay_enabled() && (!ink_step || INK_REPLAY_FORCED.load(std::sync::atomic::Ordering::Relaxed)) {
                    if let Some(writes) = E::capture_writes(&cooked.state) {
                        scope.solver_publish(Arc::new(ReplayEntry { payload: step.payload.clone(), writes, owner: cooked.owner, revision: cooked.revision }));
                    }
                }
            }
            if let Some(scope) = scope { scope.executor().close(); }
            let result = result?;
            cooked.last = Some((frame, result.payload.clone()));
            check_replay(&mut cooked, frame, &result.payload)?;
            Ok(result)
        }),
    ))
}
