//! Bridge between cooked `Payload::Volume` values and Lisp volume records / packed grid arrays
//! (specification/volume.md sections 2, 3 and 7).
use std::fmt::Write as _;
use std::sync::Arc;

use flow_eval as E;
use flow_ir::flow_ir::{executor, Sink};
use flow_syntax::symbol::Symbol;
use flow_syntax::ty;
use flow_syntax::value::{self as V, Value};
use rays_diagnostic::Diagnostic;
use rays_math::text_array::TextArray;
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
            let args = &g.fields;
            let (Some(id), Some(name)) = (args.get_str("volume").and_then(volume_id), args.get_str("grid").and_then(text_of)) else {
                return Some(err("E_VOLUME", "sop/volume_grid needs a volume and grid name."));
            };
            let v = match volumes(id) { Some(v) => v, None => return Some(not_cooked()) };
            let want = match args.get_str("type").and_then(text_of).as_deref() {
                None | Some("float") => 1usize,
                Some("vec3") => 3usize,
                Some(other) => return Some(err("E_VOLUME", &format!("Volume grid type must be float or vec3, not {other}."))),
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
            let found = volume::find(&v, &name).is_some_and(|grid| match requested.as_deref() {
                None => true,
                Some("float") => grid.components == 1,
                Some("vec3") => grid.components == 3,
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
            let label = match volume::find(&v, &name) {
                Some(grid) if grid.components == 1 => "float",
                Some(grid) if grid.components == 3 => "vec3",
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
            let names: Vec<Vec<u8>> = volume::grids(&v).iter().map(|(n, _)| n.as_bytes().to_vec()).collect();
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

fn pack_record(fields: &V::Record) -> Result<volume::T, Diagnostic> {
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
    let resolution = [int_field("nx")?, int_field("ny")?, int_field("nz")?];
    let origin = vec3_field("origin")?;
    let size = vec3_field("size")?;
    let mut grids = Vec::new();
    for (name, val) in fields.iter() {
        if matches!(name.as_str(), "nx" | "ny" | "nz" | "origin" | "size") {
            continue;
        }
        let grid = match val {
            Value::Floats(1, xs) => volume::grid(1, (**xs).clone())?,
            Value::Floats(3, xs) => volume::grid(3, (**xs).clone())?,
            _ => return err("E_VOLUME", &format!("Volume grid {name} must be (array float) or (array vec3).")),
        };
        grids.push((name.as_str().to_owned(), grid));
    }
    volume::create(resolution, origin, size, grids)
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
) -> Result<Cooked, Diagnostic> {
    match operation {
        "sop/volume_pack" => match forced.get_str("record") {
            Some(Value::Record(fields)) => Ok(Cooked { payload: payload::T::Volume(pack_record(fields)?), instances: None }),
            _ => err("E_VOLUME", "sop/volume_pack needs a volume record."),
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

/// Build a cooked SOP node for `sop/volume_pack`, `sop/volume_with_grid`, or `sop/volume_slice_image`.
#[allow(clippy::too_many_arguments)]
pub fn node(
    operation: &str,
    args: &[(Symbol, Value)],
    sources: &[i64],
    inputs: &[node::T],
    state: Option<&E::State>,
    elems: Option<&[(Symbol, Value)]>,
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
    let op_owned = operation.to_owned();
    let args_owned = args.to_vec();
    let sources_owned = sources.to_vec();
    let state_owned = state.cloned();
    let elems_owned = elems.map(|e| e.to_vec());
    let deps = ak::dependencies(&data_val);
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
            let vols = lookup(payloads, &sources_owned);
            let geos = geometry_lookup(payloads, &sources_owned);
            let resolve: flow_ir::core_exec::ResolveFn = {
                let (vols, geos, ctx_c) = (vols.clone(), geos.clone(), ctx.clone());
                ln::resolver(Arc::new(move |v: &Value| {
                    resolve(&vols, v).unwrap_or_else(|| ak::resolve(Some(&ctx_c), &geos, v))
                }))
            };
            let options = executor::ForceOptions {
                resident: None,
                state: state_owned.clone(),
                elems: elems_owned.clone(),
                resolve: Some(resolve),
                reference,
                strict,
            };
            let cancel = context::cancel_token(ctx).clone();
            let mut forced = Err(V::fail("E_CANCELLED", "Volume kernel cancelled."));
            E::with_interrupt(Arc::new(move || rdk_core::cancel::is_cancelled(&cancel)), &mut || {
                forced = executor::force(&program, &options, context::input(ctx));
            });
            match forced? {
                Value::Record(fields) => cook_op(&op_owned, &args_owned, &fields, &vols, ctx),
                _ => err("E_VOLUME", "Volume kernel data must be a record."),
            }
        }),
    ))
}
