//! Native geometry/points-to-volume SOP factories.
use std::sync::Arc;

use param::Value;
use rdk_ops::volume_raster::{self, GridBox, Mode};

use crate::context::{self, dependencies};
use crate::decl::{self, Meta, Spec, Values};
use crate::edit_graph::Factory;
use crate::node::{self, CookMode, Cooked, build};
use crate::{payload, support, volume};

const MESH: Meta = Meta {
    key: "volume_from_geometry",
    label: "Volume from Geometry",
    description: "Rasterize a closed mesh to density or signed distance over its padded bounds.",
    category: "Create/Volume",
    inputs: 1,
    slots: Some("geometry"),
    output: Some("volume"),
    ..decl::META
};
const POINTS: Meta = Meta {
    key: "volume_from_points",
    label: "Volume from Points",
    description: "Count points or sum a point attribute per cell of a volume.",
    ..MESH
};
const MODE: support::Choice<Mode> = support::Choice(&[("Density", Mode::Density), ("SDF", Mode::Sdf)]);
const RESOLUTION: [&str; 3] = ["resolution_x", "resolution_y", "resolution_z"];
const ORIGIN: [&str; 3] = ["origin_x", "origin_y", "origin_z"];
const SIZE: [&str; 3] = ["size_x", "size_y", "size_z"];

fn vec_specs(
    group: &'static str,
    names: [&'static str; 3],
    value: f64,
    min: f64,
    max: f64,
) -> impl Iterator<Item = Spec> {
    names.into_iter().enumerate().map(move |(axis, name)| Spec {
        vec3: Some((group, axis as i64)),
        primary: group == "resolution" && axis == 0,
        ..decl::spec(name, decl::float_kind(min, max, None, None), Value::Float(value))
    })
}

fn resolution(values: &Values<'_>) -> Result<[i64; 3], String> {
    let components = RESOLUTION.map(|name| decl::float(&values[name]));
    if components
        .iter()
        .any(|&v| v < 1.0 || v >= i64::MAX as f64 || v.fract() != 0.0)
    {
        return Err("Volume resolution must be a vec3 of positive whole numbers".into());
    }
    Ok(components.map(|v| v as i64))
}

fn cooked(
    b: GridBox,
    name: String,
    components: usize,
    values: Vec<f64>,
) -> Result<Cooked, rays_diagnostic::Diagnostic> {
    let grid = volume::grid(components, values)?;
    let v = volume::create(b.resolution, b.origin, b.size, vec![(name, grid)])?;
    Ok(Cooked {
        payload: payload::T::Volume(v),
        instances: None,
    })
}

fn generator(key: &str, label: &str, input: node::T) -> build::Args {
    build::Args {
        label: Some(label.to_owned()),
        cook_mode: CookMode::Generator,
        dependencies: dependencies::STATIC,
        inputs: vec![input],
        ..build::args(key)
    }
}

fn mesh_operator(label: &str, values: &Values<'_>, inputs: &[Option<node::T>]) -> Result<node::T, String> {
    let mode = MODE.of(&values["mode"]);
    let resolution = resolution(values)?;
    Ok(build::make(
        generator(MESH.key, label, inputs[0].clone().unwrap()),
        None,
        Arc::new(move |_, cx, inputs| {
            let geometry = payload::geometry(&inputs[0])?;
            let (b, data) = volume_raster::from_mesh(&geometry, resolution, mode, Some(context::cancel_token(cx)))
                .map_err(|e| support::structured_rdk_error(&e))?;
            let name = match mode {
                Mode::Density => "density",
                Mode::Sdf => "sdf",
            };
            cooked(b, name.into(), 1, data)
        }),
    ))
}

fn points_operator(label: &str, values: &Values<'_>, inputs: &[Option<node::T>]) -> Result<node::T, String> {
    points_operator_with(None, label, values, inputs)
}

pub type DevicePointBinner = Arc<dyn Fn(&rdk_core::geometry::T, GridBox, &str, &str) ->
    Result<Option<volume::T>, rays_diagnostic::Diagnostic> + Send + Sync>;

fn points_operator_with(device: Option<DevicePointBinner>, label: &str, values: &Values<'_>, inputs: &[Option<node::T>]) -> Result<node::T, String> {
    let b = GridBox {
        resolution: resolution(values)?,
        origin: ORIGIN.map(|name| decl::float(&values[name])),
        size: SIZE.map(|name| decl::float(&values[name])),
    };
    let attribute = decl::text(&values["attribute"]);
    let name = decl::text(&values["grid"]);
    Ok(build::make(
        generator(POINTS.key, label, inputs[0].clone().unwrap()),
        None,
        Arc::new(move |node_id, cx, inputs| {
            let geometry = payload::geometry(&inputs[0])?;
            if !context::device_refused(cx, node_id)
                && let Some(device) = &device
                && let Some(volume) = device(&geometry, b, &attribute, &name)?
            {
                return Ok(Cooked { payload: payload::T::Volume(volume), instances: None });
            }
            let (components, data) =
                volume_raster::from_points(&geometry, b, &attribute, Some(context::cancel_token(cx)))
                    .map_err(|e| support::structured_rdk_error(&e))?;
            cooked(b, name.clone(), components, data)
        }),
    ))
}

pub fn volume_from_geometry() -> Factory {
    let specs = vec_specs("resolution", RESOLUTION, 32.0, 1.0, 256.0)
        .chain([Spec {
            label: "Mode",
            ..decl::spec("mode", MODE.kind(), MODE.at(0))
        }])
        .collect();
    decl::native(&MESH, specs, mesh_operator)
}

pub fn volume_from_points() -> Factory {
    let specs = point_specs();
    decl::native(&POINTS, specs, points_operator)
}

pub fn volume_from_points_with_device(device: DevicePointBinner) -> Factory {
    decl::native_bound(&POINTS, point_specs(), points_operator, Some(Arc::new(move |label, values, inputs| {
        points_operator_with(Some(device.clone()), label, values, inputs)
    })))
}

fn point_specs() -> Vec<Spec> {
    let specs = vec_specs("resolution", RESOLUTION, 32.0, 1.0, 256.0)
        .chain(vec_specs("origin", ORIGIN, -1.0, -10.0, 10.0))
        .chain(vec_specs("size", SIZE, 2.0, 0.01, 10.0))
        .chain([
            Spec {
                label: "Point attribute",
                ..decl::spec("attribute", decl::text_kind(), Value::Text(b""[..].into()))
            },
            Spec {
                label: "Grid name",
                ..decl::spec("grid", decl::text_kind(), Value::Text(b"density"[..].into()))
            },
        ])
        .collect();
    specs
}
