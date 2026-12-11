//! Native curve smooth / Catmull-Rom resample SOP factories.
use std::sync::Arc;

use param::Value;

use crate::curve_ops::{self, ResampleMethod, ResampleParams, SmoothMode, SmoothParams};
use crate::decl::{self, Meta, Spec, Values};
use crate::edit_graph::Factory;
use crate::node::{self, CookMode, build};
use crate::support::{self, Choice};

const SMOOTH_MODE: Choice<SmoothMode> = Choice(&[
    ("Laplacian", SmoothMode::Laplacian),
    ("Taubin", SmoothMode::Taubin),
]);
const RESAMPLE_METHOD: Choice<ResampleMethod> = Choice(&[
    ("Linear", ResampleMethod::Linear),
    ("Catmull-Rom", ResampleMethod::CatmullRom),
]);

fn smooth_validate(values: &Values<'_>) -> Result<(), String> {
    let iterations = decl::int(&values["iterations"]);
    let step = decl::float(&values["step"]);
    if iterations < 0 {
        return Err("curve_smooth: iterations must be >= 0".into());
    }
    if !step.is_finite() || !(0.0..=1.0).contains(&step) {
        return Err("curve_smooth: step must be finite and in [0, 1]".into());
    }
    Ok(())
}

fn resample_validate(values: &Values<'_>) -> Result<(), String> {
    if decl::int(&values["segments"]) < 1 {
        return Err("curve_resample: segments must be >= 1".into());
    }
    Ok(())
}

const SMOOTH: Meta = Meta {
    key: "curve_smooth",
    label: "Curve Smooth",
    description: "Laplacian or Taubin smooth along polyline curves, optionally pinning open ends.",
    category: "Deform/Curve",
    inputs: 1,
    slots: Some("geometry"),
    validate: Some(smooth_validate),
    ..decl::META
};

const RESAMPLE: Meta = Meta {
    key: "curve_resample",
    label: "Curve Resample",
    description: "Resample polylines to a fixed segment count with linear or Catmull-Rom interpolation.",
    category: "Topology/Curve",
    inputs: 1,
    slots: Some("geometry"),
    validate: Some(resample_validate),
    ..decl::META
};

fn smooth_operator(label: &str, values: &Values<'_>, inputs: &[Option<node::T>]) -> Result<node::T, String> {
    let params = SmoothParams {
        iterations: decl::int(&values["iterations"]),
        mode: SMOOTH_MODE.of(&values["mode"]),
        step: decl::float(&values["step"]),
        pin_ends: decl::bool(&values["pin_ends"]),
    };
    Ok(build::make_geometry(
        build::Args {
            label: Some(label.to_owned()),
            cook_mode: CookMode::DuplicateInput(0),
            inputs: vec![inputs[0].clone().expect("geometry")],
            ..build::args(SMOOTH.key)
        },
        None,
        Arc::new(move |_, _, inputs| match curve_ops::smooth(&inputs[0], &params) {
            Ok(g) => support::cooked(g),
            Err(e) => Err(support::structured_rdk_error(&e)),
        }),
    ))
}

fn resample_operator(label: &str, values: &Values<'_>, inputs: &[Option<node::T>]) -> Result<node::T, String> {
    let params = ResampleParams {
        segments: decl::int(&values["segments"]),
        method: RESAMPLE_METHOD.of(&values["method_"]),
    };
    Ok(build::make_geometry(
        build::Args {
            label: Some(label.to_owned()),
            cook_mode: CookMode::DuplicateInput(0),
            inputs: vec![inputs[0].clone().expect("geometry")],
            ..build::args(RESAMPLE.key)
        },
        None,
        Arc::new(move |_, _, inputs| match curve_ops::resample(&inputs[0], &params) {
            Ok(g) => support::cooked(g),
            Err(e) => Err(support::structured_rdk_error(&e)),
        }),
    ))
}

pub fn curve_smooth() -> Factory {
    decl::native(
        &SMOOTH,
        vec![
            Spec {
                label: "Iterations",
                primary: true,
                ..decl::spec("iterations", decl::int_kind(0, 200, Some(0), None), Value::Int(8))
            },
            Spec {
                label: "Mode",
                ..decl::spec("mode", SMOOTH_MODE.kind(), SMOOTH_MODE.at(1))
            },
            Spec {
                label: "Step",
                ..decl::spec(
                    "step",
                    decl::float_kind(0.0, 1.0, Some(0.0), Some(1.0)),
                    Value::Float(0.5),
                )
            },
            Spec {
                label: "Pin ends",
                ..decl::spec("pin_ends", decl::toggle_kind(), Value::Bool(true))
            },
        ],
        smooth_operator,
    )
}

pub fn curve_resample() -> Factory {
    decl::native(
        &RESAMPLE,
        vec![
            Spec {
                label: "Segments",
                primary: true,
                ..decl::spec("segments", decl::int_kind(1, 4096, Some(1), None), Value::Int(32))
            },
            Spec {
                label: "Method",
                primary: true,
                ..decl::spec("method_", RESAMPLE_METHOD.kind(), RESAMPLE_METHOD.at(1))
            },
        ],
        resample_operator,
    )
}
