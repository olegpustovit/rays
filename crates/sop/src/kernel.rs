//! a deferred per-element computation carried as a payload.
use std::sync::Arc;

use rays_diagnostic::Diagnostic;

use crate::context;

#[derive(Clone, Debug, PartialEq)]
pub enum Column {
    Floats(Vec<f64>),
    Vec3s(Vec<f64>),
}

pub type Runner = Box<dyn Fn(&context::T) -> Result<Column, Diagnostic> + Send + Sync>;
pub type Prepare = Arc<dyn Fn(&[Column]) -> Result<Runner, Diagnostic> + Send + Sync>;
pub type GeometryCapture = Arc<dyn Fn(i64) -> Option<rdk_core::geometry::T> + Send + Sync>;
pub type VolumeCapture = Arc<dyn Fn(i64) -> Option<crate::volume::T> + Send + Sync>;

#[derive(Clone)]
pub struct T {
    id: i64,
    bytes: i64,
    prepare: Prepare,
    geometry_capture: GeometryCapture,
    volume_capture: VolumeCapture,
}

/// `geometry_capture` defaults to `|_| None` when absent.
pub fn create(geometry_capture: Option<GeometryCapture>, payload_bytes: i64, prepare: Prepare) -> T {
    assert!(payload_bytes >= 0, "Kernel.create: negative payload size");
    T {
        id: rdk_core::geometry::fresh_data_id(),
        bytes: payload_bytes,
        prepare,
        geometry_capture: geometry_capture.unwrap_or_else(|| Arc::new(|_| None)),
        volume_capture: Arc::new(|_| None),
    }
}

pub fn with_volume_capture(volume_capture: VolumeCapture, t: &T) -> T {
    T { volume_capture, ..t.clone() }
}

pub fn data_id(t: &T) -> i64 {
    t.id
}
pub fn payload_bytes(t: &T) -> i64 {
    t.bytes
}
pub fn prepare(t: &T) -> &Prepare {
    &t.prepare
}
pub fn geometry_capture(t: &T) -> &GeometryCapture {
    &t.geometry_capture
}
pub fn volume_capture(t: &T) -> &VolumeCapture {
    &t.volume_capture
}

pub fn remap_geometry_captures(sources: &[(i64, i64)], t: &T) -> T {
    if sources.is_empty() {
        return t.clone();
    }
    let sources_g = sources.to_vec();
    let sources_v = sources.to_vec();
    let inner_g = Arc::clone(&t.geometry_capture);
    let inner_v = Arc::clone(&t.volume_capture);
    T {
        geometry_capture: Arc::new(move |id| {
            sources_g.iter().find(|(_, mapped)| id == *mapped).and_then(|(original, _)| inner_g(*original))
        }),
        volume_capture: Arc::new(move |id| {
            sources_v.iter().find(|(_, mapped)| id == *mapped).and_then(|(original, _)| inner_v(*original))
        }),
        ..t.clone()
    }
}
