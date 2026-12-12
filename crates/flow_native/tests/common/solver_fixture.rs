use std::sync::Arc;

use flow_ir::core_exec::Resident;
use flow_syntax::{ty::Ty, value::Value};
use sop::node::{self, build};
use sop::{edit_graph, payload, volume};

fn ok<T>(result: Result<T, rays_diagnostic::Diagnostic>) -> T {
    result.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}

pub fn constant_grid(resident: &dyn Resident, n: i64, ty: Ty, value: Value) -> volume::DeviceGrid {
    constant_grid_with_storage(resident, n, ty, value, false)
}

fn constant_grid_with_storage(resident: &dyn Resident, n: i64, ty: Ty, value: Value, half: bool) -> volume::DeviceGrid {
    let filled = if half {
        let Value::Float(x) = value else { panic!("half fixture needs a scalar") };
        ok(resident.half_fill(n, x))
    } else {
        ok(resident.fill(&Ty::Array(Box::new(ty)), n, &value))
    }.expect("native grid fill");
    let held = ok(resident.keep(&filled)).expect("resident grid fill");
    let Value::Floats(components, handle) = &held else { panic!("native float grid fill") };
    let components = *components;
    let handle = handle.clone();
    let read = Arc::new(move || match flow_eval::device::thaw(&held) {
        Value::Floats(_, data) => Ok(data),
        _ => Err(flow_syntax::value::fail("E_VOLUME", "A benchmark grid did not read back as floats.")),
    });
    ok(volume::device_grid(components, handle, read))
}

pub fn fixture(resident: &dyn Resident, name: &str, resolution: [i64; 3], smoke: bool, k: f64) -> edit_graph::Factory {
    sized_fixture(resident, name, resolution, [1.0; 3], smoke, k)
}

pub fn sized_fixture(resident: &dyn Resident, name: &str, resolution: [i64; 3], size: [f64; 3], smoke: bool, k: f64) -> edit_graph::Factory {
    sized_fixture_with_storage(resident, name, resolution, size, smoke, k, false)
}

pub fn fixture_with_storage(resident: &dyn Resident, name: &str, resolution: [i64; 3], smoke: bool, k: f64, half: bool) -> edit_graph::Factory {
    sized_fixture_with_storage(resident, name, resolution, [1.0; 3], smoke, k, half)
}

fn sized_fixture_with_storage(resident: &dyn Resident, name: &str, resolution: [i64; 3], size: [f64; 3], smoke: bool, k: f64, half: bool) -> edit_graph::Factory {
    let n = ok(volume::cell_count(resolution)) as i64;
    let velocity = constant_grid(resident, n, Ty::Vec3, Value::Vec3(0.0, k * 0.1, 0.0));
    let mut grids = vec![("velocity".to_owned(), velocity)];
    if smoke {
        let scalar = constant_grid_with_storage(resident, n, Ty::Float, Value::Float(k), half);
        grids.push(("density".to_owned(), scalar.clone()));
        grids.push(("temperature".to_owned(), scalar));
    } else {
        let dye = constant_grid(resident, n, Ty::Vec3, Value::Vec3(k, k * 0.5, 0.0));
        grids.push(("dye".to_owned(), dye));
    }
    volume_factory(name, resolution, size, grids)
}

pub fn volume_factory(name: &str, resolution: [i64; 3], size: [f64; 3], grids: Vec<(String, volume::DeviceGrid)>) -> edit_graph::Factory {
    let payload = payload::T::Volume(ok(volume::create_device(resolution, [0.0; 3], size, grids)));
    let node = build::make(build::args(name), None, Arc::new(move |_, _, _| {
        Ok(node::Cooked { payload: payload.clone(), instances: None })
    }));
    let args = edit_graph::factory_args(name, name, &["Benchmark"]);
    edit_graph::with_output(edit_graph::factory(args, 0, Arc::new(move |_| Ok(node.clone()))), "volume")
}
