//! Scatter queue-lane outputs into stable path slots before the next compaction.
use crate::frame_data::{gpu_err, put_u32};
use ogpu_core::backend::{self as b, Buffer, Commands, Device, Library, Pipeline};
use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};

const ENTRY: &str = "scatter_paths";
const GROUP: i64 = 256;
const ROW: i64 = flow_shader::emit::NATIVE_ROW_THREADS;

pub(crate) fn pipeline(device: &Device) -> Result<(Library, Pipeline), String> {
    let backend = ogpu_core::impl_::backend().map_err(gpu_err)?;
    let source = match backend.as_str() {
        "metal" => include_bytes!("wavefront_scatter.metal").as_slice(),
        "vulkan" => include_bytes!("wavefront_scatter.spv").as_slice(),
        _ => return Err(format!("Wavefront scatter is unavailable on {backend}")),
    };
    let bindings: Vec<_> = (0..=11)
        .map(|binding| Binding {
            group: 0,
            binding,
            kind: if binding == 10 {
                BindingKind::UniformBuffer
            } else {
                BindingKind::StorageBuffer
            },
            visibility: vec![Stage::Compute],
        })
        .collect();
    let shader = shader::create(shader::Descriptor {
        backend,
        label: Some("pathtracer-wavefront-scatter".to_owned()),
        bytes: source.to_vec(),
        entry_points: vec![EntryPoint {
            name: ENTRY.to_owned(),
            stage: Stage::Compute,
        }],
        bindings: bindings.clone(),
    })
    .map_err(gpu_err)?;
    let library = b::create_library(device, &shader).map_err(gpu_err)?;
    match b::create_compute_pipeline_from(&library, ENTRY, None, &bindings) {
        Ok(pipeline) => Ok((library, pipeline)),
        Err(error) => {
            let _ = b::destroy_library(&library);
            Err(gpu_err(error))
        }
    }
}

/// Encode one pass on the supplied commands. Each plane has one vec4 per lane, state has six
/// vec4s per slot, and alive has one u32 per slot. Buffers cover `capacity` paths.
/// Compacted stages supply (unique u32 slot IDs, u32 count, indirect groups of 256 threads).
/// A material queue instead supplies compacted lane IDs and maps them through the parent queue.
/// Unvisited slots are left as-is. The caller commits the commands.
pub(crate) fn dispatch(
    commands: &Commands,
    pipeline: &Pipeline,
    planes: [&Buffer; 6],
    state: &Buffer,
    alive: &Buffer,
    capacity: i64,
    compacted: Option<(&Buffer, &Buffer, &Buffer)>,
    remap: Option<&Buffer>,
    pack_flight: bool,
) -> Result<(), String> {
    if capacity == 0 {
        return Ok(());
    }
    if u32::try_from(capacity).is_err() {
        return Err("Wavefront scatter capacity is outside the u32 range".to_owned());
    }
    if planes
        .iter()
        .any(|plane| b::buffer_size(plane) < capacity * 16)
        || b::buffer_size(state) < capacity * 96
        || b::buffer_size(alive) < capacity * 4
        || remap.is_some_and(|indices| b::buffer_size(indices) < capacity * 4)
        || compacted.is_some_and(|(indices, count, groups)| {
            b::buffer_size(indices) < capacity * 4
                || b::buffer_size(count) < 4
                || b::buffer_size(groups) < 12
        })
    {
        return Err("Wavefront scatter buffer is smaller than the dispatch requires".to_owned());
    }

    let encoder = b::compute_encoder(commands).map_err(gpu_err)?;
    let result = (|| {
        b::set_pipeline(&encoder, pipeline)?;
        let [p0, p1, p2, p3, p4, p5] = planes;
        let (indices, count) = compacted.map_or((p0, p0), |(indices, count, _)| (indices, count));
        for (binding, buffer) in [p0, p1, p2, p3, p4, p5, state, alive, indices, count]
            .into_iter()
            .enumerate()
        {
            b::set_buffer(&encoder, binding as i64, buffer)?;
        }
        let mut params = [0; 8];
        put_u32(&mut params, 0, capacity);
        put_u32(
            &mut params,
            4,
            i64::from(compacted.is_some())
                | (i64::from(remap.is_some()) << 1)
                | (i64::from(pack_flight) << 2),
        );
        b::set_bytes(&encoder, 10, &params)?;
        b::set_buffer(&encoder, 11, remap.unwrap_or(p0))?;
        let group = (GROUP, 1, 1);
        if let Some((_, _, groups)) = compacted {
            b::dispatch_threadgroups_indirect(&encoder, groups, 0, group)
        } else {
            let grid = if capacity <= 65_535 * GROUP {
                (capacity, 1, 1)
            } else {
                (ROW, (capacity + ROW - 1) / ROW, 1)
            };
            b::dispatch_threads(&encoder, grid, group)
        }
    })();
    result.and(b::end_compute(&encoder)).map_err(gpu_err)
}
