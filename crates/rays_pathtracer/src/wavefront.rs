use crate::frame_data::{self, gpu_err};
use crate::{lisp_kernel, wavefront_scatter};
use flow_gpu::{pipelines, run};
use ogpu_core::backend::{self as b, Accel, Buffer, Commands, Device, Queue};
use ogpu_core::types::{BufferUsage, Memory};

pub(crate) struct Scratch {
    capacity: i64,
    path: Buffer,
    alive: Buffer,
    queue: Buffer,
    count: Buffer,
    blocks: Buffer,
    groups: Buffer,
    film: Buffer,
    planes: Vec<Buffer>,
    hit: Vec<Buffer>,
    volume: Vec<Buffer>,
    packed_flight: Option<Buffer>,
    shadows: [Option<Buffer>; 8],
    shadow_mask: u8,
    connected: Vec<Buffer>,
    classes: Option<Classes>,
    scatter: (b::Library, b::Pipeline),
}

struct Classes {
    // Two masks and the exact slot number in a scalar Flow gather plane.
    routing: [Buffer; 3],
    indices: Buffer,
    count: Buffer,
}

impl Scratch {
    pub(crate) fn new(
        device: &Device,
        capacity: i64,
        volume: bool,
        pack_flight: bool,
        shadow_mask: u8,
        class_queues: bool,
    ) -> Result<Self, String> {
        let mut owned = Vec::new();
        let result = (|| {
            let mut alloc = |label, size, memory| {
                let buffer =
                    frame_data::buffer(memory, vec![BufferUsage::Storage], device, label, size)?;
                owned.push(buffer.clone());
                Ok::<_, String>(buffer)
            };
            let mut local = |label, size| alloc(label, size, Memory::DeviceLocal);
            let path = local("wavefront-path", capacity * 96)?;
            let alive = local("wavefront-alive", capacity * 4)?;
            let queue = local("wavefront-queue", capacity * 4)?;
            let blocks = local("wavefront-blocks", run::compact_blocks(capacity))?;
            let groups = local("wavefront-groups", 12)?;
            let film = local("wavefront-film", capacity * 16)?;
            let mut planes = |label, n| {
                (0..n)
                    .map(|_| local(label, capacity * 16))
                    .collect::<Result<Vec<_>, _>>()
            };
            let (stage, hit, medium) = (
                planes("wavefront-stage", 6)?,
                planes("wavefront-hit", 2)?,
                planes("wavefront-medium", if volume { 5 } else { 0 })?,
            );
            let connected = planes("wavefront-connected", if shadow_mask != 0 { 2 } else { 0 })?;
            let packed_flight = if pack_flight {
                Some(local("wavefront-packed-flight", capacity * 96)?)
            } else {
                None
            };
            let mut shadows = std::array::from_fn(|_| None);
            for (i, plane) in shadows.iter_mut().enumerate() {
                if shadow_mask & (1 << i) != 0 {
                    *plane = Some(local("wavefront-shadow", capacity * 16)?);
                }
            }
            let classes = if class_queues {
                Some(Classes {
                    routing: [
                        local("wavefront-simple-mask", capacity * 4)?,
                        local("wavefront-special-mask", capacity * 4)?,
                        local("wavefront-slot-map", capacity * 4)?,
                    ],
                    indices: local("wavefront-class-indices", capacity * 4)?,
                    count: local("wavefront-class-count", 4)?,
                })
            } else {
                None
            };
            let count = alloc("wavefront-count", 4, Memory::Shared)?;
            Ok(Self {
                capacity,
                path,
                alive,
                queue,
                count,
                blocks,
                groups,
                film,
                planes: stage,
                hit,
                volume: medium,
                packed_flight,
                shadows,
                shadow_mask,
                connected,
                classes,
                scatter: wavefront_scatter::pipeline(device)?,
            })
        })();
        if result.is_err() {
            for buffer in &owned {
                let _ = b::destroy_buffer(buffer);
            }
        }
        result
    }

    pub(crate) fn matches(
        &self,
        capacity: i64,
        volume: bool,
        pack_flight: bool,
        shadow_mask: u8,
        class_queues: bool,
    ) -> bool {
        self.capacity == capacity
            && self.volume.is_empty() != volume
            && self.packed_flight.is_some() == pack_flight
            && self.shadow_mask == shadow_mask
            && self.classes.is_some() == class_queues
    }

    pub(crate) fn splits_shadows(&self) -> bool {
        self.shadow_mask != 0
    }

    pub(crate) fn splits_materials(&self) -> bool {
        self.classes.is_some()
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        for buffer in [
            &self.path,
            &self.alive,
            &self.queue,
            &self.count,
            &self.blocks,
            &self.groups,
            &self.film,
        ]
        .into_iter()
        .chain(&self.planes)
        .chain(&self.hit)
        .chain(&self.volume)
        .chain(&self.packed_flight)
        .chain(self.shadows.iter().flatten())
        .chain(&self.connected)
        .chain(self.classes.iter().flat_map(|classes| {
            classes
                .routing
                .iter()
                .chain([&classes.indices, &classes.count])
        })) {
            let _ = b::destroy_buffer(buffer);
        }
        let _ = b::destroy_pipeline(&self.scatter.1);
        let _ = b::destroy_library(&self.scatter.0);
    }
}

pub(crate) struct Frame<'a> {
    pub queue: &'a Queue,
    pub commands: &'a Commands,
    pub kernels: &'a lisp_kernel::T,
    pub lease: &'a renderer::renderer::Gpu,
    pub pipelines: &'a pipelines::T,
    pub film: &'a frame_data::Film,
    pub cell: &'a Buffer,
    pub scene: run::Scene,
    pub extras: run::Extras,
    pub resident: &'a [Accel],
    pub density: Option<&'a crate::volume_prepare::SampledDensity>,
    pub words: &'a dyn Fn(&str) -> Vec<f64>,
    pub tables: &'a dyn Fn(&str) -> (Buffer, i64),
    pub profile: bool,
}

impl Frame<'_> {
    fn submit(
        &self,
        name: &str,
        encode: impl FnOnce(&Commands) -> Result<(), String>,
    ) -> Result<(), String> {
        crate::rays_pathtracer::encode_profiled(
            self.queue,
            self.commands,
            name,
            self.profile,
            encode,
        )
        .map_err(|error| format!("{name}: {error}"))
    }
}

pub(crate) fn encode(scratch: &Scratch, frame: Frame<'_>) -> Result<(), String> {
    let n = scratch.capacity;
    let active = (&scratch.queue, &scratch.count);
    let stage = |name, sample, outputs: &[Buffer], queued: Option<(&Buffer, &Buffer)>| {
        let words = |name: &str| {
            if name == "wfsample" {
                vec![sample as f64]
            } else {
                (frame.words)(name)
            }
        };
        let tables = |name: &str| {
            let buffer = match name {
                "wfpath" => return (scratch.path.clone(), 6 * n),
                "wfflight" => {
                    return (
                        scratch
                            .packed_flight
                            .as_ref()
                            .expect("packed medium flights")
                            .clone(),
                        6 * n,
                    );
                }
                "wfpixels" => &frame.film.pixels,
                "wffilm" => &scratch.film,
                "wfh0" => &scratch.hit[0],
                "wfh1" => &scratch.hit[1],
                "wfv0" => &scratch.volume[0],
                "wfv1" => &scratch.volume[1],
                "wfv2" => &scratch.volume[2],
                "wfv3" => &scratch.volume[3],
                "wfv4" => &scratch.volume[4],
                "wfp0" => &scratch.planes[0],
                "wfp3" => &scratch.planes[3],
                "wfp4" => &scratch.planes[4],
                "wfp5" => &scratch.planes[5],
                "wfslots" => &scratch.classes.as_ref().expect("material routing").routing[2],
                "wfs0" => scratch.shadows[0].as_ref().expect("rect ray"),
                "wfs1" => scratch.shadows[1].as_ref().expect("rect light"),
                "wfs2" => scratch.shadows[2].as_ref().expect("world ray"),
                "wfs3" => scratch.shadows[3].as_ref().expect("world light"),
                "wfs4" => scratch.shadows[4].as_ref().expect("sun ray"),
                "wfs5" => scratch.shadows[5].as_ref().expect("sun light"),
                "wfs6" => scratch.shadows[6].as_ref().expect("panel ray"),
                "wfs7" => scratch.shadows[7].as_ref().expect("panel light"),
                _ => return (frame.tables)(name),
            };
            (buffer.clone(), n)
        };
        frame.submit(name, |commands| {
            lisp_kernel::dispatch_pass(
                frame.kernels,
                frame.lease,
                frame.pipelines,
                commands,
                n,
                queued
                    .filter(|_| name != "wf-connect-pass")
                    .map_or(&frame.film.linear, |(indices, _)| indices),
                Some(&frame.film.linear),
                frame.cell,
                outputs,
                Some(frame.scene.clone()),
                Some(frame.extras.clone()),
                frame.resident.to_vec(),
                None,
                queued.map(|(_, count)| count),
                frame.density,
                &words,
                &tables,
                name,
            )
        })
    };
    let split_shadows = scratch.splits_shadows();
    let scatter = |queued: Option<(&Buffer, &Buffer)>, remap: Option<&Buffer>| {
        frame.submit("wf-scatter", |commands| {
            wavefront_scatter::dispatch(
                commands,
                &scratch.scatter.1,
                std::array::from_fn(|i| {
                    if queued.is_some() && split_shadows && (3..=4).contains(&i) {
                        &scratch.connected[i - 3]
                    } else {
                        &scratch.planes[i]
                    }
                }),
                &scratch.path,
                &scratch.alive,
                n,
                queued.map(|(indices, count)| (indices, count, &scratch.groups)),
                remap,
                false,
            )
        })
    };
    let compact =
        |name, mask: &Buffer, input_count: Option<&Buffer>, indices: &Buffer, count: &Buffer| {
            frame.submit(name, |commands| {
                let encoder = b::compute_encoder(commands).map_err(gpu_err)?;
                let result = (|| {
                    run::compact(
                        input_count.is_none(),
                        Some(&encoder),
                        commands,
                        frame.pipelines,
                        mask,
                        n,
                        input_count,
                        indices,
                        count,
                        &scratch.blocks,
                        &scratch.groups,
                    )
                    .map_err(|d| rays_diagnostic::to_string(&d))?;
                    run::dispatch_arguments(
                        &encoder,
                        frame.pipelines,
                        count,
                        1,
                        1,
                        n,
                        256,
                        0,
                        &scratch.groups,
                    )
                    .map_err(|d| rays_diagnostic::to_string(&d))
                })();
                result.and(b::end_compute(&encoder).map_err(gpu_err))
            })
        };
    let proposal_planes = split_shadows.then(|| {
        scratch
            .planes
            .iter()
            .chain(scratch.shadows.iter().flatten())
            .cloned()
            .collect::<Vec<_>>()
    });
    let shade = |sample, name, queued, remap| {
        stage(
            name,
            sample,
            proposal_planes.as_deref().unwrap_or(&scratch.planes),
            Some(queued),
        )?;
        if split_shadows {
            stage("wf-connect-pass", sample, &scratch.connected, Some(queued))?;
        }
        scatter(Some(queued), remap)
    };
    for sample in 0..frame.kernels.facts.spp {
        stage("wf-gen-pass", sample, &scratch.planes, None)?;
        scatter(None, None)?;
        for bounce in 0..frame.kernels.facts.bounces {
            compact("wf-compact", &scratch.alive, None, active.0, active.1)?;
            if frame.profile {
                let bytes = b::read_buffer(&scratch.count, 0, 4).map_err(gpu_err)?;
                let rays = u32::from_le_bytes(bytes[..4].try_into().expect("wavefront count"));
                eprintln!("pathtracer wavefront sample={sample} bounce={bounce} paths={rays}");
                if rays == 0 {
                    break;
                }
            }
            stage("wf-extend-pass", sample, &scratch.hit, Some(active))?;
            if frame.kernels.facts.volume {
                stage("wf-volume-pass", sample, &scratch.volume, Some(active))?;
            }
            if let Some(packed) = &scratch.packed_flight {
                frame.submit("wf-pack-flight", |commands| {
                    wavefront_scatter::dispatch(
                        commands,
                        &scratch.scatter.1,
                        std::array::from_fn(|i| &scratch.volume[i.min(4)]),
                        packed,
                        &scratch.alive,
                        n,
                        Some((active.0, active.1, &scratch.groups)),
                        None,
                        true,
                    )
                })?;
            }
            if let Some(classes) = &scratch.classes {
                stage("wf-classify-pass", sample, &classes.routing, Some(active))?;
                let grouped = (&classes.indices, &classes.count);
                let names = if split_shadows {
                    ["wf-propose-simple-pass", "wf-propose-special-pass"]
                } else {
                    ["wf-shade-simple-pass", "wf-shade-special-pass"]
                };
                for (i, name) in names.into_iter().enumerate() {
                    compact(
                        "wf-compact-material",
                        &classes.routing[i],
                        Some(active.1),
                        grouped.0,
                        grouped.1,
                    )?;
                    shade(sample, name, grouped, Some(active.0))?;
                }
            } else {
                shade(
                    sample,
                    if split_shadows {
                        "wf-propose-pass"
                    } else if scratch.packed_flight.is_some() {
                        "wf-shade-packed-flight-pass"
                    } else {
                        "wf-shade-pass"
                    },
                    active,
                    None,
                )?;
            }
        }
        stage(
            "wf-accumulate-pass",
            sample,
            std::slice::from_ref(&scratch.film),
            None,
        )?;
    }
    stage(
        "wf-finish-pass",
        0,
        std::slice::from_ref(&frame.film.accum),
        None,
    )
}
