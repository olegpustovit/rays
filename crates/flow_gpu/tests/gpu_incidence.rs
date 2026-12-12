//! GPU-only construction of deterministic incidence/fan tables and packed coordinate planes.
use crate::common;
use flow_gpu::{pipelines, run};
use flow_ir::flow_ir::executor;
use flow_ir::flow_ir::gpu::Residency as _;
use flow_syntax::{ty::Ty, value::Value};
use ogpu_core::{backend as b, types::{BufferDescriptor, BufferUsage}};

fn buffer(device: &b::Device, words: i64) -> b::Buffer {
    b::create_buffer(device, BufferDescriptor {
        label: Some("incidence regression".into()), size: 4 * words.max(1),
        usage: vec![BufferUsage::Storage, BufferUsage::CopySrc, BufferUsage::CopyDst],
    }, None).unwrap()
}
fn write(buffer: &b::Buffer, values: &[u32]) {
    if !values.is_empty() { b::write_buffer(buffer, 0, &values.iter().flat_map(|x| x.to_le_bytes()).collect::<Vec<_>>()).unwrap(); }
}
fn read(buffer: &b::Buffer, words: usize) -> Vec<u32> {
    if words == 0 { return Vec::new(); }
    b::read_buffer(buffer, 0, words as i64 * 4).unwrap().chunks_exact(4).map(|w| u32::from_le_bytes(w.try_into().unwrap())).collect()
}
fn incidence() {
    assert!(common::gpu());
    let gpu = common::lease();
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0., &device);
    let mut cases = vec![(0, 0), (7, 0), (1, 1), (37, 341), (37, 342), (37, 343), (1025, 2003), (131071, 21845)];
    if std::env::var_os("RAYS_SLOW").is_some() { cases.push((1_000_000, 1_996_002)); }
    for (points, primitives) in cases {
        let nv = primitives * 3;
        let vertices: Vec<u32> = (0..nv).map(|v| ((v as u64 * 2654435761 >> 13) % points as u64) as u32).collect();
        let offsets: Vec<u32> = (0..=primitives).map(|p| p as u32 * 3).collect();
        let kinds: Vec<u32> = (0..primitives).map(|p| p as u32 % 3).collect();
        let v = buffer(&device, nv); let o = buffer(&device, primitives + 1); let k = buffer(&device, primitives);
        write(&v, &vertices); write(&o, &offsets); write(&k, &kinds);
        let point_offsets = buffer(&device, points + 1);
        let point_vertices = buffer(&device, nv);
        let primitive_of_vertex = buffer(&device, nv);
        let first = buffer(&device, nv); let corners = buffer(&device, nv);
        let scratch = buffer(&device, nv); let blocks = buffer(&device, run::compact_blocks(nv) / 4 + 1);
        let out = run::Incidence { point_offsets: &point_offsets, point_vertices: &point_vertices,
            primitive_of_vertex: &primitive_of_vertex, first: &first, corners: &corners };
        let began = std::time::Instant::now();
        run::point_incidence(&queue, &pipes, points, (&v, nv), (&o, primitives + 1), (&k, primitives), &out, &scratch, &blocks).unwrap();
        println!("incidence {points} points, {nv} vertices: {:?}", began.elapsed());
        let mut expected: Vec<u32> = (0..nv as u32).collect();
        expected.sort_by_key(|v| (vertices[*v as usize], *v));
        let mut expected_offsets = vec![0u32; points as usize + 1];
        for p in &vertices { expected_offsets[*p as usize + 1] += 1; }
        for p in 0..points as usize { expected_offsets[p + 1] += expected_offsets[p]; }
        let expected_first: Vec<u32> = expected.iter().map(|v| v / 3 * 3).collect();
        let expected_corners: Vec<u32> = expected.iter().map(|v| if kinds[*v as usize / 3] == 0 { 3 } else { 0 }).collect();
        assert_eq!(read(&point_vertices, nv as usize), expected);
        assert_eq!(read(&point_offsets, points as usize + 1), expected_offsets);
        assert_eq!(read(&primitive_of_vertex, nv as usize), (0..nv as u32).map(|v| v / 3).collect::<Vec<_>>());
        assert_eq!(read(&first, nv as usize), expected_first);
        assert_eq!(read(&corners, nv as usize), expected_corners);
        // Reuse dirty scratch and outputs: no result depends on zero-initialized storage.
        run::point_incidence(&queue, &pipes, points, (&v, nv), (&o, primitives + 1), (&k, primitives), &out, &scratch, &blocks).unwrap();
        assert_eq!(read(&point_vertices, nv as usize), expected);
        for b in [&v, &o, &k, &point_offsets, &point_vertices, &primitive_of_vertex, &first, &corners, &scratch, &blocks] { b::destroy_buffer(b).unwrap(); }
    }
    pipelines::close(&pipes);
}
fn cell_order() {
    if !common::gpu() { return; }
    let gpu = common::lease();
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0., &device);
    let cells = 512i64.pow(3);
    // Distinct keys beyond float32's exact integer range, duplicate keys and a partial group.
    let pattern = [cells as u32 - 1, (1 << 24) + 1, 0, 1 << 24, (1 << 24) + 1, 17];
    let count = 1031;
    let keys: Vec<u32> = pattern.into_iter().cycle().take(count).collect();
    let key_buffer = buffer(&device, count as i64);
    let sorted = buffer(&device, count as i64);
    let scratch = buffer(&device, count as i64);
    let blocks = buffer(&device, run::compact_blocks(count as i64) / 4 + 1);
    write(&key_buffer, &keys);
    let commands = b::begin_commands(&queue).unwrap();
    let encoder = b::compute_encoder(&commands).unwrap();
    assert!(run::encode_cell_order(&encoder, &pipes, cells, (&key_buffer, count as i64 + 1), &sorted, &scratch, &blocks).is_err());
    assert!(run::encode_cell_order(&encoder, &pipes, cells, (&key_buffer, count as i64), &sorted, &sorted, &blocks).is_err());
    run::encode_cell_order(&encoder, &pipes, cells, (&key_buffer, count as i64), &sorted, &scratch, &blocks).unwrap();
    b::end_compute(&encoder).unwrap();
    let receipt = b::commit(&commands).unwrap();
    b::complete_through(&queue, receipt.epoch).unwrap();
    let mut expected: Vec<u32> = (0..count as u32).collect();
    expected.sort_by_key(|i| keys[*i as usize]);
    assert_eq!(read(&sorted, count), expected);
    for buffer in [&key_buffer, &sorted, &scratch, &blocks] { b::destroy_buffer(buffer).unwrap(); }
    pipelines::close(&pipes);
}
fn active_volume_tiles() {
    if !common::gpu() { return; }
    let gpu = common::lease();
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0., &device);
    let shape = [25, 17, 9];
    let cells = shape.into_iter().product::<u32>() as usize;
    let signal = buffer(&device, cells as i64);
    let velocity = buffer(&device, 3 * cells as i64);
    let flags = buffer(&device, 24);
    let tiles = buffer(&device, 24);
    let arguments = buffer(&device, 4);
    let mut density = vec![0.125_f32.to_bits(); cells];
    density[cells - 1] = 1.0_f32.to_bits();
    let mut vectors = vec![0; 3 * cells];
    vectors[1] = 0.5_f32.to_bits();
    write(&velocity, &vectors);
    let sparse = vec![0, 1, 4, 5, 6, 7, 10, 11, 12, 13, 16, 17, 18, 19, 22, 23];
    for (threshold, expected) in [(0.125, sparse), (0.0, (0..24).collect()), (2.0, vec![])] {
        write(&signal, &density);
        let commands = b::begin_commands(&queue).unwrap();
        let encoder = b::compute_encoder(&commands).unwrap();
        let output = run::ActiveVolumeTiles { flags: &flags, tiles: &tiles, arguments: &arguments };
        run::encode_active_volume_tiles(&encoder, &pipes, shape, &signal, &velocity, threshold, output).unwrap();
        b::end_compute(&encoder).unwrap();
        let receipt = b::commit(&commands).unwrap();
        b::complete_through(&queue, receipt.epoch).unwrap();
        let count = expected.len();
        let groups_per_tile = if pipelines::is_vulkan() { 1 } else { 2 };
        assert_eq!(read(&arguments, 4), [(groups_per_tile * count as u32).max(1), 1, 1, count as u32]);
        let mut compacted = read(&tiles, count);
        compacted.sort_unstable();
        assert_eq!(compacted, expected);
    }
    for b in [&signal, &velocity, &flags, &tiles, &arguments] { b::destroy_buffer(b).unwrap(); }
    pipelines::close(&pipes);
}

fn active_volume_tiles_crosses_dispatch_row() {
    if !common::gpu() { return; }
    let lease = common::lease();
    let device = renderer::renderer::gpu_device(&lease);
    let queue = renderer::renderer::gpu_queue(&lease);
    let pipes = pipelines::create(&|| 0., &device);
    let count = 32769;
    let cells = 8 * count;
    let signal = buffer(&device, cells);
    let velocity = buffer(&device, 3 * cells);
    let flags = buffer(&device, count);
    let tiles = buffer(&device, count);
    let arguments = buffer(&device, 4);
    write(&signal, &vec![1.0_f32.to_bits(); cells as usize]);
    write(&velocity, &vec![0; 3 * cells as usize]);
    let commands = b::begin_commands(&queue).unwrap();
    let encoder = b::compute_encoder(&commands).unwrap();
    run::encode_active_volume_tiles(&encoder, &pipes, [1, 1, cells as u32], &signal, &velocity, 0.1,
        run::ActiveVolumeTiles { flags: &flags, tiles: &tiles, arguments: &arguments }).unwrap();
    b::end_compute(&encoder).unwrap();
    let receipt = b::commit(&commands).unwrap();
    b::complete_through(&queue, receipt.epoch).unwrap();
    let rows = if pipelines::is_vulkan() { 2 } else { 3 };
    assert_eq!(read(&arguments, 4), [32768, rows, 1, count as u32]);
    let mut ids = read(&tiles, count as usize);
    ids.sort_unstable();
    assert!(ids.into_iter().eq(0..count as u32));
    for b in [&signal, &velocity, &flags, &tiles, &arguments] { b::destroy_buffer(b).unwrap(); }
    pipelines::close(&pipes);
}

fn volume_point_bins() {
    if !common::gpu() { return; }
    let gpu = common::lease();
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0., &device);
    let p: [[f32; 3]; 8] = [
        [0., 0., 0.], [1., 0., 0.], [0.25, 0.5, 0.], [2., 0., 0.],
        [-0.125, 0., 0.], [1.5, 1.5, 0.5], [0.75, 0.5, 0.], [0., 2., 0.],
    ];
    let weights: Vec<f32> = (0..24).map(|k| k as f32 - 7.).collect();
    let positions = buffer(&device, 24);
    let values = buffer(&device, 24);
    let keys = buffer(&device, 8);
    let order = buffer(&device, 8);
    let scratch = buffer(&device, 8);
    let blocks = buffer(&device, run::compact_blocks(8) / 4 + 1);
    let grid = buffer(&device, 12);
    write(&positions, &p.into_iter().flatten().map(f32::to_bits).collect::<Vec<_>>());
    for (count, width) in [(8, 3), (8, 1), (8, 0), (0, 3)] {
        write(&values, &weights.iter().copied().map(f32::to_bits).collect::<Vec<_>>());
        let commands = b::begin_commands(&queue).unwrap();
        let encoder = b::compute_encoder(&commands).unwrap();
        let output = run::VolumePointBins { keys: &keys, order: &order, scratch: &scratch, blocks: &blocks, grid: &grid };
        run::encode_volume_point_bins(&encoder, &pipes, [2, 2, 1], [0.; 3], [2., 2., 1.],
            (&positions, count), (width > 0).then_some((&values, width)), output).unwrap();
        b::end_compute(&encoder).unwrap();
        let receipt = b::commit(&commands).unwrap();
        b::complete_through(&queue, receipt.epoch).unwrap();
        let stride = width.max(1) as usize;
        let mut expected = vec![0.0_f32; 4 * stride];
        for (i, [x, y, z]) in p.into_iter().take(count as usize).enumerate() {
            if (0.0..2.0).contains(&x) && (0.0..2.0).contains(&y) && (0.0..1.0).contains(&z) {
                let cell = x as usize + 2 * y as usize;
                for channel in 0..stride {
                    expected[cell * stride + channel] += if width == 0 { 1.0 } else { weights[i * stride + channel] };
                }
            }
        }
        assert_eq!(read(&grid, expected.len()), expected.into_iter().map(f32::to_bits).collect::<Vec<_>>());
        if count > 0 {
            assert_eq!(read(&order, 8), [0, 2, 6, 1, 5, 3, 4, 7], "stable order within cells and the outside bucket");
        }
    }
    for b in [&positions, &values, &keys, &order, &scratch, &blocks, &grid] { b::destroy_buffer(b).unwrap(); }
    pipelines::close(&pipes);
}

fn planes() {
    assert!(common::gpu());
    let gpu = common::lease();
    let device = renderer::renderer::gpu_device(&gpu);
    let queue = renderer::renderer::gpu_queue(&gpu);
    let pipes = pipelines::create(&|| 0., &device);
    for count in [0, 1, 255, 256, 257, 65537] {
        let x = buffer(&device, count); let y = buffer(&device, count); let z = buffer(&device, count);
        let out = buffer(&device, count * 3);
        let values: Vec<Vec<u32>> = [1., -0., -0.25].into_iter().map(|step| (0..count).map(|i| (i as f32 * step).to_bits()).collect()).collect();
        for (b, data) in [&x, &y, &z].into_iter().zip(&values) { write(b, data); }
        run::pack_planes(&queue, &pipes, [&x, &y, &z], &out, count).unwrap();
        assert_eq!(read(&out, count as usize * 3), (0..count as usize).flat_map(|i| values.iter().map(move |v| v[i])).collect::<Vec<_>>());
        assert!(run::pack_planes(&queue, &pipes, [&x, &y, &z], &out, count + 1).is_err());
        for b in [&x, &y, &z, &out] { b::destroy_buffer(b).unwrap(); }
    }
    pipelines::close(&pipes);
}
fn constant_arrays() {
    assert!(common::gpu());
    let gpu = common::lease();
    let host = flow_gpu::host::create(&|| 0., &gpu);
    for count in [0, 1, 1025] {
        for (kind, literal, row) in [("float", "-0.", vec![-0.]), ("vec3", "[1.25 -0. -3.]", vec![1.25, -0., -3.]),
            ("vec4", "[1. -2. 3. -4.]", vec![1., -2., 3., -4.]), ("range", ":type \"float\"", vec![0.])]
        {
            let body = format!("(array/{kind} (int/add {count} (frame/index)) {literal})");
            let ws = common::test_program::check_workspace(&format!("(workspace w (graph g :context value (let* [tested {body}] 0.)))"));
            let evaluated = flow_eval::r#static(&ws, true, None).unwrap();
            let value = &evaluated.records.iter().find(|(p, _)| p == &["g", "tested"]).unwrap().1[0].1;
            let compiled = executor::compile(value, &executor::CompileOptions { strict: true, ..Default::default() }).unwrap();
            let scope = flow_gpu::host::backend(&host).residency(true).unwrap();
            let before = flow_gpu::host::stats(&host);
            let made = executor::force(&compiled, &executor::ForceOptions { strict: true, resident: Some(scope.executor().clone()), ..Default::default() }, &input::at_time(1.)).unwrap();
            assert_eq!(scope.executor().count(&made).unwrap(), Some(count));
            let kept = scope.retain_float(&made).expect("constant array stayed on the CPU");
            scope.executor().close();
            let after = flow_gpu::host::stats(&host);
            assert_eq!(after.input_uploaded_bytes, before.input_uploaded_bytes);
            assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
            assert_eq!((kept.count, kept.width), (count, row.len() as i64));
            let planes = kept.materialise().unwrap();
            for (column, expected) in planes.iter().zip(row) {
                let expected = if kind == "range" { (0..count).map(|i| (i as f64).to_bits()).collect() } else { vec![f64::to_bits(expected); count as usize] };
                assert_eq!(column.iter().map(|x| x.to_bits()).collect::<Vec<_>>(), expected);
            }
            kept.release(false);
        }
    }
    let scope = flow_gpu::host::resident_scope(true, true, &host);
    assert!(scope.executor().fill(&Ty::Array(Box::new(Ty::Float)), 1, &Value::Float(f64::MAX)).unwrap().is_none());
    assert!(scope.executor().fill(&Ty::Array(Box::new(Ty::Text)), 1, &Value::Text(Vec::new().into())).unwrap().is_none());
    scope.executor().close();
    flow_gpu::host::close(&host);
}
fn literal_map_stays_resident() {
    assert!(common::gpu());
    let lease = common::lease();
    let host = flow_gpu::host::create(&|| 0., &lease);
    let count = 262_144;
    let source = format!(r#"(workspace w (graph g :context value
      (let* [tested (map (fn [(i : int)] 1.25) (array/range (int/add {count} (frame/index)) :type "int"))] 0.)))"#);
    let ws = common::test_program::check_workspace(&source);
    let evaluated = flow_eval::r#static(&ws, true, None).unwrap();
    let value = &evaluated.records.iter().find(|(p, _)| p == &["g", "tested"]).unwrap().1[0].1;
    let compiled = executor::compile(value, &executor::CompileOptions { strict: true, ..Default::default() }).unwrap();
    let scope = flow_gpu::host::backend(&host).residency_with_resolver(true, Some(std::sync::Arc::new(|v| Ok(v.clone())))).unwrap();
    let resident = scope.executor();
    let before = flow_gpu::host::stats(&host);
    let before_alloc = mem_sys::alloc_bytes_total();
    let made = executor::force(&compiled, &executor::ForceOptions { strict: true, resident: Some(resident.clone()), ..Default::default() }, &input::at_time(0.)).unwrap();
    let mapped = flow_gpu::host::stats(&host);
    assert!(mapped.resident_dispatches > before.resident_dispatches);
    assert_eq!(resident.extent(&made).unwrap(), Some((1.25, 1.25)));
    assert_eq!(flow_gpu::host::stats(&host).count_readback_bytes, mapped.count_readback_bytes);
    let allocated = mem_sys::alloc_bytes_total() - before_alloc;
    let grid_bytes = count as u64 * size_of::<f64>() as u64;
    assert!((1..grid_bytes).contains(&allocated), "literal map allocated {allocated} host bytes");
    let kept = scope.retain_float(&made).expect("literal map must stay on the device");
    assert_eq!((kept.count, kept.width), (count, 1));
    resident.close();
    let after = flow_gpu::host::stats(&host);
    assert_eq!(after.input_uploaded_bytes, before.input_uploaded_bytes);
    assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
    kept.release(false);
    flow_gpu::host::close(&host);
}

fn retained_extent_is_reused_across_scopes() {
    assert!(common::gpu());
    let lease = common::lease();
    let host = flow_gpu::host::create(&|| 0., &lease);
    let source = r#"(workspace w (graph g :context value
      (let* [tested (map (fn [(i : int)] (+ (float i) t)) (array/range 1024 :type "int"))] 0.)))"#;
    let ws = common::test_program::check_workspace(source);
    let evaluated = flow_eval::r#static(&ws, true, None).unwrap();
    let value = &evaluated.records.iter().find(|(p, _)| p == &["g", "tested"]).unwrap().1[0].1;
    let compiled = executor::compile(value, &executor::CompileOptions { strict: true, ..Default::default() }).unwrap();
    let backend = flow_gpu::host::backend(&host);
    let scope = || backend.residency_with_resolver(true, Some(std::sync::Arc::new(|v| Ok(v.clone())))).unwrap();
    let seed = scope();
    let resident = seed.executor();
    let make = |t| {
        let made = executor::force(&compiled, &executor::ForceOptions { strict: true, resident: Some(resident.clone()), ..Default::default() }, &input::at_time(t)).unwrap();
        resident.keep(&made).unwrap().expect("retain the scalar grid")
    };
    let first = make(0.);
    let second = make(10.);
    resident.close();

    for (grid, expected) in [(first, (0., 1023.)), (second, (10., 1033.))] {
        let before = flow_gpu::host::stats(&host).count_readback_bytes;
        for read in 1..=2 {
            let frame = scope();
            let resident = frame.executor();
            let actual = resident.extent(&grid).unwrap();
            resident.close();
            assert_eq!(actual, Some(expected));
            assert_eq!(flow_gpu::host::stats(&host).count_readback_bytes, before + 12, "extent read {read}");
        }
    }
    flow_gpu::host::close(&host);
}

pub const CASES: &[(&str, fn())] = &[
    ("incidence", incidence),
    ("cell_order", cell_order),
    ("active_volume_tiles", active_volume_tiles),
    ("active_volume_tiles_crosses_dispatch_row", active_volume_tiles_crosses_dispatch_row),
    ("volume_point_bins", volume_point_bins),
    ("planes", planes),
    ("constant_arrays", constant_arrays),
    ("literal_map_stays_resident", literal_map_stays_resident),
    ("retained_extent_is_reused_across_scopes", retained_extent_is_reused_across_scopes),
];
