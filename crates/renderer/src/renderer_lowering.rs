use crate::renderer_retained_plans::Resource;
use crate::scene_execution::{self, Bytes, Draw, empty_bytes, Mesh, MeshKey, new_bytes, PipelineFamily, SampledDraw, SampledTexture, State, TextureLevel};
use crate::side_lru::{self, Item, TableKey};
use ogpu_core::error::{self, Error, ErrorKind};
use ogpu_core::pipeline::Blend;
use ogpu_core::render_pass::{Comparison, Cull, Load, Primitive};
use ogpu_core::types::{AddressMode, MipFilter, SamplerDescriptor, SamplerFilter};
use runtime::PresentationFacts;
use scene_command::render_ir::{self as ir, Command, Geometry, Rect, Transform};
use scene_command::ui_batch::Table as Shapes;
use std::cell::RefCell;
use std::rc::Rc;


pub fn default_state(viewport: (i64, i64, i64, i64), scissor: (i64, i64, i64, i64)) -> State {
    State {
        viewport,
        scissor,
        cull: Cull::CullNone,
        depth_compare: Comparison::Always,
        depth_write: false,
        depth_load: Load::Load,
        depth_clear: 1.0,
        transform_uniforms: None,
    }
}

fn put(target: &mut [u8], index: usize, value: f32) {
    target[index * 4..index * 4 + 4].copy_from_slice(&value.to_le_bytes());
}

fn put_word(target: &mut [u8], index: usize, value: i32) {
    target[index * 4..index * 4 + 4].copy_from_slice(&value.to_le_bytes());
}

pub fn write_affine(target: &mut [u8], transform: &Transform) {
    put(target, 0, transform.xx as f32);
    put(target, 1, transform.yx as f32);
    put(target, 2, transform.tx as f32);
    put(target, 3, transform.xy as f32);
    put(target, 4, transform.yy as f32);
    put(target, 5, transform.ty as f32);
}

pub fn identity_transform(transform: &Transform) -> bool {
    transform.xx == 1.0 && transform.xy == 0.0 && transform.yx == 0.0 && transform.yy == 1.0 && transform.tx == 0.0 && transform.ty == 0.0
}

pub fn affine_uniforms(transform: &Transform) -> Bytes {
    let mut target = vec![0u8; 24];
    if identity_transform(transform) {
        put(&mut target, 0, 1.0);
        put(&mut target, 4, 1.0);
    } else {
        write_affine(&mut target, transform);
    }
    new_bytes(target)
}

/// A Scene2 vertex (marks.rays, geometry-vertex): its float2 position and colour word
fn put_vertex(vertices: &mut [u8], index: usize, x: f64, y: f64, color: i32) {
    put(vertices, index * 3, x as f32);
    put(vertices, index * 3 + 1, y as f32);
    put_word(vertices, index * 3 + 2, color);
}

fn scene2_draw(key: String, vertices: Vec<u8>, vertex_count: i64, indices: Vec<u8>, index_count: i64, viewport: (i64, i64, i64, i64), clip: (i64, i64, i64, i64), transform: &Transform) -> SampledDraw {
    scene_execution::SampledDraw { instance_matrices: None, ui: None,
        family: PipelineFamily::Scene2,
        blend: Blend::Alpha,
        texture: None,
        auxiliary: None,
        vertex_attributes: None,
        samples: 1,
        draw: scene_execution::GeometryDraw {
            mesh: Mesh {
                key: MeshKey::Host(key),
                vertices: new_bytes(vertices),
                shared_vertices: None,
                vertex_count,
                indices: new_bytes(indices),
                index_count,
                primitive: Primitive::TriangleList,
            },
            state: State {
                transform_uniforms: if identity_transform(transform) { None } else { Some(affine_uniforms(transform)) },
                ..default_state(viewport, clip)
            },
        },
    }
}

pub fn mesh_of_geometry(number: i64, transform: &Transform, viewport: (i64, i64, i64, i64), clip: (i64, i64, i64, i64), geometry: &Geometry) -> SampledDraw {
    let count = geometry.vertices.len() / 2;
    let mut vertices = vec![0u8; count * 12];
    for index in 0..count {
        put_vertex(&mut vertices, index, geometry.vertices[index * 2], geometry.vertices[index * 2 + 1], geometry.color);
    }
    let mut indices = vec![0u8; geometry.indices.len() * 4];
    for (index, value) in geometry.indices.iter().enumerate() {
        put_word(&mut indices, index, *value as i32);
    }
    scene2_draw(format!("ir-0-{}", number), vertices, count as i64, indices, geometry.indices.len() as i64, viewport, clip, transform)
}

pub fn mesh_of_geometry_run(number: i64, transform: &Transform, viewport: (i64, i64, i64, i64), clip: (i64, i64, i64, i64), commands: &[Command], first: usize, stop: usize) -> SampledDraw {
    let geometries: Vec<&Geometry> = commands[first..stop]
        .iter()
        .map(|command| match command {
            Command::Geometry(g) => g,
            _ => unreachable!("mesh_of_geometry_run: not a geometry"),
        })
        .collect();
    let vertex_count: usize = geometries.iter().map(|g| g.vertices.len() / 2).sum();
    let index_count: usize = geometries.iter().map(|g| g.indices.len()).sum();
    let mut vertices = vec![0u8; vertex_count * 12];
    let mut indices = vec![0u8; index_count * 4];
    let (mut vertex_offset, mut index_offset) = (0usize, 0usize);
    for g in geometries {
        let count = g.vertices.len() / 2;
        for j in 0..count {
            put_vertex(&mut vertices, vertex_offset + j, g.vertices[j * 2], g.vertices[j * 2 + 1], g.color);
        }
        for j in 0..g.indices.len() {
            put_word(&mut indices, index_offset + j, (g.indices[j] + vertex_offset as i64) as i32);
        }
        vertex_offset += count;
        index_offset += g.indices.len();
    }
    scene2_draw(format!("ir-run-{}", number), vertices, vertex_count as i64, indices, index_count as i64, viewport, clip, transform)
}

pub fn compose_raster(a: &Transform, b: &Transform) -> Transform {
    if identity_transform(b) {
        *a
    } else if identity_transform(a) {
        *b
    } else {
        Transform {
            xx: (a.xx * b.xx) + (a.yx * b.xy),
            xy: (a.xy * b.xx) + (a.yy * b.xy),
            yx: (a.xx * b.yx) + (a.yx * b.yy),
            yy: (a.xy * b.yx) + (a.yy * b.yy),
            tx: (a.xx * b.tx) + (a.yx * b.ty) + a.tx,
            ty: (a.xy * b.tx) + (a.yy * b.ty) + a.ty,
        }
    }
}

/// `Shapes` instances sample nearest physical texels.
pub fn ui_sampler() -> SamplerDescriptor {
    SamplerDescriptor {
        label: Some("ui".to_owned()),
        min_filter: SamplerFilter::Nearest,
        mag_filter: SamplerFilter::Nearest,
        mip_filter: MipFilter::NoMip,
        address_u: AddressMode::ClampToEdge,
        address_v: AddressMode::ClampToEdge,
        lod_min: 0.0,
        lod_max: 0.0,
        max_anisotropy: 1,
    }
}

thread_local! {
    static UI_WHITE: Rc<SampledTexture> = Rc::new(SampledTexture {
        key: "ui-white".to_owned(),
        levels: Rc::new(vec![TextureLevel { width: 1, height: 1, bytes: new_bytes(vec![255; 4]) }]),
        sampler: ui_sampler(),
        gpu: None,
    });
}

/// The one shared white texel texture: draws that share it may merge.
pub fn ui_white_texture() -> Rc<SampledTexture> {
    UI_WHITE.with(|texture| texture.clone())
}

struct CachedQuadPayload {
    mesh_key: String,
    vertices: Bytes,
    indices: Bytes,
}

pub struct UiSlot {
    pub vertices: Bytes,
    pub indices: Bytes,
    pub affine: Bytes,
    pub source: Bytes,
}

pub type UiSlotRef = Rc<RefCell<UiSlot>>;

const UI_SLOT_CAPACITY: i64 = 256;
pub const SNAPSHOT_CACHE_ENTRY_BYTE_CAPACITY: i64 = 1024 * 1024;

pub fn sampled_texture_bytes(texture: &SampledTexture) -> i64 {
    texture.levels.iter().fold(0i64, |total, level| total.saturating_add(level.bytes.capacity() as i64))
}

struct GeometrySlot {
    number: usize,
    geometry: Geometry,
    transform: Transform,
    clip: (i64, i64, i64, i64),
    draw: Draw,
}

pub struct Lowering {
    quad_cache: side_lru::Table,
    quad_payload_cache: side_lru::Table,
    out_slots: Vec<Draw>,
    out_list: Rc<Vec<Draw>>,
    out_spares: Vec<Rc<Vec<Draw>>>,
    ui_layers: Vec<Draw>,
    transforms: Vec<Transform>,
    clips: Vec<(i64, i64, i64, i64)>,
    image_runs: Vec<Draw>,
    geometry_slots: [Option<GeometrySlot>; 8],
    ui_slots: side_lru::Table,
    ui_indices_scratch: Bytes,
}

pub fn create() -> Lowering {
    Lowering {
        quad_cache: side_lru::create(lru::cache("renderer.quad"), true, 64 * 1024 * 1024, Box::new(|_, _| {}), 1024),
        quad_payload_cache: side_lru::create(lru::cache("renderer.quad_payload"), true, side_lru::UNBOUNDED_BYTES, Box::new(|_, _| {}), 256),
        out_slots: Vec::new(),
        out_list: Rc::new(Vec::new()),
        out_spares: Vec::new(),
        ui_layers: Vec::new(),
        transforms: Vec::new(),
        clips: Vec::new(),
        image_runs: Vec::new(),
        geometry_slots: [const { None }; 8],
        ui_slots: side_lru::create(lru::cache("renderer.ui_slots"), true, side_lru::UNBOUNDED_BYTES, Box::new(|_, _| {}), UI_SLOT_CAPACITY),
        ui_indices_scratch: empty_bytes(),
    }
}

pub fn ui_layer(value: &mut Lowering, framebuffer: (i64, i64, i64, i64), ui: scene_execution::UiLayer) -> Draw {
    if let Some(i) = value.ui_layers.iter().position(|draw| {
        draw.ui.as_ref().is_some_and(|old| old.identity() == ui.identity())
            && draw.draw.state.viewport == framebuffer
    }) {
        let draw = value.ui_layers.remove(i);
        value.ui_layers.push(draw.clone());
        return draw;
    }
    let draw = Rc::new(SampledDraw { instance_matrices: None,
        ui: Some(ui),
        family: PipelineFamily::Ui,
        blend: Blend::Alpha,
        texture: None,
        auxiliary: None,
        vertex_attributes: None,
        samples: 1,
        draw: scene_execution::GeometryDraw {
            mesh: Mesh {
                key: MeshKey::Host("ui-layer".to_owned()),
                vertices: empty_bytes(),
                shared_vertices: None,
                vertex_count: 0,
                indices: empty_bytes(),
                index_count: 0,
                primitive: Primitive::TriangleList,
            },
            state: default_state(framebuffer, framebuffer),
        },
    });
    if value.ui_layers.len() == 16 { value.ui_layers.remove(0); }
    value.ui_layers.push(draw.clone());
    draw
}

pub fn ui_affine(transform: &Transform) -> Bytes {
    let mut target = vec![0u8; 24];
    write_affine(&mut target, transform);
    new_bytes(target)
}

pub fn ui_index_bytes(value: &mut Lowering, count: i64) -> Result<Bytes, Error> {
    let operation = "Renderer.ui_index_bytes";
    if count < 0 || count > i32::MAX as i64 / 4 {
        return Err(error::make(operation, ErrorKind::Capacity, "UI indices exceed signed 32-bit vertex addressing"));
    }
    let needed = usize::try_from(count * 24).map_err(|_| error::make(operation, ErrorKind::Capacity, "UI indices exceed native address space"))?;
    let length = value.ui_indices_scratch.len();
    if length < needed {
        let maximum = (i32::MAX as usize / 4).saturating_mul(24);
        let capacity = needed.max(length.saturating_mul(2).min(maximum));
        let mut data = runtime_resources::byte_buffer(operation, capacity)?;
        data.resize(capacity, 0);
        let mut shared = new_bytes(data);
        let data = Rc::get_mut(&mut shared).expect("a fresh buffer is unique");
        for quad in 0..capacity / 24 {
            let base = (quad * 4) as i32;
            let at = quad * 24;
            for (offset, word) in [base, base + 1, base + 2, base, base + 2, base + 3].into_iter().enumerate() {
                data[at + offset * 4..at + offset * 4 + 4].copy_from_slice(&word.to_le_bytes());
            }
        }
        value.ui_indices_scratch = shared;
    }
    if value.ui_indices_scratch.len() == needed {
        Ok(value.ui_indices_scratch.clone())
    } else {
        runtime_resources::copy_bytes(operation, &value.ui_indices_scratch[..needed])
    }
}

pub fn clear(value: &mut Lowering) {
    side_lru::clear(&mut value.quad_cache);
    side_lru::clear(&mut value.quad_payload_cache);
    value.out_slots = Vec::new();
    value.out_list = Rc::new(Vec::new());
    value.out_spares.clear();
    value.ui_layers.clear();
    value.image_runs.clear();
    value.geometry_slots.fill_with(|| None);
    side_lru::clear(&mut value.ui_slots);
}

pub fn find_ui_slot(value: &mut Lowering, key: i64) -> UiSlotRef {
    if let Some(item) = side_lru::find(&mut value.ui_slots, &TableKey::Int(key)) {
        return item.downcast::<RefCell<UiSlot>>().unwrap_or_else(|_| unreachable!("ui slot table item"));
    }
    let slot: UiSlotRef = Rc::new(RefCell::new(UiSlot {
        vertices: empty_bytes(),
        indices: empty_bytes(),
        affine: empty_bytes(),
        source: empty_bytes(),
    }));
    let item: Item = slot.clone();
    side_lru::add(&mut value.ui_slots, 0, TableKey::Int(key), item);
    slot
}


fn rect_bits(r: &Rect) -> [f64; 4] {
    [r.x, r.y, r.width, r.height]
}

fn transform_bits(t_: &Transform) -> [f64; 6] {
    [t_.xx, t_.xy, t_.yx, t_.yy, t_.tx, t_.ty]
}

/// A quad's bits as two independent 64-bit hashes: a table key without text.
fn wide(words: &[u64]) -> (u64, u64) {
    use std::hash::{Hash, Hasher};
    let hash = |seed: u64| {
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        seed.hash(&mut hasher);
        words.hash(&mut hasher);
        hasher.finish()
    };
    (hash(0x9e37_79b9_7f4a_7c15), hash(0xc2b2_ae3d_27d4_eb4f))
}

/// One quad's constants (marks.rays `quad-vertex`): 20 floats / 80 bytes — affine, white ink, rect, UV.
fn write_quad_constants(vertices: &mut [u8], base_float: usize, transform: &Transform, destination: &Rect, uv: (f64, f64, f64, f64)) {
    let (u0, v0, u1, v1) = uv;
    let at = base_float * 4;
    write_affine(&mut vertices[at..], transform);
    for (index, value) in [1.0, 1.0, 1.0, 1.0, destination.x, destination.y, destination.width, destination.height, u0, v0, u1, v1]
        .into_iter()
        .enumerate()
    {
        put(&mut vertices[at..], 8 + index, value as f32);
    }
}

fn image_run_capacity(quads: usize) -> usize {
    quads.next_power_of_two().clamp(1, 256)
}

/// Consecutive same-texture Images (atlas glyph quads): one Scene2Textured draw whose constants are
/// `affine[20k..]` per the native marks.rays quad-vertex. Capacity is the next power of two so a
/// changing string patches instance bytes without a new mesh key / plan rebuild.
fn quads_run(
    state_: &mut Lowering,
    texture: &Rc<SampledTexture>,
    mut quads: impl ExactSizeIterator<Item = (Rect, (f64, f64, f64, f64))>,
    transform: &Transform,
    clip: (i64, i64, i64, i64),
    framebuffer: (i64, i64, i64, i64),
) -> Result<Draw, Error> {
    let n = quads.len();
    if n <= 1 {
        let (dest, uv) = quads.next().unwrap_or((Rect { x: 0., y: 0., width: 0., height: 0. }, (0., 0., 1., 1.)));
        return Ok(quad(state_, texture, &dest, uv, transform, clip, framebuffer));
    }
    let capacity = image_run_capacity(n);
    let fit = |draw: &Draw| {
        Rc::strong_count(draw) == 1 && Rc::weak_count(draw) == 0
            && Rc::strong_count(&draw.draw.mesh.vertices) == 1 && Rc::weak_count(&draw.draw.mesh.vertices) == 0
            && draw.draw.mesh.vertices.len() == capacity * 80
            && draw.texture.as_ref().is_some_and(|old| old.key == texture.key)
    };
    let mut draw = match state_.image_runs.iter().position(fit) {
        Some(i) => state_.image_runs.swap_remove(i),
        None => Rc::new(SampledDraw { instance_matrices: None,
            ui: None,
            family: PipelineFamily::Scene2Textured,
            blend: Blend::Alpha,
            texture: None,
            auxiliary: None,
            vertex_attributes: None,
            samples: 1,
            draw: scene_execution::GeometryDraw {
                mesh: Mesh {
                    key: MeshKey::Host(format!("image-run:{}:{capacity}", texture.key)),
                    vertices: new_bytes(vec![0u8; capacity * 80]),
                    shared_vertices: None,
                    vertex_count: 4 * capacity as i64,
                    indices: ui_index_bytes(state_, capacity as i64)?,
                    index_count: 6 * capacity as i64,
                    primitive: Primitive::TriangleList,
                },
                state: default_state(framebuffer, clip),
            },
        }),
    };
    let slot = Rc::get_mut(&mut draw).unwrap();
    slot.texture = Some(texture.clone());
    slot.draw.state = default_state(framebuffer, clip);
    let vertices = Rc::get_mut(&mut slot.draw.mesh.vertices).unwrap();
    let empty = Rect { x: 0., y: 0., width: 0., height: 0. };
    for slot in vertices.chunks_exact_mut(80) {
        let (dest, uv) = quads.next().unwrap_or((empty, (0., 0., 0., 0.)));
        write_quad_constants(slot, 0, transform, &dest, uv);
    }
    // ponytail: retain at most 16 quad runs; size per texture if many different runs stay live.
    if state_.image_runs.len() == 16 { state_.image_runs.remove(0); }
    state_.image_runs.push(draw.clone());
    Ok(draw)
}

/// Cached quads retain texture owners, so pointer identity cannot be reused while the draw is cached.
fn quad(
    state_: &mut Lowering,
    texture: &Rc<SampledTexture>,
    destination: &Rect,
    uv: (f64, f64, f64, f64),
    transform: &Transform,
    clip: (i64, i64, i64, i64),
    framebuffer: (i64, i64, i64, i64),
) -> Draw {
    let (u0, v0, u1, v1) = uv;
    // exact bits on the stack: the payload key, then the texture and framebuffer complete a draw's
    let mut words = [0u64; 24];
    let geometry = rect_bits(destination).into_iter().chain(transform_bits(transform)).map(f64::to_bits)
        .chain([clip.0, clip.1, clip.2, clip.3].map(|v| v as u64)).chain([u0, v0, u1, v1].map(f64::to_bits));
    for (slot, word) in words.iter_mut().zip(geometry) {
        *slot = word;
    }
    let (payload_hi, payload_lo) = wide(&words);
    let payload_key = TableKey::Wide(payload_hi, payload_lo);
    words[18] = Rc::as_ptr(texture) as usize as u64;
    for (slot, v) in words[19..].iter_mut().zip([framebuffer.0, framebuffer.1, framebuffer.2, framebuffer.3]) {
        *slot = v as u64;
    }
    let (quad_hi, quad_lo) = wide(&words);
    let quad_key = TableKey::Wide(quad_hi, quad_lo);
    if let Some(item) = side_lru::find(&mut state_.quad_cache, &quad_key) {
        return item.downcast::<SampledDraw>().unwrap_or_else(|_| unreachable!("quad table item"));
    }
    let (vertices, indices, key) = match side_lru::find(&mut state_.quad_payload_cache, &payload_key) {
        Some(item) => {
            let cached = item.downcast::<CachedQuadPayload>().unwrap_or_else(|_| unreachable!("quad payload table item"));
            (cached.vertices.clone(), cached.indices.clone(), cached.mesh_key.clone())
        }
        None => {
            let mut vertices = vec![0u8; 80];
            write_quad_constants(&mut vertices, 0, transform, destination, uv);
            let mut indices = vec![0u8; 24];
            for (i, n) in [0, 1, 2, 0, 2, 3].into_iter().enumerate() {
                put_word(&mut indices, i, n);
            }
            let key = format!("quad:{payload_hi:016x}{payload_lo:016x}");
            let payload = Rc::new(CachedQuadPayload {
                mesh_key: key.clone(),
                vertices: new_bytes(vertices),
                indices: new_bytes(indices),
            });
            let result = (payload.vertices.clone(), payload.indices.clone(), key);
            side_lru::add(&mut state_.quad_payload_cache, 0, payload_key, payload);
            result
        }
    };
    let result: Draw = Rc::new(SampledDraw { instance_matrices: None, ui: None,
        family: PipelineFamily::Scene2Textured,
        blend: Blend::Alpha,
        texture: Some(texture.clone()),
        auxiliary: None,
        vertex_attributes: None,
        samples: 1,
        draw: scene_execution::GeometryDraw {
            mesh: Mesh { key: MeshKey::Host(key), vertices, shared_vertices: None, vertex_count: 4, indices, index_count: 6, primitive: Primitive::TriangleList },
            state: default_state(framebuffer, clip),
        },
    });
    let bytes = sampled_texture_bytes(texture);
    if bytes <= SNAPSHOT_CACHE_ENTRY_BYTE_CAPACITY {
        let item: Item = result.clone();
        // Cached draws own their snapshots, including pixels from older image generations.
        side_lru::add(&mut state_.quad_cache, bytes, quad_key, item);
    }
    result
}

fn emit(state_: &mut Lowering, number: &mut usize, blend: Blend, draw_: Draw) {
    let draw_ = if draw_.blend == blend {
        draw_
    } else {
        let mut copy = (*draw_).clone();
        copy.blend = blend;
        Rc::new(copy)
    };
    if *number < state_.out_slots.len() {
        state_.out_slots[*number] = draw_;
    } else {
        state_.out_slots.push(draw_);
    }
    *number += 1;
}

fn to_blend(mode: ir::Blend) -> Blend {
    match mode {
        ir::Blend::Replace | ir::Blend::Copy => Blend::Replace,
        ir::Blend::Alpha | ir::Blend::SourceOver => Blend::Alpha,
        ir::Blend::Add => Blend::Add,
        ir::Blend::Multiply => Blend::Multiply,
        ir::Blend::Screen => Blend::Screen,
        ir::Blend::Subtract => Blend::Subtract,
    }
}

fn lower_geometry(
    value: &mut Lowering,
    number: usize,
    geometry: &Geometry,
    transform: &Transform,
    framebuffer: (i64, i64, i64, i64),
    clip: (i64, i64, i64, i64),
) -> Draw {
    if geometry.vertices.len() > 8 || geometry.indices.len() > 6 {
        return Rc::new(mesh_of_geometry(number as i64, transform, framebuffer, clip, geometry));
    }
    // The small meshes typically form a scene's backdrop. Keep their last draw by position.
    let i = number % value.geometry_slots.len();
    let slot = &mut value.geometry_slots[i];
    if let Some(old) = slot.as_ref().filter(|old| {
        old.number == number && old.geometry == *geometry && old.transform == *transform
            && old.clip == clip && old.draw.draw.state.viewport == framebuffer
    }) {
        return old.draw.clone();
    }
    let draw = Rc::new(mesh_of_geometry(number as i64, transform, framebuffer, clip, geometry));
    *slot = Some(GeometrySlot { number, geometry: geometry.clone(), transform: *transform, clip, draw: draw.clone() });
    draw
}

pub fn lower_scene2(
    state_: &mut Lowering,
    facts: &PresentationFacts,
    density: i64,
    snapshot: &mut dyn FnMut(i64, Resource) -> Result<(i64, i64, Rc<SampledTexture>), Error>,
    resolve_gpu: &dyn Fn(&Shapes) -> Result<Option<String>, String>,
    rollback: &dyn Fn(),
    resolve: &dyn Fn(i64) -> Option<Resource>,
    commands: &[Command],
) -> Result<Rc<Vec<Draw>>, Error> {
    let identity = Transform { xx: 1.0, xy: 0.0, yx: 0.0, yy: 1.0, tx: 0.0, ty: 0.0 };
    let native_projection = Transform {
        xx: 2.0 / facts.logical_width as f64,
        xy: 0.0,
        yx: 0.0,
        yy: -2.0 / facts.logical_height as f64,
        tx: -1.0,
        ty: 1.0,
    };
    let render_transform = |transform: &Transform| compose_raster(&native_projection, transform);
    let framebuffer = (0, 0, facts.logical_width, facts.logical_height);
    let mut transforms = std::mem::take(&mut state_.transforms);
    let mut clips = std::mem::take(&mut state_.clips);
    transforms.clear();
    transforms.push(identity);
    clips.clear();
    clips.push(framebuffer);
    let mut blend = Blend::Alpha;
    let mut number: usize = 0;
    let mut failure: Option<String> = None;
    let clip_live = |clips: &Vec<(i64, i64, i64, i64)>| {
        let (_, _, width, height) = *clips.last().expect("clip");
        width > 0 && height > 0
    };
    let mut cursor = 0;
    while cursor < commands.len() && failure.is_none() {
        let first = cursor;
        let command = &commands[first];
        cursor += 1;
        match command {
            Command::Clear(_) => {}
            Command::SetBlend(mode) => blend = to_blend(*mode),
            Command::PushTransform(transform) => {
                let top = *transforms.last().expect("transform");
                transforms.push(compose_raster(&top, transform));
            }
            Command::PopTransform => {
                if transforms.len() > 1 {
                    transforms.pop();
                }
            }
            Command::PushClip(rect) => {
                let (px, py, pw, ph) = *clips.last().expect("clip");
                let x = rect.x.floor() as i64;
                let y = rect.y.floor() as i64;
                let right = (rect.x + rect.width).ceil() as i64;
                let bottom = (rect.y + rect.height).ceil() as i64;
                let x = (px + pw).min(px.max(x));
                let y = (py + ph).min(py.max(y));
                let right = (px + pw).min(right);
                let bottom = (py + ph).min(bottom);
                clips.push((x, y, 0.max(right - x), 0.max(bottom - y)));
            }
            Command::PopClip => {
                if clips.len() > 1 {
                    clips.pop();
                }
            }
            Command::Shapes(shapes) => {
                let gpu_key = match resolve_gpu(shapes) {
                    Ok(key) => key.map(Rc::new),
                    Err(message) => {
                        failure = Some(message);
                        None
                    }
                };
                if failure.is_none() && clip_live(&clips) && shapes.count() > 0 {
                    let count = shapes.count();
                    let instances = shapes.instances_shared();
                    let slot_key = -1 - number as i64;
                    let slot = find_ui_slot(state_, slot_key);
                    {
                        // Published UI bytes remain immutable; the draw retains their Arc directly.
                        let mut s = slot.borrow_mut();
                        if !s.vertices.is_empty() { s.vertices=empty_bytes(); }
                        s.source=s.vertices.clone();
                        if s.indices.len() as i64 != count * 24 {
                            s.indices = match ui_index_bytes(state_, count) {
                                Ok(indices) => indices,
                                Err(error) => {
                                    drop(s);
                                    state_.transforms = transforms;
                                    state_.clips = clips;
                                    rollback();
                                    return Err(error);
                                }
                            };
                        }
                        let mut affine = [0; 24];
                        write_affine(&mut affine, &render_transform(transforms.last().expect("transform")));
                        if s.affine.as_slice() != affine {
                            s.affine = new_bytes(affine.to_vec());
                        }
                    }
                    let s = slot.borrow();
                    let family = match &gpu_key {
                        None => PipelineFamily::Ui,
                        Some(key) if key.starts_with("marks-fill:") => PipelineFamily::MarksFill,
                        Some(_) => PipelineFamily::Marks,
                    };
                    let draw_: Draw = Rc::new(SampledDraw { instance_matrices: None, ui: None,
                        family,
                        blend,
                        texture: if family == PipelineFamily::Ui { Some(ui_white_texture()) } else { None },
                        auxiliary: None,
                        vertex_attributes: None,
                        samples: 1,
                        draw: scene_execution::GeometryDraw {
                            mesh: Mesh {
                                key: match &gpu_key {
                                    Some(key) => MeshKey::GpuVertices { name: key.clone(), indices: None },
                                    None => MeshKey::Host(format!("shapes:{}", slot_key)),
                                },
                                vertices: if gpu_key.is_none() { s.vertices.clone() } else { empty_bytes() },
                                shared_vertices: if gpu_key.is_none() { Some(instances.clone()) } else { None },
                                vertex_count: 4 * count,
                                indices: s.indices.clone(),
                                index_count: 6 * count,
                                primitive: Primitive::TriangleList,
                            },
                            state: State {
                                transform_uniforms: Some(s.affine.clone()),
                                ..default_state(framebuffer, *clips.last().expect("clip"))
                            },
                        },
                    });
                    emit(state_, &mut number, blend, draw_);
                }
            }
            Command::Geometry(geometry) => {
                // A run of more than 64 geometries shares transform, clip, and blend: pack it into
                // one draw. Shorter runs keep one draw per geometry so a moving member does not
                // re-upload its unchanged neighbours.
                let mut stop = cursor;
                while stop < commands.len() && matches!(commands[stop], Command::Geometry(_)) {
                    stop += 1;
                }
                let clip = *clips.last().expect("clip");
                let transform = render_transform(transforms.last().expect("transform"));
                if stop - first > 64 {
                    cursor = stop;
                    if clip_live(&clips) {
                        let d = mesh_of_geometry_run(number as i64, &transform, framebuffer, clip, commands, first, stop);
                        emit(state_, &mut number, blend, Rc::new(d));
                    }
                } else if clip_live(&clips) {
                    let draw = lower_geometry(state_, number, geometry, &transform, framebuffer, clip);
                    emit(state_, &mut number, blend, draw);
                }
            }
            Command::Image(command) => {
                // Same-texture Image runs → one instanced quad batch (marks.rays affine[20k..]).
                let resource_id = command.resource_id;
                let mut stop = cursor;
                while stop < commands.len() {
                    match &commands[stop] {
                        Command::Image(next) if next.resource_id == resource_id => stop += 1,
                        _ => break,
                    }
                }
                cursor = stop;
                if clip_live(&clips) {
                    match resolve(resource_id) {
                        None => failure = Some("resource id is unbound".to_owned()),
                        Some(source) => match snapshot(density, source) {
                            Err(e) => failure = Some(error::to_string(&e)),
                            Ok((width, height, texture)) => {
                                if width <= 0 || height <= 0 {
                                    failure = Some("resource extent is invalid".to_owned());
                                } else {
                                    let (w, h) = (width as f64, height as f64);
                                    let transform = render_transform(transforms.last().expect("transform"));
                                    let clip = *clips.last().expect("clip");
                                    let quads = commands[first..stop].iter().map(|cmd| {
                                        let Command::Image(img) = cmd else { unreachable!() };
                                        let s = img.source;
                                        (img.destination, (s.x / w, s.y / h, (s.x + s.width) / w, (s.y + s.height) / h))
                                    });
                                    match quads_run(state_, &texture, quads, &transform, clip, framebuffer) {
                                        Ok(d) => emit(state_, &mut number, blend, d),
                                        Err(e) => failure = Some(error::to_string(&e)),
                                    }
                                }
                            }
                        },
                    }
                }
            }
            Command::Glyphs(glyphs) => {
                if clip_live(&clips) && !glyphs.glyphs.is_empty() {
                    match resolve(glyphs.resource_id) {
                        None => failure = Some("glyph resource id is unbound".to_owned()),
                        Some(source) => match snapshot(density, source) {
                            Err(e) => failure = Some(error::to_string(&e)),
                            Ok((width, height, texture)) => {
                                let transform = render_transform(transforms.last().expect("transform"));
                                let clip = *clips.last().expect("clip");
                                let quads = glyphs
                                    .glyphs
                                    .iter()
                                    .map(|glyph| {
                                        (
                                            Rect { x: glyph.x, y: glyph.y, width: width as f64, height: height as f64 },
                                            (0.0, 0.0, 1.0, 1.0),
                                        )
                                    });
                                match quads_run(state_, &texture, quads, &transform, clip, framebuffer) {
                                    Ok(d) => emit(state_, &mut number, blend, d),
                                    Err(e) => failure = Some(error::to_string(&e)),
                                }
                            }
                        },
                    }
                }
            }
        }
    }
    state_.transforms = transforms;
    state_.clips = clips;
    if let Some(message) = failure {
        rollback();
        return Err(error::make("Renderer.lower_scene2", ErrorKind::InvalidState, &message));
    }
    let same = state_.out_list.len() == number && (0..number).all(|i| Rc::ptr_eq(&state_.out_slots[i], &state_.out_list[i]));
    if same {
        return Ok(state_.out_list.clone());
    }
    if Rc::get_mut(&mut state_.out_list).is_none() {
        let spare = state_.out_spares.iter().position(|list| Rc::strong_count(list) == 1 && Rc::weak_count(list) == 0)
            .map_or_else(|| Rc::new(Vec::new()), |i| state_.out_spares.swap_remove(i));
        if state_.out_spares.len() == 16 { state_.out_spares.remove(0); }
        state_.out_spares.push(std::mem::replace(&mut state_.out_list, spare));
    }
    let list = Rc::get_mut(&mut state_.out_list).unwrap();
    list.clear();
    list.extend_from_slice(&state_.out_slots[..number]);
    Ok(state_.out_list.clone())

}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ui_draw_storage_matches_viewport_and_layer() {
        let mut state = create();
        let paint: scene_execution::UiPaint = Rc::new(|_, _| Ok(()));
        let ui = |layer| scene_execution::UiLayer { paint: paint.clone(), layer };
        let at = (0, 0, 640, 360);
        let first = ui_layer(&mut state, at, ui(0));
        assert!(Rc::ptr_eq(&first, &ui_layer(&mut state, at, ui(0))));
        let resized = ui_layer(&mut state, (0, 0, 1280, 720), ui(0));
        assert!(!Rc::ptr_eq(&first, &resized));
        assert!(!Rc::ptr_eq(&first, &ui_layer(&mut state, at, ui(1))));
        assert_eq!(first.draw.state.viewport, at);
    }

    #[test]
    fn image_run_batches_same_texture_quads() {
        let mut state = create();
        let transform = Transform { xx: 1., xy: 0., yx: 0., yy: 1., tx: 0., ty: 0. };
        let viewport = (0, 0, 64, 64);
        let pixels = new_bytes(vec![255; 64 * 64 * 4]);
        let texture = Rc::new(SampledTexture {
            key: "atlas".into(),
            levels: Rc::new(vec![TextureLevel { width: 64, height: 64, bytes: pixels }]),
            sampler: ui_sampler(),
            gpu: None,
        });
        let quads: Vec<(Rect, (f64, f64, f64, f64))> = (0..5)
            .map(|i| {
                let x = i as f64 * 8.;
                (
                    Rect { x, y: 0., width: 8., height: 8. },
                    (x / 64., 0., (x + 8.) / 64., 8. / 64.),
                )
            })
            .collect();
        let draw = quads_run(&mut state, &texture, quads.iter().copied(), &transform, viewport, viewport).unwrap();
        assert_eq!(draw.family, PipelineFamily::Scene2Textured);
        assert_eq!(draw.draw.mesh.vertex_count, 4 * 8); // capacity 8 for 5 quads
        assert_eq!(draw.draw.mesh.index_count, 6 * 8);
        assert!(matches!(&draw.draw.mesh.key, MeshKey::Host(k) if k == "image-run:atlas:8"));
        // Same capacity: a longer run still under 8 keeps the mesh identity for in-place patch.
        let again = quads_run(&mut state, &texture, quads[..3].iter().copied(), &transform, viewport, viewport).unwrap();
        assert!(matches!(&again.draw.mesh.key, MeshKey::Host(k) if k == "image-run:atlas:4"));
        let old = Rc::as_ptr(&draw);
        drop(draw);
        let next = quads_run(&mut state, &texture, quads.iter().copied(), &transform, viewport, viewport).unwrap();
        assert_eq!(Rc::as_ptr(&next), old, "a released run supplies storage for the next frame");
        assert_eq!(again.draw.mesh.vertex_count, 16, "the retained draw still has its own mesh");
    }

    #[test]
    fn animated_quad_snapshots_obey_the_byte_budget() {
        let mut state = create();
        let destination = Rect { x: 0., y: 0., width: 512., height: 512. };
        let transform = Transform { xx: 1., xy: 0., yx: 0., yy: 1., tx: 0., ty: 0. };
        let viewport = (0, 0, 512, 512);
        let mut snapshots = Vec::new();
        for generation in 0..70 {
            let pixels = new_bytes(vec![generation; 512 * 512 * 4]);
            snapshots.push(Rc::downgrade(&pixels));
            let texture = Rc::new(SampledTexture {
                key: format!("image:frame:{generation}"),
                levels: Rc::new(vec![TextureLevel { width: 512, height: 512, bytes: pixels }]),
                sampler: ui_sampler(), gpu: None,
            });
            let draw = quad(&mut state, &texture, &destination, (0., 0., 1., 1.), &transform, viewport, viewport);
            if generation == 69 {
                let cached = quad(&mut state, &texture, &destination, (0., 0., 1., 1.), &transform, viewport, viewport);
                assert!(Rc::ptr_eq(&draw, &cached), "unchanged snapshots should reuse their draw");
            }
            assert!(side_lru::bytes(&state.quad_cache) <= 64 * 1024 * 1024);
        }
        assert!(snapshots[..6].iter().all(|pixels| pixels.upgrade().is_none()), "old frame pixels stayed alive through cached quads");
        assert_eq!(side_lru::length(&mut state.quad_cache), 64);
    }
}
