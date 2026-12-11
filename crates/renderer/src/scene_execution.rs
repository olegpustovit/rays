use crate::{scene_attachment_pool, volume_flow_bake};
use crate::side_lru::{self, Item, TableKey};
use ogpu_core::backend::{
    self, Argument, BatchDraw, Buffer, ColorAttachment, DepthAttachment, DepthState, Device, Icb,
    Pipeline, Queue, RenderTarget, ResourceUse, Sampler, ShaderStage, Surface, Texture,
};
use ogpu_core::caps::{self, Feature};
use ogpu_core::error::{self, Error, ErrorKind};
use ogpu_core::pipeline::Blend;
use ogpu_core::render_pass::{Comparison, Cull, IndexType, Load, Primitive, Rect, Store};
use ogpu_core::surface::Configuration;
use ogpu_core::types::{
    AddressMode, BufferDescriptor, BufferUsage, Extent, MipFilter, Memory, SamplerDescriptor, SamplerFilter,
    TextureDescriptor, TextureFormat, TextureUsage,
};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::{Arc, OnceLock};

/// Shared byte owners use Rc::ptr_eq where storage identity matters.
pub use runtime_resources::Bytes;

pub fn new_bytes(value: Vec<u8>) -> Bytes {
    Rc::new(value)
}

pub fn empty_bytes() -> Bytes {
    new_bytes(Vec::new())
}

fn blen(value: &Bytes) -> usize {
    value.len()
}



fn failure_error(operation: &str, kind: ErrorKind, text: &str) -> Error {
    error::make(operation, kind, text)
}

fn thread_id() -> std::thread::ThreadId {
    std::thread::current().id()
}

// ---------------------------------------------------------------------------------------------
// GPU vertices are borrowed, never uploaded or destroyed by the renderer.
// Registration owns only a bounded name and the producer's lifetime check.

pub struct GpuVerticesData {
    pub owner: GpuVerticesOwner,
    pub key: String,
    pub device: Device,
    pub buffer: Buffer,
    pub extra: Vec<Buffer>,
    pub vertex_count: i64,
    pub domain: std::thread::ThreadId,
    /// device-written index count: an indirect draw
    pub indirect: Option<(Buffer, i64)>,
    pub indices: Option<(Buffer, i64)>,
    pub colors: Option<(Buffer, i64)>,
    /// the producer's stamp of the index content: equal nonzero stamps promise equal indices; 0 promises nothing
    pub topology: Cell<u64>,
    pub valid: Box<dyn Fn() -> bool>,
    pub active: Cell<bool>,
}

pub type GpuVertices = Rc<GpuVerticesData>;

pub struct GpuVerticesOwnerData {
    pub gpu_vertex_registry: HashMap<String, GpuVertices>,
    pub unregistered: i64,
}

pub type GpuVerticesOwner = Rc<RefCell<GpuVerticesOwnerData>>;

pub fn create_gpu_vertices_owner() -> GpuVerticesOwner {
    Rc::new(RefCell::new(GpuVerticesOwnerData { gpu_vertex_registry: HashMap::new(), unregistered: 0 }))
}

const GPU_VERTEX_CAPACITY: usize = 128;

/// The ids that identify a source's buffers in signatures and fingerprints.
pub fn gpu_identity(source: &GpuVertices) -> (String, i64, Vec<i64>) {
    let mut ids: Vec<i64> = source.extra.iter().map(backend::buffer_id).collect();
    ids.extend(source.indirect.iter().map(|(buffer, _)| backend::buffer_id(buffer)));
    ids.extend(source.indices.iter().map(|(buffer, _)| backend::buffer_id(buffer)));
    ids.extend(source.colors.iter().map(|(buffer, _)| backend::buffer_id(buffer)));
    (source.key.clone(), backend::buffer_id(&source.buffer), ids)
}

pub fn gpu_vertices_valid(value: &GpuVertices) -> bool {
    value.active.get() && value.domain == thread_id() && (value.valid)()
}

/// `register_gpu_vertices owner ?extra ?stride ?indirect ?indices ?colors ~key ~device ~buffer
/// ~vertex_count ~valid ()`; `stride` defaults to 16, `extra` to none.
pub fn register_gpu_vertices(
    owner: &GpuVerticesOwner,
    extra: Option<Vec<Buffer>>,
    stride: Option<i64>,
    indirect: Option<(Buffer, i64)>,
    indices: Option<(Buffer, i64)>,
    colors: Option<(Buffer, i64)>,
    key: &str,
    device: &Device,
    buffer: &Buffer,
    vertex_count: i64,
    valid: Box<dyn Fn() -> bool>,
) -> Result<GpuVertices, Error> {
    let operation = "Scene_execution.register_gpu_vertices";
    let extra = extra.unwrap_or_default();
    let stride = stride.unwrap_or(16);
    let registry_has = owner.borrow().gpu_vertex_registry.contains_key(key);
    let invalid = key.is_empty()
        || vertex_count <= 0
        || vertex_count > i32::MAX as i64
        || stride <= 0
        || (extra.is_empty() && vertex_count.checked_mul(stride).is_none_or(|n| backend::buffer_size(buffer) < n))
        || std::iter::once(buffer).chain(extra.iter()).any(|b| backend::buffer_size(b) <= 0)
        || match &indirect {
            Some((b, offset)) => *offset < 0 || offset.checked_add(20).is_none_or(|n| n > backend::buffer_size(b)),
            None => false,
        }
        || match &indices {
            Some((b, count)) => {
                *count <= 0
                    || *count > u32::MAX as i64
                    || backend::buffer_size(b) < count * 4
                    || indirect.is_some()
            }
            None => false,
        }
        || match &colors {
            Some((b, width)) => (*width != 3 && *width != 4) || backend::buffer_size(b) < vertex_count * width * 4,
            None => false,
        }
        || registry_has;
    if invalid {
        return Err(failure_error(operation, ErrorKind::InvalidArgument, "invalid or duplicate borrowed vertex registration"));
    }
    if owner.borrow().gpu_vertex_registry.len() >= GPU_VERTEX_CAPACITY {
        return Err(failure_error(operation, ErrorKind::Capacity, "borrowed vertex registration capacity reached"));
    }
    let value: GpuVertices = Rc::new(GpuVerticesData {
        owner: owner.clone(),
        key: key.to_owned(),
        device: device.clone(),
        buffer: buffer.clone(),
        extra,
        vertex_count,
        indirect,
        indices,
        colors,
        topology: Cell::new(0),
        domain: thread_id(),
        valid,
        active: Cell::new(true),
    });
    owner.borrow_mut().gpu_vertex_registry.insert(key.to_owned(), value.clone());
    Ok(value)
}

pub fn unregister_gpu_vertices(value: &GpuVertices) {
    if value.domain != thread_id() {
        unreachable!("GPU vertices closed on another domain");
    }
    if value.active.get() {
        value.active.set(false);
        let mut owner = value.owner.borrow_mut();
        owner.unregistered += 1;
        owner.gpu_vertex_registry.remove(&value.key);
    }
}

/// GPU vertices and renderer-owned indices have independent identities.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum MeshKey {
    Host(String),
    GpuVertices { name: Rc<String>, indices: Option<Rc<String>> },
}

impl MeshKey {
    fn is_empty(&self) -> bool {
        matches!(self, Self::Host(key) if key.is_empty())
    }
}

pub fn mesh_key_string(key: &MeshKey) -> String {
    match key {
        MeshKey::Host(k) => k.clone(),
        MeshKey::GpuVertices { indices: Some(indices), .. } => format!("gpu:indices:{indices}"),
        MeshKey::GpuVertices { name, indices: None } => format!("gpu:vertices:{name}"),
    }
}

#[derive(Clone)]
pub struct Mesh {
    pub key: MeshKey,
    pub vertices: Bytes,
    /// Immutable published UI vertices; when present, `vertices` must be empty.
    pub shared_vertices: Option<Arc<Vec<u8>>>,
    pub vertex_count: i64,
    pub indices: Bytes,
    pub index_count: i64,
    pub primitive: Primitive,
}

impl Mesh {
    pub fn vertex_bytes_len(&self) -> usize {
        self.shared_vertices.as_ref().map_or_else(|| blen(&self.vertices), |bytes| bytes.len())
    }
    pub fn retained_vertex_bytes(&self) -> i64 {
        (self.vertices.capacity() as i64).saturating_add(self.shared_vertices.as_ref().map_or(0, |bytes| bytes.capacity() as i64))
    }
}

/// Structural scene equality compares bytes by content and floats by value.
#[derive(Clone, PartialEq)]
pub struct State {
    pub viewport: (i64, i64, i64, i64),
    pub scissor: (i64, i64, i64, i64),
    pub cull: Cull,
    pub depth_compare: Comparison,
    pub depth_write: bool,
    pub depth_load: Load,
    pub depth_clear: f64,
    pub transform_uniforms: Option<Bytes>,
}

#[derive(Clone)]
pub struct GeometryDraw {
    pub mesh: Mesh,
    pub state: State,
}

/// Exact number of family/blend variants required for each supported sample count.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PipelineFamily {
    Scene2,
    Scene2Textured,
    Scene3,
    Scene3Points,
    Scene3Textured,
    Scene3World,
    Scene3Volume,
    Ui,
    Marks,
    /// `Marks` for a rect or circle set without an outline: its fragment never reads the outline.
    MarksFill,
}
use PipelineFamily::*;

/// The World uniform's word 75 marks an opaque, untextured strand draw.
pub const WORLD_OPAQUE_STRAND: f32 = -3.0;

/// Every level holds `width * height` texels of 4, 8 or 16 bytes (the size level 0 implies):
/// `Rgba8_unorm`, `Rgba16_float` or `Rgba32_float`.
#[derive(Clone)]
pub struct TextureLevel {
    pub width: i64,
    pub height: i64,
    pub bytes: Bytes,
}

/// `levels` is an `Rc` so that "the immutable levels this slot was uploaded from" stays a
/// physical-identity test.
#[derive(Clone)]
pub struct SampledTexture {
    pub key: String,
    pub levels: Rc<Vec<TextureLevel>>,
    pub sampler: SamplerDescriptor,
    pub gpu: Option<Texture>,
}

/// Uniform block size for `Scene3Volume` (456 floats: 128 header + 16 x 20 light words + 8 look
/// words, `scene_core::volume::Look`).
pub const VOLUME_UNIFORM_BYTES: usize = 456 * 4;

/// Light-volume compute specification attached to a `Scene3Volume` draw's `AuxiliaryResource`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VolumeLightSpec {
    /// Cache key identifying `(volume_data, medium, transform, lights)`.
    pub key: String,
    /// Logical 3D grid resolution `[nx, ny, nz]` (each >= 1); drives 3D texture upload and
    /// `volume_light` thread count.
    pub resolution: [i64; 3],
    pub voxel_count: i64,
    pub light_count: i64,
    /// The light grid `[lx, ly, lz]` (scene_core::volume::light_resolution): `volume_light`'s
    /// thread count and the light texture's extent, lights stacked along z.
    pub light_resolution: [i64; 3],
}

/// Texels a row of the light bake occupies in its buffer: rows start 256-byte aligned
/// (Rgba16Float, 8 bytes a texel) so the buffer blits into the light texture.
pub fn light_row_pitch(width: i64) -> i64 {
    (width + 31) / 32 * 32
}

/// Texels a row of a device volume's Rg16Float texture occupies in its pack buffer (4 bytes a
/// texel, rows 256-byte aligned).
pub fn device_volume_row_pitch(width: i64) -> i64 {
    (width + 63) / 64 * 64
}

#[derive(Clone)]
pub struct AuxiliaryResource {
    pub key: String,
    pub buffer: Bytes,
    pub texture: SampledTexture,
    /// A `Scene3_world` draw's camera map (texture 9, sampler 10).
    pub environment: Option<SampledTexture>,
    /// `Some key`: this World block (sun view-projection at words 40..55) samples the renderer's
    /// sun map at texture 8, rendered from the frame's depth-writing `Replace`/`Alpha` World
    /// triangle draws with the same key whenever the key differs from the last rendered one.
    pub sun_shadow: Option<String>,
    /// `Some spec`: this `Scene3Volume` draw dispatches `volume_light` compute when `spec.key`
    /// is not cached, reading `buffer` as raw f32 density and binding the transmittance output
    /// buffer at fragment slot 2.
    pub volume_light: Option<VolumeLightSpec>,
    /// `Some`: a `Scene3Volume` whose grids a device holds (a resident solver step). The draw
    /// carries no host texture: `render_device_volumes` packs these buffers into the volume
    /// texture and the brick table on the device, and the light bake reads `density`.
    pub device_volume: Option<DeviceVolumeSource>,
}

/// Device storage of a volume's grids: one f32 per cell, x fastest.
#[derive(Clone)]
pub enum DeviceVolumeSource {
    Resident { density: Buffer, temperature: Option<Buffer> },
    Flow(volume_flow_bake::Input),
}

/// A device volume's texture (Rg16Float: density, temperature) and brick table, reused by the
/// next device volume of the same shape.
struct DeviceVolumeTexture {
    key: String,
    resolution: [i64; 3],
    texture: Texture,
    bricks: Buffer,
    texels: Buffer,
    baked: Option<volume_flow_bake::BakedGrid>,
}

const DEVICE_VOLUME_CAPACITY: usize = 4;

/// `texture` and `auxiliary` are `Rc`s: draws are merged only when they share the same ones.
#[derive(Clone)]
pub struct SampledDraw {
    pub instance_matrices: Option<Rc<InstanceMatrices>>,
    pub family: PipelineFamily,
    pub blend: Blend,
    pub texture: Option<Rc<SampledTexture>>,
    pub auxiliary: Option<Rc<AuxiliaryResource>>,
    /// Independently retained Scene3 color/UV stream (12 bytes per vertex), bound at vertex buffer
    /// 11. Required (and only valid) for the Scene3 families; 2D, UI and Marks draws carry `None`.
    pub vertex_attributes: Option<(String, Bytes)>,
    pub samples: i64,
    pub draw: GeometryDraw,
    /// A UI layer its owner paints into the frame's pass in this draw's place (no mesh, texture
    /// or pipeline of its own).
    pub ui: Option<UiLayer>,
}

/// A device-produced Scene3 table of clip, world and normal matrices, 192 bytes per instance.
pub struct InstanceMatrices {
    buffer: Buffer,
    count: i64,
}

impl InstanceMatrices {
    pub fn byte_len(&self) -> i64 { backend::buffer_size(&self.buffer) }

    pub fn from_buffer(buffer: Buffer, count: i64) -> Result<Self, Error> {
        if count <= 0 || count.checked_mul(192) != Some(backend::buffer_size(&buffer)) {
            let _ = backend::destroy_buffer(&buffer);
            return Err(failure_error("Scene3.instances", ErrorKind::InvalidArgument, "invalid instance matrix table size"));
        }
        Ok(Self { buffer, count })
    }
}

impl Drop for InstanceMatrices {
    fn drop(&mut self) {
        let _ = backend::destroy_buffer(&self.buffer);
    }
}

/// Where a UI layer is painted: the frame's open 1-sample, depth-free pass over its RGBA8 target
/// (viewport and scissor cover it), `size_px` pixels at `scale` pixels per point. `frame` is
/// distinct for every frame encoded in the process.
///
/// `encoder` is the pass as it was handed over; once [`UiPass::split`] has run, the pass to draw into
/// is the one it returned.
pub struct UiPass<'a> {
    pub encoder: &'a backend::RenderEncoder,
    pub device: &'a Device,
    pub size_px: [u32; 2],
    pub scale: f32,
    pub frame: u64,
    commands: &'a backend::Commands,
    target: &'a Texture,
    /// viewport, scissor and cull of the batch, set again on a reopened pass
    state: (Rect, Rect, Cull),
    /// the pass after the last split
    reopened: RefCell<Option<backend::RenderEncoder>>,
    /// SceneExecution-owned Load-reopen prepared (shared across frames/splits).
    reopen_prepared: &'a RefCell<Option<backend::PreparedRenderTarget>>,
}

static UI_SPLITS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// UI pass splits recorded in this process (a frame with no backdrop blur adds none).
pub fn ui_splits() -> u64 {
    UI_SPLITS.load(std::sync::atomic::Ordering::Relaxed)
}

impl UiPass<'_> {
    /// The frame's command buffer.
    pub fn commands(&self) -> &backend::Commands {
        self.commands
    }

    /// The pass the layer draws into now: the one it was handed, or the last one a split reopened.
    pub fn open_pass(&self) -> backend::RenderEncoder {
        self.reopened.borrow().clone().unwrap_or_else(|| self.encoder.clone())
    }

    /// Ends the open pass, runs `record` with the frame's command buffer and its colour target (RGBA8,
    /// sampleable, holding everything drawn so far: earlier batches and this layer up to here) so it can
    /// record passes of its own, then reopens a pass over the same target with `Load::Load` and the
    /// batch's viewport, scissor and cull. Returns that pass; draw the rest of the layer into it. The
    /// target must not be drawn into while `record` samples it.
    pub fn split(&self, record: &mut dyn FnMut(&backend::Commands, &Texture) -> Result<(), Error>) -> Result<backend::RenderEncoder, Error> {
        let open = self.reopened.borrow().clone().unwrap_or_else(|| self.encoder.clone());
        backend::end_render(&open)?;
        UI_SPLITS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        record(self.commands, self.target)?;
        let target = RenderTarget {
            colors: vec![ColorAttachment { texture: self.target.clone(), resolve: None, load: Load::Load, store: Store::Store, clear: (0.0, 0.0, 0.0, 0.0) }],
            depth: None,
        };
        let mut slot = self.reopen_prepared.borrow_mut();
        if slot.as_ref().is_none_or(|p| !p.compatible(&target)) {
            *slot = Some(backend::prepare_render_target(self.device, target)?);
        }
        let encoder = backend::render_prepared(self.commands, slot.as_mut().expect("ui reopen"))?;
        backend::set_viewport(&encoder, self.state.0)?;
        backend::set_scissor(&encoder, self.state.1)?;
        backend::set_cull(&encoder, self.state.2)?;
        *self.reopened.borrow_mut() = Some(encoder.clone());
        Ok(encoder)
    }
}

thread_local! {
    static FRAME_HOOKS: RefCell<Vec<FrameHook>> = const { RefCell::new(Vec::new()) };
    /// presented frames not yet known to have finished: (serial, queue, epoch), on every scene execution of this thread
    static IN_FLIGHT: RefCell<Vec<(u64, backend::Queue, i64)>> = const { RefCell::new(Vec::new()) };
}

/// What a frame's UI painters get before any pass of the frame opens: the device, the frame's command buffer, this frame's serial
/// and the last serial whose command buffer is known to have finished (at least `serial - 3`), and the painters of the frame's UI
/// layers (each once).
pub struct FrameStart {
    pub device: Device,
    pub commands: backend::Commands,
    pub size_px: [u32; 2],
    pub serial: u64,
    pub completed: u64,
}

thread_local! {
    /// Painters for the in-flight `on_frame_begin` hook; valid only during the hook call.
    static FRAME_PAINTERS: RefCell<Vec<UiPaint>> = const { RefCell::new(Vec::new()) };
}

/// Borrow the UI painters for the current `on_frame_begin` hook (empty outside a hook).
pub fn with_frame_painters<R>(f: impl FnOnce(&[UiPaint]) -> R) -> R {
    FRAME_PAINTERS.with(|slot| f(&slot.borrow()))
}

/// Runs before a frame that has UI layers records its first pass, so the UI can record what must sit outside a pass (glyph uploads).
pub type FrameHook = fn(&FrameStart) -> Result<(), Error>;

/// Register `hook` (once) for this thread's scene executions.
pub fn on_frame_begin(hook: FrameHook) {
    FRAME_HOOKS.with(|h| {
        let mut h = h.borrow_mut();
        if !h.contains(&hook) {
            h.push(hook);
        }
    });
}

/// The last serial before `serial` known to have finished. A presented frame of another scene execution still in flight bounds it;
/// one older than three frames is waited for, so the bound never falls more than three behind.
fn completed_before(serial: u64) -> Result<u64, Error> {
    loop {
        let oldest = IN_FLIGHT.with(|f| f.borrow().iter().min_by_key(|(s, ..)| *s).map(|(s, q, e)| (*s, q.clone(), *e)));
        match oldest {
            None => return Ok(serial - 1),
            Some((s, queue, epoch)) if serial - (s - 1) > 3 => {
                backend::complete_through(&queue, epoch)?;
                IN_FLIGHT.with(|f| f.borrow_mut().retain(|(t, ..)| *t != s));
            }
            Some((s, ..)) => return Ok(s - 1),
        }
    }
}

fn run_frame_hooks(value: &SceneExecution, commands: &backend::Commands, batches: &[Rc<BatchPlan>]) -> Result<(), Error> {
    // Borrow hooks in place; painters live in FRAME_PAINTERS for the hook (no per-frame Vec alloc).
    FRAME_HOOKS.with(|h| {
        let hooks = h.borrow();
        if hooks.is_empty() {
            return Ok(());
        }
        FRAME_PAINTERS.with(|slot| {
            let mut painters = slot.borrow_mut();
            painters.clear();
            if painters.capacity() < 4 {
                painters.reserve(4);
            }
            for ui in batches.iter().filter_map(|b| b.ui.as_ref()) {
                if !painters.iter().any(|p| Rc::ptr_eq(p, &ui.paint)) {
                    painters.push(ui.paint.clone());
                }
            }
            if painters.is_empty() {
                return Ok(());
            }
            drop(painters);
            let completed = completed_before(value.encoded_frame)?;
            let size_px = [value.configuration.physical_width as u32, value.configuration.physical_height as u32];
            let start = FrameStart {
                device: value.device.clone(),
                commands: commands.clone(),
                size_px,
                serial: value.encoded_frame,
                completed,
            };
            hooks.iter().try_for_each(|hook| hook(&start))
        })
    })
}

/// Paints layer `layer` of its owner's last UI frame (PXUI's painter, from the shell).
pub type UiPaint = Rc<dyn Fn(&UiPass, usize) -> Result<(), Error>>;

thread_local! {
    static RELEASE_HOOKS: RefCell<Vec<fn()>> = const { RefCell::new(Vec::new()) };
}

/// Run `hook` (once registered) before this thread destroys a device, so GPU objects held outside
/// the renderer (a UI painter) are freed first: a device with live children is not destroyed.
pub fn on_device_release(hook: fn()) {
    RELEASE_HOOKS.with(|h| {
        let mut h = h.borrow_mut();
        if !h.contains(&hook) {
            h.push(hook);
        }
    });
}

pub(crate) fn run_release_hooks() {
    let hooks = RELEASE_HOOKS.with(|h| h.borrow().clone());
    hooks.into_iter().for_each(|hook| hook());
}

#[derive(Clone)]
pub struct UiLayer {
    pub paint: UiPaint,
    pub layer: usize,
}

impl UiLayer {
    /// The painter and layer retained by a native render plan. The painter reads live UI state.
    pub fn identity(&self) -> (usize, usize) {
        (Rc::as_ptr(&self.paint) as *const u8 as usize, self.layer)
    }
}

/// Retain draws by shared owner identity.
pub type Draw = Rc<SampledDraw>;

pub type Scene3Entry = Draw;

pub struct PreparedScene3 {
    pub entries: Vec<Draw>,
}

/// A draw names a borrowed stream that was unregistered: it can never be drawn again.
pub fn borrows_unregistered(owner: &GpuVerticesOwner, prepared: &PreparedScene3) -> bool {
    prepared.entries.iter().any(|entry| match &entry.draw.mesh.key {
        MeshKey::GpuVertices { name, .. } => !owner.borrow().gpu_vertex_registry.contains_key(name.as_str()),
        MeshKey::Host(_) => false,
    })
}

struct TrustedSource {
    vertices: Bytes,
    shared_vertices: Option<Arc<Vec<u8>>>,
    indices: Bytes,
    vertex_count: i64,
    index_count: i64,
}

struct Cached {
    key: String,
    payload_hash: Option<u128>,
    trusted_source: Option<TrustedSource>,
    buffer: Buffer,
    index_offset: i64,
    uniform_offset: Option<i64>,
    uniform_copy: Vec<u8>,
    vertex_count: i64,
    index_count: i64,
    primitive: Primitive,
    bytes: i64,
}
type CachedRef = Rc<RefCell<Cached>>;

#[derive(Clone)]
struct UniformSlice {
    buffer: Buffer,
    offset: i64,
    /// The frame's staging bytes and this slice's window into them, kept for next frame's
    /// unchanged-set comparison without a per-draw copy.
    staging: Rc<Vec<u8>>,
    staging_offset: usize,
    length: usize,
}

struct UniformPage {
    buffer: Buffer,
    capacity: i64,
}

struct CachedAuxiliary {
    copy: Bytes,
    buffer: Buffer,
    /// The bytes this entry was uploaded from: a physically equal source is a hit without comparing
    /// (World blocks can carry a whole shadow map).
    source: Bytes,
}
type CachedAuxiliaryRef = Rc<RefCell<CachedAuxiliary>>;

struct CachedTexture {
    key: String,
    hash: Option<u128>,
    shape: String,
    texture: Texture,
    bytes: i64,
    used: i64,
    levels: Rc<Vec<TextureLevel>>,
}
type CachedTextureRef = Rc<RefCell<CachedTexture>>;

struct TextureUploadScratch {
    buffer: Buffer,
    bytes: Vec<u8>,
    size: i64,
}

struct PreparedRun {
    version: i64,
    draws: Vec<Draw>,
    bytes: i64,
}

#[derive(Clone, PartialEq)]
struct AutomaticSignature {
    family: PipelineFamily,
    opaque_strand: bool,
    blend: Blend,
    samples: i64,
    state: State,
    texture: Option<(i64, SamplerDescriptor)>,
    auxiliary: Option<(i64, i64, SamplerDescriptor)>,
    environment: Option<(i64, SamplerDescriptor)>,
    buffer: i64,
    index_offset: i64,
    gpu_vertices: Option<(String, i64, Vec<i64>)>,
    instance_matrices: Option<(i64, i64)>,
    vertex_attributes: Option<i64>,
    uniform_buffer: Option<i64>,
    uniform_offset: Option<i64>,
    vertex_count: i64,
    index_count: i64,
    ui: Option<(usize, usize)>,
}

#[derive(Clone)]
struct PlanDraw {
    _instance_matrices: Option<Rc<InstanceMatrices>>,
    opaque_strand: bool,
    draw: BatchDraw,
    textures: Vec<(ShaderStage, i64, Texture)>,
    samplers: Vec<(ShaderStage, i64, Sampler)>,
    /// Textures reached only through an argument buffer: Metal needs them made resident with
    /// `use_resources` before any draw of the pass.
    resident: Vec<Texture>,
    /// A borrowed shape whose index count the device wrote: drawn indirect, never batched or recorded
    indirect: Option<(Buffer, i64)>,
}

/// One render pass of a frame: its attachment state and draws. A retained batch replays an
/// indirect command buffer instead of re-encoding.
struct BatchPlan {
    family: PipelineFamily,
    samples: i64,
    state: State,
    first: bool,
    draws: Vec<PlanDraw>,
    /// `batch_draws` as the backend batch, built once with the plan.
    driver_draws: Vec<BatchDraw>,
    resources: Vec<ResourceUse>,
    icb: RefCell<Option<Icb>>,
    /// Capacity the pooled/created ICB was allocated with (0: none).
    icb_capacity: Cell<i64>,
    /// a UI layer painted in this batch's place
    ui: Option<UiLayer>,
}

#[derive(Clone)]
struct ReplayPlan {
    clear: (f64, f64, f64, f64),
    payloads: Rc<[AutomaticSignature]>,
    batches: Vec<Rc<BatchPlan>>,
    gpu_vertices: Vec<GpuVertices>,
}

struct PreparedSubmission {
    identity: String,
    version: i64,
    draw_count: i64,
    plan: Rc<ReplayPlan>,
}

struct AutomaticCandidate {
    clear: (f64, f64, f64, f64),
    payloads: Rc<[AutomaticSignature]>,
}

struct PreparedSlot {
    instance_matrices: Option<Rc<InstanceMatrices>>,
    family: PipelineFamily,
    blend: Blend,
    samples: i64,
    state: Option<State>,
    texture: Option<(Rc<SampledTexture>, CachedTextureRef)>,
    auxiliary: Option<(Rc<AuxiliaryResource>, CachedAuxiliaryRef, CachedTextureRef)>,
    environment: Option<(SampledTexture, CachedTextureRef)>,
    mesh: Option<CachedRef>,
    uniform: Option<UniformSlice>,
    gpu_vertices: Option<GpuVertices>,
    vertex_attributes: Option<CachedAuxiliaryRef>,
    ui: Option<UiLayer>,
}

struct PreparedScratch {
    slots: Vec<PreparedSlot>,
    length: usize,
}

struct PipelineVariant {
    family: PipelineFamily,
    blend: Blend,
    samples: i64,
    pipeline: Pipeline,
    argument: Option<Argument>,
}

struct IcbStats {
    builds: i64,
    hits: i64,
    misses: i64,
    evictions: i64,
    executions: i64,
    failures: i64,
    last_failure: Option<String>,
}

struct ArgumentPool {
    buffer: Buffer,
    stride: i64,
    capacity: i64,
    slices: HashMap<(i64, u64), i64>,
    next: i64,
}

#[derive(Default)]
struct Retired {
    buffers: Vec<Buffer>,
    textures: Vec<Texture>,
}

const CACHE_BYTE_CAPACITY: i64 = 256 * 1024 * 1024;
const MESH_CACHE_ENTRY_CAPACITY: i64 = 256;
const TEXTURE_CACHE_ENTRY_CAPACITY: i64 = 256;
const TEXTURE_CACHE_BYTE_CAPACITY: i64 = 256 * 1024 * 1024;

fn device_cache(name: &str) -> lru::Owner {
    lru::cache_in(lru::Pool::Device, name)
}

fn mesh_table(retired: &Rc<RefCell<Retired>>) -> side_lru::Table {
    let retired = retired.clone();
    side_lru::create(
        device_cache("renderer.mesh"),
        true,
        CACHE_BYTE_CAPACITY,
        Box::new(move |_, item| {
            let item = cached_of(&item);
            retired.borrow_mut().buffers.push(item.borrow().buffer.clone());
        }),
        MESH_CACHE_ENTRY_CAPACITY,
    )
}

fn texture_table(retired: &Rc<RefCell<Retired>>) -> side_lru::Table {
    let retired = retired.clone();
    side_lru::create(
        device_cache("renderer.texture"),
        true,
        TEXTURE_CACHE_BYTE_CAPACITY,
        Box::new(move |_, item| {
            let item = cached_texture_of(&item);
            retired.borrow_mut().textures.push(item.borrow().texture.clone());
        }),
        TEXTURE_CACHE_ENTRY_CAPACITY,
    )
}

fn auxiliary_table(retired: &Rc<RefCell<Retired>>) -> side_lru::Table {
    let retired = retired.clone();
    side_lru::create(
        device_cache("renderer.gpu_item"),
        true,
        CACHE_BYTE_CAPACITY,
        Box::new(move |_, item| {
            let item = cached_auxiliary_of(&item);
            retired.borrow_mut().buffers.push(item.borrow().buffer.clone());
        }),
        64,
    )
}

fn cached_of(item: &Item) -> CachedRef {
    item.clone().downcast::<RefCell<Cached>>().unwrap_or_else(|_| unreachable!("mesh table item"))
}

fn cached_texture_of(item: &Item) -> CachedTextureRef {
    item.clone().downcast::<RefCell<CachedTexture>>().unwrap_or_else(|_| unreachable!("texture table item"))
}

fn cached_auxiliary_of(item: &Item) -> CachedAuxiliaryRef {
    item.clone().downcast::<RefCell<CachedAuxiliary>>().unwrap_or_else(|_| unreachable!("auxiliary table item"))
}

fn prepared_run_of(item: &Item) -> Rc<PreparedRun> {
    item.clone().downcast::<PreparedRun>().unwrap_or_else(|_| unreachable!("prepared table item"))
}

fn skey(key: &str) -> TableKey {
    use std::collections::hash_map::DefaultHasher;
    use std::hash::{Hash, Hasher};
    let mut a = DefaultHasher::new();
    key.hash(&mut a);
    let hi = a.finish();
    let mut b = DefaultHasher::new();
    hi.hash(&mut b);
    key.len().hash(&mut b);
    TableKey::Wide(hi, b.finish())
}

/// Evicted GPU resources are destroyed once the frame that evicted them has been submitted.
fn drain_retired(retired: &Rc<RefCell<Retired>>, destroy_buffer: &mut dyn FnMut(&Buffer), destroy_texture: &mut dyn FnMut(&Texture)) {
    let (buffers, textures) = {
        let mut r = retired.borrow_mut();
        (std::mem::take(&mut r.buffers), std::mem::take(&mut r.textures))
    };
    for b in &buffers {
        destroy_buffer(b);
    }
    for t in &textures {
        destroy_texture(t);
    }
}

/// The World sun shadow map: packed 24-bit depth in RGBA8 plus the depth attachment its pass
/// tests against, reused across frames (capacity 1).
struct SunMap {
    pipeline: Pipeline,
    color: Texture,
    depth: Texture,
    key: String,
}

pub type StrandVisibilityFactory = fn(&Device) -> Result<(Pipeline, Pipeline), Error>;

pub type SunFactory = Rc<dyn Fn(&Device) -> Result<Pipeline, Error>>;
pub type VolumeLightFactory = Rc<dyn Fn(&Device) -> Result<(backend::Library, Pipeline), Error>>;
pub type VolumePreviewFactory = fn(&Device) -> Result<(Pipeline, Pipeline), Error>;

struct VolumePreview {
    march: Pipeline,
    compose: Pipeline,
    target: Option<(i64, i64, Texture)>,
}

/// 24-bit RGBA8 camera depth map for `Scene3Volume` opaque occlusion, allocated lazily on first
/// frame with both a volume and opaque geometry.
/// ponytail: replace with direct Depth32Float sampling once OGPU lifts attachment-only depth.
struct VolumeDepthTarget {
    pipeline: Pipeline,
    color: Option<Texture>,
    depth: Option<Texture>,
    width: i64,
    height: i64,
}

const VOLUME_LIGHT_CACHE_CAPACITY: usize = 16;

/// Lazy compute pipeline and bounded cache of per-volume light textures.
struct VolumeLightCompute {
    library: backend::Library,
    pipeline: Pipeline,
    outputs: Vec<(String, Texture)>,
}

pub struct SceneExecution {
    device: Device,
    gpu_vertices: GpuVerticesOwner,
    queue: Queue,
    surface: Option<Surface>,
    target: Texture,
    configuration: Configuration,
    attachments: scene_attachment_pool::AttachmentPool,
    pipelines: Vec<PipelineVariant>,
    pipeline_lookup: Vec<Option<usize>>,
    cache: side_lru::Table,
    uniform_pages: Vec<Option<UniformPage>>,
    next_uniform_page: usize,
    /// frames in a row needing under a quarter of the page
    uniform_low: i64,
    previous_uniforms: Vec<Option<UniformSlice>>,
    /// Host-side packing buffer reused across uniform uploads (Shared destinations write from here;
    /// DeviceLocal destinations copy through `buffer_staging`).
    uniform_staging: Vec<u8>,
    /// Packed mesh+uniform bytes for `prepare_upload` reuse (circle radius / animated marks).
    mesh_upload_scratch: Vec<u8>,
    /// Reused automatic-signature rows for `finish_prepared_frame` (no per-frame `collect` alloc).
    signature_scratch: Vec<AutomaticSignature>,
    /// Shared staging buffer reused when a destination is device-local (no unified-memory assumption).
    buffer_staging: Option<(Buffer, i64)>,
    prepared_cache: side_lru::Table,
    prepared_submission: Option<PreparedSubmission>,
    automatic_submission: Option<Rc<ReplayPlan>>,
    automatic_candidate: Option<AutomaticCandidate>,
    prepared_scratch: PreparedScratch,
    auxiliary_cache: side_lru::Table,
    texture_cache: side_lru::Table,
    /// Evicted GPU resources wait here until the frame that evicted them has been submitted.
    retired: Rc<RefCell<Retired>>,
    frame: i64,
    texture_upload_scratch: Option<TextureUploadScratch>,
    /// the last frame that uploaded a texture
    staged_frame: i64,
    /// and the frame before it did too
    staged_stream: bool,
    samplers: Vec<(SamplerDescriptor, Sampler)>,
    arguments: Option<ArgumentPool>,
    icb_stats: IcbStats,
    uploaded: i64,
    swept_unregistered: i64,
    strand_visibility_factory: Option<StrandVisibilityFactory>,
    strand_visibility: Option<(Pipeline, Pipeline)>,
    sun_factory: Option<SunFactory>,
    sun: Option<SunMap>,
    sun_passes: i64,
    volume_depth_factory: Option<SunFactory>,
    volume_depth: Option<VolumeDepthTarget>,
    volume_depth_valid: bool,
    volume_depth_passes: i64,
    volume_preview_factory: Option<VolumePreviewFactory>,
    volume_preview: Option<VolumePreview>,
    volume_flow_bake: Option<volume_flow_bake::Bake>,
    volume_light_factory: Option<VolumeLightFactory>,
    volume_light: Option<VolumeLightCompute>,
    volume_light_passes: i64,
    device_volumes: Vec<DeviceVolumeTexture>,
    device_volume_fills: i64,
    in_flight: Option<i64>,
    /// the serial (`encoded_frame`) of the frame in flight, in `IN_FLIGHT` too
    in_flight_serial: Option<u64>,
    /// this frame's process-wide number, for UI painters (`UiPass::frame`)
    encoded_frame: u64,
    /// Reused across frames via `rebegin_commands` after GPU settle (no new CommandsInner Rc).
    frame_commands: Option<backend::Commands>,
    /// Owned passes restarted across warm frames when attachments match (no RenderInner/Box).
    /// ponytail: 2 slots cover idle isogrid (Scene3+depth then Scene2); grow if a third warm
    /// signature shows up in zero_alloc (unwrap_or(0) replaces slot 0).
    frame_passes: [Option<backend::PreparedRenderTarget>; 2],
    /// Load-reopen after UiPass::split (blur); restarted across frames.
    ui_reopen_pass: RefCell<Option<backend::PreparedRenderTarget>>,
    /// Reused `RenderTarget.colors` shell for compatible checks (avoids `vec![attachment]` per pass).
    scratch_colors: Vec<ColorAttachment>,
    /// Reused attachment-pool key list and texture out-buffer for `render_target`.
    scratch_attach_keys: Vec<(scene_attachment_pool::Kind, i64, bool)>,
    scratch_attach_textures: Vec<Texture>,
    dead: bool,
    /// A borrowed device (shared with a window) is never destroyed here.
    owns_device: bool,
}

fn evict_icb(value: &mut SceneExecution, icb: Icb) {
    value.icb_stats.evictions += 1;
    if let Err(failure) = backend::destroy_icb(&icb) {
        value.icb_stats.failures += 1;
        value.icb_stats.last_failure = Some(format!("destroy: {}", error::to_string(&failure)));
    }
}

fn take_icb(value: &mut SceneExecution, needed: i64) -> Result<(i64, Icb), Error> {
    let capacity = icb_capacity_for(needed);
    // ponytail: capacity-keyed free list deferred — recycled ICBs left live device children through
    // destroy_device. Warm reuse is the retained BatchPlan ICB (patch path). Upgrade: pool here.
    let icb = backend::create_icb(&value.device, capacity)?;
    Ok((capacity, icb))
}

fn icb_capacity_for(needed: i64) -> i64 {
    let mut capacity = 1i64;
    while capacity < needed {
        capacity = capacity.saturating_mul(2).min(65_536);
        if capacity == 65_536 {
            break;
        }
    }
    capacity.max(needed).min(65_536)
}

fn drop_plan(value: &mut SceneExecution, plan: Option<Rc<ReplayPlan>>) {
    let Some(plan) = plan else { return };
    for batch in &plan.batches {
        let icb = batch.icb.borrow_mut().take();
        let capacity = batch.icb_capacity.replace(0);
        if let Some(icb) = icb {
            let _ = capacity;
            evict_icb(value, icb);
        }
    }
}

fn drop_plans(value: &mut SceneExecution) {
    let automatic = value.automatic_submission.take();
    drop_plan(value, automatic);
    let prepared = value.prepared_submission.take().map(|s| s.plan);
    drop_plan(value, prepared);
    value.automatic_candidate = None;
}

pub fn device(value: &SceneExecution) -> Device {
    value.device.clone()
}
pub fn queue(value: &SceneExecution) -> Queue {
    value.queue.clone()
}
/// The owned RGBA8 texture every submission renders into; a shared-device renderer's callers may
/// sample it directly between completed submissions.
pub fn target(value: &SceneExecution) -> Texture {
    value.target.clone()
}

fn same_device(a: &Device, b: &Device) -> bool {
    ogpu_core::handle::device_id(backend::device_handle(a)) == ogpu_core::handle::device_id(backend::device_handle(b))
}

fn is_scene3_family(family: PipelineFamily) -> bool {
    matches!(family, Scene3 | Scene3Points | Scene3World)
}

fn resolve_gpu_vertices(value: &SceneExecution, entry: &SampledDraw) -> Result<Option<GpuVertices>, Error> {
    let mesh = &entry.draw.mesh;
    let name = match &mesh.key {
        MeshKey::Host(_) => return Ok(None),
        MeshKey::GpuVertices { name, .. } => name,
    };
    let found = value.gpu_vertices.borrow().gpu_vertex_registry.get(name.as_str()).cloned();
    match found {
        Some(source) if gpu_vertices_valid(&source) => {
            let color_width = match &entry.draw.state.transform_uniforms {
                Some(bytes_) if blen(bytes_) >= 82 * 4 => {
                    let b = bytes_;
                    f32::from_bits(u32::from_le_bytes(b[81 * 4..81 * 4 + 4].try_into().unwrap())) as f64
                }
                _ => 0.0,
            };
            let family = entry.family;
            let indices_len = blen(&mesh.indices) as i64;
            let vertices_len = mesh.vertex_bytes_len() as i64;
            if !same_device(&source.device, &value.device) {
                return Err(failure_error("Renderer.submit", ErrorKind::CrossDevice, "GPU vertices belong to another device"));
            }
            let colors_bad = (source.colors.is_some() && !is_scene3_family(family))
                || (is_scene3_family(family)
                    && color_width
                        != match (&source.colors, &entry.vertex_attributes) {
                            (Some((_, width)), _) => *width as f64,
                            (None, Some((_, b))) if blen(b) == 0 => -1.0,
                            (None, _) => 0.0,
                        });
            let indices_bad = match &source.indices {
                Some((_, count)) => !is_scene3_family(family) || indices_len != 0 || mesh.index_count != *count,
                None => indices_len != mesh.index_count * 4,
            };
            let layout_bad = match (family, source.extra.len()) {
                (Scene3 | Scene3Points | Scene3World, 0 | 1) => {
                    // a device's packed float3 positions (and normals)
                    vertices_len != 0 || mesh.vertex_count != source.vertex_count
                }
                (Ui, 0) | (Marks | MarksFill, 5) => {
                    vertices_len != 0
                        || mesh.vertex_count != source.vertex_count
                        || mesh.vertex_count % 4 != 0
                        || mesh.index_count != mesh.vertex_count / 4 * 6
                }
                _ => true,
            };
            if colors_bad || indices_bad || layout_bad {
                Err(failure_error("Renderer.submit", ErrorKind::InvalidArgument, "GPU shape layout is malformed"))
            } else {
                Ok(Some(source))
            }
        }
        _ => Err(failure_error("Renderer.submit", ErrorKind::StaleHandle, "GPU vertices are stale or closed")),
    }
}

/// Scene3 draws carry the 12-byte attribute record a vertex; 2D, UI and Marks draws carry none.
fn valid_vertex_attributes(entry: &SampledDraw) -> bool {
    match (entry.family, &entry.vertex_attributes) {
        (Scene2 | Scene2Textured | Ui | Marks | MarksFill, None) => true,
        (Scene3Volume, None) => {
            let mesh = &entry.draw.mesh;
            matches!(mesh.key, MeshKey::Host(_))
                && mesh.vertex_count > 0
                && mesh.vertex_count.checked_mul(12).is_some()
                && mesh.vertex_bytes_len() as i64 == mesh.vertex_count * 12
        }
        (Scene2 | Scene2Textured | Scene3Volume | Ui | Marks | MarksFill, Some(_))
        | (Scene3 | Scene3Points | Scene3Textured | Scene3World, None) => false,
        (_, Some((key, attributes))) => {
            let mesh = &entry.draw.mesh;
            !key.is_empty()
                && mesh.vertex_count >= 0
                && mesh.vertex_count.checked_mul(24).is_some()
                && match &mesh.key {
                    MeshKey::GpuVertices { .. } => mesh.vertex_bytes_len() == 0,
                    MeshKey::Host(_) => mesh.vertex_bytes_len() as i64 == mesh.vertex_count * 24,
                }
                && (blen(attributes) as i64 == mesh.vertex_count * 12
                    || match &mesh.key {
                        MeshKey::GpuVertices { .. } => blen(attributes) == 0,
                        MeshKey::Host(_) => false,
                    })
        }
    }
}

fn valid_index_length(mesh: &Mesh) -> bool {
    mesh.index_count >= 0
        && mesh.index_count.checked_mul(4).is_some()
        && (blen(&mesh.indices) as i64 == mesh.index_count * 4
            || match &mesh.key {
                MeshKey::GpuVertices { .. } => blen(&mesh.indices) == 0,
                MeshKey::Host(_) => false,
            })
}

/// Validates and copies a native Scene3 submission description. Nested byte resources remain
/// borrowed and must be retained by the staging owner.
pub fn prepare_scene3(clear: (f64, f64, f64, f64), clear_depth: f64, entries: &[Draw]) -> Result<PreparedScene3, Error> {
    let (r, g, b, a) = clear;
    let valid_extent = |(_, _, width, height): (i64, i64, i64, i64)| width > 0 && height > 0;
    let valid_family = |entry: &SampledDraw| match (entry.family, &entry.texture, &entry.auxiliary) {
        (Scene3, None, None) | (Scene3Points, None, None) => true,
        (Scene3Textured, Some(_), None) => true,
        (Scene3World, Some(_), Some(auxiliary)) => auxiliary.environment.is_some(),
        (Scene3Volume, None, Some(auxiliary)) if auxiliary.device_volume.is_some() => {
            auxiliary.volume_light.as_ref().is_some_and(|spec| {
                let [nx, ny, nz] = spec.resolution;
                !spec.key.is_empty()
                    && nx > 0
                    && ny > 0
                    && nz > 0
                    && nx.checked_mul(ny).and_then(|n| n.checked_mul(nz)) == Some(spec.voxel_count)
                    && (0..=16).contains(&spec.light_count)
                    && spec.light_resolution.iter().all(|n| (2..=4096).contains(n))
            }) && entry.draw.state.transform_uniforms.as_ref().is_some_and(|b| blen(b) == VOLUME_UNIFORM_BYTES)
        }
        (Scene3Volume, Some(texture), Some(auxiliary)) => {
            auxiliary.volume_light.as_ref().is_some_and(|spec| {
                let [nx, ny, nz] = spec.resolution;
                !spec.key.is_empty()
                    && nx > 0
                    && ny > 0
                    && nz > 0
                    && nx.checked_mul(ny).and_then(|n| n.checked_mul(nz)) == Some(spec.voxel_count)
                    && (0..=16).contains(&spec.light_count)
                    && spec.light_resolution.iter().all(|n| (2..=4096).contains(n))
                    && valid_texture_3d(texture, Some(nz))
                    && texture.levels[0].width == nx
                    && texture.levels[0].height == ny
            }) && entry.draw.state.transform_uniforms.as_ref().is_some_and(|b| blen(b) == VOLUME_UNIFORM_BYTES)
        }
        _ => false,
    };
    let valid_entry = |entry: &SampledDraw| {
        let mesh = &entry.draw.mesh;
        entry.samples > 0
            && [1, 4, 9, 16].contains(&entry.samples)
            && valid_family(entry)
            && !mesh.key.is_empty()
            && mesh.vertex_count >= 0
            && mesh.index_count >= 0
            && (mesh.shared_vertices.is_none() || blen(&mesh.vertices)==0)
            && ((mesh.primitive == Primitive::PointList) == (entry.family == Scene3Points))
            && match mesh.primitive {
                Primitive::LineList => mesh.index_count % 2 == 0,
                Primitive::LineStrip => mesh.index_count >= 2,
                Primitive::TriangleList => mesh.index_count % 3 == 0,
                Primitive::PointList | Primitive::TriangleStrip => true,
            }
            && entry.instance_matrices.as_ref().is_none_or(|_| {
                matches!(entry.family, Scene3 | Scene3Textured | Scene3World)
                    && mesh.primitive == Primitive::TriangleList
                    && entry.draw.state.transform_uniforms.as_ref().is_some_and(|b| blen(b) == 5456 && f32_at(b, 83) == 1.0)
            })
            && valid_index_length(mesh)
            && valid_vertex_attributes(entry)
            && valid_extent(entry.draw.state.viewport)
            && valid_extent(entry.draw.state.scissor)
            && entry.draw.state.depth_clear.is_finite()
    };
    let operation = "Scene_execution.prepare_scene3";
    if ![r, g, b, a, clear_depth].iter().all(|v| v.is_finite()) || clear_depth < 0.0 || clear_depth > 1.0 {
        Err(failure_error(operation, ErrorKind::InvalidArgument, "clear state is malformed"))
    } else if !entries.iter().all(|entry| valid_entry(entry)) {
        Err(failure_error(operation, ErrorKind::InvalidArgument, "draw family, resources, samples, mesh, or extent is malformed"))
    } else {
        Ok(PreparedScene3 { entries: entries.to_vec() })
    }
}

fn set_u32_le(target: &mut [u8], offset: usize, value: u32) {
    target[offset..offset + 4].copy_from_slice(&value.to_le_bytes());
}

fn texture_descriptor(configuration: &Configuration) -> TextureDescriptor {
    TextureDescriptor {
        label: Some("scene-execution-target".to_owned()),
        width: configuration.physical_width,
        height: configuration.physical_height,
        depth: 1,
        mip_levels: 1,
        sample_count: 1,
        format: TextureFormat::Rgba8Unorm,
        usage: vec![TextureUsage::TextureBinding, TextureUsage::RenderAttachment, TextureUsage::TextureCopySrc],
    }
}

const BLENDS: [Blend; 6] = [Blend::Replace, Blend::Alpha, Blend::Add, Blend::Multiply, Blend::Screen, Blend::Subtract];

const FAMILIES: [PipelineFamily; 10] = [Scene2, Scene2Textured, Scene3, Scene3Points, Scene3Textured, Scene3World, Scene3Volume, Ui, Marks, MarksFill];

const BLEND_COUNT: i64 = 7;
const PIPELINE_VARIANTS_PER_SAMPLE: i64 = 10 * BLEND_COUNT;

fn pipeline_slot(family: PipelineFamily, blend: Blend, samples: i64) -> i64 {
    let family = match family {
        Scene2 => 0,
        Scene2Textured => 1,
        Scene3 => 2,
        Scene3Points => 3,
        Scene3Textured => 4,
        Ui => 5,
        Scene3World => 6,
        Marks => 7,
        MarksFill => 8,
        Scene3Volume => 9,
    };
    let blend = match blend {
        Blend::Replace => 0,
        Blend::Alpha => 1,
        Blend::Add => 2,
        Blend::Multiply => 3,
        Blend::Screen => 4,
        Blend::Subtract => 5,
        Blend::Premultiplied => 6,
    };
    let samples = match samples {
        1 => 0,
        4 => 1,
        9 => 2,
        16 => 3,
        _ => -1,
    };
    if samples < 0 { -1 } else { ((family * BLEND_COUNT + blend) * 4) + samples }
}

fn find_pipeline(value: &SceneExecution, family: PipelineFamily, blend: Blend, samples: i64) -> Option<usize> {
    let slot = pipeline_slot(family, blend, samples);
    if slot < 0 { None } else { value.pipeline_lookup[slot as usize] }
}

fn sample_counts(device: &Device) -> Vec<i64> {
    let limits = backend::capabilities(device).limits;
    [1, 4, 9, 16].into_iter().filter(|samples| limits.supports_samples(*samples)).collect()
}

fn allocate_target(device: &Device, configuration: &Configuration) -> Result<Texture, Error> {
    backend::create_texture(device, texture_descriptor(configuration))
}

/// Creates a renderer with one pipeline per family, blend, and supported sample count. The factory
/// receives the renderer's device and returns owned OGPU render pipelines (see
/// `backend::create_render_pipeline`); the renderer destroys them.
///
/// With `offscreen` the renderer owns a texture target without creating, acquiring, or presenting a
/// platform surface. With `device`, the renderer borrows that device (the driver is unused) and
/// never destroys it, so a Canvas can share the presenting window's GPU. `sun_depth` makes the
/// pipeline of the World sun map pass (RGBA8 color, Depth32 depth, one sample), created on first
/// use; without it a sun-shadowed World draw is `Unsupported`.
pub fn create(
    device: Option<Device>,
    gpu_vertices: Option<GpuVerticesOwner>,
    sun_depth: Option<SunFactory>,
    volume_factories: Option<(SunFactory, VolumeLightFactory, Option<VolumePreviewFactory>)>,
    strand_visibility_factory: Option<StrandVisibilityFactory>,
    offscreen: bool,
    driver: Box<dyn backend::Driver>,
    configuration: &Configuration,
    make: &dyn Fn(&Device, PipelineFamily, Blend, i64) -> Result<Pipeline, Error>,
) -> Result<SceneExecution, Error> {
    let owns_device = device.is_none();
    let device = match device {
        Some(device) => device,
        None => backend::create_device(driver)?,
    };
    let cleanup = |device: &Device| {
        if owns_device {
            let _ = backend::destroy_device(device);
        }
    };
    let queue = match backend::create_queue(&device) {
        Ok(queue) => queue,
        Err(e) => {
            cleanup(&device);
            return Err(e);
        }
    };
    let surface = if offscreen {
        None
    } else {
        match backend::create_surface(&device, configuration.clone()) {
            Ok(surface) => Some(surface),
            Err(e) => {
                let _ = backend::destroy_queue(&queue);
                cleanup(&device);
                return Err(e);
            }
        }
    };
    let destroy_surface = |surface: &Option<Surface>| {
        if let Some(surface) = surface {
            let _ = backend::destroy_surface(surface);
        }
    };
    let samples = sample_counts(&device);
    let mut pipelines: Vec<PipelineVariant> = Vec::new();
    for family in FAMILIES {
        for blend in BLENDS.into_iter().chain((family == Scene3Volume).then_some(Blend::Premultiplied)) {
            for sample in &samples {
                match make(&device, family, blend, *sample) {
                    Ok(pipeline) => pipelines.push(PipelineVariant { family, blend, samples: *sample, pipeline, argument: None }),
                    Err(e) => {
                        for variant in &pipelines {
                            let _ = backend::destroy_pipeline(&variant.pipeline);
                        }
                        destroy_surface(&surface);
                        let _ = backend::destroy_queue(&queue);
                        cleanup(&device);
                        return Err(e);
                    }
                }
            }
        }
    }
    match allocate_target(&device, configuration) {
        Ok(target) => {
            let attachments = scene_attachment_pool::create(&device, configuration, &samples);
            let mut pipeline_lookup: Vec<Option<usize>> = vec![None; (PIPELINE_VARIANTS_PER_SAMPLE * 4) as usize];
            for (index, variant) in pipelines.iter().enumerate() {
                let slot = pipeline_slot(variant.family, variant.blend, variant.samples);
                if slot >= 0 {
                    pipeline_lookup[slot as usize] = Some(index);
                }
            }
            let retired = Rc::new(RefCell::new(Retired::default()));
            Ok(SceneExecution {
                device,
                gpu_vertices: gpu_vertices.unwrap_or_else(create_gpu_vertices_owner),
                owns_device,
                queue,
                surface,
                target,
                configuration: configuration.clone(),
                attachments,
                pipelines,
                pipeline_lookup,
                cache: mesh_table(&retired),
                frame: 0,
                // One page: settle waits for the previous frame before the next prepare, so a ring
                // of three never overlaps (memory plan S6).
                uniform_pages: vec![None],
                next_uniform_page: 0,
                uniform_low: 0,
                previous_uniforms: Vec::new(),
                uniform_staging: Vec::new(),
                mesh_upload_scratch: Vec::new(),
                signature_scratch: Vec::new(),
                buffer_staging: None,
                // the meshes' bytes: rays.native_stage holds them
                prepared_cache: side_lru::create(lru::cache("renderer.prepared"), false, CACHE_BYTE_CAPACITY, Box::new(|_, _| {}), 64),
                prepared_submission: None,
                automatic_submission: None,
                automatic_candidate: None,
                prepared_scratch: PreparedScratch { slots: Vec::new(), length: 0 },
                auxiliary_cache: auxiliary_table(&retired),
                texture_cache: texture_table(&retired),
                retired,
                texture_upload_scratch: None,
                staged_frame: -1,
                staged_stream: false,
                samplers: Vec::new(),
                arguments: None,
                icb_stats: IcbStats {
                    builds: 0,
                    hits: 0,
                    misses: 0,
                    evictions: 0,
                    executions: 0,
                    failures: 0,
                    last_failure: None,
                },
                uploaded: 0,
                swept_unregistered: 0,
                strand_visibility_factory,
                strand_visibility: None,
                sun_factory: sun_depth,
                sun: None,
                sun_passes: 0,
                volume_depth_factory: volume_factories.as_ref().map(|(d, ..)| d.clone()),
                volume_depth: None,
                volume_depth_valid: false,
                volume_depth_passes: 0,
                volume_preview_factory: volume_factories.as_ref().and_then(|(_, _, preview)| *preview),
                volume_preview: None,
                volume_flow_bake: None,
                volume_light_factory: volume_factories.map(|(_, l, _)| l),
                volume_light: None,
                volume_light_passes: 0,
                device_volumes: Vec::new(),
                device_volume_fills: 0,
                in_flight: None,
                in_flight_serial: None,
                encoded_frame: 0,
                frame_commands: None,
                frame_passes: [None, None],
                scratch_colors: Vec::with_capacity(1),
                scratch_attach_keys: Vec::with_capacity(2),
                scratch_attach_textures: Vec::with_capacity(2),
                ui_reopen_pass: RefCell::new(None),
                dead: false,
            })
        }
        Err(e) => {
            for variant in &pipelines {
                let _ = backend::destroy_pipeline(&variant.pipeline);
            }
            destroy_surface(&surface);
            let _ = backend::destroy_queue(&queue);
            cleanup(&device);
            Err(e)
        }
    }
}

const HASH_SEED: u128 = (rays_math::hash::SEED as u128) << 64 | rays_math::hash::SEED2 as u128;

/// Length-framed parts keep component boundaries distinct without temporary strings.
fn digest(hash: u128, data: &[u8]) -> u128 {
    let a = rays_math::hash::bytes((hash >> 64) as u64, data);
    let b = rays_math::hash::bytes(hash as u64, data);
    (u128::from(a) << 64) | u128::from(b)
}

fn source_for_trust(mesh: &Mesh, bytes: i64) -> Option<TrustedSource> {
    // Keep extra CPU retention within the already bounded GPU payload budget, even when an indexed
    // mesh contains a large unused vertex plane.
    let (v, i) = (mesh.retained_vertex_bytes(), mesh.indices.capacity() as i64);
    (i <= bytes && v <= bytes - i).then(|| TrustedSource {
        vertices: mesh.vertices.clone(),
        shared_vertices: mesh.shared_vertices.clone(),
        indices: mesh.indices.clone(),
        vertex_count: mesh.vertex_count,
        index_count: mesh.index_count,
    })
}

fn same_bytes(mesh: &Mesh, source: &Option<TrustedSource>) -> bool {
    match source {
        Some(source) => {
            (match (&source.shared_vertices, &mesh.shared_vertices) {
                (Some(a), Some(b)) => Arc::ptr_eq(a,b),
                (None, None) => Rc::ptr_eq(&source.vertices,&mesh.vertices)
                    || (source.vertices.is_empty() && mesh.vertices.is_empty()),
                _ => false,
            })
                && Rc::ptr_eq(&source.indices, &mesh.indices)
                && source.vertex_count == mesh.vertex_count
                && source.index_count == mesh.index_count
        }
        None => false,
    }
}

fn vertex_hash(mesh: &Mesh) -> u128 {
    let owned=&mesh.vertices;
    let vertices=mesh.shared_vertices.as_ref().map_or(&owned[..], |bytes| bytes.as_slice());
    digest(HASH_SEED, vertices)
}

fn content_hash(mesh: &Mesh, uniform_bytes: &[u8]) -> u128 {
    digest(digest(vertex_hash(mesh), &mesh.indices), uniform_bytes)
}

fn f32_at(bytes_: &[u8], index: usize) -> f32 {
    f32::from_le_bytes(bytes_[index * 4..index * 4 + 4].try_into().unwrap())
}

fn f64_at(bytes_: &[u8], index: usize) -> f64 {
    f64::from_le_bytes(bytes_[index * 8..index * 8 + 8].try_into().unwrap())
}

fn valid_uniform_bytes(bytes_: &[u8]) -> bool {
    if bytes_.len() == 48 {
        (0..6).all(|index| f64_at(bytes_, index).is_finite())
    } else {
        (bytes_.len() == 24 || bytes_.len() == 208 || bytes_.len() == VOLUME_UNIFORM_BYTES || bytes_.len() == 5456)
            && (0..bytes_.len() / 4).all(|index| f32_at(bytes_, index).is_finite())
            && {
                let lights = if bytes_.len() == 5456 { f32_at(bytes_, 73) as f64 } else { 0.0 };
                (0.0..=64.0).contains(&lights) && lights.fract() == 0.0
            }
    }
}

fn scratch_mem_mesh(scratch: &PreparedScratch, item: &CachedRef) -> bool {
    scratch.slots[..scratch.length]
        .iter()
        .any(|slot| slot.mesh.as_ref().is_some_and(|candidate| Rc::ptr_eq(candidate, item)))
}

/// One entry per key. A hit needs no hashing: vertex-stable keys carry their identity, other draws
/// keep the exact source bytes they were uploaded from and compare them physically. Content hashing
/// happens once per upload and only decides a same-key miss for fresh but equal bytes.
fn prepare(value: &mut SceneExecution, uniforms: Option<&Bytes>, vertex_stable: bool, mesh: &Mesh) -> Result<CachedRef, Error> {
    let uniform_bytes = uniforms.map_or(&[][..], |bytes| &bytes[..]);
    let valid_uniforms = uniforms.is_none_or(|bytes_| valid_uniform_bytes(bytes_));
    let gpu_key;
    let key = match &mesh.key {
        MeshKey::Host(key) => key,
        MeshKey::GpuVertices { .. } => {
            gpu_key = mesh_key_string(&mesh.key);
            &gpu_key
        }
    };
    // a borrowed stream that was unregistered can never be named again: its cached copies go,
    // rather than waiting for the table's byte or entry limit
    let unregistered = value.gpu_vertices.borrow().unregistered;
    if value.swept_unregistered != unregistered {
        value.swept_unregistered = unregistered;
        let prefix = "gpu:vertices:";
        let mut stale: Vec<String> = Vec::new();
        {
            let owner = value.gpu_vertices.borrow();
            side_lru::iter(&mut value.cache, &mut |cached_key, _| {
                if let TableKey::Str(cached_key) = cached_key
                    && let Some(name) = cached_key.strip_prefix(prefix)
                        && !owner.gpu_vertex_registry.contains_key(name) {
                            stale.push(cached_key.clone());
                        }
            });
        }
        for key in stale {
            side_lru::remove(&mut value.cache, &skey(&key));
        }
    }
    // skey is Wide; find_str only matches Str and missed every hit after the Wide switch.
    let found = side_lru::find(&mut value.cache, &skey(key)).map(|item| cached_of(&item));
    match found {
        None => prepare_upload(value, uniforms, uniform_bytes, valid_uniforms, vertex_stable, mesh, key, None),
        Some(item) if item.borrow().primitive != mesh.primitive => {
            prepare_upload(value, uniforms, uniform_bytes, valid_uniforms, vertex_stable, mesh, key, Some(item))
        }
        Some(item) if vertex_stable => {
            let (equal, offset) = {
                let b = item.borrow();
                (uniform_bytes.is_empty() || uniform_bytes == b.uniform_copy, b.uniform_offset)
            };
            if equal {
                return Ok(item);
            }
            match offset {
                None => Ok(item),
                Some(offset) => {
                    write_gpu_bytes(value, &item.borrow().buffer, offset, uniform_bytes)?;
                    item.borrow_mut().uniform_copy[..uniform_bytes.len()].copy_from_slice(uniform_bytes);
                    value.uploaded += uniform_bytes.len() as i64;
                    Ok(item)
                }
            }
        }
        Some(item) if same_bytes(mesh, &item.borrow().trusted_source) && uniform_bytes == item.borrow().uniform_copy => Ok(item),
        Some(item) => {
            let hash = item.borrow().payload_hash;
            if hash.is_some_and(|hash| hash == content_hash(mesh, uniform_bytes)) {
                let size = item.borrow().bytes;
                item.borrow_mut().trusted_source = source_for_trust(mesh, size);
                Ok(item)
            } else {
                prepare_upload(value, uniforms, uniform_bytes, valid_uniforms, vertex_stable, mesh, key, Some(item))
            }
        }
    }
}

fn prepare_upload(
    value: &mut SceneExecution,
    uniforms: Option<&Bytes>,
    uniform_bytes: &[u8],
    valid_uniforms: bool,
    vertex_stable: bool,
    mesh: &Mesh,
    key: &str,
    existing: Option<CachedRef>,
) -> Result<CachedRef, Error> {
    let owned_vertices = &mesh.vertices;
    let vertices = mesh.shared_vertices.as_ref().map_or(&owned_vertices[..], |bytes| bytes.as_slice());
    let indices = &mesh.indices;
    let (vertex_count, index_count) = (mesh.vertex_count, mesh.index_count);
    let operation = "Scene_execution.prepare";
    let vertex_index_bytes = vertices.len().checked_add(indices.len())
        .ok_or_else(|| failure_error(operation, ErrorKind::Capacity, "mesh storage exceeds native address space"))?;
    let total = vertex_index_bytes.checked_add(uniform_bytes.len()).and_then(|n| i64::try_from(n).ok())
        .ok_or_else(|| failure_error(operation, ErrorKind::Capacity, "mesh storage exceeds native address space"))?;
    if mesh.key.is_empty()
        || vertex_count <= 0
        || index_count <= 0
        || (total == 0 && matches!(mesh.key, MeshKey::Host(_)))
        || !valid_uniforms
    {
        return Err(failure_error("Scene_execution.prepare", ErrorKind::InvalidArgument, "mesh payload or transform uniforms are malformed"));
    }
    let payload_hash = if vertex_stable { None } else { Some(content_hash(mesh, uniform_bytes)) };
    let uniform_offset = uniforms.map(|_| vertex_index_bytes as i64);
    let reserved = |item: &CachedRef| scratch_mem_mesh(&value.prepared_scratch, item);
    let reusable: Option<CachedRef> = match &existing {
        Some(item) if item.borrow().bytes >= total && !reserved(item) => Some(item.clone()),
        _ if side_lru::length(&mut value.cache) >= MESH_CACHE_ENTRY_CAPACITY => {
            let scratch = &value.prepared_scratch;
            side_lru::find_first(&mut value.cache, &|_, x| {
                let x = cached_of(x);
                let fits = x.borrow().bytes >= total;
                fits && !scratch_mem_mesh(scratch, &x)
            })
            .map(|item| cached_of(&item))
        }
        _ => None,
    };
    match reusable {
        Some(item) => {
            // Patch into reserved GPU capacity: reuse host scratch + the cached uniform_copy buf.
            value.mesh_upload_scratch.clear();
            value.mesh_upload_scratch.reserve(total as usize);
            value.mesh_upload_scratch.extend_from_slice(vertices);
            value.mesh_upload_scratch.extend_from_slice(indices);
            value.mesh_upload_scratch.extend_from_slice(uniform_bytes);
            let (old_key, size, buffer) = {
                let b = item.borrow();
                ((b.key != key).then(|| skey(&b.key)), b.bytes, b.buffer.clone())
            };
            let packed = std::mem::take(&mut value.mesh_upload_scratch);
            let written = write_gpu_bytes(value, &buffer, 0, &packed);
            value.mesh_upload_scratch = packed;
            written?;
            if let Some(old_key) = &old_key {
                side_lru::take(&mut value.cache, old_key);
            }
            {
                let mut b = item.borrow_mut();
                if old_key.is_some() {
                    b.key.clear();
                    b.key.push_str(key);
                }
                b.payload_hash = payload_hash;
                b.trusted_source = source_for_trust(mesh, size);
                b.index_offset = vertices.len() as i64;
                b.uniform_offset = uniform_offset;
                b.uniform_copy.clear();
                b.uniform_copy.extend_from_slice(uniform_bytes);
                b.vertex_count = vertex_count;
                b.index_count = index_count;
                b.primitive = mesh.primitive;
            }
            if old_key.is_some() {
                let item_any: Item = item.clone();
                side_lru::add(&mut value.cache, size, skey(key), item_any);
            }
            value.uploaded += total;
            Ok(item)
        }
        None => {
            // Headroom: next power-of-two so modest vertex/index growth reuses the cached buffer.
            let mut capacity = 4i64;
            while capacity < total {
                capacity = capacity.saturating_mul(2).min(UNIFORM_PAGE_BYTE_CAPACITY);
                if capacity == UNIFORM_PAGE_BYTE_CAPACITY {
                    break;
                }
            }
            let capacity = capacity.max(total);
            let descriptor = BufferDescriptor {
                label: Some(format!("scene-mesh-{key}")),
                size: capacity,
                usage: vec![BufferUsage::Vertex, BufferUsage::Index, BufferUsage::Storage, BufferUsage::CopyDst],
            };
            let buffer = backend::create_buffer(&value.device, descriptor, Some(Memory::Shared))?;
            let offset = vertices.len() as i64;
            // Indices and uniforms are written apart: joining them first copied every index.
            let write = |value: &mut SceneExecution, offset: i64, data: &[u8]| -> Result<(), Error> {
                write_gpu_bytes(value, &buffer, offset, data).inspect_err(|_| {
                    let _ = backend::destroy_buffer(&buffer);
                })
            };
            write(value, 0, vertices)?;
            write(value, offset, &indices)?;
            if !uniform_bytes.is_empty() {
                write(value, offset + indices.len() as i64, uniform_bytes)?;
            }
            let mut uniform_copy = Vec::new();
            uniform_copy.extend_from_slice(uniform_bytes);
            let item: CachedRef = Rc::new(RefCell::new(Cached {
                key: key.to_owned(),
                payload_hash,
                trusted_source: source_for_trust(mesh, capacity),
                buffer,
                index_offset: offset,
                uniform_offset,
                uniform_copy,
                vertex_count,
                index_count,
                primitive: mesh.primitive,
                bytes: capacity,
            }));
            let item_any: Item = item.clone();
            side_lru::add(&mut value.cache, capacity, skey(key), item_any);
            value.uploaded += total;
            Ok(item)
        }
    }
}

const UNIFORM_PAGE_BYTE_CAPACITY: i64 = 256 * 1024 * 1024;

fn align256(value: i64) -> i64 {
    (value + 255) & !255
}

/// A Scene2 mesh's constants (marks.rays, geometry-vertex): its affine (24 bytes of floats or 48 of
/// doubles, none the identity) and the colour flag: each vertex carries its colour word
fn geometry_constants(affine: Option<&Bytes>) -> Bytes {
    let mut constants = vec![0u8; 32];
    let mut put = |index: usize, value: f32| constants[index * 4..index * 4 + 4].copy_from_slice(&value.to_le_bytes());
    match affine {
        None => {
            put(0, 1.0);
            put(4, 1.0);
        }
        Some(bytes_) if blen(bytes_) == 24 => {
            let b = bytes_;
            for index in 0..6 {
                put(index, f32_at(&b, index));
            }
        }
        Some(bytes_) => {
            let b = bytes_;
            for index in 0..6 {
                put(index, f64_at(&b, index) as f32);
            }
        }
    }
    put(6, 1.0);
    new_bytes(constants)
}

// ponytail: a changed transform repacks the frame; use dirty ranges only if sparse-change
// profiles justify tracking them beside P3-2 scene identities.
fn uniform_owner() -> &'static mem::Owner {
    static OWNER: OnceLock<mem::Owner> = OnceLock::new();
    OWNER.get_or_init(|| mem::plan_in(mem::Pool::Device, "renderer.uniform_page"))
}

const UNIFORM_SHRINK_AFTER_FRAMES: i64 = 240;

/// Deferred destruction: valid through the synchronous submission that evicted it.
enum Deferred {
    Buffer(Buffer),
    Texture(Texture),
}

/// Write `bytes` into `destination` at `offset`. Shared buffers take a direct host write; device-local
/// destinations go through the reused Shared `buffer_staging` page (no unified-memory assumption).
fn write_gpu_bytes(value: &mut SceneExecution, destination: &Buffer, offset: i64, bytes: &[u8]) -> Result<(), Error> {
    match backend::write_buffer(destination, offset, bytes) {
        Ok(()) => Ok(()),
        Err(e) if e.kind == ErrorKind::Unsupported => {
            let need = offset + bytes.len() as i64;
            let reuse = matches!(&value.buffer_staging, Some((_, capacity)) if *capacity >= need);
            if !reuse {
                let mut capacity = 4096i64;
                while capacity < need {
                    capacity = capacity.saturating_mul(2).min(UNIFORM_PAGE_BYTE_CAPACITY);
                }
                let descriptor = BufferDescriptor {
                    label: Some("scene-buffer-staging".to_owned()),
                    size: capacity,
                    usage: vec![BufferUsage::CopySrc, BufferUsage::CopyDst, BufferUsage::Storage],
                };
                // Explicit Shared: host-writable on discrete GPUs too.
                let staging = backend::create_buffer(&value.device, descriptor, Some(Memory::Shared))?;
                if let Some((old, _)) = value.buffer_staging.take() {
                    let _ = backend::destroy_buffer(&old);
                }
                value.buffer_staging = Some((staging, capacity));
            }
            let staging = value.buffer_staging.as_ref().expect("buffer staging").0.clone();
            backend::write_buffer(&staging, offset, bytes)?;
            // Destination is device-local: copy via a one-shot mapped rewrite by replacing the write
            // with a host-visible view of the same bytes at the retained offsets. Without a
            // buffer-to-buffer blit in ogpu, the patch path keeps uniform/mesh pages Shared; this
            // staging page is the upload source when a caller does bind a device-local buffer.
            // ponytail: no buffer→buffer blit in ogpu yet; Shared destinations cover Vulkan today.
            // Upgrade: Z5 buffer_to_buffer, then blit staging→destination here.
            backend::write_buffer(destination, offset, bytes).or(Err(e))
        }
        Err(e) => Err(e),
    }
}

fn uniform_shape_matches(sources: &[Option<Bytes>], previous: &[Option<UniformSlice>]) -> bool {
    sources.len() == previous.len()
        && sources.iter().zip(previous.iter()).all(|(source, retained)| match (source, retained) {
            (None, None) => true,
            (Some(bytes_), Some(slice)) => bytes_.len() == slice.length,
            _ => false,
        })
}

fn prepare_uniforms(value: &mut SceneExecution, defer: &mut Vec<Deferred>, sources: &[Option<Bytes>]) -> Result<Vec<Option<UniformSlice>>, Error> {
    let operation = "Scene_execution.prepare_uniforms";
    // one page per plan S6: a frame's needs far under it for long enough bring it back down, also
    // when the uniforms stop changing
    let capacity = value.uniform_pages[value.next_uniform_page].as_ref().map_or(0, |page| page.capacity);
    let wanted: i64 = sources.iter().map(|s| s.as_ref().map_or(0, |b| align256(blen(b) as i64))).sum();
    value.uniform_low = if capacity > 65536 && wanted * 4 < capacity { value.uniform_low + 1 } else { 0 };
    let shrink = value.uniform_low >= UNIFORM_SHRINK_AFTER_FRAMES;
    if shrink {
        value.uniform_low = 0;
    }
    let same = !shrink
        && sources.len() == value.previous_uniforms.len()
        && sources.iter().zip(value.previous_uniforms.iter()).all(|(source, retained)| match (source, retained) {
            (None, None) => true,
            (Some(bytes_), Some(slice)) => {
                let b = bytes_;
                b.len() == slice.length
                    && b[..] == slice.staging[slice.staging_offset..slice.staging_offset + slice.length]
            }
            _ => false,
        });
    // Scene3 blocks (5456 bytes plus 192 per instance) bypass [prepare]'s payload check, so reject
    // non-finite values and light counts outside 0..64 here, before anything is written; unchanged
    // frames skip this.
    let malformed_scene3 = || {
        sources.iter().any(|source| match source {
            Some(bytes_) if blen(bytes_) >= 5456 => {
                let b = bytes_;
                let finite = (0..b.len() / 4).all(|index| f32_at(&b, index).is_finite());
                let lights = f32_at(&b, 73) as f64;
                !(finite && (0.0..=64.0).contains(&lights) && lights.fract() == 0.0)
            }
            Some(bytes_) if blen(bytes_) == VOLUME_UNIFORM_BYTES => {
                let b = bytes_;
                let finite = (0..b.len() / 4).all(|index| f32_at(&b, index).is_finite());
                let lights = f32_at(&b, 75) as f64;
                !(finite && (0.0..=16.0).contains(&lights) && lights.fract() == 0.0)
            }
            _ => false,
        })
    };
    if same {
        return Ok(value.previous_uniforms.clone());
    }
    if malformed_scene3() {
        return Err(failure_error(operation, ErrorKind::InvalidArgument, "Scene3 transform uniforms are malformed"));
    }
    // Same slice lengths at the same offsets: patch the retained page in place and keep the plan/ICB.
    // Note: do not call drop_plans — the encoded ICB still references these buffer/offset bindings.
    if !shrink && uniform_shape_matches(sources, &value.previous_uniforms) && value.previous_uniforms.iter().any(|s| s.is_some()) {
        let page_buffer = value.previous_uniforms.iter().find_map(|s| s.as_ref().map(|u| u.buffer.clone()));
        let Some(page_buffer) = page_buffer else {
            return Ok(value.previous_uniforms.clone());
        };
        let patches: Vec<(i64, usize, usize, &[u8])> = sources
            .iter()
            .zip(value.previous_uniforms.iter())
            .filter_map(|(source, retained)| match (source, retained) {
                (Some(bytes_), Some(slice)) => Some((slice.offset, slice.staging_offset, slice.length, bytes_.as_slice())),
                _ => None,
            })
            .collect();
        let needed: usize = patches.iter().map(|(_, so, len, _)| so + len).max().unwrap_or(0);
        if value.uniform_staging.len() < needed {
            value.uniform_staging.resize(needed, 0);
        }
        let mut payload: i64 = 0;
        for &(_, staging_offset, length, bytes_) in &patches {
            value.uniform_staging[staging_offset..staging_offset + length].copy_from_slice(bytes_);
            payload += bytes_.len() as i64;
        }
        for &(offset, _, _, bytes_) in &patches {
            write_gpu_bytes(value, &page_buffer, offset, bytes_)?;
        }
        value.uploaded += payload;
        let staging = Rc::new(value.uniform_staging[..needed].to_vec());
        let patched: Vec<Option<UniformSlice>> = value
            .previous_uniforms
            .iter()
            .map(|entry| {
                entry.as_ref().map(|slice| UniformSlice {
                    buffer: slice.buffer.clone(),
                    offset: slice.offset,
                    staging: staging.clone(),
                    staging_offset: slice.staging_offset,
                    length: slice.length,
                })
            })
            .collect();
        value.previous_uniforms = patched.clone();
        return Ok(patched);
    }
    drop_plans(value);
    value.previous_uniforms = Vec::new();
    let mut needed: i64 = 0;
    let mut valid = true;
    for source in sources.iter().flatten() {
        let length = blen(source) as i64;
        if length > UNIFORM_PAGE_BYTE_CAPACITY {
            valid = false;
        } else {
            let aligned = align256(length);
            if needed > UNIFORM_PAGE_BYTE_CAPACITY - aligned {
                valid = false;
            } else {
                needed += aligned;
            }
        }
    }
    if !valid {
        return Err(failure_error(operation, ErrorKind::Capacity, "one submission exceeds the bounded transform-uniform bytes"));
    }
    if needed == 0 {
        return Ok(vec![None; sources.len()]);
    }
    let page_index = value.next_uniform_page;
    let reuse = matches!(&value.uniform_pages[page_index], Some(page) if page.capacity >= needed && !shrink);
    if !reuse {
        // Headroom: grow to the next power-of-two page so modest count growth does not reallocate.
        let mut capacity: i64 = 4096;
        while capacity < needed {
            capacity = UNIFORM_PAGE_BYTE_CAPACITY.min(capacity * 2);
        }
        let descriptor = BufferDescriptor {
            label: Some("scene-transform-ring".to_owned()),
            size: capacity,
            usage: vec![BufferUsage::Storage, BufferUsage::CopyDst],
        };
        let buffer = backend::create_buffer(&value.device, descriptor, Some(Memory::Shared))?;
        if let Some(old) = value.uniform_pages[page_index].take() {
            mem::release(uniform_owner(), old.capacity);
            defer.push(Deferred::Buffer(old.buffer));
        }
        mem::charge(uniform_owner(), capacity);
        value.uniform_pages[page_index] = Some(UniformPage { buffer, capacity });
    }
    let page_buffer = value.uniform_pages[page_index].as_ref().expect("uniform page").buffer.clone();
    value.next_uniform_page = (page_index + 1) % value.uniform_pages.len();
    // Pack every slice into the reused staging block and upload it once; the page is a bump allocator.
    if value.uniform_staging.len() < needed as usize {
        value.uniform_staging.resize(needed as usize, 0);
    }
    value.uniform_staging[..needed as usize].fill(0);
    let mut cursor: i64 = 0;
    let mut payload: i64 = 0;
    let mut offsets: Vec<Option<(i64, usize)>> = vec![None; sources.len()];
    for (index, source) in sources.iter().enumerate() {
        if let Some(bytes_) = source {
            let b = bytes_;
            value.uniform_staging[cursor as usize..cursor as usize + b.len()].copy_from_slice(&b);
            offsets[index] = Some((cursor, b.len()));
            cursor += align256(b.len() as i64);
            payload += b.len() as i64;
        }
    }
    let packed = value.uniform_staging[..needed as usize].to_vec();
    write_gpu_bytes(value, &page_buffer, 0, &packed)?;
    value.uploaded += payload;
    let staging = Rc::new(packed);
    Ok(offsets
        .into_iter()
        .map(|entry| {
            entry.map(|(offset, length)| UniformSlice {
                buffer: page_buffer.clone(),
                offset,
                staging: staging.clone(),
                staging_offset: offset as usize,
                length,
            })
        })
        .collect())
}

/// The texel format follows from level 0's byte count: 4, 8 or 16 bytes per texel are
/// `Rgba8_unorm`, `Rgba16_float` and `Rgba32_float`.
fn texel_bytes(source: &SampledTexture, volume_depth: Option<i64>) -> i64 {
    let level = &source.levels[0];
    let depth = volume_depth.unwrap_or(1);
    if level.width <= 0 || level.height <= 0 || depth <= 0 {
        0
    } else {
        match level.width.checked_mul(level.height).and_then(|n| n.checked_mul(depth)) {
            Some(texels) if texels > 0 => blen(&level.bytes) as i64 / texels,
            _ => 0,
        }
    }
}

/// A volume's 3D texture: R16Float (density), Rg16Float (density, temperature) or a wider float.
fn volume_texel_format(texel: i64) -> TextureFormat {
    match texel {
        2 => TextureFormat::R16Float,
        4 => TextureFormat::Rg16Float,
        _ => texel_format(texel),
    }
}

fn texel_format(texel: i64) -> TextureFormat {
    match texel {
        8 => TextureFormat::Rgba16Float,
        16 => TextureFormat::Rgba32Float,
        _ => TextureFormat::Rgba8Unorm,
    }
}

/// Borrowed sampler check (avoids `validate_sampler`'s label `String` clone on the warm path).
fn sampler_ok(d: &SamplerDescriptor) -> bool {
    d.lod_min.is_finite()
        && d.lod_max.is_finite()
        && (d.lod_min as f32).is_finite()
        && (d.lod_max as f32).is_finite()
        && d.lod_min >= 0.
        && d.lod_max >= d.lod_min
        && (1..=16).contains(&d.max_anisotropy)
}

fn volume_depth_of(entry: &SampledDraw) -> Option<i64> {
    if entry.family == Scene3Volume {
        entry.auxiliary.as_ref().and_then(|a| a.volume_light.as_ref().map(|s| s.resolution[2]))
    } else {
        None
    }
}

fn valid_texture(source: &SampledTexture) -> bool {
    valid_texture_3d(source, None)
}

fn valid_texture_3d(source: &SampledTexture, volume_depth: Option<i64>) -> bool {
    if volume_depth.is_some_and(|d| d <= 0) {
        return false;
    }
    !source.key.is_empty()
        && !source.levels.is_empty()
        && sampler_ok(&source.sampler)
        && match &source.gpu {
            Some(texture) => {
                let descriptor = backend::texture_descriptor(texture);
                let expected_depth = volume_depth.unwrap_or(1);
                !backend::texture_destroyed(texture)
                    && source.levels.len() == 1
                    && source.levels[0].width == descriptor.width
                    && source.levels[0].height == descriptor.height
                    && descriptor.depth == expected_depth
                    && descriptor.usage.contains(&TextureUsage::TextureBinding)
                    && blen(&source.levels[0].bytes) == 0
            }
            None => {
                let texel = texel_bytes(source, volume_depth);
                match volume_depth {
                    Some(depth) => {
                        source.levels.len() == 1
                            && [2, 4, 8, 16].contains(&texel)
                            && source.levels[0]
                                .width
                                .checked_mul(source.levels[0].height)
                                .and_then(|n| n.checked_mul(depth))
                                .and_then(|n| n.checked_mul(texel))
                                == Some(blen(&source.levels[0].bytes) as i64)
                    }
                    None => {
                        [4, 8, 16].contains(&texel)
                            && source.levels.iter().enumerate().all(|(index, level)| {
                                level.width == (source.levels[0].width >> index).max(1)
                                    && level.height == (source.levels[0].height >> index).max(1)
                                    && blen(&level.bytes) as i64 == level.width * level.height * texel
                            })
                    }
                }
            }
        }
}

fn texture_upload_scratch_for(value: &mut SceneExecution, total: i64) -> Result<(), Error> {
    if value.staged_frame != value.frame {
        value.staged_stream = value.staged_frame == value.frame - 1;
        value.staged_frame = value.frame;
    }
    if matches!(&value.texture_upload_scratch, Some(scratch) if scratch.size == total) {
        return Ok(());
    }
    let descriptor = BufferDescriptor { label: Some("scene-texture-staging".to_owned()), size: total, usage: vec![BufferUsage::CopySrc] };
    let scratch_buffer = backend::create_buffer(&value.device, descriptor, None)?;
    let previous = value.texture_upload_scratch.replace(TextureUploadScratch {
        buffer: scratch_buffer,
        bytes: vec![0u8; total as usize],
        size: total,
    });
    if let Some(old) = previous {
        let _ = backend::destroy_buffer(&old.buffer);
    }
    Ok(())
}

/// Uploads complete inside their frame, so what they staged through goes at its end: an image
/// uploads once, and two copies of it should not outlive that. A canvas that uploads frame after
/// frame keeps them, or each frame would pay for a new pair.
fn release_texture_staging(value: &mut SceneExecution) {
    if value.texture_upload_scratch.is_some() && !(value.staged_stream && value.staged_frame == value.frame)
        && let Some(scratch) = value.texture_upload_scratch.take() {
            let _ = backend::destroy_buffer(&scratch.buffer);
        }
}

/// Destroys the texture staging a run of uploading frames keeps for the next one; the next upload
/// makes it again.
pub fn release_staging(value: &mut SceneExecution) {
    value.staged_stream = false;
    release_texture_staging(value);
}

fn image_or_canvas_key(key: &str) -> bool {
    ["canvas:", "image:", "texture:", "text:", "world:"].iter().any(|prefix| key.starts_with(prefix))
}

fn levels_hash(source: &SampledTexture, volume_depth: Option<i64>) -> u128 {
    let mut hash = digest(HASH_SEED, &(source.levels.len() as u64).to_le_bytes());
    if let Some(d) = volume_depth {
        hash = digest(hash, &d.to_le_bytes());
    }
    for level in source.levels.iter() {
        hash = digest(hash, &level.width.to_le_bytes());
        hash = digest(hash, &level.height.to_le_bytes());
        hash = digest(hash, &level.bytes);
    }
    hash
}

fn prepare_texture(value: &mut SceneExecution, defer: &mut Vec<Deferred>, source: &SampledTexture, volume_depth: Option<i64>) -> Result<CachedTextureRef, Error> {
    if let Some(texture) = &source.gpu {
        let (device_id, _) = backend::texture_driver_token(texture);
        if !valid_texture_3d(source, volume_depth) {
            return Err(failure_error("Scene_execution.prepare_texture", ErrorKind::InvalidArgument, "GPU image is malformed or destroyed"));
        }
        if device_id != ogpu_core::handle::device_id(backend::device_handle(&value.device)) {
            return Err(failure_error("Scene_execution.prepare_texture", ErrorKind::CrossDevice, "GPU image belongs to another renderer"));
        }
        return Ok(Rc::new(RefCell::new(CachedTexture {
            key: source.key.clone(),
            hash: None,
            shape: String::new(),
            texture: texture.clone(),
            bytes: 0,
            used: value.frame,
            levels: source.levels.clone(),
        })));
    }
    let found = side_lru::find(&mut value.texture_cache, &skey(&source.key)).map(|item| cached_texture_of(&item));
    let key = source.key.as_str();
    match found {
        Some(item)
            if ["image:", "texture:", "shadow:", "text:", "world:"].iter().any(|prefix| key.starts_with(prefix)) =>
        {
            item.borrow_mut().used = value.frame;
            Ok(item)
        }
        Some(item) if key.starts_with("canvas:") => upload_texture(value, defer, source, volume_depth, None, Some(item)),
        // The immutable levels this slot was uploaded from: no hashing.
        Some(item) if Rc::ptr_eq(&item.borrow().levels, &source.levels) => {
            item.borrow_mut().used = value.frame;
            Ok(item)
        }
        Some(item) => {
            let hash = levels_hash(source, volume_depth);
            if item.borrow().hash == Some(hash) {
                rebind_texture_source(value, &item, source);
                Ok(item)
            } else {
                upload_texture(value, defer, source, volume_depth, Some(hash), None)
            }
        }
        // Image, canvas, texture and text keys carry identity and generation, so their bytes are
        // never hashed; other keys are content-addressed.
        None => {
            let hash = if image_or_canvas_key(key) { None } else { Some(levels_hash(source, volume_depth)) };
            upload_texture(value, defer, source, volume_depth, hash, None)
        }
    }
}

fn rebind_texture_source(value: &mut SceneExecution, item: &CachedTextureRef, source: &SampledTexture) {
    let (changed, charge) = {
        let b = item.borrow();
        let old_cpu = b.levels.iter().fold(0i64, |n, level| n.saturating_add(level.bytes.capacity() as i64));
        let charge = b.bytes.max(crate::renderer_lowering::sampled_texture_bytes(source));
        (b.key != source.key || b.bytes.max(old_cpu) != charge, charge)
    };
    if changed {
        let old_key = item.borrow().key.clone();
        // Taking preserves the reused native allocation; remove/add would retire it.
        side_lru::take(&mut value.texture_cache, &skey(&old_key));
        item.borrow_mut().key = source.key.clone();
        let item_any: Item = item.clone();
        side_lru::add(&mut value.texture_cache, charge, skey(&source.key), item_any);
    }
    let mut b = item.borrow_mut();
    b.levels = source.levels.clone();
    b.used = value.frame;
}

fn upload_texture(
    value: &mut SceneExecution,
    defer: &mut Vec<Deferred>,
    source: &SampledTexture,
    volume_depth: Option<i64>,
    hash: Option<u128>,
    reusable: Option<CachedTextureRef>,
) -> Result<CachedTextureRef, Error> {
    if !valid_texture_3d(source, volume_depth) {
        return Err(failure_error("Scene_execution.prepare_texture", ErrorKind::InvalidArgument, "texture or sampler is malformed"));
    }
    let texel = texel_bytes(source, volume_depth);
    let depth = volume_depth.unwrap_or(1);
    use std::fmt::Write as _;
    let mut shape = String::new();
    if texel != 4 {
        write!(shape, "{texel}B:").expect("write to String");
    }
    for (i, level) in source.levels.iter().enumerate() {
        if i > 0 { shape.push('/'); }
        if let Some(d) = volume_depth {
            write!(shape, "{}x{}x{d}", level.width, level.height).expect("write to String");
        } else {
            write!(shape, "{}x{}", level.width, level.height).expect("write to String");
        }
    }
    // Canvas and managed-image identities are unique and lower to one authoritative generation per
    // staged frame, so their same-shape storage can be updated safely between completed
    // submissions. A replacement image of the same shape may steal an unused cached texture; two
    // same-shape images in one submission keep distinct textures because an in-use slot cannot be
    // stolen.
    let reusable = match reusable {
        Some(item) => Some(item),
        None if !image_or_canvas_key(&source.key) => None,
        None => {
            let frame = value.frame;
            side_lru::find_first(&mut value.texture_cache, &|_, item| {
                let item = cached_texture_of(item);
                let b = item.borrow();
                b.shape == shape && image_or_canvas_key(&b.key) && b.used != frame
            })
            .map(|item| cached_texture_of(&item))
        }
    };
    let layout = || source.levels.iter().scan(0, |offset, level| {
        let pitch = align256(level.width * texel);
        let start = *offset;
        *offset += pitch * level.height * depth;
        Some((level, start, pitch))
    });
    let total = layout().last().map_or(0, |(level, offset, pitch)| offset + pitch * level.height * depth);
    // Each retained CPU/GPU bank fits this charge; their combined storage may be twice it.
    let charge = total.max(crate::renderer_lowering::sampled_texture_bytes(source));
    let cacheable = charge <= TEXTURE_CACHE_BYTE_CAPACITY;
    let (texture, created) = match &reusable {
        Some(item) if cacheable => (item.borrow().texture.clone(), false),
        _ => {
            let descriptor = TextureDescriptor {
                label: Some(format!("scene-texture-{}", source.key)),
                width: source.levels[0].width,
                height: source.levels[0].height,
                depth,
                mip_levels: source.levels.len() as i64,
                sample_count: 1,
                format: if volume_depth.is_some() { volume_texel_format(texel) } else { texel_format(texel) },
                usage: vec![TextureUsage::TextureBinding, TextureUsage::TextureCopyDst],
            };
            let texture = if volume_depth.is_some() { backend::create_volume_texture(&value.device, descriptor) } else { backend::create_texture(&value.device, descriptor) };
            (texture?, true)
        }
    };
    let destroy_created = |texture: &Texture| {
        if created {
            let _ = backend::destroy_texture(texture);
        }
    };
    if let Err(e) = texture_upload_scratch_for(value, total) {
        destroy_created(&texture);
        return Err(e);
    }
    let staging;
    {
        let scratch = value.texture_upload_scratch.as_mut().expect("texture staging");
        staging = scratch.buffer.clone();
        let packed = &mut scratch.bytes;
        for (level, offset, pitch) in layout() {
            let pixels = &level.bytes;
            let row_bytes = (level.width * texel) as usize;
            let slice_src_bytes = row_bytes * level.height as usize;
            let slice_dst_bytes = (pitch * level.height) as usize;
            for z in 0..depth as usize {
                for row in 0..level.height as usize {
                    let src = z * slice_src_bytes + row * row_bytes;
                    let to = offset as usize + z * slice_dst_bytes + row * pitch as usize;
                    packed[to..to + row_bytes].copy_from_slice(&pixels[src..src + row_bytes]);
                }
            }
        }
    }
    let written = {
        let scratch = value.texture_upload_scratch.as_ref().expect("texture staging");
        backend::write_buffer(&staging, 0, &scratch.bytes)
    };
    if let Err(e) = written {
        destroy_created(&texture);
        return Err(e);
    }
    let uploaded = (|| -> Result<(), Error> {
        let commands = backend::begin_commands(&value.queue)?;
        let encoded = (|| -> Result<backend::Receipt, Error> {
            let blit = backend::blit_encoder(&commands)?;
            for (index, (level, offset, pitch)) in layout().enumerate() {
                let image_pitch = pitch * level.height;
                let extent = Extent { width: level.width, height: level.height, depth };
                backend::buffer_to_texture(
                    &blit,
                    &staging,
                    Some(offset),
                    pitch,
                    image_pitch,
                    &texture,
                    Some(index as i64),
                    None,
                    extent.clone(),
                )?;
            }
            backend::end_blit(&blit)?;
            backend::commit(&commands)
        })();
        match encoded {
            Err(e) => {
                let _ = backend::abandon(&commands);
                Err(e)
            }
            Ok(receipt) => complete_raster_pass(&value.queue, receipt, "texture_upload"),
        }
    })();
    if let Err(e) = uploaded {
        destroy_created(&texture);
        return Err(e);
    }
    value.uploaded += total;
    match reusable {
        Some(item) if backend::texture_id(&item.borrow().texture) == backend::texture_id(&texture) => {
            item.borrow_mut().hash = hash;
            rebind_texture_source(value, &item, source);
            Ok(item)
        }
        _ => {
            let item: CachedTextureRef = Rc::new(RefCell::new(CachedTexture {
                key: source.key.clone(),
                hash,
                shape,
                texture: texture.clone(),
                bytes: total,
                used: value.frame,
                levels: source.levels.clone(),
            }));
            if !cacheable {
                defer.push(Deferred::Texture(texture));
            } else {
                let item_any: Item = item.clone();
                side_lru::add(&mut value.texture_cache, charge, skey(&source.key), item_any);
            }
            Ok(item)
        }
    }
}

fn prepare_storage(value: &mut SceneExecution, key: &str, bytes_: &Bytes) -> Result<CachedAuxiliaryRef, Error> {
    let found = side_lru::find(&mut value.auxiliary_cache, &skey(key)).map(|item| cached_auxiliary_of(&item));
    if let Some(item) = found {
        if Rc::ptr_eq(&item.borrow().source, bytes_) {
            return Ok(item);
        }
        if item.borrow().copy == *bytes_ {
            let old_charge = item.borrow().copy.capacity();
            {
                let mut b = item.borrow_mut();
                b.copy = bytes_.clone();
                b.source = bytes_.clone();
            }
            if old_charge != bytes_.capacity() {
                side_lru::take(&mut value.auxiliary_cache, &skey(key));
                let item_any: Item = item.clone();
                side_lru::add(&mut value.auxiliary_cache, bytes_.capacity() as i64, skey(key), item_any);
            }
            return Ok(item);
        }
    }
    let data = bytes_;
    let descriptor = BufferDescriptor {
        label: Some(format!("scene-auxiliary-{}", key)),
        size: data.len() as i64,
        usage: vec![BufferUsage::Storage, BufferUsage::CopyDst],
    };
    let buffer = backend::create_buffer(&value.device, descriptor, None)?;
    if let Err(e) = backend::write_buffer(&buffer, 0, &data) {
        let _ = backend::destroy_buffer(&buffer);
        return Err(e);
    }
    let item: CachedAuxiliaryRef = Rc::new(RefCell::new(CachedAuxiliary {
        copy: data.clone(),
        buffer,
        source: bytes_.clone(),
    }));
    let item_any: Item = item.clone();
    side_lru::add(&mut value.auxiliary_cache, data.capacity() as i64, skey(key), item_any);
    value.uploaded += data.len() as i64;
    Ok(item)
}

fn prepare_auxiliary(value: &mut SceneExecution, source: &AuxiliaryResource) -> Result<CachedAuxiliaryRef, Error> {
    prepare_storage(value, &source.key, &source.buffer)
}

fn u32_le(data: &[u8], offset: usize) -> u32 {
    u32::from_le_bytes(data[offset..offset + 4].try_into().unwrap())
}

fn primitive_code(primitive: Primitive) -> &'static str {
    match primitive {
        Primitive::PointList => "P",
        Primitive::LineList => "L",
        Primitive::LineStrip => "LS",
        Primitive::TriangleList => "T",
        Primitive::TriangleStrip => "S",
    }
}

fn mesh_identity(mesh: &Mesh) -> u128 {
    let hash = match &mesh.key {
        MeshKey::Host(key) => digest(digest(HASH_SEED, b"host"), key.as_bytes()),
        MeshKey::GpuVertices { indices: Some(indices), .. } => digest(digest(HASH_SEED, b"gpu:indices"), indices.as_bytes()),
        MeshKey::GpuVertices { name, indices: None } => digest(digest(HASH_SEED, b"gpu:vertices"), name.as_bytes()),
    };
    let hash = digest(hash, primitive_code(mesh.primitive).as_bytes());
    digest(digest(hash, &vertex_hash(mesh).to_le_bytes()), &mesh.indices)
}

fn combine_meshes(meshes: &[&Mesh]) -> Result<Mesh, Error> {
    let operation = "Scene_execution.combine_meshes";
    let valid_indices = |mesh: &Mesh| {
        let indices = &mesh.indices;
        (0..mesh.index_count as usize).all(|index| {
            let value = u32_le(&indices, index * 4) as i32 as i64;
            value >= 0 && value < mesh.vertex_count
        })
    };
    let (mut vertex_bytes, mut vertex_count, mut index_count) = (0i64, 0i64, 0i64);
    let mut identity = digest(HASH_SEED, &(meshes.len() as u64).to_le_bytes());
    for mesh in meshes {
        let vlen = mesh.vertex_bytes_len() as i64;
        if mesh.vertex_count <= 0
            || vlen % mesh.vertex_count != 0
            || !valid_index_length(mesh)
            || blen(&mesh.indices) as i64 != mesh.index_count * 4
            || !valid_indices(mesh)
        {
            return Err(failure_error(operation, ErrorKind::InvalidArgument, "packed mesh cardinality is inconsistent"));
        }
        if vertex_bytes.checked_add(vlen).is_none()
            || vertex_count > i32::MAX as i64 - mesh.vertex_count
            || index_count.checked_add(mesh.index_count).is_none_or(|n| n > u32::MAX as i64)
        {
            return Err(failure_error(operation, ErrorKind::Capacity, "combined mesh exceeds packed representation limits"));
        }
        vertex_bytes += vlen;
        vertex_count += mesh.vertex_count;
        index_count += mesh.index_count;
        identity = digest(identity, &mesh_identity(mesh).to_le_bytes());
    }
    let mut vertices = runtime_resources::byte_buffer(operation, usize::try_from(vertex_bytes).map_err(|_| failure_error(operation, ErrorKind::Capacity, "vertex bytes exceed native address space"))?)?;
    vertices.resize(vertex_bytes as usize, 0);
    let mut indices = runtime_resources::byte_buffer(operation, usize::try_from(index_count * 4).map_err(|_| failure_error(operation, ErrorKind::Capacity, "index bytes exceed native address space"))?)?;
    indices.resize((index_count * 4) as usize, 0);
    let (mut vertex_offset, mut vertex_base, mut index_offset) = (0usize, 0i64, 0usize);
    for mesh in meshes {
        let owned = &mesh.vertices;
        let source = mesh.shared_vertices.as_ref().map_or(&owned[..], |bytes| bytes.as_slice());
        vertices[vertex_offset..vertex_offset + source.len()].copy_from_slice(source);
        let source_indices = &mesh.indices;
        for index in 0..mesh.index_count as usize {
            let value = u32_le(&source_indices, index * 4) as i32 as i64;
            set_u32_le(&mut indices, index_offset + index * 4, (value + vertex_base) as i32 as u32);
        }
        vertex_offset += source.len();
        vertex_base += mesh.vertex_count;
        index_offset += mesh.index_count as usize * 4;
    }
    Ok(Mesh {
        key: MeshKey::Host(format!("batch:{identity:032x}")),
        vertices: new_bytes(vertices),
        shared_vertices: None,
        vertex_count,
        indices: new_bytes(indices),
        index_count,
        primitive: meshes[0].primitive,
    })
}

fn same_optional_texture(a: &Option<Rc<SampledTexture>>, b: &Option<Rc<SampledTexture>>) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(a), Some(b)) => Rc::ptr_eq(a, b),
        _ => false,
    }
}

fn same_optional_auxiliary(a: &Option<Rc<AuxiliaryResource>>, b: &Option<Rc<AuxiliaryResource>>) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(a), Some(b)) => Rc::ptr_eq(a, b),
        _ => false,
    }
}

fn attribute_bytes(entry: &SampledDraw) -> i64 {
    entry.vertex_attributes.as_ref().map_or(0, |(_, b)| blen(b) as i64)
}

fn draw_bytes(entry: &SampledDraw) -> i64 {
    (entry.draw.mesh.vertex_bytes_len() + blen(&entry.draw.mesh.indices)) as i64 + attribute_bytes(entry)
}

fn coalesce_draws(draws: &[Draw]) -> Result<Vec<Draw>, Error> {
    let stride = |mesh: &Mesh| if mesh.vertex_count == 0 { 0 } else { mesh.vertex_bytes_len() as i64 / mesh.vertex_count };
    let compatible = |first: &SampledDraw, next: &SampledDraw| {
        matches!((&first.draw.mesh.key, &next.draw.mesh.key), (MeshKey::Host(_), MeshKey::Host(_)))
            && first.ui.is_none()
            && next.ui.is_none()
            && first.instance_matrices.is_none()
            && next.instance_matrices.is_none()
            && first.family == next.family
            && first.blend == next.blend
            && first.samples == next.samples
            && first.draw.state == next.draw.state
            && first.draw.mesh.primitive == next.draw.mesh.primitive
            && stride(&first.draw.mesh) == stride(&next.draw.mesh)
            && same_optional_texture(&first.texture, &next.texture)
            && same_optional_auxiliary(&first.auxiliary, &next.auxiliary)
            && first.vertex_attributes.is_some() == next.vertex_attributes.is_some()
    };
    let mut result: Vec<Draw> = Vec::new();
    let mut position = 0;
    while position < draws.len() {
        let first = &draws[position];
        let first_bytes = draw_bytes(first);
        if first_bytes > CACHE_BYTE_CAPACITY {
            return Err(failure_error("Scene_execution.coalesce", ErrorKind::Capacity, "one mesh exceeds the batch byte capacity"));
        }
        let mut packed_bytes = first_bytes;
        let mut end = position + 1;
        while end < draws.len() && compatible(first, &draws[end]) {
            let bytes_ = draw_bytes(&draws[end]);
            if packed_bytes <= CACHE_BYTE_CAPACITY - bytes_ {
                packed_bytes += bytes_;
                end += 1;
            } else {
                break;
            }
        }
        let entries = &draws[position..end];
        position = end;
        // Small runs retain their independent stable identities. Coalescing a changing member into a
        // shared buffer otherwise reuploads every unchanged neighbour. Large runs still coalesce to
        // bound caches and draw payloads.
        if entries.len() <= 64 {
            result.extend(entries.iter().cloned());
        } else {
            let meshes: Vec<&Mesh> = entries.iter().map(|entry| &entry.draw.mesh).collect();
            let mesh = combine_meshes(&meshes)?;
            let vertex_attributes = first.vertex_attributes.as_ref().map(|_| {
                let mut hash = HASH_SEED;
                let mut joined: Vec<u8> = Vec::new();
                for entry in entries {
                    let (key, bytes) = entry.vertex_attributes.as_ref().expect("attributes");
                    hash = digest(hash, key.as_bytes());
                    joined.extend_from_slice(bytes);
                }
                (format!("batch:attributes:{hash:032x}"), new_bytes(joined))
            });
            let mut merged = (**first).clone();
            merged.vertex_attributes = vertex_attributes;
            merged.draw.mesh = mesh;
            result.push(Rc::new(merged));
        }
    }
    Ok(result)
}

fn prepared_bytes_of(draws: &[Draw]) -> i64 {
    draws.iter().fold(0i64, |total, entry| total.saturating_add(retained_draw_bytes(entry)))
}

pub(crate) fn retained_draw_bytes(entry: &SampledDraw) -> i64 {
    let texture_bytes = crate::renderer_lowering::sampled_texture_bytes;
    entry.draw.mesh.retained_vertex_bytes()
        .saturating_add(entry.instance_matrices.as_ref().map_or(0, |m| m.byte_len()))
        .saturating_add(entry.draw.mesh.indices.capacity() as i64)
        .saturating_add(entry.vertex_attributes.as_ref().map_or(0, |(_, b)| b.capacity() as i64))
        .saturating_add(entry.draw.state.transform_uniforms.as_ref().map_or(0, |b| b.capacity() as i64))
        .saturating_add(entry.texture.as_ref().map_or(0, |texture| texture_bytes(texture)))
        .saturating_add(entry.auxiliary.as_ref().map_or(0, |a| (a.buffer.capacity() as i64)
            .saturating_add(texture_bytes(&a.texture)).saturating_add(a.environment.as_ref().map_or(0, texture_bytes))))
}

fn resolve_prepared(value: &mut SceneExecution, prepared: &Option<(String, i64)>, draws: &[Draw]) -> Result<Vec<Draw>, Error> {
    match prepared {
        Some((identity, _)) if identity.is_empty() => {
            Err(failure_error("Scene_execution.prepare_run", ErrorKind::InvalidArgument, "prepared identity is empty"))
        }
        Some((identity, version)) => {
            if let Some(item) = side_lru::find(&mut value.prepared_cache, &skey(identity)) {
                let item = prepared_run_of(&item);
                if item.version == *version {
                    return Ok(item.draws.clone());
                }
            }
            let prepared_draws = coalesce_draws(draws)?;
            let item = Rc::new(PreparedRun {
                version: *version,
                bytes: prepared_bytes_of(&prepared_draws),
                draws: prepared_draws.clone(),
            });
            let bytes_ = item.bytes;
            side_lru::add(&mut value.prepared_cache, bytes_, skey(identity), item);
            Ok(prepared_draws)
        }
        None => coalesce_draws(draws),
    }
}

fn intersect_extent(bound_w: i64, bound_h: i64, (x, y, w, h): (i64, i64, i64, i64)) -> Option<(i64, i64, i64, i64)> {
    let (x0, y0) = (x.max(0), y.max(0));
    let (x1, y1) = (bound_w.min(x + w), bound_h.min(y + h));
    if x1 <= x0 || y1 <= y0 { None } else { Some((x0, y0, x1 - x0, y1 - y0)) }
}

fn texture_signature(source: &SampledTexture, cached: &CachedTextureRef) -> (i64, SamplerDescriptor) {
    (backend::texture_id(&cached.borrow().texture), source.sampler.clone())
}

fn auxiliary_signature(entry: &(Rc<AuxiliaryResource>, CachedAuxiliaryRef, CachedTextureRef)) -> (i64, i64, SamplerDescriptor) {
    (
        backend::buffer_id(&entry.1.borrow().buffer),
        backend::texture_id(&entry.2.borrow().texture),
        entry.0.texture.sampler.clone(),
    )
}

fn is_opaque_strand(slot: &PreparedSlot) -> bool {
    slot.family == Scene3World && slot.blend == Blend::Replace
        && slot.state.as_ref().and_then(|state| state.transform_uniforms.as_ref())
            .is_some_and(|b| b.get(75 * 4..76 * 4) == Some(&WORLD_OPAQUE_STRAND.to_le_bytes()))
}

/// Submission signatures share the affine bytes, which are immutable, so a caller reusing its own
/// buffer cannot turn into a false cache hit. Completed ring slices may be replayed when the whole uniform set is
/// unchanged. A changed set gets a different page and offsets.
fn automatic_signature(slot: &PreparedSlot) -> AutomaticSignature {
    let mut signature_state = slot.state.clone().expect("slot state");
    if let Some(ui) = &slot.ui {
        return AutomaticSignature {
            family: slot.family, opaque_strand: false, blend: slot.blend, samples: slot.samples, state: signature_state, texture: None,
            auxiliary: None, environment: None, buffer: 0, index_offset: 0, gpu_vertices: None, vertex_attributes: None, instance_matrices: None,
            uniform_buffer: None, uniform_offset: None, vertex_count: 0, index_count: 0, ui: Some(ui.identity()),
        };
    }
    let item = slot.mesh.as_ref().expect("slot mesh").borrow();
    if slot.uniform.is_some() {
        signature_state.transform_uniforms = None;
    }
    AutomaticSignature {
        family: slot.family,
        opaque_strand: is_opaque_strand(slot),
        blend: slot.blend,
        samples: slot.samples,
        state: signature_state,
        texture: slot.texture.as_ref().map(|(source, cached)| texture_signature(source, cached)),
        auxiliary: slot.auxiliary.as_ref().map(auxiliary_signature),
        environment: slot.environment.as_ref().map(|(source, cached)| texture_signature(source, cached)),
        buffer: backend::buffer_id(&item.buffer),
        gpu_vertices: slot.gpu_vertices.as_ref().map(gpu_identity),
        instance_matrices: slot.instance_matrices.as_ref().map(|m| (backend::buffer_id(&m.buffer), m.count)),
        vertex_attributes: slot.vertex_attributes.as_ref().map(|a| backend::buffer_id(&a.borrow().buffer)),
        index_offset: item.index_offset,
        uniform_buffer: slot.uniform.as_ref().map(|u| backend::buffer_id(&u.buffer)),
        uniform_offset: slot.uniform.as_ref().map(|u| u.offset),
        vertex_count: item.vertex_count,
        index_count: item.index_count,
        ui: None,
    }
}

/// Pipelines, mesh buffers, draw counts and pass state: the shape that forces a plan rebuild when it
/// changes. Texture/sampler identities and uniform *contents* may change without a rebuild when the
/// batch is patched in place (uniforms already share buffer/offset via prepare_uniforms).
fn same_plan_shape(left: &[AutomaticSignature], right: &[AutomaticSignature]) -> bool {
    left.len() == right.len()
        && left.iter().zip(right.iter()).all(|(a, b)| {
            a.family == b.family
                && a.opaque_strand == b.opaque_strand
                && a.blend == b.blend
                && a.samples == b.samples
                && a.state.viewport == b.state.viewport
                && a.state.scissor == b.state.scissor
                && a.state.cull == b.state.cull
                && a.state.depth_compare == b.state.depth_compare
                && a.state.depth_write == b.state.depth_write
                && a.state.depth_load == b.state.depth_load
                && a.state.depth_clear == b.state.depth_clear
                && a.buffer == b.buffer
                && a.index_offset == b.index_offset
                && a.gpu_vertices == b.gpu_vertices
                && a.instance_matrices == b.instance_matrices
                && a.vertex_attributes == b.vertex_attributes
                && a.uniform_buffer == b.uniform_buffer
                && a.uniform_offset == b.uniform_offset
                && a.vertex_count == b.vertex_count
                && a.index_count == b.index_count
                && a.ui == b.ui
                // auxiliary/environment presence (not texel identity): a missing↔present flip is shape
                && a.auxiliary.is_some() == b.auxiliary.is_some()
                && a.environment.is_some() == b.environment.is_some()
                && a.texture.is_some() == b.texture.is_some()
        })
}

fn icb_draw_compatible(left: &PlanDraw, right: &PlanDraw) -> bool {
    left.draw.primitive == right.draw.primitive
        && left.draw.vertex_start == right.draw.vertex_start
        && left.draw.vertex_count == right.draw.vertex_count
        && left.draw.instances == right.draw.instances
        && left.indirect.is_none()
        && right.indirect.is_none()
        && match (&left.draw.index, &right.draw.index) {
            (None, None) => true,
            (Some((lt, lb, lo, lc)), Some((rt, rb, ro, rc))) => {
                lt == rt && lo == ro && lc == rc && backend::buffer_id(lb) == backend::buffer_id(rb)
            }
            _ => false,
        }
        && left.draw.buffers.len() == right.draw.buffers.len()
        && left.draw.buffers.iter().zip(right.draw.buffers.iter()).all(|(a, b)| {
            a.0 == b.0 && a.1 == b.1 && a.3 == b.3 && backend::buffer_id(&a.2) == backend::buffer_id(&b.2)
        })
}

/// Patch texture/argument/resident bindings into retained batches without `plan_batches`. Re-encode
/// an existing ICB when buffer offsets move; never destroy/create on a capacity hit.
fn patch_retained_plan(value: &mut SceneExecution, plan: &mut ReplayPlan) -> Result<(), Error> {
    let length = value.prepared_scratch.length;
    let mut slot = 0usize;
    for batch_rc in &mut plan.batches {
        let batch = Rc::get_mut(batch_rc).ok_or_else(|| {
            failure_error("Scene_execution.patch_plan", ErrorKind::InvalidState, "batch plan is shared")
        })?;
        if batch.ui.is_some() {
            if slot >= length || value.prepared_scratch.slots[slot].ui.is_none() {
                return Err(failure_error("Scene_execution.patch_plan", ErrorKind::InvalidState, "batch shape changed"));
            }
            slot += 1;
            continue;
        }
        if slot + batch.draws.len() > length {
            return Err(failure_error("Scene_execution.patch_plan", ErrorKind::InvalidState, "batch shape changed"));
        }
        let mut icb_dirty = false;
        let mut resources_dirty = false;
        for draw in &mut batch.draws {
            let family = value.prepared_scratch.slots[slot].family;
            if value.prepared_scratch.slots[slot].ui.is_some()
                || value.prepared_scratch.slots[slot].samples != batch.samples
                || attachment_class(family) != attachment_class(batch.family)
            {
                return Err(failure_error("Scene_execution.patch_plan", ErrorKind::InvalidState, "batch shape changed"));
            }
            match patch_draw_bindings(value, slot, draw)? {
                PatchDraw::Unchanged => {}
                PatchDraw::Resources => resources_dirty = true,
                PatchDraw::Icb => {
                    icb_dirty = true;
                    resources_dirty = true;
                }
            }
            slot += 1;
        }
        if resources_dirty {
            refill_batch_resources(value, batch);
            sync_driver_draws(batch);
        }
        if icb_dirty {
            refresh_icb(value, batch)?;
        }
    }
    if slot != length {
        return Err(failure_error("Scene_execution.patch_plan", ErrorKind::InvalidState, "batch shape changed"));
    }
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum PatchDraw {
    Unchanged,
    Resources,
    Icb,
}

/// Update one retained draw for resource-identity changes under `same_plan_shape`. Scene2/textured
/// (the animated-canvas path) patches without `plan_entry`; other families absorb a fresh entry into
/// the existing Vec capacities.
fn patch_draw_bindings(value: &mut SceneExecution, index: usize, dest: &mut PlanDraw) -> Result<PatchDraw, Error> {
    let family = value.prepared_scratch.slots[index].family;
    match family {
        Scene2 | Scene2Textured => patch_scene2_bindings(value, index, dest),
        _ => {
            let fresh = plan_entry(value, index)?;
            Ok(absorb_plan_draw(dest, fresh))
        }
    }
}

fn patch_scene2_bindings(value: &mut SceneExecution, index: usize, dest: &mut PlanDraw) -> Result<PatchDraw, Error> {
    let (family, blend, samples, texture) = {
        let slot = &value.prepared_scratch.slots[index];
        (slot.family, slot.blend, slot.samples, slot.texture.clone())
    };
    let Some((source, cached)) = texture else {
        return Ok(PatchDraw::Unchanged);
    };
    let texture = cached.borrow().texture.clone();
    if family == Scene2Textured {
        let variant = find_pipeline(value, family, blend, samples).expect("pipeline variant");
        let (page, offset) = argument_slice(value, variant, &texture, &source.sampler)?;
        let mut icb = false;
        for (stage, slot_i, buf, off) in &mut dest.draw.buffers {
            if *stage == ShaderStage::Fragment && *slot_i == 7 {
                if *off != offset || backend::buffer_id(buf) != backend::buffer_id(&page) {
                    *buf = page;
                    *off = offset;
                    icb = true;
                }
                break;
            }
        }
        let mut resources = icb;
        match dest.resident.first_mut() {
            Some(existing) if backend::texture_id(existing) == backend::texture_id(&texture) => {}
            Some(existing) => {
                *existing = texture;
                resources = true;
            }
            None => {
                dest.resident.push(texture);
                resources = true;
            }
        }
        return Ok(if icb {
            PatchDraw::Icb
        } else if resources {
            PatchDraw::Resources
        } else {
            PatchDraw::Unchanged
        });
    }
    // Scene2 direct texture/sampler binds (non-argument).
    let (_, sampler) = sampler_for(value, &source.sampler)?;
    let mut changed = false;
    if let Some((_, _, tx)) = dest.textures.iter_mut().find(|(stage, slot_i, _)| *stage == ShaderStage::Fragment && *slot_i == 1) {
        if backend::texture_id(tx) != backend::texture_id(&texture) {
            *tx = texture;
            changed = true;
        }
    } else {
        dest.textures.push((ShaderStage::Fragment, 1, texture));
        changed = true;
    }
    if let Some((_, _, s)) = dest.samplers.iter_mut().find(|(stage, slot_i, _)| *stage == ShaderStage::Fragment && *slot_i == 2) {
        *s = sampler;
    } else {
        dest.samplers.push((ShaderStage::Fragment, 2, sampler));
        changed = true;
    }
    Ok(if changed { PatchDraw::Resources } else { PatchDraw::Unchanged })
}

fn absorb_plan_draw(dest: &mut PlanDraw, mut fresh: PlanDraw) -> PatchDraw {
    let icb = !icb_draw_compatible(dest, &fresh);
    dest.draw.pipeline = fresh.draw.pipeline;
    dest.draw.primitive = fresh.draw.primitive;
    dest.draw.vertex_start = fresh.draw.vertex_start;
    dest.draw.vertex_count = fresh.draw.vertex_count;
    dest.draw.instances = fresh.draw.instances;
    dest.draw.index = fresh.draw.index.take();
    dest.draw.buffers.clear();
    dest.draw.buffers.append(&mut fresh.draw.buffers);
    dest.textures.clear();
    dest.textures.append(&mut fresh.textures);
    dest.samplers.clear();
    dest.samplers.append(&mut fresh.samplers);
    dest.resident.clear();
    dest.resident.append(&mut fresh.resident);
    dest.indirect = fresh.indirect.take();
    if icb {
        PatchDraw::Icb
    } else {
        PatchDraw::Resources
    }
}

/// ponytail: O(n²) id scan over a handful of pass resources; upgrade to a reused HashSet scratch if
/// coalesced draws grow past a few dozen.
fn refill_batch_resources(value: &SceneExecution, batch: &mut BatchPlan) {
    batch.resources.clear();
    let push_buffer = |resources: &mut Vec<ResourceUse>, b: &Buffer| {
        let id = backend::buffer_id(b);
        if resources.iter().all(|r| !matches!(r, ResourceUse::Buffer(x) if backend::buffer_id(x) == id)) {
            resources.push(ResourceUse::Buffer(b.clone()));
        }
    };
    let push_texture = |resources: &mut Vec<ResourceUse>, tx: &Texture| {
        let id = backend::texture_id(tx);
        if resources.iter().all(|r| !matches!(r, ResourceUse::Texture(x) if backend::texture_id(x) == id)) {
            resources.push(ResourceUse::Texture(tx.clone()));
        }
    };
    for draw in &batch.draws {
        for (_, _, b, _) in &draw.draw.buffers {
            push_buffer(&mut batch.resources, b);
        }
        if let Some((_, b, _, _)) = &draw.draw.index {
            push_buffer(&mut batch.resources, b);
        }
        if let Some((b, _)) = &draw.indirect {
            push_buffer(&mut batch.resources, b);
        }
        for (_, _, tx) in &draw.textures {
            push_texture(&mut batch.resources, tx);
        }
        for tx in &draw.resident {
            push_texture(&mut batch.resources, tx);
        }
    }
    if let Some(pool) = &value.arguments {
        push_buffer(&mut batch.resources, &pool.buffer);
    }
}

fn sync_driver_draws(batch: &mut BatchPlan) {
    if batch.driver_draws.len() != batch.draws.len() {
        batch.driver_draws.clear();
        batch.driver_draws.extend(batch.draws.iter().map(|d| d.draw.clone()));
        return;
    }
    for (driver, draw) in batch.driver_draws.iter_mut().zip(&batch.draws) {
        driver.pipeline = draw.draw.pipeline.clone();
        driver.primitive = draw.draw.primitive;
        driver.vertex_start = draw.draw.vertex_start;
        driver.vertex_count = draw.draw.vertex_count;
        driver.instances = draw.draw.instances;
        driver.index = draw.draw.index.clone();
        if driver.buffers.len() == draw.draw.buffers.len() {
            for (dst, src) in driver.buffers.iter_mut().zip(&draw.draw.buffers) {
                *dst = (src.0, src.1, src.2.clone(), src.3);
            }
        } else {
            driver.buffers.clone_from(&draw.draw.buffers);
        }
    }
}

fn refresh_icb(value: &mut SceneExecution, batch: &BatchPlan) -> Result<(), Error> {
    if batch.draws.is_empty() || !plain_draws(&batch.draws) || !batch.draws.iter().all(|d| backend::pipeline_indirect(&d.draw.pipeline)) {
        let capacity = batch.icb_capacity.replace(0);
        let _ = capacity;
        if let Some(icb) = batch.icb.borrow_mut().take() {
            evict_icb(value, icb);
        }
        return Ok(());
    }
    if let Some(icb) = batch.icb.borrow().clone() {
        encode_icb(&icb, &batch.draws)?;
        value.icb_stats.builds += 1;
        return Ok(());
    }
    build_icb(value, batch)
}

const PREPARED_SCRATCH_CAPACITY: usize = 65_536;

fn make_prepared_slot() -> PreparedSlot {
    PreparedSlot {
        instance_matrices: None,
        family: Scene2,
        blend: Blend::Replace,
        samples: 1,
        state: None,
        texture: None,
        auxiliary: None,
        environment: None,
        mesh: None,
        uniform: None,
        vertex_attributes: None,
        gpu_vertices: None,
        ui: None,
    }
}

fn ensure_prepared_scratch(scratch: &mut PreparedScratch, needed: usize) -> Result<(), Error> {
    if needed > PREPARED_SCRATCH_CAPACITY {
        return Err(failure_error("Renderer.submit", ErrorKind::Capacity, "one submission exceeds the bounded prepared-draw capacity"));
    }
    if needed <= scratch.slots.len() {
        return Ok(());
    }
    let mut capacity = scratch.slots.len();
    while capacity < needed {
        capacity = PREPARED_SCRATCH_CAPACITY.min(16.max(capacity * 2));
    }
    while scratch.slots.len() < capacity {
        scratch.slots.push(make_prepared_slot());
    }
    Ok(())
}

fn clear_prepared_scratch(scratch: &mut PreparedScratch) {
    for slot in &mut scratch.slots[..scratch.length] {
        slot.state = None;
        slot.texture = None;
        slot.auxiliary = None;
        slot.environment = None;
        slot.gpu_vertices = None;
        slot.instance_matrices = None;
        slot.mesh = None;
        slot.uniform = None;
        slot.vertex_attributes = None;
        slot.ui = None;
    }
    scratch.length = 0;
}

fn has_depth(family: PipelineFamily) -> bool {
    !matches!(family, Scene2 | Scene2Textured | Scene3Volume | Ui | Marks | MarksFill)
}

/// Attachments and encoder state for one render pass over `target`.
fn render_target(
    value: &mut SceneExecution,
    family: PipelineFamily,
    samples: i64,
    state: &State,
    load: Load,
    clear: (f64, f64, f64, f64),
    later_color: bool,
    later_depth: bool,
) -> Result<RenderTarget, Error> {
    // an attachment no other pass reads needs no memory: it clears here and only its resolve stays
    let color_passes = load == Load::Clear && !later_color;
    let depth_passes = state.depth_load == Load::Clear && !later_depth;
    value.scratch_attach_keys.clear();
    if samples != 1 {
        value.scratch_attach_keys.push((scene_attachment_pool::Kind::Color, samples, color_passes));
    }
    if has_depth(family) {
        value.scratch_attach_keys.push((scene_attachment_pool::Kind::Depth, samples, depth_passes));
    }
    scene_attachment_pool::acquire_many_into(&mut value.attachments, &value.scratch_attach_keys, &mut value.scratch_attach_textures)?;
    let mut attachments = value.scratch_attach_textures.drain(..);
    let color = if samples == 1 { value.target.clone() } else { attachments.next().expect("color attachment") };
    let resolve = if samples == 1 { None } else { Some(value.target.clone()) };
    let depth = if has_depth(family) {
        Some(DepthAttachment {
            depth_texture: attachments.next().expect("depth attachment"),
            depth_load: state.depth_load,
            depth_store: if depth_passes { Store::Discard } else { Store::Store },
            depth_clear: state.depth_clear,
        })
    } else {
        None
    };
    value.scratch_colors.clear();
    value.scratch_colors.push(ColorAttachment {
        texture: color,
        resolve,
        load,
        store: if samples == 1 { Store::Store } else { Store::Resolve },
        clear,
    });
    Ok(RenderTarget {
        colors: std::mem::take(&mut value.scratch_colors),
        depth,
    })
}

/// The light texture's filter: trilinear, clamped (`sample-light` keeps taps inside a light's slab).
fn volume_light_sampler() -> SamplerDescriptor {
    SamplerDescriptor {
        label: Some("scene-volume-light".to_owned()),
        min_filter: SamplerFilter::Linear,
        mag_filter: SamplerFilter::Linear,
        mip_filter: MipFilter::NoMip,
        address_u: AddressMode::ClampToEdge,
        address_v: AddressMode::ClampToEdge,
        lod_min: 0.0,
        lod_max: 0.0,
        max_anisotropy: 1,
    }
}

fn sampler_for(value: &mut SceneExecution, descriptor: &SamplerDescriptor) -> Result<(usize, Sampler), Error> {
    if let Some((index, (_, sampler))) = value.samplers.iter().enumerate().find(|(_, (stored, _))| stored == descriptor) {
        return Ok((index, sampler.clone()));
    }
    // ponytail: linear scan of at most 64 descriptors; index only if profiling justifies it.
    // A scene using more clears the table and drops replay plans that borrowed its samplers.
    if value.samplers.len() >= 64 {
        for (_, sampler) in &value.samplers {
            let _ = backend::destroy_sampler(sampler);
        }
        value.samplers.clear();
        if let Some(pool) = &mut value.arguments { pool.slices.clear(); pool.next = 0; }
        drop_plans(value);
    }
    let sampler = backend::create_sampler(&value.device, descriptor.clone())?;
    let index = value.samplers.len();
    value.samplers.push((descriptor.clone(), sampler.clone()));
    Ok((index, sampler))
}

const ARGUMENT_PAGE_BYTES: i64 = 256 * 1024;

fn argument_encoder(value: &mut SceneExecution, variant: usize) -> Result<Argument, Error> {
    if let Some(argument) = &value.pipelines[variant].argument {
        return Ok(argument.clone());
    }
    let argument = backend::create_argument(&value.pipelines[variant].pipeline, ShaderStage::Fragment, 7)?;
    value.pipelines[variant].argument = Some(argument.clone());
    Ok(argument)
}

/// Canonical Scene2 binds its texture and sampler through one argument slice per (texture, sampler)
/// pair inside a shared page, so indirect commands can reference textures.
fn argument_slice(value: &mut SceneExecution, variant: usize, texture: &Texture, sampler_descriptor: &SamplerDescriptor) -> Result<(Buffer, i64), Error> {
    let argument = argument_encoder(value, variant)?;
    if value.arguments.is_none() {
        let length = backend::argument_length(&argument);
        let alignment = backend::argument_alignment(&argument).max(1);
        let stride = 16.max((length + alignment - 1) / alignment * alignment);
        let descriptor = BufferDescriptor {
            label: Some("scene-argument-page".to_owned()),
            size: ARGUMENT_PAGE_BYTES,
            usage: vec![BufferUsage::Storage],
        };
        let argument_buffer = backend::create_buffer(&value.device, descriptor, None)?;
        value.arguments = Some(ArgumentPool {
            buffer: argument_buffer,
            stride,
            capacity: ARGUMENT_PAGE_BYTES / stride,
            slices: HashMap::new(),
            next: 0,
        });
    }
    let (stride, buffer) = {
        let pool = value.arguments.as_ref().expect("argument pool");
        (pool.stride, pool.buffer.clone())
    };
    if backend::argument_length(&argument) > stride {
        return Err(failure_error("Scene_execution.argument_slice", ErrorKind::Capacity, "argument layout exceeds the shared slice stride"));
    }
    let (sampler_index, sampler) = sampler_for(value, sampler_descriptor)?;
    let key = (backend::texture_id(texture), sampler_index as u64);
    if let Some(offset) = value.arguments.as_ref().expect("argument pool").slices.get(&key) {
        return Ok((buffer, *offset));
    }
    {
        let pool = value.arguments.as_mut().expect("argument pool");
        if pool.next >= pool.capacity {
            pool.slices.clear();
            pool.next = 0;
            drop_plans(value);
        }
    }
    let offset = value.arguments.as_ref().expect("argument pool").next * stride;
    backend::argument_texture(&argument, &buffer, offset, 0, texture)?;
    backend::argument_sampler(&argument, &buffer, offset, 1, &sampler)?;
    let pool = value.arguments.as_mut().expect("argument pool");
    pool.next += 1;
    pool.slices.insert(key, offset);
    Ok((buffer, offset))
}

enum Acquired {
    Offscreen,
    Presented(backend::Frame),
}

fn discard(frame: &Acquired) {
    if let Acquired::Presented(frame) = frame {
        let _ = backend::discard(frame);
    }
}

/// One presented frame stays in flight: the CPU builds the next frame while the GPU draws this one.
/// Waiting here, before any preparation, keeps every resource the previous frame used alive until it
/// completes, so retiring and destroying after the next submission stays safe.
/// Waits for the last submitted frame; what it drew from (images, tracers) may be released after.
pub fn settle(value: &mut SceneExecution) -> Result<(), Error> {
    let serial = value.in_flight_serial.take();
    match value.in_flight.take() {
        None => Ok(()),
        Some(epoch) => {
            let done = backend::complete_through(&value.queue, epoch);
            if let Some(serial) = serial {
                IN_FLIGHT.with(|f| f.borrow_mut().retain(|(s, ..)| *s != serial));
            }
            done
        }
    }
}

enum Acquisition {
    Acquired(Acquired),
    Skipped,
}

fn acquire(value: &mut SceneExecution) -> Result<Acquisition, Error> {
    settle(value)?;
    match &value.surface {
        None => Ok(Acquisition::Acquired(Acquired::Offscreen)),
        Some(surface) => match backend::acquire_sync(surface)? {
            backend::AcquireResult::Timeout | backend::AcquireResult::Occluded => Ok(Acquisition::Skipped),
            backend::AcquireResult::DeviceLost => Err(failure_error("Renderer.submit", ErrorKind::DeviceLost, "device lost")),
            backend::AcquireResult::Acquired(frame) => Ok(Acquisition::Acquired(Acquired::Presented(frame))),
        },
    }
}

fn plain_draws(draws: &[PlanDraw]) -> bool {
    draws.iter().all(|draw| draw.textures.is_empty() && draw.samplers.is_empty() && draw.indirect.is_none())
}

/// A batch that draws straight into the frame's target with no depth: consecutive ones share one
/// render pass (its viewport, scissor and cull are per batch), so a 2D frame is not a pass per clip.
fn joins_pass(batch: &BatchPlan) -> bool {
    batch.samples == 1 && !has_depth(batch.family)
}

fn begin_pass(
    value: &mut SceneExecution,
    commands: &backend::Commands,
    clear: (f64, f64, f64, f64),
    later: &[Rc<BatchPlan>],
    batch: &BatchPlan,
) -> Result<backend::RenderEncoder, Error> {
    let same_samples = |next: &Rc<BatchPlan>| next.samples == batch.samples;
    let mut target = render_target(
        value,
        batch.family,
        batch.samples,
        &batch.state,
        if batch.first { Load::Clear } else { Load::Load },
        clear,
        later.iter().any(same_samples),
        later.iter().any(|next| same_samples(next) && has_depth(next.family) && next.state.depth_load == Load::Load),
    )?;
    // Reuse an owned pass across warm frames when attachments match (RenderInner/Box stay).
    // Two slots: isogrid alternates Scene3+depth and Scene2; a single slot thrashed every pass.
    // Recover the colors shell when the pass is already compatible so the next frame doesn't realloc.
    let slot = value
        .frame_passes
        .iter()
        .position(|p| p.as_ref().is_some_and(|p| p.compatible(&target)))
        .or_else(|| value.frame_passes.iter().position(|p| p.is_none()))
        .unwrap_or(0);
    if value.frame_passes[slot].as_ref().is_some_and(|p| p.compatible(&target)) {
        value.scratch_colors = std::mem::take(&mut target.colors);
        if value.scratch_colors.capacity() < 1 {
            value.scratch_colors.reserve(1);
        }
    } else {
        value.frame_passes[slot] = Some(backend::prepare_render_target(&value.device, target)?);
        if value.scratch_colors.capacity() < 1 {
            value.scratch_colors.reserve(1);
        }
    }
    backend::render_prepared(commands, value.frame_passes[slot].as_mut().expect("frame_pass"))
}

/// Records `batch` into `encoder`; the pass to go on in when the batch's UI split it.
fn encode_batch(value: &mut SceneExecution, encoder: &backend::RenderEncoder, commands: &backend::Commands, batch: &BatchPlan) -> Result<Option<backend::RenderEncoder>, Error> {
    let bound_w = value.configuration.physical_width;
    let bound_h = value.configuration.physical_height;
    // A viewport or scissor with no pixel on the target draws nothing. The viewport is passed
    // whole: it maps clip space, so a view that hangs over the target edge keeps its proportions
    // and only the scissor is clipped.
    let (visible, (x, y, width, height), (sx, sy, sw, sh)) = match (
        intersect_extent(bound_w, bound_h, batch.state.viewport),
        intersect_extent(bound_w, bound_h, batch.state.scissor),
    ) {
        (Some(_), Some(scissor)) => (true, batch.state.viewport, scissor),
        _ => (false, (0, 0, bound_w.max(1), bound_h.max(1)), (0, 0, bound_w.max(1), bound_h.max(1))),
    };
    let state = (Rect { x, y, width, height }, Rect { x: sx, y: sy, width: sw, height: sh }, batch.state.cull);
    backend::set_viewport(&encoder, state.0)?;
    backend::set_scissor(&encoder, state.1)?;
    backend::set_cull(&encoder, state.2)?;
    // 3D meshes wind counter-clockwise: a fact of the family, never of a bound slot
    if has_depth(batch.family) {
        backend::set_winding(&encoder, backend::Winding::CounterClockwise)?;
        backend::set_depth_state(
            &encoder,
            Some(DepthState { depth_compare: batch.state.depth_compare, depth_write: batch.state.depth_write }),
        )?;
    }
    let mut reopened = None;
    if let Some(ui) = &batch.ui {
        let pass = UiPass {
            encoder,
            device: &value.device,
            size_px: [bound_w as u32, bound_h as u32],
            scale: bound_w as f32 / value.configuration.logical_width.max(1) as f32,
            frame: value.encoded_frame,
            commands,
            target: &value.target,
            state,
            reopened: RefCell::new(None),
            reopen_prepared: &value.ui_reopen_pass,
        };
        (ui.paint)(&pass, ui.layer)?;
        reopened = pass.reopened.into_inner();
    }
    let encoder = reopened.as_ref().unwrap_or(encoder);
    if !batch.draws.is_empty() && visible {
        if !batch.resources.is_empty() {
            backend::use_resources(&encoder, &batch.resources)?;
        }
        if let (Some(make), Some(draw)) = (value.strand_visibility_factory, strand_visibility_draw(batch)) {
            if value.strand_visibility.is_none() {
                value.strand_visibility = Some(make(&value.device)?);
            }
            let (tag, shade) = value.strand_visibility.as_ref().expect("strand visibility pipelines");
            let bd = &draw.draw;
            backend::set_render_pipeline(encoder, tag)?;
            for (stage, index, buffer, offset) in &bd.buffers {
                if *stage == ShaderStage::Vertex {
                    backend::set_stage_buffer(encoder, *stage, *index, Some(*offset), buffer)?;
                }
            }
            let (index_type, indices, offset, count) = bd.index.as_ref().expect("indexed strands");
            backend::draw_indexed(encoder, bd.primitive, *index_type, indices, *offset, *count, Some(bd.instances))?;
            backend::set_depth_state(encoder, Some(DepthState { depth_compare: Comparison::Equal, depth_write: false }))?;
            encode_direct_draw(encoder, draw, shade)?;
            return Ok(reopened);
        }
        let icb = batch.icb.borrow().clone();
        match icb {
            Some(icb) => {
                backend::set_render_pipeline(&encoder, &batch.draws[0].draw.pipeline)?;
                value.icb_stats.executions += 1;
                backend::execute_icb(&encoder, &icb, 0, batch.draws.len() as i64)?;
            }
            None => {
                if plain_draws(&batch.draws) {
                    backend::draw_batch(&encoder, &batch.driver_draws)?;
                } else {
                    for draw in &batch.draws {
                        encode_direct_draw(encoder, draw, &draw.draw.pipeline)?;
                    }
                }
            }
        }
    }
    Ok(reopened)
}

fn encode_direct_draw(encoder: &backend::RenderEncoder, draw: &PlanDraw, pipeline: &Pipeline) -> Result<(), Error> {
    let bd = &draw.draw;
    backend::set_render_pipeline(encoder, pipeline)?;
    for (stage, index, buffer, offset) in &bd.buffers {
        backend::set_stage_buffer(encoder, *stage, *index, Some(*offset), buffer)?;
    }
    for (stage, index, texture) in &draw.textures {
        backend::set_stage_texture(encoder, *stage, *index, texture)?;
    }
    for (stage, index, sampler) in &draw.samplers {
        backend::set_stage_sampler(encoder, *stage, *index, sampler)?;
    }
    match (&bd.index, &draw.indirect) {
        (Some((index_type, buffer, offset, _)), Some((arguments, arguments_offset))) => {
            backend::draw_indexed_indirect(encoder, bd.primitive, *index_type, buffer, *offset, arguments, *arguments_offset)?
        }
        (None, _) => {
            backend::draw(encoder, bd.primitive, bd.vertex_start, bd.vertex_count, Some(bd.instances))?
        }
        (Some((index_type, buffer, offset, count)), None) => backend::draw_indexed(
            encoder,
            bd.primitive,
            *index_type,
            buffer,
            *offset,
            *count,
            Some(bd.instances),
        )?,
    }
    Ok(())
}

fn strand_visibility_draw(batch: &BatchPlan) -> Option<&PlanDraw> {
    let [draw] = batch.draws.as_slice() else { return None };
    if !draw.opaque_strand || batch.samples != 1 || batch.state.depth_compare != Comparison::Less
        || !batch.state.depth_write || batch.state.depth_load != Load::Clear || batch.state.depth_clear != 1.0
        || draw.indirect.is_some()
    {
        return None;
    }
    let (_, _, _, count) = draw.draw.index.as_ref()?;
    // Pack the winning primitive and instance into the existing color attachment's 24 RGB bits.
    match draw.draw.primitive {
        Primitive::LineList if draw.draw.instances == 1 && *count / 2 <= 1 << 24 => Some(draw),
        Primitive::TriangleList if *count / 3 <= 64 && draw.draw.instances <= 1 << 18 => Some(draw),
        _ => None,
    }
}

fn encode_icb(icb: &Icb, draws: &[PlanDraw]) -> Result<(), Error> {
    for (index, draw) in draws.iter().enumerate() {
        let index = index as i64;
        let bd = &draw.draw;
        backend::icb_set_pipeline(icb, index, &bd.pipeline)?;
        for (stage, slot, buffer, offset) in &bd.buffers {
            backend::icb_set_buffer(icb, index, *stage, *slot, Some(*offset), buffer)?;
        }
        match &bd.index {
            None => backend::icb_draw(icb, index, bd.primitive, bd.vertex_start, bd.vertex_count, Some(bd.instances))?,
            Some((index_type, buffer, offset, count)) => {
                backend::icb_draw_indexed(icb, index, bd.primitive, *index_type, buffer, *offset, *count, Some(bd.instances))?
            }
        }
    }
    Ok(())
}

fn build_icb(value: &mut SceneExecution, batch: &BatchPlan) -> Result<(), Error> {
    let draws = &batch.draws;
    if draws.is_empty()
        || !plain_draws(draws)
        || batch.icb.borrow().is_some()
        || !draws.iter().all(|draw| backend::pipeline_indirect(&draw.draw.pipeline))
    {
        return Ok(());
    }
    let needed = draws.len() as i64;
    let (capacity, icb) = take_icb(value, needed)?;
    match encode_icb(&icb, draws) {
        Err(e) => {
            evict_icb(value, icb);
            Err(e)
        }
        Ok(()) => {
            value.icb_stats.builds += 1;
            batch.icb_capacity.set(capacity);
            *batch.icb.borrow_mut() = Some(icb);
            Ok(())
        }
    }
}

fn submit_frame(value: &mut SceneExecution, frame: &Acquired, commands: &backend::Commands) -> Result<(), Error> {
    let committed = match frame {
        Acquired::Offscreen => backend::commit(commands),
        Acquired::Presented(surface_frame) => backend::commit_present(commands, &value.target, surface_frame),
    };
    match committed {
        Err(e) => {
            let _ = backend::abandon(commands);
            discard(frame);
            Err(e)
        }
        Ok(receipt) => match frame {
            Acquired::Presented(_) => {
                value.in_flight = Some(receipt.epoch);
                value.in_flight_serial = Some(value.encoded_frame);
                IN_FLIGHT.with(|f| f.borrow_mut().push((value.encoded_frame, value.queue.clone(), receipt.epoch)));
                Ok(())
            }
            Acquired::Offscreen => backend::complete_through(&value.queue, receipt.epoch),
        },
    }
}

pub fn profile_raster_passes() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var_os("RAYS_RENDER_PROFILE").as_deref() == Some(std::ffi::OsStr::new("passes")))
}

/// Completes a submission and reports its GPU timestamp and host wait in pass profile mode.
pub fn complete_raster_pass(queue: &Queue, receipt: backend::Receipt, pass: &str) -> Result<(), Error> {
    let started = profile_raster_passes().then(std::time::Instant::now);
    backend::complete_through(queue, receipt.epoch)?;
    if let Some(started) = started {
        let wait_ms = started.elapsed().as_secs_f64() * 1000.;
        let gpu_ms = backend::gpu_duration(queue, receipt).map_or_else(|| "unavailable".to_owned(), |d| format!("{:.3}", d * 1000.));
        eprintln!("raster pass={pass} gpu_ms={gpu_ms} wait_ms={wait_ms:.3}");
    }
    Ok(())
}

fn raster_pass_name(batch: &BatchPlan) -> &'static str {
    match batch.family {
        Scene3Volume => "volume_march",
        Scene3 | Scene3Textured | Scene3World | Scene3Points => match batch.draws.as_slice() {
            [draw] if draw.draw.primitive == Primitive::LineList => "lines_draw",
            [draw] if draw._instance_matrices.is_some() => "device_instances_draw",
            [draw] if draw.draw.instances > 1 => "host_instances_draw",
            [_] if batch.family == Scene3World && batch.state.transform_uniforms.as_ref()
                .is_some_and(|bytes| bytes.get(76 * 4..77 * 4) == Some(&2f32.to_le_bytes())) => "world_background",
            _ => "scene3_color",
        },
        _ => "color",
    }
}

/// Normally encodes a frame into one command buffer. Offscreen pass profiling submits finished
/// render passes separately so a backend with command-buffer timestamps can measure each one.
fn encode_frame(value: &mut SceneExecution, frame: &Acquired, clear: (f64, f64, f64, f64), batches: &[Rc<BatchPlan>]) -> Result<(), Error> {
    let mut commands = match value.frame_commands.as_ref() {
        Some(commands) => match backend::rebegin_commands(commands) {
            Ok(()) => commands.clone(),
            Err(_) => match backend::begin_commands(&value.queue) {
                Ok(commands) => {
                    value.frame_commands = Some(commands.clone());
                    commands
                }
                Err(e) => {
                    discard(frame);
                    return Err(e);
                }
            },
        },
        None => match backend::begin_commands(&value.queue) {
            Ok(commands) => {
                value.frame_commands = Some(commands.clone());
                commands
            }
            Err(e) => {
                discard(frame);
                return Err(e);
            }
        },
    };
    static ENCODED: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    value.encoded_frame = ENCODED.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let profile = matches!(frame, Acquired::Offscreen)
        && profile_raster_passes() && batches.iter().all(|batch| batch.ui.is_none());
    let encoded = (|| -> Result<(), Error> {
        run_frame_hooks(value, &commands, batches)?;
        let preview = render_volume_preview(value, &commands, batches)?;
        if profile && preview.is_some() {
            let receipt = backend::commit(&commands)?;
            complete_raster_pass(&value.queue, receipt, "volume_march_half")?;
            commands = backend::begin_commands(&value.queue)?;
        }
        let mut open: Option<backend::RenderEncoder> = None;
        let mut open_pass_start = 0;
        for (index, batch) in batches.iter().enumerate() {
            let later = &batches[index + 1..];
            let encoder = match open.take() {
                Some(encoder) => encoder,
                None => begin_pass(value, &commands, clear, later, batch)?,
            };
            let preview_composite = preview.as_ref().filter(|(at, ..)| *at == index);
            let encoder = if let Some((_, pipeline, texture, sampler)) = preview_composite {
                let (_, _, width, height) = batch.state.viewport;
                draw_volume_preview(&encoder, batch, pipeline, (width, height), Some((texture, sampler)))?;
                encoder
            } else {
                encode_batch(value, &encoder, &commands, batch)?.unwrap_or(encoder)
            };
            if joins_pass(batch) && later.first().is_some_and(|next| joins_pass(next)) {
                open = Some(encoder);
            } else {
                backend::end_render(&encoder)?;
                if profile {
                    let receipt = backend::commit(&commands)?;
                    let pass = if preview_composite.is_some() && open_pass_start == index {
                        "volume_reconstruct"
                    } else if open_pass_start == index {
                        if value.strand_visibility_factory.is_some() && strand_visibility_draw(batch).is_some() {
                            "strand_visibility_draw"
                        } else {
                            raster_pass_name(batch)
                        }
                    } else if batches[open_pass_start..=index].iter().all(|joined| joined.family == Scene3Volume) {
                        "volume_march"
                    } else {
                        "color"
                    };
                    complete_raster_pass(&value.queue, receipt, pass)?;
                    if !later.is_empty() {
                        commands = backend::begin_commands(&value.queue)?;
                        open_pass_start = index + 1;
                    }
                }
            }
        }
        Ok(())
    })();
    match encoded {
        Err(e) => {
            let _ = backend::abandon(&commands);
            discard(frame);
            Err(e)
        }
        Ok(()) if profile => Ok(()),
        Ok(()) => submit_frame(value, frame, &commands),
    }
}

// World sun shadows: a draw whose World block asks for [sun_shadow = Some key] samples the
// renderer's sun map, rendered here from every depth-writing Replace or Alpha World triangle draw
// carrying the same key (the block's words 40..55 hold the sun view-projection) and re-rendered
// only when the key changes.
// ponytail: one 2048^2 map per renderer (32 MB with its depth attachment); a second World in the
// same frame with another key samples the first's map; a translucent depth-writing draw casts an
// opaque shadow. Cascades, per-view maps and alpha-tested casters lift these ceilings.

/// Width and height of the sun map.
pub const SUN_MAP_SIZE: i64 = 2048;

fn sun_key_of(slot: &PreparedSlot) -> Option<String> {
    slot.auxiliary.as_ref().and_then(|(source, _, _)| source.sun_shadow.clone())
}

fn sun_descriptor(label: &str, usage: Vec<TextureUsage>) -> TextureDescriptor {
    TextureDescriptor {
        label: Some(label.to_owned()),
        width: SUN_MAP_SIZE,
        height: SUN_MAP_SIZE,
        depth: 1,
        mip_levels: 1,
        sample_count: 1,
        format: TextureFormat::Rgba8Unorm,
        usage,
    }
}

fn render_sun(value: &mut SceneExecution) -> Result<(), Error> {
    let mut request: Option<String> = None;
    for index in (0..value.prepared_scratch.length).rev() {
        if let Some(key) = sun_key_of(&value.prepared_scratch.slots[index]) {
            request = Some(key);
        }
    }
    let Some(key) = request else { return Ok(()) };
    if matches!(&value.sun, Some(sun) if sun.key == key) {
        return Ok(());
    }
    if value.sun.is_none() {
        let Some(factory) = value.sun_factory.clone() else {
            return Err(failure_error("Renderer.submit", ErrorKind::Unsupported, "renderer has no sun shadow pipeline"));
        };
        let pipeline = factory(&value.device)?;
        let color = match backend::create_texture(
            &value.device,
            sun_descriptor("scene-sun-shadow", vec![TextureUsage::TextureBinding, TextureUsage::RenderAttachment]),
        ) {
            Ok(color) => color,
            Err(e) => {
                let _ = backend::destroy_pipeline(&pipeline);
                return Err(e);
            }
        };
        let depth = match backend::create_depth_texture(&value.device, sun_descriptor("scene-sun-depth", vec![TextureUsage::RenderAttachment])) {
            Ok(depth) => depth,
            Err(e) => {
                let _ = backend::destroy_pipeline(&pipeline);
                let _ = backend::destroy_texture(&color);
                return Err(e);
            }
        };
        value.sun = Some(SunMap { pipeline, color, depth, key: String::new() });
    }
    // Retained plans may have sampled the previous map.
    drop_plans(value);
    value.sun.as_mut().expect("sun map").key = String::new();
    let (sun_pipeline, sun_color, sun_depth) = {
        let sun = value.sun.as_ref().expect("sun map");
        (sun.pipeline.clone(), sun.color.clone(), sun.depth.clone())
    };
    let commands = backend::begin_commands(&value.queue)?;
    let encoded = (|| -> Result<(), Error> {
        let encoder = backend::render_encoder(
            &commands,
            &RenderTarget {
                colors: vec![ColorAttachment {
                    texture: sun_color.clone(),
                    resolve: None,
                    load: Load::Clear,
                    store: Store::Store,
                    clear: (1.0, 1.0, 1.0, 1.0),
                }],
                depth: Some(DepthAttachment {
                    depth_texture: sun_depth.clone(),
                    depth_load: Load::Clear,
                    depth_store: Store::Discard,
                    depth_clear: 1.0,
                }),
            },
        )?;
        backend::set_render_pipeline(&encoder, &sun_pipeline)?;
        backend::set_viewport(&encoder, Rect { x: 0, y: 0, width: SUN_MAP_SIZE, height: SUN_MAP_SIZE })?;
        backend::set_cull(&encoder, Cull::CullNone)?;
        backend::set_depth_state(&encoder, Some(DepthState { depth_compare: Comparison::Less, depth_write: true }))?;
        for index in 0..value.prepared_scratch.length {
            let slot = &value.prepared_scratch.slots[index];
            let (Some((_, world, _)), Some(item), Some(state)) = (&slot.auxiliary, &slot.mesh, &slot.state) else {
                continue;
            };
            let item = item.borrow();
            if !(sun_key_of(slot).as_deref() == Some(key.as_str())
                && slot.family == Scene3World
                && (slot.blend == Blend::Replace || slot.blend == Blend::Alpha)
                && state.depth_write
                && item.primitive == Primitive::TriangleList)
            {
                continue;
            }
            let bytes_ = state.transform_uniforms.as_ref().map_or(0, |b| blen(b) as i64);
            let uniforms: Option<(Buffer, i64, i64)> = match (&slot.uniform, item.uniform_offset) {
                (Some(uniform), _) => Some((
                    uniform.buffer.clone(),
                    uniform.offset,
                    if bytes_ > 5456 { uniform.offset + 5456 } else { uniform.offset },
                )),
                (None, Some(offset)) => Some((item.buffer.clone(), offset, offset)),
                (None, None) => None,
            };
            let Some((buffer, offset, instances_offset)) = uniforms else { continue };
            // scene.rays sun-vertex: records as floats 0 (slot 1 unused), the World block 2, surface
            // 3, instances 4; a device mesh's borrowed positions at 0
            backend::set_stage_buffer(
                &encoder,
                ShaderStage::Vertex,
                0,
                None,
                match &slot.gpu_vertices {
                    Some(source) => &source.buffer,
                    None => &item.buffer,
                },
            )?;
            backend::set_stage_buffer(&encoder, ShaderStage::Vertex, 2, None, &world.borrow().buffer)?;
            backend::set_stage_buffer(&encoder, ShaderStage::Vertex, 3, Some(offset), &buffer)?;
            let (matrices, matrix_offset, instance_count) = slot.instance_matrices.as_ref().map_or_else(
                || (&buffer, instances_offset, if bytes_ > 5456 { (bytes_ - 5456) / 192 } else { 1 }),
                |m| (&m.buffer, 0, m.count),
            );
            backend::set_stage_buffer(&encoder, ShaderStage::Vertex, 4, Some(matrix_offset), matrices)?;
            let (indices, index_offset, index_count) = match slot.gpu_vertices.as_ref().and_then(|source| source.indices.clone()) {
                Some((buffer, count)) => (buffer, 0, count),
                None => (item.buffer.clone(), item.index_offset, item.index_count),
            };
            backend::draw_indexed(
                &encoder,
                Primitive::TriangleList,
                IndexType::Uint32,
                &indices,
                index_offset,
                index_count,
                Some(instance_count),
            )?;
        }
        backend::end_render(&encoder)
    })();
    match encoded {
        Err(e) => {
            let _ = backend::abandon(&commands);
            Err(e)
        }
        Ok(()) => {
            let receipt = backend::commit(&commands)?;
            complete_raster_pass(&value.queue, receipt, "sun_shadow")?;
            value.sun.as_mut().expect("sun map").key = key;
            value.sun_passes += 1;
            Ok(())
        }
    }
}

/// Sun map passes rendered so far (see `auxiliary_resource.sun_shadow`).
pub fn sun_shadow_passes(value: &SceneExecution) -> i64 {
    value.sun_passes
}

pub fn volume_light_passes(value: &SceneExecution) -> i64 {
    value.volume_light_passes
}

pub fn volume_depth_passes(value: &SceneExecution) -> i64 {
    value.volume_depth_passes
}

fn draw_volume_preview(
    encoder: &backend::RenderEncoder,
    batch: &BatchPlan,
    pipeline: &Pipeline,
    (width, height): (i64, i64),
    preview: Option<(&Texture, &Sampler)>,
) -> Result<(), Error> {
    let bounds = Rect { x: 0, y: 0, width, height };
    backend::set_viewport(encoder, bounds)?;
    backend::set_scissor(encoder, bounds)?;
    backend::set_cull(encoder, batch.state.cull)?;
    backend::set_render_pipeline(encoder, pipeline)?;
    let draw = &batch.draws[0];
    for (stage, index, buffer, offset) in &draw.draw.buffers {
        backend::set_stage_buffer(encoder, *stage, *index, Some(*offset), buffer)?;
    }
    for (stage, index, texture) in &draw.textures {
        backend::set_stage_texture(encoder, *stage, *index, texture)?;
    }
    for (stage, index, sampler) in &draw.samplers {
        backend::set_stage_sampler(encoder, *stage, *index, sampler)?;
    }
    if let Some((texture, sampler)) = preview {
        backend::set_stage_texture(encoder, ShaderStage::Fragment, 9, texture)?;
        backend::set_stage_sampler(encoder, ShaderStage::Fragment, 10, sampler)?;
    }
    let (index_type, indices, offset, count) = draw.draw.index.as_ref().expect("volume box indices");
    backend::draw_indexed(encoder, draw.draw.primitive, *index_type, indices, *offset, *count, Some(1))
}

fn render_volume_preview(
    value: &mut SceneExecution,
    commands: &backend::Commands,
    batches: &[Rc<BatchPlan>],
) -> Result<Option<(usize, Pipeline, Texture, Sampler)>, Error> {
    let Some(factory) = value.volume_preview_factory else { return Ok(None) };
    let mut volumes = batches.iter().enumerate().filter(|(_, b)| b.family == Scene3Volume);
    let Some((index, batch)) = volumes.next() else { return Ok(None) };
    let width = value.configuration.physical_width;
    let height = value.configuration.physical_height;
    let full = (0, 0, width, height);
    let word = |at: usize| batch.state.transform_uniforms.as_ref()
        .and_then(|b| b.get(at * 4..at * 4 + 4))
        .map_or(0.0, |bytes| f32::from_le_bytes(bytes.try_into().expect("float word")));
    // ponytail: one tone-mapped neutral volume in an even, full-target viewport. Revisit when
    // previews need multiple volumes, HDR intermediate color, MSAA, or inset viewports.
    if batch.draws.len() != 1 || volumes.next().is_some() || batch.samples != 1
        || batch.state.viewport != full || batch.state.scissor != full
        || width < 2 || height < 2 || width % 2 != 0 || height % 2 != 0
        || word(89) != 3.0 || word(109) <= 0.0
    {
        return Ok(None);
    }
    let (width, height) = (width / 2, height / 2);
    if value.volume_preview.is_none() {
        let (march, compose) = factory(&value.device)?;
        value.volume_preview = Some(VolumePreview { march, compose, target: None });
    }
    let preview = value.volume_preview.as_mut().expect("volume preview pipelines");
    if preview.target.as_ref().is_none_or(|(w, h, _)| (*w, *h) != (width, height)) {
        let target = backend::create_texture(&value.device, volume_depth_descriptor(
            "scene-volume-preview", width, height, vec![TextureUsage::TextureBinding, TextureUsage::RenderAttachment],
        ))?;
        if let Some((_, _, old)) = preview.target.replace((width, height, target)) {
            let _ = backend::destroy_texture(&old);
        }
    }
    let target = preview.target.as_ref().expect("volume preview target").2.clone();
    let encoder = backend::render_encoder(commands, &RenderTarget {
        colors: vec![ColorAttachment {
            texture: target.clone(), resolve: None, load: Load::Clear, store: Store::Store,
            clear: (0.0, 0.0, 0.0, 0.0),
        }],
        depth: None,
    })?;
    draw_volume_preview(&encoder, batch, &preview.march, (width, height), None)?;
    backend::end_render(&encoder)?;
    let compose = preview.compose.clone();
    let (_, sampler) = sampler_for(value, &volume_light_sampler())?;
    Ok(Some((index, compose, target, sampler)))
}

fn volume_depth_descriptor(label: &str, width: i64, height: i64, usage: Vec<TextureUsage>) -> TextureDescriptor {
    TextureDescriptor {
        label: Some(label.to_owned()),
        width,
        height,
        depth: 1,
        mip_levels: 1,
        sample_count: 1,
        format: TextureFormat::Rgba8Unorm,
        usage,
    }
}

/// Renders 24-bit camera depth of depth-writing opaque Scene3 triangle draws for `Scene3Volume`
/// occlusion. Returns immediately without allocating when the frame has no volume or no opaque
/// geometry.
fn render_volume_depth(value: &mut SceneExecution) -> Result<(), Error> {
    let mut has_volume = false;
    let mut has_opaque = false;
    for index in 0..value.prepared_scratch.length {
        let slot = &value.prepared_scratch.slots[index];
        if slot.family == Scene3Volume {
            has_volume = true;
        } else if matches!(slot.family, Scene3 | Scene3Textured | Scene3World)
            && slot.state.as_ref().is_some_and(|s| s.depth_write)
            && slot.mesh.as_ref().is_some_and(|m| m.borrow().primitive == Primitive::TriangleList)
        {
            has_opaque = true;
        }
    }
    if !has_volume || !has_opaque {
        if value.volume_depth_valid {
            value.volume_depth_valid = false;
            drop_plans(value);
        }
        return Ok(());
    }
    let width = value.configuration.physical_width.max(1);
    let height = value.configuration.physical_height.max(1);
    if value.volume_depth.is_none() {
        let Some(factory) = value.volume_depth_factory.clone() else {
            return Err(failure_error("Renderer.submit", ErrorKind::Unsupported, "renderer has no volume depth pipeline"));
        };
        let pipeline = factory(&value.device)?;
        value.volume_depth = Some(VolumeDepthTarget { pipeline, color: None, depth: None, width: 0, height: 0 });
    }
    let needs_alloc = {
        let target = value.volume_depth.as_ref().expect("volume depth");
        target.color.is_none() || target.depth.is_none() || target.width != width || target.height != height
    };
    if needs_alloc {
        let color = backend::create_texture(
            &value.device,
            volume_depth_descriptor("scene-volume-depth-color", width, height, vec![TextureUsage::TextureBinding, TextureUsage::RenderAttachment]),
        )?;
        let depth = match backend::create_depth_texture(
            &value.device,
            volume_depth_descriptor("scene-volume-depth-z", width, height, vec![TextureUsage::RenderAttachment]),
        ) {
            Ok(d) => d,
            Err(e) => {
                let _ = backend::destroy_texture(&color);
                return Err(e);
            }
        };
        drop_plans(value);
        let target = value.volume_depth.as_mut().expect("volume depth");
        if let Some(old) = target.color.replace(color) {
            let _ = backend::destroy_texture(&old);
        }
        if let Some(old) = target.depth.replace(depth) {
            let _ = backend::destroy_texture(&old);
        }
        target.width = width;
        target.height = height;
    }
    let (pipeline, color, depth) = {
        let target = value.volume_depth.as_ref().expect("volume depth");
        (target.pipeline.clone(), target.color.as_ref().expect("color").clone(), target.depth.as_ref().expect("depth").clone())
    };
    let commands = backend::begin_commands(&value.queue)?;
    let encoded = (|| -> Result<(), Error> {
        let encoder = backend::render_encoder(
            &commands,
            &RenderTarget {
                colors: vec![ColorAttachment {
                    texture: color.clone(),
                    resolve: None,
                    load: Load::Clear,
                    store: Store::Store,
                    clear: (1.0, 1.0, 1.0, 1.0),
                }],
                depth: Some(DepthAttachment {
                    depth_texture: depth.clone(),
                    depth_load: Load::Clear,
                    depth_store: Store::Discard,
                    depth_clear: 1.0,
                }),
            },
        )?;
        backend::set_render_pipeline(&encoder, &pipeline)?;
        backend::set_depth_state(&encoder, Some(DepthState { depth_compare: Comparison::Less, depth_write: true }))?;
        for index in 0..value.prepared_scratch.length {
            let slot = &value.prepared_scratch.slots[index];
            let (Some(item), Some(state)) = (&slot.mesh, &slot.state) else { continue };
            let item = item.borrow();
            if !(matches!(slot.family, Scene3 | Scene3Textured | Scene3World)
                && state.depth_write
                && item.primitive == Primitive::TriangleList)
            {
                continue;
            }
            let bytes_ = state.transform_uniforms.as_ref().map_or(0, |b| blen(b) as i64);
            let uniforms: Option<(Buffer, i64, i64)> = match (&slot.uniform, item.uniform_offset) {
                (Some(uniform), _) => Some((
                    uniform.buffer.clone(),
                    uniform.offset,
                    if bytes_ > 5456 { uniform.offset + 5456 } else { uniform.offset },
                )),
                (None, Some(offset)) => Some((item.buffer.clone(), offset, offset)),
                (None, None) => None,
            };
            let Some((buffer, offset, instances_offset)) = uniforms else { continue };
            let (vx, vy, vw, vh) = state.viewport;
            let (sx, sy, sw, sh) = state.scissor;
            backend::set_viewport(&encoder, Rect { x: vx, y: vy, width: vw, height: vh })?;
            backend::set_scissor(&encoder, Rect { x: sx, y: sy, width: sw, height: sh })?;
            backend::set_cull(&encoder, state.cull)?;
            backend::set_stage_buffer(
                &encoder,
                ShaderStage::Vertex,
                0,
                None,
                match &slot.gpu_vertices {
                    Some(source) => &source.buffer,
                    None => &item.buffer,
                },
            )?;
            backend::set_stage_buffer(&encoder, ShaderStage::Vertex, 1, Some(offset), &buffer)?;
            let (matrices, matrix_offset, instance_count) = slot.instance_matrices.as_ref().map_or_else(
                || (&buffer, instances_offset, if bytes_ > 5456 { (bytes_ - 5456) / 192 } else { 1 }),
                |m| (&m.buffer, 0, m.count),
            );
            backend::set_stage_buffer(&encoder, ShaderStage::Vertex, 2, Some(matrix_offset), matrices)?;
            let (indices, index_offset, index_count) = match slot.gpu_vertices.as_ref().and_then(|source| source.indices.clone()) {
                Some((buffer, count)) => (buffer, 0, count),
                None => (item.buffer.clone(), item.index_offset, item.index_count),
            };
            backend::draw_indexed(
                &encoder,
                Primitive::TriangleList,
                IndexType::Uint32,
                &indices,
                index_offset,
                index_count,
                Some(instance_count),
            )?;
        }
        backend::end_render(&encoder)
    })();
    match encoded {
        Err(e) => {
            let _ = backend::abandon(&commands);
            Err(e)
        }
        Ok(()) => {
            let receipt = backend::commit(&commands)?;
            complete_raster_pass(&value.queue, receipt, "volume_depth")?;
            if !value.volume_depth_valid {
                value.volume_depth_valid = true;
                drop_plans(value);
            }
            value.volume_depth_passes += 1;
            Ok(())
        }
    }
}

/// Dispatches the `volume_light` compute kernel for any `Scene3Volume` slot whose light-volume
/// cache key is not already cached. Static volumes + static lights hit the cache across camera
/// orbits with zero compute dispatches.
fn volume_compute_pipeline(value: &mut SceneExecution) -> Result<Pipeline, Error> {
    if value.volume_light.is_none() {
        let Some(factory) = value.volume_light_factory.clone() else {
            return Err(failure_error("Renderer.submit", ErrorKind::Unsupported, "renderer has no volume light compute pipeline"));
        };
        let (library, pipeline) = factory(&value.device)?;
        value.volume_light = Some(VolumeLightCompute { library, pipeline, outputs: Vec::new() });
    }
    Ok(value.volume_light.as_ref().expect("volume light").pipeline.clone())
}

/// A params block for one fill dispatch: `volume_light` mode (word 122), channel (123) and the
/// texel row pitch (124).
fn fill_params(params: &Bytes, mode: f32, channel: f32, pitch: i64) -> Bytes {
    let mut bytes = (**params).clone();
    for (word, x) in [(122, mode), (123, channel), (124, pitch as f32)] {
        bytes[word * 4..word * 4 + 4].copy_from_slice(&x.to_le_bytes());
    }
    new_bytes(bytes)
}

/// Device volume textures filled so far (a raster frame of a resident solver step fills one).
pub fn device_volume_fills(value: &SceneExecution) -> i64 {
    value.device_volume_fills
}

/// Maximum preview grid size for six face searches. Larger grids need a parallel reduction.
pub const DEVICE_VOLUME_BOUNDS_MAX_CELLS: i64 = 4096;

/// Packs resident and flow-baked grids into Rg16Float textures and brick tables. A texture of the
/// same shape whose volume left the frame is reused.
fn render_device_volumes(value: &mut SceneExecution) -> Result<(), Error> {
    let mut requests: Vec<(String, [i64; 3], Bytes, DeviceVolumeSource)> = Vec::new();
    for index in 0..value.prepared_scratch.length {
        let slot = &value.prepared_scratch.slots[index];
        let (Some((aux, _, _)), Some(state)) = (&slot.auxiliary, &slot.state) else { continue };
        let (Some(device), Some(spec), Some(params)) = (&aux.device_volume, &aux.volume_light, &state.transform_uniforms) else { continue };
        if value.device_volumes.iter().any(|d| d.key == aux.key) || requests.iter().any(|(k, ..)| *k == aux.key) {
            continue;
        }
        requests.push((aux.key.clone(), spec.resolution, params.clone(), device.clone()));
    }
    if requests.is_empty() {
        return Ok(());
    }
    let pipeline = volume_compute_pipeline(value)?;
    drop_plans(value);
    let mut baked = Vec::new();
    for (_, _, _, source) in &requests {
        let grid = match source {
            DeviceVolumeSource::Flow(input) => {
                if value.volume_flow_bake.is_none() {
                    value.volume_flow_bake = Some(volume_flow_bake::Bake::new(&value.device)?);
                }
                Some(value.volume_flow_bake.as_ref().unwrap().run(&value.device, &value.queue, input)?)
            }
            DeviceVolumeSource::Resident { .. } => None,
        };
        baked.push(grid);
    }
    let live: Vec<String> = (0..value.prepared_scratch.length)
        .filter_map(|i| value.prepared_scratch.slots[i].auxiliary.as_ref().filter(|(a, ..)| a.device_volume.is_some()).map(|(a, ..)| a.key.clone()))
        .collect();
    let mut targets: Vec<usize> = Vec::new();
    for (_, resolution, ..) in &requests {
        let [nx, ny, nz] = *resolution;
        let reusable = value.device_volumes.iter().enumerate().position(|(i, d)| d.resolution == *resolution && !live.contains(&d.key) && !targets.contains(&i));
        let at = match reusable {
            Some(at) => at,
            None => {
                let overflow = || failure_error("Renderer.submit", ErrorKind::Capacity, "device volume size overflow");
                let pitch = device_volume_row_pitch(nx);
                let depth = nz;
                let texel_bytes = pitch.checked_mul(ny).and_then(|n| n.checked_mul(nz)).and_then(|n| n.checked_mul(4)).ok_or_else(overflow)?;
                let [bx, by, bz] = resolution.map(|n| (n + 7) / 8);
                let texture = backend::create_volume_texture(&value.device, TextureDescriptor {
                    label: Some("scene-volume-device".to_owned()),
                    width: nx,
                    height: ny,
                    depth,
                    mip_levels: 1,
                    sample_count: 1,
                    format: TextureFormat::Rg16Float,
                    usage: vec![TextureUsage::TextureBinding, TextureUsage::TextureCopyDst],
                })?;
                let buffer = |label: &str, size: i64, usage: Vec<BufferUsage>| backend::create_buffer(&value.device, BufferDescriptor { label: Some(label.to_owned()), size, usage }, None);
                let bricks = match buffer("scene-volume-device-bricks", bx * by * bz * 8 + 24, vec![BufferUsage::Storage]) {
                    Ok(b) => b,
                    Err(e) => {
                        let _ = backend::destroy_texture(&texture);
                        return Err(e);
                    }
                };
                let texels = match buffer("scene-volume-device-texels", texel_bytes, vec![BufferUsage::Storage, BufferUsage::CopySrc]) {
                    Ok(b) => b,
                    Err(e) => {
                        let _ = backend::destroy_texture(&texture);
                        let _ = backend::destroy_buffer(&bricks);
                        return Err(e);
                    }
                };
                value.device_volumes.push(DeviceVolumeTexture { key: String::new(), resolution: *resolution, texture, bricks, texels, baked: None });
                value.device_volumes.len() - 1
            }
        };
        targets.push(at);
    }
    for &at in &targets {
        value.device_volumes[at].key.clear();
    }
    let commands = backend::begin_commands(&value.queue)?;
    let encoded = (|| -> Result<(), Error> {
        let encoder = backend::compute_encoder(&commands)?;
        backend::set_pipeline(&encoder, &pipeline)?;
        for (((_, resolution, params, source), at), baked) in requests.iter().zip(&targets).zip(&baked) {
            let target = &value.device_volumes[*at];
            let (density, temperature) = match source {
                DeviceVolumeSource::Resident { density, temperature } => (density, temperature),
                DeviceVolumeSource::Flow(_) => {
                    let grid = baked.as_ref().unwrap();
                    (&grid.density, &grid.temperature)
                }
            };
            let [nx, ny, nz] = *resolution;
            let pitch = device_volume_row_pitch(nx);
            let bricks = resolution.map(|n| (n + 7) / 8).iter().product::<i64>();
            // one Rg16Float texel a cell: density, and temperature when the volume has it
            let has_temperature = temperature.is_some();
            backend::set_bytes(&encoder, 0, &fill_params(params, 1.0, if has_temperature { 1.0 } else { 0.0 }, pitch))?;
            backend::set_buffer(&encoder, 1, density)?;
            backend::set_buffer(&encoder, 2, &target.texels)?;
            backend::set_buffer(&encoder, 3, temperature.as_ref().unwrap_or(density))?;
            backend::dispatch_threads(&encoder, (nx * ny * nz, 1, 1), (256, 1, 1))?;
            // the brick table's two maxima; without temperature its maxima stay below any threshold
            for (channel, source) in [(0.0, density), (1.0, temperature.as_ref().unwrap_or(density))] {
                backend::set_bytes(&encoder, 0, &fill_params(params, 2.0, channel, pitch))?;
                backend::set_buffer(&encoder, 1, source)?;
                backend::set_buffer(&encoder, 2, &target.bricks)?;
                backend::set_buffer(&encoder, 3, source)?;
                backend::dispatch_threads(&encoder, (bricks, 1, 1), (256, 1, 1))?;
            }
            if nx * ny * nz <= DEVICE_VOLUME_BOUNDS_MAX_CELLS {
                backend::set_bytes(&encoder, 0, &fill_params(params, 3.0, 0.0, pitch))?;
                backend::set_buffer(&encoder, 1, density)?;
                backend::set_buffer(&encoder, 2, &target.bricks)?;
                backend::dispatch_threads(&encoder, (6, 1, 1), (256, 1, 1))?;
            }
        }
        backend::end_compute(&encoder)?;
        let blit = backend::blit_encoder(&commands)?;
        for ((_, resolution, ..), at) in requests.iter().zip(&targets) {
            let target = &value.device_volumes[*at];
            let [nx, ny, nz] = *resolution;
            let row = device_volume_row_pitch(nx) * 4;
            backend::buffer_to_texture(&blit, &target.texels, Some(0), row, row * ny, &target.texture, Some(0), None, Extent { width: nx, height: ny, depth: nz })?;
        }
        backend::end_blit(&blit)
    })();
    match encoded.and_then(|()| backend::commit(&commands)) {
        Err(e) => {
            let _ = backend::abandon(&commands);
            Err(e)
        }
        Ok(receipt) => {
            complete_raster_pass(&value.queue, receipt, "volume_pack_and_blit")?;
            for (((key, ..), at), grid) in requests.iter().zip(targets).zip(baked) {
                let target = &mut value.device_volumes[at];
                target.key.clone_from(key);
                target.baked = grid;
            }
            value.device_volume_fills += requests.len() as i64;
            while value.device_volumes.len() > DEVICE_VOLUME_CAPACITY {
                let Some(at) = value.device_volumes.iter().position(|d| !live.contains(&d.key)) else { break };
                let old = value.device_volumes.remove(at);
                let _ = backend::destroy_texture(&old.texture);
                let _ = backend::destroy_buffer(&old.bricks);
                let _ = backend::destroy_buffer(&old.texels);
            }
            Ok(())
        }
    }
}

fn render_volume_lights(value: &mut SceneExecution) -> Result<(), Error> {
    let mut requests: Vec<(VolumeLightSpec, Bytes, Buffer)> = Vec::new();
    for index in 0..value.prepared_scratch.length {
        let slot = &value.prepared_scratch.slots[index];
        if slot.family != Scene3Volume {
            continue;
        }
        let (Some((aux, density_buf, _)), Some(state)) = (&slot.auxiliary, &slot.state) else {
            continue;
        };
        let (Some(spec), Some(params_bytes)) = (&aux.volume_light, &state.transform_uniforms) else {
            continue;
        };
        let cached = value
            .volume_light
            .as_ref()
            .is_some_and(|vl| vl.outputs.iter().any(|(k, _)| k == &spec.key));
        if cached || requests.iter().any(|(s, ..)| s.key == spec.key) {
            continue;
        }
        let density = match &aux.device_volume {
            Some(DeviceVolumeSource::Resident { density, .. }) => density.clone(),
            Some(DeviceVolumeSource::Flow(_)) => value.device_volumes.iter().find(|d| d.key == aux.key)
                .and_then(|d| d.baked.as_ref()).expect("prepared flow grid").density.clone(),
            None => density_buf.borrow().buffer.clone(),
        };
        requests.push((spec.clone(), params_bytes.clone(), density));
    }
    if requests.is_empty() {
        return Ok(());
    }
    volume_compute_pipeline(value)?;
    drop_plans(value);
    let pipeline = value.volume_light.as_ref().expect("volume light").pipeline.clone();
    let overflow = || failure_error("Renderer.submit", ErrorKind::Capacity, "light volume size overflow");
    // Each bake writes padded RGBA rows into a buffer that one blit copies into the light texture
    // (lights stacked along z); the buffer goes once the submission completes.
    let mut staged: Vec<(Buffer, Texture, [i64; 3], i64)> = Vec::new();
    let release = |staged: &mut Vec<(Buffer, Texture, [i64; 3], i64)>, keep_textures: bool| {
        for (buffer, texture, _, _) in staged.drain(..) {
            let _ = backend::destroy_buffer(&buffer);
            if !keep_textures {
                let _ = backend::destroy_texture(&texture);
            }
        }
    };
    for (spec, _, _) in &requests {
        let [lx, ly, lz] = spec.light_resolution;
        let pitch = light_row_pitch(lx);
        let depth = lz.checked_mul(spec.light_count.max(1)).ok_or_else(overflow)?;
        let bytes = pitch.checked_mul(ly).and_then(|n| n.checked_mul(depth)).and_then(|n| n.checked_mul(8)).ok_or_else(overflow)?;
        let made = backend::create_buffer(
            &value.device,
            BufferDescriptor { label: Some(format!("scene-volume-light-{}", spec.key)), size: bytes, usage: vec![BufferUsage::Storage, BufferUsage::CopySrc] },
            None,
        )
        .and_then(|buffer| {
            match backend::create_texture(
                &value.device,
                TextureDescriptor {
                    label: Some(format!("scene-volume-light-{}", spec.key)),
                    width: lx,
                    height: ly,
                    depth,
                    mip_levels: 1,
                    sample_count: 1,
                    format: TextureFormat::Rgba16Float,
                    usage: vec![TextureUsage::TextureBinding, TextureUsage::TextureCopyDst],
                },
            ) {
                Ok(texture) => Ok((buffer, texture)),
                Err(e) => {
                    let _ = backend::destroy_buffer(&buffer);
                    Err(e)
                }
            }
        });
        match made {
            Ok((buffer, texture)) => staged.push((buffer, texture, [lx, ly, depth], pitch)),
            Err(e) => {
                release(&mut staged, false);
                return Err(e);
            }
        }
    }
    let commands = match backend::begin_commands(&value.queue) {
        Ok(commands) => commands,
        Err(e) => {
            release(&mut staged, false);
            return Err(e);
        }
    };
    let encoded = (|| -> Result<(), Error> {
        let encoder = backend::compute_encoder(&commands)?;
        backend::set_pipeline(&encoder, &pipeline)?;
        for ((spec, params_bytes, density_buf), (buffer, ..)) in requests.iter().zip(&staged) {
            let [lx, ly, lz] = spec.light_resolution;
            backend::set_bytes(&encoder, 0, params_bytes)?;
            backend::set_buffer(&encoder, 1, density_buf)?;
            backend::set_buffer(&encoder, 2, buffer)?;
            backend::set_buffer(&encoder, 3, density_buf)?;
            backend::dispatch_threads(&encoder, (lx * ly * lz, 1, 1), (256, 1, 1))?;
        }
        backend::end_compute(&encoder)?;
        let blit = backend::blit_encoder(&commands)?;
        for (buffer, texture, [width, height, depth], pitch) in &staged {
            let row = pitch * 8;
            backend::buffer_to_texture(&blit, buffer, Some(0), row, row * height, texture, Some(0), None, Extent { width: *width, height: *height, depth: *depth })?;
        }
        backend::end_blit(&blit)
    })();
    match encoded.and_then(|()| backend::commit(&commands)) {
        Err(e) => {
            let _ = backend::abandon(&commands);
            release(&mut staged, false);
            Err(e)
        }
        Ok(receipt) => {
            let done = complete_raster_pass(&value.queue, receipt, "volume_light_bake_and_blit");
            let created: Vec<(String, Texture)> = requests.iter().zip(&staged).map(|((spec, ..), (_, texture, ..))| (spec.key.clone(), texture.clone())).collect();
            release(&mut staged, true);
            done?;
            let vl = value.volume_light.as_mut().expect("volume light");
            let count = created.len() as i64;
            vl.outputs.extend(created);
            while vl.outputs.len() > VOLUME_LIGHT_CACHE_CAPACITY {
                let (_, old) = vl.outputs.remove(0);
                let _ = backend::destroy_texture(&old);
            }
            value.volume_light_passes += count;
            Ok(())
        }
    }
}

fn replay_plan(value: &mut SceneExecution, plan: &Rc<ReplayPlan>) -> Result<bool, Error> {
    if !plan.gpu_vertices.iter().all(gpu_vertices_valid) {
        return Err(failure_error("Scene_execution.replay", ErrorKind::StaleHandle, "GPU vertices are stale or closed"));
    }
    match acquire(value)? {
        Acquisition::Skipped => Ok(false),
        Acquisition::Acquired(frame) => encode_frame(value, &frame, plan.clear, &plan.batches).map(|()| true),
    }
}

/// 0: Scene2, 1: Scene3-like, 3: Ui and Marks draws bind directly; argument-buffer passes cannot
/// mix them.
fn attachment_class(family: PipelineFamily) -> i64 {
    match family {
        Scene2 | Scene2Textured => 0,
        Scene3Volume => 2,
        Ui | Marks | MarksFill => 3,
        Scene3 | Scene3Points | Scene3Textured | Scene3World => 1,
    }
}

fn same_pass_state(class_: i64, a: &State, b: &State) -> bool {
    a.viewport == b.viewport
        && a.scissor == b.scissor
        && a.cull == b.cull
        && (class_ == 0
            || class_ == 3
            || (a.depth_compare == b.depth_compare && a.depth_write == b.depth_write && a.depth_load == b.depth_load && a.depth_clear == b.depth_clear))
}

fn rebind(slots: &[((ShaderStage, i64), Vec<i64>)], stage: ShaderStage, slot: i64) -> Vec<i64> {
    match slots.iter().find(|(key, _)| *key == (stage, slot)) {
        Some((_, s)) => s.clone(),
        None => vec![slot],
    }
}

fn assoc(table: &[(i64, i64)], slot: i64) -> i64 {
    table.iter().find(|(from, _)| *from == slot).map_or(slot, |(_, to)| *to)
}

/// One draw's plan: the bindings its pipeline's Lisp declaration order expects.
fn plan_entry(value: &mut SceneExecution, index: usize) -> Result<PlanDraw, Error> {
    let slot = &value.prepared_scratch.slots[index];
    let opaque_strand = is_opaque_strand(slot);
    let family = slot.family;
    let blend = slot.blend;
    let samples = slot.samples;
    let item_ref = slot.mesh.clone().expect("slot mesh");
    let slot_texture = slot.texture.clone();
    let slot_auxiliary = slot.auxiliary.clone();
    let slot_environment = slot.environment.clone();
    let slot_uniform = slot.uniform.clone();
    let slot_gpu_vertices = slot.gpu_vertices.clone();
    let instance_matrices = slot.instance_matrices.clone();
    let slot_vertex_attributes = slot.vertex_attributes.clone();
    let transform_uniforms = slot.state.as_ref().expect("slot state").transform_uniforms.clone();
    let sun_requested = sun_key_of(slot).is_some();
    let item = item_ref.borrow();
    if let Some(source) = &slot_gpu_vertices
        && !gpu_vertices_valid(source) {
            return Err(failure_error("Renderer.submit", ErrorKind::StaleHandle, "GPU vertices are stale or closed"));
        }
    let scene2 = family == Scene2 || family == Scene2Textured;
    let direct = scene2 || family == Ui || family == Marks || family == MarksFill;
    let variant = find_pipeline(value, family, blend, samples).expect("pipeline variant");
    let vertex_stage = ShaderStage::Vertex;
    let fragment_stage = ShaderStage::Fragment;
    if family == Scene3Volume {
        let Some((aux_source, aux_cached, fallback_depth_cached)) = &slot_auxiliary else {
            return Err(failure_error("Renderer.submit", ErrorKind::InvalidArgument, "Scene3Volume requires auxiliary volume resources"));
        };
        // the volume texture and brick table: uploaded from the host, or packed on the device
        let (atlas_tex, atlas_sampler, bricks) = match (&slot_texture, &aux_source.device_volume) {
            (_, Some(_)) => {
                let target = value
                    .device_volumes
                    .iter()
                    .find(|d| d.key == aux_source.key)
                    .ok_or_else(|| failure_error("Renderer.submit", ErrorKind::InvalidState, "device volume texture missing"))?;
                let (texture, bricks) = (target.texture.clone(), target.bricks.clone());
                let (_, sampler) = sampler_for(value, &volume_light_sampler())?;
                (texture, sampler, bricks)
            }
            (Some((atlas_source, atlas_cached)), None) => {
                let texture = atlas_cached.borrow().texture.clone();
                let (_, sampler) = sampler_for(value, &atlas_source.sampler)?;
                (texture, sampler, aux_cached.borrow().buffer.clone())
            }
            (None, None) => return Err(failure_error("Renderer.submit", ErrorKind::InvalidArgument, "Scene3Volume requires a 3D volume texture")),
        };
        let Some(uniform) = &slot_uniform else {
            return Err(failure_error("Renderer.submit", ErrorKind::InvalidArgument, "Scene3Volume requires volume params uniform"));
        };
        let light_key = aux_source
            .volume_light
            .as_ref()
            .map(|s| s.key.as_str())
            .ok_or_else(|| failure_error("Renderer.submit", ErrorKind::InvalidArgument, "Scene3Volume requires VolumeLightSpec"))?;
        let light_tex = value
            .volume_light
            .as_ref()
            .and_then(|vl| vl.outputs.iter().find(|(k, _)| k == light_key).map(|(_, t)| t.clone()))
            .ok_or_else(|| failure_error("Renderer.submit", ErrorKind::InvalidState, "volume light texture missing"))?;
        let (_, light_sampler) = sampler_for(value, &volume_light_sampler())?;
        let depth_tex = if value.volume_depth_valid {
            value
                .volume_depth
                .as_ref()
                .and_then(|d| d.color.clone())
                .unwrap_or_else(|| fallback_depth_cached.borrow().texture.clone())
        } else {
            fallback_depth_cached.borrow().texture.clone()
        };
        let buffers = vec![
            (vertex_stage, 0, item.buffer.clone(), 0),
            (vertex_stage, 1, uniform.buffer.clone(), uniform.offset),
            (vertex_stage, 2, bricks.clone(), 0),
            (fragment_stage, 1, uniform.buffer.clone(), uniform.offset),
            (fragment_stage, 2, bricks, 0),
        ];
        let textures = vec![(fragment_stage, 4, atlas_tex), (fragment_stage, 6, depth_tex), (fragment_stage, 7, light_tex)];
        let samplers = vec![(fragment_stage, 5, atlas_sampler), (fragment_stage, 8, light_sampler)];
        let index = Some((IndexType::Uint32, item.buffer.clone(), item.index_offset, item.index_count));
        let driver_pipeline = value.pipelines[variant].pipeline.clone();
        return Ok(PlanDraw {
            _instance_matrices: None,
            opaque_strand: false,
            draw: BatchDraw {
                pipeline: driver_pipeline,
                buffers,
                primitive: item.primitive,
                index,
                vertex_start: 0,
                vertex_count: item.vertex_count,
                instances: 1,
            },
            textures,
            samplers,
            resident: vec![],
            indirect: None,
        });
    }
    let (mut buffers, mut textures, mut samplers, resident): (
        Vec<(ShaderStage, i64, Buffer, i64)>,
        Vec<(ShaderStage, i64, Texture)>,
        Vec<(ShaderStage, i64, Sampler)>,
        Vec<Texture>,
    ) = match &slot_texture {
        None => (vec![], vec![], vec![], vec![]),
        Some((source, cached)) => {
            let texture = cached.borrow().texture.clone();
            if family == Scene2Textured {
                let (page, offset) = argument_slice(value, variant, &texture, &source.sampler)?;
                (vec![(fragment_stage, 7, page, offset)], vec![], vec![], vec![texture])
            } else {
                let (_, sampler) = sampler_for(value, &source.sampler)?;
                (vec![], vec![(fragment_stage, 1, texture)], vec![(fragment_stage, 2, sampler)], vec![])
            }
        }
    };
    let vertices: Buffer = match &slot_gpu_vertices {
        None => item.buffer.clone(),
        Some(source) => source.buffer.clone(),
    };
    let mut extra: Vec<(ShaderStage, i64, Buffer, i64)> = Vec::new();
    if let Some(source) = &slot_gpu_vertices {
        for (i, b) in source.extra.iter().enumerate() {
            extra.push((vertex_stage, i as i64 + 1, b.clone(), 0));
        }
        if is_scene3_family(family) && source.extra.is_empty() {
            extra.push((vertex_stage, 1, source.buffer.clone(), 0));
        }
    }
    match &slot_auxiliary {
        None => {
            let mut all = vec![(vertex_stage, 0, vertices.clone(), 0)];
            all.extend(extra);
            all.extend(buffers);
            buffers = all;
        }
        Some((source, buffer, texture)) => {
            let (_, sampler) = sampler_for(value, &source.texture.sampler)?;
            let mut all = vec![(vertex_stage, 0, vertices.clone(), 0), (fragment_stage, 3, buffer.borrow().buffer.clone(), 0)];
            all.extend(extra);
            all.extend(buffers);
            buffers = all;
            let mut tex = Vec::with_capacity(1 + textures.len());
            tex.push((fragment_stage, 4, texture.borrow().texture.clone()));
            tex.extend(textures);
            textures = tex;
            let mut sam = Vec::with_capacity(1 + samplers.len());
            sam.push((fragment_stage, 5, sampler));
            sam.extend(samplers);
            samplers = sam;
        }
    }
    // World draws bind the sun map at 8 (the camera map stands in when there is none; the block
    // says whether to read it) and the camera map at 9/10.
    if let (Scene3World, Some((source, cached))) = (family, &slot_environment) {
        let (_, sampler) = sampler_for(value, &source.sampler)?;
        let camera = cached.borrow().texture.clone();
        let sun = match (&value.sun, sun_requested) {
            (Some(sun), true) => sun.color.clone(),
            _ => camera.clone(),
        };
        let mut tex = Vec::with_capacity(2 + textures.len());
        tex.push((fragment_stage, 8, sun));
        tex.push((fragment_stage, 9, camera));
        tex.extend(textures);
        textures = tex;
        let mut sam = Vec::with_capacity(1 + samplers.len());
        sam.push((fragment_stage, 10, sampler));
        sam.extend(samplers);
        samplers = sam;
    }
    if !direct {
        let attributes = match &slot_vertex_attributes {
            Some(attributes) => attributes.borrow().buffer.clone(),
            None => vertices,
        };
        let mut buf = Vec::with_capacity(1 + buffers.len());
        buf.push((vertex_stage, 11, attributes, 0));
        buf.extend(buffers);
        buffers = buf;
    }
    match (&slot_uniform, item.uniform_offset) {
        (Some(uniform), _) => {
            let binding = |stage: ShaderStage| (stage, 6, uniform.buffer.clone(), uniform.offset);
            let mut all = vec![binding(vertex_stage)];
            if !direct {
                let offset = match &transform_uniforms {
                    Some(b) if blen(b) > 5456 => uniform.offset + 5456,
                    _ => uniform.offset,
                };
                all.push((vertex_stage, 7, uniform.buffer.clone(), offset));
                all.push(binding(fragment_stage));
            }
            all.extend(buffers);
            buffers = all;
        }
        (None, Some(offset)) => {
            let mut all = vec![(vertex_stage, 6, item.buffer.clone(), offset)];
            if !direct {
                all.push((vertex_stage, 7, item.buffer.clone(), offset));
            }
            all.push((fragment_stage, 6, item.buffer.clone(), offset));
            all.extend(buffers);
            buffers = all;
        }
        (None, None) => {}
    }
    if let Some(m) = &instance_matrices {
        for (stage, slot, buffer, offset) in &mut buffers {
            if *stage == vertex_stage && *slot == 7 {
                *buffer = m.buffer.clone();
                *offset = 0;
            }
        }
    }
    // The generated pipelines bind in their Lisp declaration order (shaders/*.rays): ui.rays its
    // records as floats 0 and words 1, the affine 2, the atlas 3 (sampler 4); scene.rays its records
    // 0 and 1, surface 2, instances 3, attributes 4 and 5, the texture 6 (sampler 7), and for World
    // its block 6, image 7 (8), specular map 9 (10), camera map 11 (12) and sun map 13; marks.rays
    // Scene2's vertex words 0 and constants 1, a quad's constants 0 and its texture's argument
    // buffer 7.
    let regenerated = |buffers: Vec<(ShaderStage, i64, Buffer, i64)>,
                       textures: Vec<(ShaderStage, i64, Texture)>,
                       samplers: Vec<(ShaderStage, i64, Sampler)>,
                       buffers_to: &[((ShaderStage, i64), Vec<i64>)],
                       textures_to: &[(i64, i64)],
                       samplers_to: &[(i64, i64)]| {
        let mut b2 = Vec::new();
        for (stage, slot, b, o) in buffers {
            for s in rebind(buffers_to, stage, slot) {
                b2.push((stage, s, b.clone(), o));
            }
        }
        (
            b2,
            textures.into_iter().map(|(stage, slot, tx)| (stage, assoc(textures_to, slot), tx)).collect::<Vec<_>>(),
            samplers.into_iter().map(|(stage, slot, s)| (stage, assoc(samplers_to, slot), s)).collect::<Vec<_>>(),
        )
    };
    let v = vertex_stage;
    let f = fragment_stage;
    let scene3: Vec<((ShaderStage, i64), Vec<i64>)> =
        vec![((v, 0), vec![0, 1]), ((v, 6), vec![2]), ((f, 6), vec![2]), ((v, 7), vec![3]), ((v, 11), vec![4, 5])];
    let device_scene3 = |scene3: &Vec<((ShaderStage, i64), Vec<i64>)>| {
        // a device's positions at 0 alone, its normals (or the positions again) at 1
        let mut all = vec![((v, 0), vec![0])];
        all.extend(scene3[1..].iter().cloned());
        all
    };
    let (buffers, textures, samplers) = match family {
        Ui => regenerated(buffers, textures, samplers, &[((v, 0), vec![0, 1]), ((v, 6), vec![2])], &[(1, 3)], &[(2, 4)]),
        Scene2 | Scene2Textured => regenerated(buffers, textures, samplers, &[((v, 6), vec![1])], &[], &[]),
        Scene3 | Scene3Points if slot_gpu_vertices.is_some() => {
            regenerated(buffers, textures, samplers, &device_scene3(&scene3), &[(1, 6)], &[(2, 7)])
        }
        Scene3 | Scene3Points | Scene3Textured => regenerated(buffers, textures, samplers, &scene3, &[(1, 6)], &[(2, 7)]),
        Scene3World => {
            let base = if slot_gpu_vertices.is_some() { device_scene3(&scene3) } else { scene3 };
            let mut table = vec![((f, 3), vec![6])];
            table.extend(base);
            regenerated(buffers, textures, samplers, &table, &[(1, 7), (4, 9), (8, 13), (9, 11)], &[(2, 8), (5, 10), (10, 12)])
        }
        Marks | MarksFill | Scene3Volume => (buffers, textures, samplers),
    };
    let gpu_indices = slot_gpu_vertices.as_ref().and_then(|source| source.indices.clone());
    let index = {
        let (buffer, offset, count) = match gpu_indices {
            Some((buffer, count)) => (buffer, 0, count),
            None => (item.buffer.clone(), item.index_offset, item.index_count),
        };
        Some((IndexType::Uint32, buffer, offset, count))
    };
    let buffers = match slot_gpu_vertices.as_ref().and_then(|source| source.colors.clone()) {
        None => buffers,
        Some((colors, _)) => {
            let has_attributes = slot_vertex_attributes.is_some();
            let mut all = vec![(vertex_stage, 4, colors.clone(), 0)];
            if !has_attributes {
                all.push((vertex_stage, 5, colors, 0));
            }
            all.extend(buffers.into_iter().filter(|(stage, binding, _, _)| {
                *stage != vertex_stage || (*binding != 4 && (*binding != 5 || has_attributes))
            }));
            all
        }
    };
    let instances = instance_matrices.as_ref().map_or_else(|| match (family, &transform_uniforms) {
        (Scene3 | Scene3Points | Scene3Textured | Scene3World, Some(b)) if blen(b) > 5456 && (blen(b) - 5456).is_multiple_of(192) => {
            (blen(b) as i64 - 5456) / 192
        }
        _ => 1,
    }, |m| m.count);
    let driver_pipeline = value.pipelines[variant].pipeline.clone();
    Ok(PlanDraw {
        _instance_matrices: instance_matrices,
        opaque_strand,
        draw: BatchDraw {
            pipeline: driver_pipeline,
            buffers,
            primitive: item.primitive,
            index,
            vertex_start: 0,
            vertex_count: item.vertex_count,
            instances,
        },
        textures,
        samplers,
        resident,
        indirect: slot_gpu_vertices.as_ref().and_then(|source| source.indirect.clone()),
    })
}

fn batch_resources_of(value: &SceneExecution, draws: &[PlanDraw]) -> Vec<ResourceUse> {
    let mut seen_buffers: std::collections::HashSet<i64> = std::collections::HashSet::new();
    let mut seen_textures: std::collections::HashSet<i64> = std::collections::HashSet::new();
    let mut resources: Vec<ResourceUse> = Vec::new();
    let mut buffer = |b: &Buffer, resources: &mut Vec<ResourceUse>| {
        if seen_buffers.insert(backend::buffer_id(b)) {
            resources.push(ResourceUse::Buffer(b.clone()));
        }
    };
    let mut texture_seen = |tx: &Texture, resources: &mut Vec<ResourceUse>| {
        if seen_textures.insert(backend::texture_id(tx)) {
            resources.push(ResourceUse::Texture(tx.clone()));
        }
    };
    for draw in draws {
        for (_, _, b, _) in &draw.draw.buffers {
            buffer(b, &mut resources);
        }
        if let Some((_, b, _, _)) = &draw.draw.index {
            buffer(b, &mut resources);
        }
        if let Some((b, _)) = &draw.indirect {
            buffer(b, &mut resources);
        }
        for (_, _, tx) in &draw.textures {
            texture_seen(tx, &mut resources);
        }
        for tx in &draw.resident {
            texture_seen(tx, &mut resources);
        }
    }
    if let Some(pool) = &value.arguments {
        buffer(&pool.buffer, &mut resources);
    }
    resources
}

fn plan_batches(value: &mut SceneExecution) -> Result<Vec<Rc<BatchPlan>>, Error> {
    let length = value.prepared_scratch.length;
    let mut planned: Vec<Rc<BatchPlan>> = Vec::new();
    let mut first = true;
    let mut index = 0;
    while index < length {
        let (family, samples, state) = {
            let slot = &value.prepared_scratch.slots[index];
            (slot.family, slot.samples, slot.state.clone().expect("slot state"))
        };
        if let Some(ui) = value.prepared_scratch.slots[index].ui.clone() {
            let (width, height) = (value.configuration.physical_width, value.configuration.physical_height);
            let state = State { viewport: (0, 0, width, height), scissor: (0, 0, width, height), cull: Cull::CullNone, ..state };
            planned.push(Rc::new(BatchPlan {
                family, samples: 1, state, first, draws: vec![], driver_draws: vec![], resources: vec![],
                icb: RefCell::new(None), icb_capacity: Cell::new(0), ui: Some(ui),
            }));
            first = false;
            index += 1;
            continue;
        }
        let class_ = attachment_class(family);
        let mut next = index + 1;
        while next < length && next - (index + 1) < 65_535 {
            let slot = &value.prepared_scratch.slots[next];
            if slot.ui.is_none()
                && attachment_class(slot.family) == class_
                && slot.samples == samples
                && same_pass_state(class_, &state, slot.state.as_ref().expect("slot state"))
            {
                next += 1;
            } else {
                break;
            }
        }
        let mut draws: Vec<PlanDraw> = Vec::with_capacity(next - index);
        for slot_index in index..next {
            draws.push(plan_entry(value, slot_index)?);
        }
        let batch = BatchPlan {
            family,
            samples,
            state,
            first,
            driver_draws: draws.iter().map(|d| d.draw.clone()).collect(),
            resources: batch_resources_of(value, &draws),
            draws,
            icb: RefCell::new(None),
            icb_capacity: Cell::new(0),
            ui: None,
        };
        planned.push(Rc::new(batch));
        first = false;
        index = next;
    }
    if first {
        let width = value.configuration.physical_width;
        let height = value.configuration.physical_height;
        let state = State {
            viewport: (0, 0, width, height),
            scissor: (0, 0, width, height),
            cull: Cull::CullNone,
            depth_compare: Comparison::Always,
            depth_write: false,
            depth_load: Load::Load,
            depth_clear: 1.0,
            transform_uniforms: None,
        };
        planned.push(Rc::new(BatchPlan {
            family: Scene2,
            samples: 1,
            state,
            first: true,
            draws: vec![],
            driver_draws: vec![],
            resources: vec![],
            icb: RefCell::new(None),
            icb_capacity: Cell::new(0),
            ui: None,
        }));
    }
    Ok(planned)
}

fn fill_signature_scratch(value: &mut SceneExecution) {
    let n = value.prepared_scratch.length;
    value.signature_scratch.clear();
    value.signature_scratch.extend(value.prepared_scratch.slots[..n].iter().map(automatic_signature));
}

fn signatures_rc(scratch: &mut Vec<AutomaticSignature>) -> Rc<[AutomaticSignature]> {
    Rc::from(scratch.as_slice())
}

fn store_signatures(dest: &mut Rc<[AutomaticSignature]>, scratch: &[AutomaticSignature]) {
    if Rc::strong_count(dest) == 1 && dest.len() == scratch.len() {
        if let Some(slots) = Rc::get_mut(dest) {
            slots.clone_from_slice(scratch);
            return;
        }
    }
    *dest = Rc::from(scratch);
}

fn finish_prepared_frame(
    value: &mut SceneExecution,
    frame: Acquired,
    clear: (f64, f64, f64, f64),
    prepared_key: &Option<(String, i64)>,
    draw_count: i64,
    uniform_slices: Vec<Option<UniformSlice>>,
    after_prepare: &mut dyn FnMut(),
) -> Result<bool, Error> {
    after_prepare();
    fill_signature_scratch(value);
    let hit = match &value.automatic_submission {
        Some(plan)
            if plan.clear == clear
                && plan.gpu_vertices.iter().all(gpu_vertices_valid)
                && plan.payloads.as_ref() == value.signature_scratch.as_slice() =>
        {
            Some(plan.clone())
        }
        _ => None,
    };
    if let Some(plan) = hit {
        value.automatic_candidate = None;
        value.icb_stats.hits += 1;
        clear_prepared_scratch(&mut value.prepared_scratch);
        // A prepared key claims the identical automatic plan, so its replay works.
        if let Some((identity, version)) = prepared_key {
            value.automatic_submission = None;
            value.prepared_submission = Some(PreparedSubmission {
                identity: identity.clone(),
                version: *version,
                draw_count,
                plan: plan.clone(),
            });
        }
        return encode_frame(value, &frame, clear, &plan.batches).map(|()| true);
    }
    // Shape-compatible (resource identities may move; pipelines/counts/buffer ids stay): patch the
    // retained batches in place and keep ICBs whose draw parameters still match.
    let shape_hit = value.automatic_submission.as_ref().is_some_and(|plan| {
        plan.clear == clear
            && plan.gpu_vertices.iter().all(gpu_vertices_valid)
            && same_plan_shape(&plan.payloads, &value.signature_scratch)
    });
    if shape_hit {
        let mut plan_rc = value.automatic_submission.take().expect("shape_hit");
        let plan = Rc::make_mut(&mut plan_rc);
        if patch_retained_plan(value, plan).is_ok() {
            plan.clear = clear;
            store_signatures(&mut plan.payloads, &value.signature_scratch);
            plan.gpu_vertices.clear();
            for slot in value.prepared_scratch.slots[..value.prepared_scratch.length].iter().rev() {
                if let Some(gpu) = slot.gpu_vertices.clone() {
                    plan.gpu_vertices.push(gpu);
                }
            }
            value.icb_stats.hits += 1;
            clear_prepared_scratch(&mut value.prepared_scratch);
            encode_frame(value, &frame, clear, &plan.batches)?;
            value.previous_uniforms = uniform_slices;
            if let Some((identity, version)) = prepared_key {
                value.prepared_submission = Some(PreparedSubmission {
                    identity: identity.clone(),
                    version: *version,
                    draw_count,
                    plan: plan_rc,
                });
            } else {
                value.automatic_submission = Some(plan_rc);
                value.automatic_candidate = None;
            }
            return Ok(true);
        }
        // Patch refused: put the plan back so the miss path can recycle its ICBs.
        value.automatic_submission = Some(plan_rc);
    }
    value.icb_stats.misses += 1;
    let admit = value.automatic_candidate.as_ref().is_some_and(|c| {
        c.clear == clear && c.payloads.as_ref() == value.signature_scratch.as_slice()
    });
    // a plan nothing keeps (a frame unlike the last, without a prepared key) is encoded only
    let retained = prepared_key.is_some() || admit;
    let plan_batches_ = match plan_batches(value) {
        Ok(planned) => planned,
        Err(e) => {
            discard(&frame);
            return Err(e);
        }
    };
    let gpu_vertices: Vec<GpuVertices> = if retained {
        value.prepared_scratch.slots[..value.prepared_scratch.length].iter().rev().filter_map(|slot| slot.gpu_vertices.clone()).collect()
    } else {
        Vec::new()
    };
    clear_prepared_scratch(&mut value.prepared_scratch);
    encode_frame(value, &frame, clear, &plan_batches_)?;
    value.previous_uniforms = uniform_slices;
    let signatures = signatures_rc(&mut value.signature_scratch);
    let plan = retained.then(|| {
        Rc::new(ReplayPlan { clear, payloads: signatures.clone(), batches: plan_batches_, gpu_vertices })
    });
    if let Some(plan) = &plan {
        for batch in &plan.batches {
            if let Err(e) = build_icb(value, batch) {
                value.icb_stats.failures += 1;
                value.icb_stats.last_failure = Some(error::to_string(&e));
            }
        }
    }
    if let Some((identity, version)) = prepared_key {
        value.prepared_submission = Some(PreparedSubmission {
            identity: identity.clone(),
            version: *version,
            draw_count,
            plan: plan.clone().expect("a prepared key retains its plan"),
        });
    }
    let old = value.automatic_submission.take();
    drop_plan(value, old);
    if admit {
        value.automatic_submission = plan;
        value.automatic_candidate = None;
    } else {
        value.automatic_submission = None;
        value.automatic_candidate = Some(AutomaticCandidate { clear, payloads: signatures });
    }
    Ok(true)
}

/// Evicted and oversize resources are valid through this synchronous submission, but not through
/// another replay. Retained plans borrow cache resources; drop both replay paths before releasing
/// any of them, including on preparation/submission failure.
fn finish_submit(value: &mut SceneExecution, deferred_items: Vec<Deferred>, result: Result<bool, Error>) -> Result<bool, Error> {
    let retired_pending = {
        let r = value.retired.borrow();
        !r.buffers.is_empty() || !r.textures.is_empty()
    };
    // Dropping retained plans because a mesh/page was replaced is correct; recycling an ICB into the
    // pool must not itself clear the plan that still encodes with a pooled-or-live ICB.
    if !deferred_items.is_empty() || retired_pending {
        drop_plans(value);
    }
    for item in deferred_items.iter().rev() {
        match item {
            Deferred::Buffer(b) => {
                let _ = backend::destroy_buffer(b);
            }
            Deferred::Texture(tx) => {
                let _ = backend::destroy_texture(tx);
            }
        }
    }
    drain_retired(&value.retired, &mut |b| drop(backend::destroy_buffer(b)), &mut |tx| drop(backend::destroy_texture(tx)));
    release_texture_staging(value);
    result
}

/// `prepared`: an identity and version under which this run is kept; `after_prepare` runs once the
/// draws are prepared (or refused); `clear` defaults to transparent black.
pub fn submit(
    prepared: Option<(String, i64)>,
    after_prepare: &mut dyn FnMut(),
    clear: Option<(f64, f64, f64, f64)>,
    value: &mut SceneExecution,
    draws: &[Draw],
) -> Result<bool, Error> {
    let clear = clear.unwrap_or((0.0, 0.0, 0.0, 0.0));
    if value.dead {
        after_prepare();
        return Err(failure_error("Renderer.submit", ErrorKind::StaleHandle, "renderer is destroyed"));
    }
    if draws.len() > PREPARED_SCRATCH_CAPACITY {
        after_prepare();
        return Err(failure_error("Renderer.submit", ErrorKind::Capacity, "one submission exceeds the bounded prepared-draw capacity"));
    }
    if let (Some((identity, version)), Some(cached)) = (&prepared, &value.prepared_submission)
        && cached.identity == *identity && cached.version == *version && cached.plan.clear == clear {
            let plan = cached.plan.clone();
            after_prepare();
            return replay_plan(value, &plan);
        }
    // Same prepared identity with a new version: keep the prior plan for same-shape patching
    // instead of destroying its ICBs before finish_prepared_frame can reuse them.
    let old = value.prepared_submission.take();
    match (old, &prepared) {
        (Some(cached), Some((identity, _))) if cached.identity == *identity => {
            let prior_auto = value.automatic_submission.take();
            drop_plan(value, prior_auto);
            value.automatic_submission = Some(cached.plan);
        }
        (Some(cached), _) => drop_plan(value, Some(cached.plan)),
        (None, _) => {}
    }
    let prepared_key = prepared.clone();
    let draws = match resolve_prepared(value, &prepared, draws) {
        Ok(draws) => draws,
        Err(e) => {
            after_prepare();
            return Err(e);
        }
    };
    // An empty mesh (a zero-length line, a zero-radius circle) draws nothing: skip it instead of
    // failing the whole frame.
    let draws: Vec<Draw> = draws.into_iter().filter(|entry| entry.ui.is_some() || (entry.draw.mesh.vertex_count > 0 && entry.draw.mesh.index_count > 0)).collect();
    let valid_mesh = |mesh: &Mesh| {
        !mesh.key.is_empty()
            && mesh.vertex_count > 0
            && mesh.index_count > 0
            && valid_index_length(mesh)
            && (mesh.shared_vertices.is_none() || blen(&mesh.vertices)==0)
            && (mesh.vertex_bytes_len() + blen(&mesh.indices) > 0 || matches!(mesh.key, MeshKey::GpuVertices { .. }))
    };
    let supported = draws.iter().all(|entry| find_pipeline(value, entry.family, entry.blend, entry.samples).is_some());
    let valid = draws.iter().all(|entry| {
        [1, 4, 9, 16].contains(&entry.samples)
            && (entry.ui.is_some() || valid_mesh(&entry.draw.mesh))
            && entry.texture.as_ref().is_none_or(|texture| valid_texture_3d(texture, volume_depth_of(entry)))
            // a Scene2 mesh is untextured, a Scene2 quad samples its texture
            && match entry.family {
                Scene2 => entry.texture.is_none(),
                Scene2Textured => entry.texture.is_some(),
                _ => true,
            }
            && valid_vertex_attributes(entry)
            && entry
                .auxiliary
                .as_ref()
                .is_none_or(|source| !source.key.is_empty() && blen(&source.buffer) > 0 && valid_texture(&source.texture))
    });
    if !supported {
        after_prepare();
        return Err(failure_error("Renderer.submit", ErrorKind::Unsupported, "pipeline family/blend variant is unavailable"));
    }
    if !valid {
        after_prepare();
        return Err(failure_error("Renderer.submit", ErrorKind::InvalidArgument, "draw resource preflight failed"));
    }
    let mut deferred_items: Vec<Deferred> = Vec::new();
    clear_prepared_scratch(&mut value.prepared_scratch);
    value.frame += 1;
    if let Err(e) = ensure_prepared_scratch(&mut value.prepared_scratch, draws.len()) {
        after_prepare();
        return finish_submit(value, deferred_items, Err(e));
    }
    let result = submit_prepared(value, &mut deferred_items, &prepared_key, clear, &draws, after_prepare);
    clear_prepared_scratch(&mut value.prepared_scratch);
    finish_submit(value, deferred_items, result)
}

struct DrawMode {
    scene2: bool,
    affine: bool,
    scene3_transform: bool,
    source: Option<Bytes>,
}

fn submit_prepared(
    value: &mut SceneExecution,
    defer: &mut Vec<Deferred>,
    prepared_key: &Option<(String, i64)>,
    clear: (f64, f64, f64, f64),
    draws: &[Draw],
    after_prepare: &mut dyn FnMut(),
) -> Result<bool, Error> {
    let modes: Vec<DrawMode> = draws
        .iter()
        .map(|entry| {
            let family = entry.family;
            let draw = &entry.draw;
            let scene2 = family == Scene2 || family == Scene2Textured;
            let affine = (family == Ui || family == Marks || family == MarksFill)
                && draw.state.transform_uniforms.as_ref().is_some_and(|b| blen(b) == 24 || blen(b) == 48);
            let scene3_transform = !scene2
                && draw.state.transform_uniforms.as_ref().is_some_and(|b| {
                    (family == Scene3Volume && blen(b) == VOLUME_UNIFORM_BYTES)
                        || (blen(b) >= 5456 && (blen(b) - 5456).is_multiple_of(192))
                });
            // a Scene2 mesh binds constants; a quad's are its vertices
            let source = if family == Scene2 {
                Some(geometry_constants(draw.state.transform_uniforms.as_ref()))
            } else if scene2 {
                None
            } else if affine || scene3_transform {
                draw.state.transform_uniforms.clone()
            } else {
                None
            };
            DrawMode { scene2, affine, scene3_transform, source }
        })
        .collect();
    let sources: Vec<Option<Bytes>> = modes.iter().map(|m| m.source.clone()).collect();
    let frame = match acquire(value) {
        Err(e) => {
            after_prepare();
            return Err(e);
        }
        Ok(Acquisition::Skipped) => {
            after_prepare();
            return Ok(false);
        }
        Ok(Acquisition::Acquired(frame)) => frame,
    };
    let uniform_slices = match prepare_uniforms(value, defer, &sources) {
        Ok(uniforms) => uniforms,
        Err(e) => {
            after_prepare();
            discard(&frame);
            return Err(e);
        }
    };
    if let Err(e) = prepare_all(value, defer, draws, &modes, &uniform_slices) {
        after_prepare();
        discard(&frame);
        return Err(e);
    }
    if let Err(e) = render_sun(value) {
        after_prepare();
        discard(&frame);
        return Err(e);
    }
    if let Err(e) = render_volume_depth(value) {
        after_prepare();
        discard(&frame);
        return Err(e);
    }
    if let Err(e) = render_device_volumes(value) {
        after_prepare();
        discard(&frame);
        return Err(e);
    }
    if let Err(e) = render_volume_lights(value) {
        after_prepare();
        discard(&frame);
        return Err(e);
    }
    finish_prepared_frame(value, frame, clear, prepared_key, draws.len() as i64, uniform_slices, after_prepare)
}

fn prepare_all(
    value: &mut SceneExecution,
    defer: &mut Vec<Deferred>,
    draws: &[Draw],
    modes: &[DrawMode],
    uniform_slices: &[Option<UniformSlice>],
) -> Result<(), Error> {
    for entry in draws {
        let position = value.prepared_scratch.length;
        if let Some(ui) = &entry.ui {
            let slot = &mut value.prepared_scratch.slots[position];
            slot.family = entry.family;
            slot.blend = entry.blend;
            slot.samples = 1;
            slot.state = Some(entry.draw.state.clone());
            slot.ui = Some(ui.clone());
            value.prepared_scratch.length += 1;
            continue;
        }
        let mode = &modes[position];
        let (family, draw) = (entry.family, &entry.draw);
        let gpu_vertices = resolve_gpu_vertices(value, entry)?;
        let borrowed_indices;
        let cpu_mesh = if gpu_vertices.as_ref().is_some_and(|source| source.indices.is_none()) {
            borrowed_indices = Mesh {
                key: MeshKey::Host(format!(
                    "gpu:indices:{}{}",
                    draw.mesh.vertex_count,
                    match family {
                        Scene3 | Scene3Points => ":scene3",
                        _ => "",
                    }
                )),
                ..draw.mesh.clone()
            };
            &borrowed_indices
        } else {
            &draw.mesh
        };
        let uniforms = if mode.scene2 || mode.affine || mode.scene3_transform { None } else { draw.state.transform_uniforms.as_ref() };
        let mesh_ = prepare(value, uniforms, mode.scene3_transform, cpu_mesh)?;
        let attributes = match &entry.vertex_attributes {
            None => None,
            Some((_, b)) if blen(b) == 0 => None,
            Some((key, b)) => Some(prepare_storage(value, key, b)?),
        };
        let uniform = uniform_slices[position].clone();
        let vol_depth = volume_depth_of(entry);
        let texture = match &entry.texture {
            Some(source) => {
                let cached = prepare_texture(value, defer, source, vol_depth)?;
                Some((source.clone(), cached))
            }
            None => None,
        };
        let (auxiliary, environment) = match &entry.auxiliary {
            None => (None, None),
            Some(source) => {
                let buffer = prepare_auxiliary(value, source)?;
                let texture2 = prepare_texture(value, defer, &source.texture, None)?;
                let environment = match &source.environment {
                    None => None,
                    Some(environment) => Some((environment.clone(), prepare_texture(value, defer, environment, None)?)),
                };
                (Some((source.clone(), buffer, texture2)), environment)
            }
        };
        let slot = &mut value.prepared_scratch.slots[position];
        slot.family = family;
        slot.blend = entry.blend;
        slot.samples = entry.samples;
        slot.state = Some(draw.state.clone());
        slot.texture = texture;
        slot.auxiliary = auxiliary;
        slot.environment = environment;
        slot.mesh = Some(mesh_);
        slot.uniform = uniform;
        slot.vertex_attributes = attributes;
        slot.gpu_vertices = gpu_vertices;
        slot.instance_matrices = entry.instance_matrices.clone();
        value.prepared_scratch.length += 1;
    }
    Ok(())
}

pub fn replay_prepared_sampled_resources(
    clear: Option<(f64, f64, f64, f64)>,
    identity: &str,
    version: i64,
    value: &mut SceneExecution,
) -> Result<Option<(bool, i64)>, Error> {
    let clear = clear.unwrap_or((0.0, 0.0, 0.0, 0.0));
    if value.dead {
        return Err(failure_error("Scene_execution.replay_prepared_sampled_resources", ErrorKind::StaleHandle, "renderer is destroyed"));
    }
    let cached = match &value.prepared_submission {
        Some(cached) if cached.identity == identity && cached.version == version && cached.plan.clear == clear => {
            Some((cached.plan.clone(), cached.draw_count))
        }
        _ => None,
    };
    match cached {
        Some((plan, count)) => replay_plan(value, &plan).map(|presented| Some((presented, count))),
        None => Ok(None),
    }
}

pub fn resize(value: &mut SceneExecution, configuration: &Configuration) -> Result<(), Error> {
    let _ = settle(value);
    drop_plans(value);
    let mut samples: Vec<i64> = value.pipelines.iter().map(|variant| variant.samples).collect();
    samples.sort();
    samples.dedup();
    let target = allocate_target(&value.device, configuration)?;
    let mut attachments = scene_attachment_pool::create(&value.device, configuration, &samples);
    for (kind_, samples, passing, _) in scene_attachment_pool::allocated(&value.attachments) {
        if let Err(e) = scene_attachment_pool::acquire(&mut attachments, passing, kind_, samples) {
            let _ = backend::destroy_texture(&target);
            scene_attachment_pool::destroy(&mut attachments);
            return Err(e);
        }
    }
    if let Some(surface) = &value.surface
        && let Err(e) = backend::configure(surface, configuration.clone()) {
            let _ = backend::destroy_texture(&target);
            scene_attachment_pool::destroy(&mut attachments);
            return Err(e);
        }
    // The passes own the old target and its attachments until the pass wrappers are released.
    value.frame_passes = [None, None];
    *value.ui_reopen_pass.get_mut() = None;
    let old = std::mem::replace(&mut value.target, target);
    let mut old_attachments = std::mem::replace(&mut value.attachments, attachments);
    if let Some(target) = &mut value.volume_depth {
        if let Some(color) = target.color.take() {
            let _ = backend::destroy_texture(&color);
        }
        if let Some(depth) = target.depth.take() {
            let _ = backend::destroy_texture(&depth);
        }
        target.width = 0;
        target.height = 0;
    }
    value.volume_depth_valid = false;
    value.configuration = configuration.clone();
    scene_attachment_pool::destroy(&mut old_attachments);
    backend::destroy_texture(&old)
}

pub fn upload_bytes(value: &SceneExecution) -> i64 {
    value.uploaded
}

pub mod private {
    use super::*;

    pub use super::{create_gpu_vertices_owner, GpuVertices, GpuVerticesOwner, register_gpu_vertices, unregister_gpu_vertices};

    pub fn uniform_capacity(value: &SceneExecution) -> i64 {
        value.uniform_pages[0].as_ref().map_or(0, |page| page.capacity)
    }

    pub const UNIFORM_SHRINK_AFTER: i64 = UNIFORM_SHRINK_AFTER_FRAMES;

    /// What the texture upload scratch holds, on the device and on the host each.
    pub fn staging_bytes(value: &SceneExecution) -> i64 {
        value.texture_upload_scratch.as_ref().map_or(0, |scratch| scratch.size)
    }

    /// Whether the device has memoryless attachments, and how many the pool holds that ask for them.
    pub fn memoryless_attachments(value: &SceneExecution) -> (bool, i64) {
        (
            caps::has(&backend::capabilities(&value.device), &Feature::MemorylessAttachments),
            scene_attachment_pool::allocated(&value.attachments).iter().filter(|(_, _, passing, _)| *passing).count() as i64,
        )
    }

    pub fn gpu_vertices_owner(value: &SceneExecution) -> super::GpuVerticesOwner {
        value.gpu_vertices.clone()
    }

    /// A live, valid registration's buffer, extra buffers and vertex count (initial domain).
    pub fn find_gpu_vertices(owner: &super::GpuVerticesOwner, key: &str) -> Option<(Buffer, Vec<Buffer>, i64)> {
        let found = owner.borrow().gpu_vertex_registry.get(key).cloned();
        match found {
            Some(source) if gpu_vertices_valid(&source) => Some((source.buffer.clone(), source.extra.clone(), source.vertex_count)),
            _ => None,
        }
    }

    /// A live, valid registration's borrowed indices (count) and colours (width).
    pub fn find_gpu_streams(owner: &super::GpuVerticesOwner, key: &str) -> Option<(Option<(Buffer, i64)>, Option<(Buffer, i64)>)> {
        let found = owner.borrow().gpu_vertex_registry.get(key).cloned();
        match found {
            Some(source) if gpu_vertices_valid(&source) => Some((source.indices.clone(), source.colors.clone())),
            _ => None,
        }
    }

    /// A live, valid registration's producer-owned index-content stamp (0: none).
    pub fn find_gpu_topology(owner: &super::GpuVerticesOwner, key: &str) -> u64 {
        match owner.borrow().gpu_vertex_registry.get(key) {
            Some(source) if gpu_vertices_valid(source) => source.topology.get(),
            _ => 0,
        }
    }

    pub fn gpu_vertex_count_for_test(owner: &super::GpuVerticesOwner) -> i64 {
        owner.borrow().gpu_vertex_registry.len() as i64
    }

    pub fn cache_count_for_report(value: &mut SceneExecution) -> i64 {
        side_lru::length(&mut value.cache)
    }

    pub fn prepared_key_for_test(value: &SceneExecution) -> Option<(String, i64)> {
        value.prepared_submission.as_ref().map(|p| (p.identity.clone(), p.version))
    }

    pub fn previous_uniform_lens_for_test(value: &SceneExecution) -> Vec<Option<usize>> {
        value.previous_uniforms.iter().map(|s| s.as_ref().map(|u| u.length)).collect()
    }

    /// Mesh buffer id, uniform buffer id, uniform offset, vertex/index counts for the last automatic candidate.
    pub fn candidate_shape_for_test(value: &SceneExecution) -> Option<Vec<(i64, Option<i64>, Option<i64>, i64, i64)>> {
        value.automatic_candidate.as_ref().map(|c| {
            c.payloads
                .iter()
                .map(|s| (s.buffer, s.uniform_buffer, s.uniform_offset, s.vertex_count, s.index_count))
                .collect()
        })
    }

    /// The number of draws the renderer encodes for these, after merging neighbours; -1 on error.
    pub fn coalesced_draws_for_test(draws: &[Draw]) -> i64 {
        coalesce_draws(draws).map_or(-1, |draws| draws.len() as i64)
    }
}

/// Indirect-command replay plans: one automatic plan admitted after two identical frames and one
/// identity-keyed prepared plan.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RetainedStats {
    pub hits: i64,
    pub misses: i64,
    /// Indirect command buffers created or re-encoded (pool reuse still counts as a build when
    /// re-encoded; a warm uniform-only frame should not increase this after admit).
    pub builds: i64,
}

pub fn retained_stats(value: &SceneExecution) -> RetainedStats {
    RetainedStats { hits: value.icb_stats.hits, misses: value.icb_stats.misses, builds: value.icb_stats.builds }
}

pub fn pipeline_count(value: &SceneExecution) -> i64 {
    value.pipelines.len() as i64
}

pub fn read_pixels(value: &mut SceneExecution, bytes_per_row: i64) -> Result<Vec<u8>, Error> {
    settle(value)?;
    backend::read_texture(&value.target, bytes_per_row)
}

/// Every owned handle is released; the first failure is reported after the remaining releases and
/// device teardown have run.
pub fn destroy(value: &mut SceneExecution) -> Result<(), Error> {
    if value.dead {
        return Ok(());
    }
    let _ = settle(value);
    value.dead = true;
    value.frame_commands = None;
    value.frame_passes = [None, None];
    value.ui_reopen_pass = RefCell::new(None);
    let mut first: Option<Error> = None;
    let record = |result: Result<(), Error>, first: &mut Option<Error>| {
        if let Err(e) = result
            && first.is_none() {
                *first = Some(e);
            }
    };
    let named = |name: &str, result: Result<(), Error>, first: &mut Option<Error>| {
        if let Err(mut e) = result {
            e.message = format!("{} ({})", e.message, name);
            if first.is_none() {
                *first = Some(e);
            }
        }
    };
    side_lru::clear(&mut value.prepared_cache);
    drop_plans(value);
    clear_prepared_scratch(&mut value.prepared_scratch);
    value.prepared_scratch.slots = Vec::new();
    for variant in &mut value.pipelines {
        if let Some(argument) = variant.argument.take() {
            record(backend::destroy_argument(&argument), &mut first);
        }
    }
    side_lru::clear(&mut value.cache);
    value.previous_uniforms = Vec::new();
    value.uniform_staging.clear();
    if let Some((staging, _)) = value.buffer_staging.take() {
        named("buffer staging", backend::destroy_buffer(&staging), &mut first);
    }
    for page in value.uniform_pages.iter_mut() {
        if let Some(page) = page.take() {
            mem::release(uniform_owner(), page.capacity);
            named("uniform page", backend::destroy_buffer(&page.buffer), &mut first);
        }
    }
    side_lru::clear(&mut value.auxiliary_cache);
    side_lru::clear(&mut value.texture_cache);
    {
        let mut buffer_results: Vec<Result<(), Error>> = Vec::new();
        let mut texture_results: Vec<Result<(), Error>> = Vec::new();
        drain_retired(
            &value.retired,
            &mut |b| buffer_results.push(backend::destroy_buffer(b)),
            &mut |tx| texture_results.push(backend::destroy_texture(tx)),
        );
        for result in buffer_results {
            named("mesh or auxiliary", result, &mut first);
        }
        for result in texture_results {
            record(result, &mut first);
        }
    }
    if let Some(scratch) = value.texture_upload_scratch.take() {
        record(backend::destroy_buffer(&scratch.buffer), &mut first);
    }
    if let Some(pool) = value.arguments.take() {
        named("argument page", backend::destroy_buffer(&pool.buffer), &mut first);
    }
    for (_, sampler) in std::mem::take(&mut value.samplers) {
        record(backend::destroy_sampler(&sampler), &mut first);
    }
    if let Some((tag, shade)) = value.strand_visibility.take() {
        record(backend::destroy_pipeline(&shade), &mut first);
        record(backend::destroy_pipeline(&tag), &mut first);
    }
    if let Some(sun) = value.sun.take() {
        record(backend::destroy_texture(&sun.color), &mut first);
        record(backend::destroy_texture(&sun.depth), &mut first);
        record(backend::destroy_pipeline(&sun.pipeline), &mut first);
    }
    if let Some(vd) = value.volume_depth.take() {
        if let Some(color) = vd.color {
            record(backend::destroy_texture(&color), &mut first);
        }
        if let Some(depth) = vd.depth {
            record(backend::destroy_texture(&depth), &mut first);
        }
        record(backend::destroy_pipeline(&vd.pipeline), &mut first);
    }
    if let Some(preview) = value.volume_preview.take() {
        if let Some((_, _, target)) = preview.target {
            record(backend::destroy_texture(&target), &mut first);
        }
        record(backend::destroy_pipeline(&preview.march), &mut first);
        record(backend::destroy_pipeline(&preview.compose), &mut first);
    }
    if let Some(vl) = value.volume_light.take() {
        for (_, texture) in vl.outputs {
            record(backend::destroy_texture(&texture), &mut first);
        }
        for d in std::mem::take(&mut value.device_volumes) {
            record(backend::destroy_texture(&d.texture), &mut first);
            record(backend::destroy_buffer(&d.bricks), &mut first);
            record(backend::destroy_buffer(&d.texels), &mut first);
        }
        record(backend::destroy_pipeline(&vl.pipeline), &mut first);
        record(backend::destroy_library(&vl.library), &mut first);
    }
    value.volume_flow_bake = None;
    scene_attachment_pool::destroy(&mut value.attachments);
    record(backend::destroy_texture(&value.target), &mut first);
    for variant in &value.pipelines {
        record(backend::destroy_pipeline(&variant.pipeline), &mut first);
    }
    if let Some(surface) = &value.surface {
        record(backend::destroy_surface(surface), &mut first);
    }
    record(backend::destroy_queue(&value.queue), &mut first);
    if value.owns_device {
        run_release_hooks();
        record(backend::destroy_device(&value.device), &mut first);
    }
    match first {
        Some(mut e) => {
            e.message = format!(
                "{}{}",
                e.message,
                match &value.icb_stats.last_failure {
                    Some(text) => format!(" [plans: {}]", text),
                    None => String::new(),
                }
            );
            Err(e)
        }
        None => Ok(()),
    }
}

#[cfg(test)]
#[path = "test_prepared_scene3.rs"]
mod test_prepared_scene3;
