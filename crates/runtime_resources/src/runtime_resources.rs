//! Target-neutral owned resource snapshots for the SDL3 migration.
use ogpu_core::backend::{self, Texture};
use ogpu_core::error as oerror;
use ogpu_core::error::ErrorKind;
use ogpu_core::types::{TextureFormat, TextureUsage};
use std::cell::RefCell;
use std::rc::{Rc, Weak};
use std::sync::atomic::{AtomicI64, Ordering};


pub type Error = ogpu_core::error::Error;

/// A shared immutable byte buffer, compared by physical equality (`Rc::ptr_eq`) in the storage
/// hand-over between canvases and images. Image and canvas storage is written in place only through
/// [`unique`], which copies first when a lease or mirror still holds the buffer.

pub type Bytes = Rc<Vec<u8>>;


const MAX_INT: i64 = i64::MAX;

pub fn pp_error(formatter: &mut dyn std::fmt::Write, e: &Error) {
    oerror::pp(formatter, e)
}

fn err_value(operation: &str, kind: ErrorKind, message: &str) -> Error {
    oerror::make(operation, kind, message)
}

fn new_bytes(v: Vec<u8>) -> Bytes {
    Rc::new(v)
}

pub fn byte_buffer(operation: &str, length: usize) -> Result<Vec<u8>, Error> {
    let mut value = Vec::new();
    value.try_reserve_exact(length).map_err(|_| err_value(operation, ErrorKind::Capacity, "pixel storage exceeds available memory"))?;
    Ok(value)
}

pub fn copy_bytes(operation: &str, source: &[u8]) -> Result<Bytes, Error> {
    Ok(new_bytes(copy_buffer(operation, source)?))
}

fn copy_buffer(operation: &str, source: &[u8]) -> Result<Vec<u8>, Error> {
    let mut value = byte_buffer(operation, source.len())?;
    value.extend_from_slice(source);
    Ok(value)
}

/// The buffer's bytes for writing: written in place when this is the only holder, else copied into
/// a fresh buffer first.
fn unique(b: &mut Bytes) -> Result<&mut [u8], Error> {
    if Rc::get_mut(b).is_none() {
        *b = copy_bytes("Resources.unique", b)?;
    }
    Ok(Rc::get_mut(b).expect("a fresh buffer is unique"))
}

// ---------------------------------------------------------------------------------------------
// Files
// ---------------------------------------------------------------------------------------------

/// Create a directory and its parents, or return the filesystem error.
pub fn ensure_directory(path: &str) -> Result<(), String> {
    if path.is_empty() || path == "." {
        return Ok(());
    }
    match std::fs::metadata(path) {
        Ok(meta) if meta.is_dir() => Ok(()),
        Ok(_) => Err(format!("{path}: not a directory")),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            let parent = match std::path::Path::new(path).parent() {
                Some(p) if p.as_os_str().is_empty() => ".".to_string(),
                Some(p) => p.to_string_lossy().into_owned(),
                None => return Err(format!("{path}: no parent directory")),
            };
            if parent == path {
                return Err(format!("{path}: no parent directory"));
            }
            ensure_directory(&parent)?;
            match std::fs::create_dir(path) {
                Ok(()) => Ok(()),
                Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => ensure_directory(path),
                Err(e) => Err(format!("{path}: {e}")),
            }
        }
        Err(e) => Err(format!("{path}: {e}")),
    }
}

static TEMPORARY: AtomicI64 = AtomicI64::new(0);

/// Let a writer fill a temporary file beside `filename`, then sync and atomically replace it.
pub fn write_atomic(filename: &str, write: &dyn Fn(&str) -> Result<(), String>) -> Result<(), String> {
    let filename = match std::fs::canonicalize(filename) {
        Ok(p) => {
            let p = p.to_string_lossy().into_owned();
            p.strip_prefix(r"\\?\").map(str::to_owned).unwrap_or(p)
        }
        Err(_) => filename.to_owned(),
    };
    let directory = match std::path::Path::new(&filename).parent() {
        Some(p) if p.as_os_str().is_empty() => ".".to_string(),
        Some(p) => p.to_string_lossy().into_owned(),
        None => ".".to_string(),
    };
    ensure_directory(&directory)?;
    let unique = TEMPORARY.fetch_add(1, Ordering::Relaxed);
    let temporary = std::path::Path::new(&directory)
        .join(format!(".rays-{:x}{:x}.tmp", std::process::id(), unique))
        .to_string_lossy()
        .into_owned();
    std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&temporary)
        .map_err(|e| e.to_string())?;
    let finish = || -> Result<(), String> {
        write(&temporary)?;
        // write access: Windows' FlushFileBuffers refuses a read-only handle
        let file = std::fs::OpenOptions::new().write(true).open(&temporary).map_err(|e| e.to_string())?;
        file.sync_all().map_err(|e| e.to_string())?;
        drop(file);
        std::fs::rename(&temporary, &filename).map_err(|e| e.to_string())
    };
    let result = finish();
    let _ = std::fs::remove_file(&temporary);
    result
}

/// Write text through a synced temporary file and atomic rename.
pub fn write_text(filename: &str, text: &str) -> Result<(), String> {
    write_atomic(filename, &|temporary| std::fs::write(temporary, text).map_err(|e| e.to_string()))
}

fn enter(operation: &str) -> Result<(), Error> {
    if !sdl3::thread::is_initial_domain() || !sdl3::thread::is_sdl_main_thread() {
        Err(err_value(operation, ErrorKind::WrongDomain, "resource operation requires the initial SDL domain"))
    } else {
        Ok(())
    }
}

static NEXT: AtomicI64 = AtomicI64::new(1);

fn fresh_identity() -> i64 {
    NEXT.fetch_add(1, Ordering::SeqCst)
}

fn valid_storage(width: i64, height: i64, length: usize) -> bool {
    width > 0
        && height > 0
        && width <= MAX_INT / 4
        && height <= MAX_INT / (width * 4)
        && length as i64 == width * height * 4
}

// ---------------------------------------------------------------------------------------------
// Image
// ---------------------------------------------------------------------------------------------

pub mod image {
    use super::*;

    /// A borrowed, generation-validated texture source.

    pub type GpuSourceFn = Rc<dyn Fn() -> Option<Texture>>;


    #[derive(Clone)]
    pub struct GpuSource {
        texture: Texture,
        borrow: GpuSourceFn,
    }


    pub struct ImageData {
        identity: i64,
        generation: i64,
        width: i64,
        height: i64,
        rgba: Bytes,
        spare: Option<Bytes>,
        leases: Vec<(Bytes, i64)>,
        gpu: Option<GpuSource>,
        readbacks: i64,
        pub(crate) canvas_owner: Option<i64>,
        canvas_returns: Vec<(Bytes, Rc<dyn Fn(&Bytes)>)>,
        pub(crate) dead: bool,
    }

    #[derive(Clone)]
    pub struct Image(pub(crate) Rc<RefCell<ImageData>>);


    pub struct Lease {
        owner: Image,
        bytes: Bytes,
        released: bool,
    }

    pub fn identity(x: &Image) -> i64 {
        x.0.borrow().identity
    }
    pub fn generation(x: &Image) -> i64 {
        x.0.borrow().generation
    }
    pub fn destroyed(x: &Image) -> bool {
        x.0.borrow().dead
    }

    fn check(op: &str, x: &Image) -> Result<(), Error> {
        enter(op)?;
        if x.0.borrow().dead { Err(err_value(op, ErrorKind::Destroyed, "image is destroyed")) } else { Ok(()) }
    }

    pub(crate) fn owned(width: i64, height: i64, rgba: Bytes) -> Image {
        Image(Rc::new(RefCell::new(ImageData {
            identity: fresh_identity(),
            generation: 1,
            width,
            height,
            rgba,
            gpu: None,
            readbacks: 0,
            spare: None,
            leases: Vec::new(),
            canvas_owner: None,
            canvas_returns: Vec::new(),
            dead: false,
        })))
    }

    pub fn create(width: i64, height: i64, rgba: &[u8]) -> Result<Image, Error> {
        enter("Image.create")?;
            if !valid_storage(width, height, rgba.len()) {
                Err(err_value("Image.create", ErrorKind::InvalidArgument, "invalid RGBA extent or storage"))
            } else {
                Ok(owned(width, height, copy_bytes("Image.create", rgba)?))
            }
    }

    /// The decoded buffer becomes the image's storage (one move into the shared buffer).
    pub fn load_file(path: &str) -> Result<Image, Error> {
        enter("Image.load_file")?;
        match sdl3::image::load_file(path) {
            Err(e) => Err(err_value("Image.load_file", ErrorKind::Decode, &e.to_string())),
            Ok(decoded) => {
                let (w, h) = (decoded.width as i64, decoded.height as i64);
                if valid_storage(w, h, decoded.pixels.len()) {
                    Ok(owned(w, h, new_bytes(decoded.pixels)))
                } else {
                    Err(err_value("Image.load_file", ErrorKind::Decode, "decoded image has invalid RGBA storage"))
                }
            }
        }
    }

    pub fn size(x: &Image) -> Result<(i64, i64), Error> {
        check("Image.size", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
        Ok((d.width, d.height))
    }

    fn validate_gpu(operation: &str, width: i64, height: i64, source: &GpuSourceFn) -> Result<Texture, Error> {
        if width <= 0 || height <= 0 || width.checked_mul(height).and_then(|n| n.checked_mul(4)).is_none() {
            return Err(err_value(operation, ErrorKind::InvalidArgument, "invalid GPU image extent"));
        }
        match source() {
            None => Err(err_value(operation, ErrorKind::Destroyed, "GPU image source was closed or superseded")),
            Some(texture) => {
                let descriptor = backend::texture_descriptor(&texture);
                if backend::texture_destroyed(&texture) {
                    Err(err_value(operation, ErrorKind::Destroyed, "GPU image texture is destroyed"))
                } else if descriptor.width != width
                    || descriptor.height != height
                    || descriptor.depth != 1
                    || descriptor.sample_count != 1
                    || descriptor.format != TextureFormat::Rgba8Unorm
                    || !descriptor.usage.contains(&TextureUsage::TextureBinding)
                    || !descriptor.usage.contains(&TextureUsage::TextureCopySrc)
                {
                    Err(err_value(operation, ErrorKind::InvalidArgument, "GPU image texture shape, format or usage is invalid"))
                } else {
                    Ok(texture)
                }
            }
        }
    }

    fn gpu_texture(operation: &str, x: &ImageData, source: &GpuSource) -> Result<Texture, Error> {
        let texture = validate_gpu(operation, x.width, x.height, &source.borrow)?;
        if backend::texture_id(&texture) == backend::texture_id(&source.texture) {
            Ok(texture)
        } else {
            Err(err_value(operation, ErrorKind::Destroyed, "GPU image source changed without publication"))
        }
    }

    fn gpu_pixels(operation: &str, x: &mut ImageData) -> Result<Vec<u8>, Error> {
        match &x.gpu {
            None => copy_buffer(operation, &x.rgba),
            Some(source) => {
                let texture = gpu_texture(operation, x, source)?;
                let pixels = backend::read_texture(&texture, x.width * 4)?;
                x.readbacks += 1;
                Ok(pixels)
            }
        }
    }

    pub fn pixels(x: &Image) -> Result<Vec<u8>, Error> {
        check("Image.pixels", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
        gpu_pixels("Image.pixels", d)
    }

    pub(crate) fn leased(x: &ImageData, b: &Bytes) -> bool {
        x.leases.iter().any(|(l, _)| Rc::ptr_eq(l, b))
    }

    fn return_canvas_storage(x: &mut ImageData, b: &Bytes) -> bool {
        match x.canvas_returns.iter().position(|(k, _)| Rc::ptr_eq(k, b)) {
            None => false,
            Some(i) => {
                let (_, callback) = x.canvas_returns.remove(i);
                callback(b);
                true
            }
        }
    }

    pub(crate) fn register_canvas_storage(x: &mut ImageData, b: Bytes, callback: Rc<dyn Fn(&Bytes)>) {
        x.canvas_returns.retain(|(k, _)| !Rc::ptr_eq(k, &b));
        x.canvas_returns.insert(0, (b, callback));
    }

    fn canvas_storage(x: &ImageData, b: &Bytes) -> bool {
        x.canvas_returns.iter().any(|(k, _)| Rc::ptr_eq(k, b))
    }

    fn writable(x: &mut ImageData, length: usize) -> Result<Bytes, Error> {
        if x.rgba.len() == length
            && x.canvas_owner.is_none()
            && !canvas_storage(x, &x.rgba)
            && !leased(x, &x.rgba)
        {
            return Ok(x.rgba.clone());
        }
        if let Some(b) = x.spare.take() {
            if b.len() == length && !leased(x, &b) {
                return Ok(b);
            }
            x.spare = Some(b);
        }
        if x.leases.len() < 2 {
            let mut value = byte_buffer("Image.borrow_snapshot", length)?;
            value.resize(length, 0);
            Ok(new_bytes(value))
        } else {
            Err(err_value("Image.borrow_snapshot", ErrorKind::InvalidArgument, "both bounded image snapshot buffers are leased"))
        }
    }

    fn install(x: &mut ImageData, b: Bytes) {
        let old_owned = x.canvas_owner.is_none();
        let old = std::mem::replace(&mut x.rgba, b);
        x.canvas_owner = None;
        if !Rc::ptr_eq(&old, &x.rgba) && !leased(x, &old) && !return_canvas_storage(x, &old) && old_owned {
            x.spare = Some(old);
        }
    }

    /// The bytes remain stable until the lease is released, including across image destruction.
    /// Mutations use a second bounded buffer rather than changing leased storage; release is
    /// idempotent.
    pub fn borrow_snapshot(x: &Image) -> Result<(i64, i64, i64, Bytes, Lease), Error> {
        check("Image.borrow_snapshot", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            let b = match d.gpu {
                None => d.rgba.clone(),
                Some(_) => new_bytes(gpu_pixels("Image.borrow_snapshot", d)?),
            };
            let count = d.leases.iter().find(|(k, _)| Rc::ptr_eq(k, &b)).map_or(0, |(_, c)| *c);
            d.leases.retain(|(k, _)| !Rc::ptr_eq(k, &b));
            d.leases.insert(0, (b.clone(), count + 1));
            Ok((d.width, d.height, d.generation, b.clone(), Lease { owner: x.clone(), bytes: b, released: false }))
    }

    pub fn release_snapshot(l: &mut Lease) {
        if l.released {
            return;
        }
        l.released = true;
        let mut x = l.owner.0.borrow_mut();
        let count = x.leases.iter().find(|(k, _)| Rc::ptr_eq(k, &l.bytes)).map_or(0, |(_, c)| *c);
        x.leases.retain(|(k, _)| !Rc::ptr_eq(k, &l.bytes));
        if count > 1 {
            x.leases.insert(0, (l.bytes.clone(), count - 1));
        } else if !Rc::ptr_eq(&l.bytes, &x.rgba)
            && !return_canvas_storage(&mut x, &l.bytes)
            && !x.dead
            && x.gpu.is_none()
        {
            x.spare = Some(l.bytes.clone());
        }
    }

    pub fn replace(x: &Image, width: i64, height: i64, rgba: &[u8]) -> Result<(), Error> {
        check("Image.replace", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            if !valid_storage(width, height, rgba.len()) {
                return Err(err_value("Image.replace", ErrorKind::InvalidArgument, "invalid RGBA replacement"));
            }
            let mut b = writable(d, rgba.len())?;
            // the image's own storage is rewritten in place: set it aside so `b` is its only holder
            let in_place = Rc::ptr_eq(&b, &d.rgba);
            if in_place {
                d.rgba = new_bytes(Vec::new());
            }
            match unique(&mut b) {
                Ok(destination) => destination.copy_from_slice(rgba),
                Err(error) => {
                    if in_place { d.rgba = b; }
                    return Err(error);
                }
            }
            if in_place {
                d.rgba = b;
            } else {
                install(d, b);
            }
            d.width = width;
            d.height = height;
            d.gpu = None;
            d.generation += 1;
            Ok(())
    }

    pub fn of_gpu(width: i64, height: i64, source: GpuSourceFn) -> Result<Image, Error> {
        enter("Image.of_gpu")?;
            let texture = validate_gpu("Image.of_gpu", width, height, &source)?;
            let x = owned(width, height, new_bytes(Vec::new()));
            x.0.borrow_mut().gpu = Some(GpuSource { texture, borrow: source });
            Ok(x)
    }

    /// Publish a borrowed, generation-validated RGBA8 source without CPU pixel storage or
    /// readback. Replacement preserves identity and may resize. The callback must return the
    /// published texture until invalidated; substitution or expiration is an error, never a CPU
    /// fallback. Destroying the image does not destroy its source texture.
    pub fn replace_gpu_source(x: &Image, width: i64, height: i64, source: GpuSourceFn) -> Result<(), Error> {
        check("Image.replace_gpu_source", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            let texture = validate_gpu("Image.replace_gpu_source", width, height, &source)?;
            install(d, new_bytes(Vec::new()));
            d.spare = None;
            d.width = width;
            d.height = height;
            d.gpu = Some(GpuSource { texture, borrow: source });
            d.generation += 1;
            Ok(())
    }

    /// Same-shape publication for owners that already manage raw texture lifetime.
    pub fn replace_gpu(x: &Image, texture: &Texture) -> Result<(), Error> {
        let (width, height) = {
            let d = x.0.borrow();
            (d.width, d.height)
        };
        let texture = texture.clone();
        replace_gpu_source(x, width, height, Rc::new(move || Some(texture.clone())))
    }

    pub fn gpu_snapshot(x: &Image) -> Result<Option<(i64, i64, i64, Texture)>, Error> {
        check("Image.gpu_snapshot", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
        match &d.gpu {
            None => Ok(None),
            Some(source) => {
                let texture = gpu_texture("Image.gpu_snapshot", d, source)?;
                Ok(Some((d.width, d.height, d.generation, texture)))
            }
        }
    }

    /// Atomically transfer the source's owned pixel storage. On success the source is destroyed
    /// and the target retains its identity. A source with an active private snapshot lease is
    /// rejected without mutation.
    pub fn replace_owned(target: &Image, source: &Image) -> Result<(), Error> {
        enter("Image.replace_owned")?;
            let op = "Image.replace_owned";
            {
                let (tg, s) = (target.0.borrow(), source.0.borrow());
                if tg.dead {
                    return Err(err_value(op, ErrorKind::Destroyed, "target image is destroyed"));
                } else if s.dead {
                    return Err(err_value(op, ErrorKind::Destroyed, "source image is destroyed"));
                } else if s.gpu.is_some() {
                    return Err(err_value(op, ErrorKind::InvalidArgument, "GPU image cannot transfer CPU storage"));
                } else if Rc::ptr_eq(&target.0, &source.0) {
                    return Err(err_value(op, ErrorKind::InvalidArgument, "source and target images must differ"));
                } else if leased(&s, &s.rgba) {
                    return Err(err_value(op, ErrorKind::InvalidArgument, "source image storage is leased"));
                }
            }
            // Both values and the complete replacement have been validated before mutation.
            // Moving the byte storage makes replacement transactional without another
            // full-frame copy.
            let mut tg = target.0.borrow_mut();
            let mut s = source.0.borrow_mut();
            tg.width = s.width;
            tg.height = s.height;
            let moved = std::mem::replace(&mut s.rgba, new_bytes(Vec::new()));
            install(&mut tg, moved.clone());
            tg.gpu = None;
            if let Some(i) = s.canvas_returns.iter().position(|(k, _)| Rc::ptr_eq(k, &moved)) {
                let (_, callback) = s.canvas_returns.remove(i);
                register_canvas_storage(&mut tg, moved, callback);
            }
            tg.generation += 1;
            s.dead = true;
            Ok(())
    }

    pub fn destroy(x: &Image) -> Result<(), Error> {
        enter("Image.destroy")?;
            let mut d = x.0.borrow_mut();
            if d.dead {
                return Ok(());
            }
            d.dead = true;
            let held: Vec<Bytes> = d.canvas_returns.iter().map(|(b, _)| b.clone()).collect();
            for b in held {
                if !leased(&d, &b) {
                    return_canvas_storage(&mut d, &b);
                }
            }
            d.rgba = new_bytes(Vec::new());
            d.spare = None;
            d.canvas_owner = None;
            d.gpu = None;
            Ok(())
    }

    pub(crate) fn of_owned_rgba(width: i64, height: i64, rgba: Bytes) -> Image {
        owned(width, height, rgba)
    }

    /// Successful GPU pixel reads through this image; publication does not read.
    pub fn readbacks(x: &Image) -> i64 {
        x.0.borrow().readbacks
    }

    /// Current CPU bank and spare, excluding separately leased snapshots.
    pub fn cpu_storage_bytes(x: &Image) -> i64 {
        let d = x.0.borrow();
        d.rgba.capacity() as i64 + d.spare.as_ref().map_or(0, |b| b.capacity() as i64)
    }

    pub(crate) fn rgba_of(x: &ImageData) -> &Bytes {
        &x.rgba
    }
}

// ---------------------------------------------------------------------------------------------
// PNG
// ---------------------------------------------------------------------------------------------

mod png {
    const CRC_TABLE: [[u32; 256]; 8] = {
        let mut tables = [[0; 256]; 8];
        let mut i = 0;
        while i < tables[0].len() {
            let mut crc = i as u32;
            let mut bit = 0;
            while bit < 8 {
                crc = (crc >> 1) ^ if crc & 1 != 0 { 0xedb8_8320 } else { 0 };
                bit += 1;
            }
            tables[0][i] = crc;
            i += 1;
        }
        let mut row = 1;
        while row < tables.len() {
            let mut i = 0;
            while i < tables[row].len() {
                let crc = tables[row - 1][i];
                tables[row][i] = (crc >> 8) ^ tables[0][crc as u8 as usize];
                i += 1;
            }
            row += 1;
        }
        tables
    };

    fn add_u32(b: &mut Vec<u8>, x: u32) {
        b.extend_from_slice(&x.to_be_bytes());
    }

    fn crc(data: &[u8]) -> u32 {
        let mut crc: u32 = 0xffff_ffff;
        // Each row advances a byte's contribution past a different number of following bytes.
        let mut chunks = data.chunks_exact(8);
        for bytes in &mut chunks {
            let mut word = u64::from_le_bytes(bytes.try_into().unwrap()) ^ u64::from(crc);
            crc = 0;
            for table in CRC_TABLE.iter().rev() {
                crc ^= table[word as u8 as usize];
                word >>= 8;
            }
        }
        for &c in chunks.remainder() {
            crc = (crc >> 8) ^ CRC_TABLE[0][(crc as u8 ^ c) as usize];
        }
        crc ^ 0xffff_ffff
    }

    fn adler_update(checksum: u32, data: &[u8]) -> u32 {
        let (mut a, mut b) = (checksum & 65535, checksum >> 16);
        // After 5552 bytes, even all 255s keep both unreduced sums within u32.
        for chunk in data.chunks(5552) {
            for &c in chunk {
                a += c as u32;
                b += a;
            }
            a %= 65521;
            b %= 65521;
        }
        (b << 16) | a
    }

    fn chunk(out: &mut Vec<u8>, kind: &str, data: &[u8]) {
        add_u32(out, data.len() as u32);
        let start = out.len();
        out.extend_from_slice(kind.as_bytes());
        out.extend_from_slice(data);
        add_u32(out, crc(&out[start..]));
    }

    pub fn encode(width: i64, height: i64, rgba: &[u8]) -> Vec<u8> {
        let (w, h) = (width as usize, height as usize);
        let stride = 1 + w * 4;
        let mut raw = vec![0u8; h * stride];
        for y in 0..h {
            raw[y * stride] = 0;
            raw[y * stride + 1..(y + 1) * stride].copy_from_slice(&rgba[y * w * 4..(y + 1) * w * 4]);
        }
        let mut z = vec![0x78, 0x01];
        let mut p = 0;
        while p < raw.len() {
            let n = std::cmp::min(65535, raw.len() - p);
            z.push(if p + n == raw.len() { 1 } else { 0 });
            z.push((n & 255) as u8);
            z.push((n >> 8) as u8);
            let q = !n & 65535;
            z.push((q & 255) as u8);
            z.push((q >> 8) as u8);
            z.extend_from_slice(&raw[p..p + n]);
            p += n;
        }
        add_u32(&mut z, adler_update(1, &raw));
        let mut out = b"\x89PNG\r\n\x1a\n".to_vec();
        let mut ihdr = Vec::new();
        add_u32(&mut ihdr, width as u32);
        add_u32(&mut ihdr, height as u32);
        ihdr.extend_from_slice(b"\x08\x06\x00\x00\x00");
        chunk(&mut out, "IHDR", &ihdr);
        chunk(&mut out, "IDAT", &z);
        chunk(&mut out, "IEND", &[]);
        out
    }

    pub fn encode_rows(
        mut out: impl std::io::Write, width: u32, height: u32, depth: u8,
        mut read: impl FnMut(&mut [u8]) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        let mut encoded = Vec::with_capacity(65555);
        let mut row = vec![0; width as usize * usize::from(depth / 2) + 1];
        let mut ihdr = Vec::new();
        add_u32(&mut ihdr, width);
        add_u32(&mut ihdr, height);
        ihdr.extend_from_slice(&[depth, 6, 0, 0, 0]);
        out.write_all(b"\x89PNG\r\n\x1a\n")?;
        chunk(&mut encoded, "IHDR", &ihdr);
        if depth == 16 {
            chunk(&mut encoded, "sRGB", &[0]);
        }
        chunk(&mut encoded, "IDAT", &[0x78, 0x01]);
        out.write_all(&encoded)?;
        let mut checksum = 1;
        let mut block = Vec::with_capacity(65544);
        for y in 0..height {
            read(&mut row[1..])?;
            checksum = adler_update(checksum, &row);
            let mut pieces = row.chunks(65535).peekable();
            while let Some(bytes) = pieces.next() {
                let last = y + 1 == height && pieces.peek().is_none();
                block.clear();
                block.push(u8::from(last));
                let length = bytes.len() as u16;
                block.extend_from_slice(&length.to_le_bytes());
                block.extend_from_slice(&(!length).to_le_bytes());
                block.extend_from_slice(bytes);
                if last {
                    add_u32(&mut block, checksum);
                }
                encoded.clear();
                chunk(&mut encoded, "IDAT", &block);
                out.write_all(&encoded)?;
            }
        }
        encoded.clear();
        chunk(&mut encoded, "IEND", &[]);
        out.write_all(&encoded)
    }

}

/// Save a full image from sequential RGBA8 rows with only a row and a PNG chunk in memory.
pub fn save_png_rows(
    path: &str, width: u32, height: u32, read: impl FnMut(&mut [u8]) -> std::io::Result<()>,
) -> Result<(), String> {
    save_png_rows_depth(path, width, height, 8, read)
}

/// Save sequential RGBA16 rows. The caller supplies big-endian channel words.
pub fn save_png16_rows(
    path: &str, width: u32, height: u32, read: impl FnMut(&mut [u8]) -> std::io::Result<()>,
) -> Result<(), String> {
    save_png_rows_depth(path, width, height, 16, read)
}

fn save_png_rows_depth(
    path: &str, width: u32, height: u32, depth: u8, read: impl FnMut(&mut [u8]) -> std::io::Result<()>,
) -> Result<(), String> {
    use std::io::{BufWriter, Write};
    if width == 0 || height == 0 || width > 0x7fff_ffff || height > 0x7fff_ffff {
        return Err("Invalid PNG dimensions.".into());
    }
    let read = std::cell::RefCell::new(read);
    write_atomic(path, &|temporary| {
        let output = std::fs::File::create(temporary).map_err(|e| e.to_string())?;
        let mut output = BufWriter::new(output);
        png::encode_rows(&mut output, width, height, depth, |row| (read.borrow_mut())(row))
            .and_then(|_| output.flush()).map_err(|e| e.to_string())
    })
}

/// Publish an RGBA8 film as a JPEG through SDL3_image's native encoder.
pub fn save_jpeg(path: &str, width: u32, height: u32, pixels: Vec<u8>, quality: i32) -> Result<(), String> {
    let width = i32::try_from(width).map_err(|error| error.to_string())?;
    let height = i32::try_from(height).map_err(|error| error.to_string())?;
    let image = std::cell::RefCell::new(sdl3::Rgba { width, height, pixels });
    write_atomic(path, &|temporary| {
        sdl3::image::save_jpeg(temporary, &mut image.borrow_mut(), quality).map_err(|error| error.to_string())?;
        check_jpeg(temporary, quality).map_err(|error| format!("Cannot publish {width}x{height} JPEG: {error}"))
    })
}

fn check_jpeg(path: &str, quality: i32) -> std::io::Result<()> {
    use std::io::{Error, ErrorKind, Read, Seek, SeekFrom};

    let mut file = std::fs::File::open(path)?;
    let mut marker = [0; 2];
    file.read_exact(&mut marker)?;
    if marker != [0xff, 0xd8] {
        return Err(Error::new(ErrorKind::InvalidData, "missing JPEG start marker"));
    }
    // SDL_image's tinyjpeg fallback identifies itself in a comment immediately
    // after JFIF. It collapses the requested quality into three levels.
    const FALLBACK: &[u8] = b"Created by Tiny JPEG Encoder";
    let mut prefix = [0; 64];
    let length = file.read(&mut prefix)?;
    if prefix[..length].windows(FALLBACK.len()).any(|window| window == FALLBACK) {
        return Err(Error::new(ErrorKind::Unsupported,
            format!("SDL_image used tinyjpeg instead of the requested JPEG quality {quality}. Install the matching libjpeg runtime.")));
    }
    file.seek(SeekFrom::End(-2))?;
    file.read_exact(&mut marker)?;
    if marker != [0xff, 0xd9] {
        return Err(Error::new(ErrorKind::InvalidData, "missing JPEG end marker"));
    }
    Ok(())
}

#[cfg(test)]
mod jpeg_tests {
    #[test]
    fn incomplete_jpeg_does_not_replace_a_published_file() {
        let output = std::env::temp_dir().join(format!("rays-jpeg-atomic-{}.jpg", std::process::id()));
        std::fs::write(&output, b"prior image").unwrap();
        let fallback = b"\xff\xd8\xff\xe0\0\x10JFIF\0\x01\x01\0\0\x01\0\x01\0\0\xff\xfe\0\x1eCreated by Tiny JPEG Encoder\xff\xd9";
        for bytes in [&[][..], &[0xff, 0xd8, 0xff][..], &fallback[..]] {
            let result = super::write_atomic(output.to_str().unwrap(), &|temporary| {
                std::fs::write(temporary, bytes).map_err(|error| error.to_string())?;
                super::check_jpeg(temporary, 95).map_err(|error| error.to_string())
            });
            assert!(result.is_err());
            if bytes == fallback {
                assert!(result.unwrap_err().contains("tinyjpeg instead of the requested JPEG quality 95"));
            }
            assert_eq!(std::fs::read(&output).unwrap(), b"prior image");
        }
        std::fs::remove_file(output).unwrap();
    }
}

// ---------------------------------------------------------------------------------------------
// Canvas
// ---------------------------------------------------------------------------------------------

pub mod canvas {
    use super::*;


    pub struct CanvasData {
        identity: i64,
        generation: i64,
        width: i64,
        height: i64,
        rgba: Bytes,
        spare: Option<Bytes>,
        mirror: Option<image::Image>,
        blocked: Option<image::Image>,
        // The GPU frame this canvas last rendered (owned by its execution); CPU pixels are read
        // back lazily while `cpu_stale`. A CPU mutation makes the CPU bank authoritative again
        // and forgets the texture.
        gpu: Option<Texture>,
        cpu_stale: bool,
        captures: i64,
        readbacks: i64,
        dead: bool,
    }

    #[derive(Clone)]
    pub struct Canvas(Rc<RefCell<CanvasData>>);

    pub fn generation(x: &Canvas) -> i64 {
        x.0.borrow().generation
    }
    pub fn destroyed(x: &Canvas) -> bool {
        x.0.borrow().dead
    }

    fn check(op: &str, x: &Canvas) -> Result<(), Error> {
        enter(op)?;
        if x.0.borrow().dead { Err(err_value(op, ErrorKind::Destroyed, "canvas is destroyed")) } else { Ok(()) }
    }

    fn storage(operation: &str, width: i64, height: i64) -> Result<Bytes, Error> {
        if width <= 0 || height <= 0 || width > MAX_INT / 4 || height > MAX_INT / (width * 4) {
            Err(err_value(operation, ErrorKind::InvalidArgument, "invalid canvas extent"))
        } else {
            let length = usize::try_from(width * height * 4).map_err(|_| err_value(operation, ErrorKind::Capacity, "pixel storage exceeds native address space"))?;
            let mut value = byte_buffer(operation, length)?;
            value.resize(length, 0);
            Ok(new_bytes(value))
        }
    }

    fn make(width: i64, height: i64, rgba: Bytes) -> Canvas {
        Canvas(Rc::new(RefCell::new(CanvasData {
            identity: fresh_identity(),
            generation: 1,
            width,
            height,
            rgba,
            spare: None,
            mirror: None,
            blocked: None,
            gpu: None,
            cpu_stale: false,
            captures: 0,
            readbacks: 0,
            dead: false,
        })))
    }

    pub fn create(width: i64, height: i64) -> Result<Canvas, Error> {
        enter("Canvas.create")?;
        Ok(make(width, height, storage("Canvas.create", width, height)?))
    }

    /// Adopt a packed RGBA byte buffer without copying it. The caller must not read or mutate
    /// `rgba` after a successful call.
    pub fn of_rgba_bytes(width: i64, height: i64, rgba: Vec<u8>) -> Result<Canvas, Error> {
        enter("Canvas.of_rgba_bytes")?;
            let rgba = new_bytes(rgba);
            if !valid_storage(width, height, rgba.len()) {
                Err(err_value("Canvas.of_rgba_bytes", ErrorKind::InvalidArgument, "invalid RGBA extent or storage"))
            } else {
                Ok(make(width, height, rgba))
            }
    }

    pub fn size(x: &Canvas) -> Result<(i64, i64), Error> {
        check("Canvas.size", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
        Ok((d.width, d.height))
    }

    fn valid_mirror(x: &CanvasData, image: &image::Image) -> bool {
        let i = image.0.borrow();
        !i.dead && i.canvas_owner == Some(x.identity) && Rc::ptr_eq(image::rgba_of(&i), &x.rgba)
    }

    fn accept_returned_storage(x: &mut CanvasData, b: &Bytes) {
        if !x.dead && b.len() == x.rgba.len() && !Rc::ptr_eq(b, &x.rgba) && x.spare.is_none() {
            x.spare = Some(b.clone());
        }
    }

    fn publish_storage(x: &CanvasData, weak: Weak<RefCell<CanvasData>>, image: &image::Image) {
        let mut i = image.0.borrow_mut();
        i.canvas_owner = Some(x.identity);
        image::register_canvas_storage(
            &mut i,
            x.rgba.clone(),
            Rc::new(move |b: &Bytes| {
                if let Some(c) = weak.upgrade() {
                    accept_returned_storage(&mut c.borrow_mut(), b);
                }
            }),
        );
    }

    fn detach_mirror(x: &mut CanvasData) {
        if let Some(image) = x.mirror.take() {
            if valid_mirror(x, &image) {
                image.0.borrow_mut().canvas_owner = None;
            }
        }
    }

    fn discard_invalid_mirror(x: &mut CanvasData) {
        if let Some(image) = &x.mirror {
            if !valid_mirror(x, image) {
                x.mirror = None;
            }
        }
    }

    fn detach_for_mutation(x: &mut CanvasData) -> Result<(), Error> {
        match &x.mirror {
            Some(image) if valid_mirror(x, image) => {
                let replacement = match x.spare.take() {
                    Some(mut spare) if spare.len() == x.rgba.len() => {
                        unique(&mut spare)?.copy_from_slice(&x.rgba);
                        spare
                    }
                    other => {
                        x.spare = other;
                        copy_bytes("Canvas.mutate", &x.rgba)?
                    }
                };
                detach_mirror(x);
                x.rgba = replacement;
            }
            Some(_) => x.mirror = None,
            None => {}
        }
        Ok(())
    }

    fn detach_for_overwrite(x: &mut CanvasData) -> Result<(), Error> {
        match &x.mirror {
            Some(image) if valid_mirror(x, image) => {
                let replacement = match x.spare.take() {
                    Some(spare) if spare.len() == x.rgba.len() => spare,
                    other => {
                        x.spare = other;
                        let mut value = byte_buffer("Canvas.overwrite", x.rgba.len())?;
                        value.resize(x.rgba.len(), 0);
                        new_bytes(value)
                    }
                };
                detach_mirror(x);
                x.rgba = replacement;
            }
            Some(_) => x.mirror = None,
            None => {}
        }
        Ok(())
    }

    fn sync_cpu(x: &mut CanvasData) -> Result<(), Error> {
        if !x.cpu_stale {
            return Ok(());
        }
        match x.gpu.clone() {
            None => {
                x.cpu_stale = false;
                Ok(())
            }
            Some(texture) => {
                detach_for_overwrite(x)?;
                backend::read_texture_into(&texture, x.width * 4, unique(&mut x.rgba)?)?;
                x.cpu_stale = false;
                x.readbacks += 1;
                Ok(())
            }
        }
    }

    fn cpu_mutates(x: &mut CanvasData) -> Result<(), Error> {
        sync_cpu(x)?;
        x.gpu = None;
        Ok(())
    }

    /// `[0xRRGGBBAA]` at (x, y).
    pub fn set_pixel(x: &Canvas, px: i64, py: i64, color: i32) -> Result<(), Error> {
        check("Canvas.set_pixel", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            if px < 0 || py < 0 || px >= d.width || py >= d.height {
                return Err(err_value("Canvas.set_pixel", ErrorKind::InvalidArgument, "pixel is out of bounds"));
            }
            cpu_mutates(d)?;
            detach_for_mutation(d)?;
            let offset = (((py * d.width) + px) * 4) as usize;
            unique(&mut d.rgba)?[offset..offset + 4].copy_from_slice(&color.to_be_bytes());
            d.generation += 1;
            Ok(())
    }

    /// Atomically replace `image` with the current canvas pixels while retaining the image
    /// identity. Equal extents reuse the image's owned storage.
    pub fn snapshot(x: &Canvas) -> Result<(i64, i64, i64, Vec<u8>), Error> {
        check("Canvas.snapshot", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            sync_cpu(d)?;
            Ok((d.width, d.height, d.generation, copy_buffer("Canvas.snapshot", &d.rgba)?))
    }

    /// Bring the latest GPU canvas into the existing CPU storage without making a snapshot.
    pub fn readback(x: &Canvas) -> Result<(), Error> {
        check("Canvas.readback", x)?;
        sync_cpu(&mut x.0.borrow_mut())
    }

    pub fn capture(x: &Canvas) -> Result<image::Image, Error> {
        check("Canvas.capture", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            sync_cpu(d)?;
            discard_invalid_mirror(d);
            let image = if d.mirror.is_none() && d.blocked.is_none() {
                let image = image::of_owned_rgba(d.width, d.height, d.rgba.clone());
                publish_storage(d, Rc::downgrade(&x.0), &image);
                d.mirror = Some(image.clone());
                image
            } else {
                image::of_owned_rgba(d.width, d.height, copy_bytes("Canvas.capture", &d.rgba)?)
            };
            d.captures += 1;
            Ok(image)
    }

    pub fn save_png(x: &Canvas, path: &str) -> Result<(), Error> {
        check("Canvas.save_png", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            sync_cpu(d)?;
            let encoded = png::encode(d.width, d.height, &d.rgba);
            match std::fs::write(path, encoded) {
                Ok(()) => Ok(()),
                Err(e) => Err(err_value("Canvas.save_png", ErrorKind::Io, &e.to_string())),
            }
    }

    pub fn identity(x: &Canvas) -> i64 {
        x.0.borrow().identity
    }

    /// Successful captures and actual successful GPU pixel readbacks.
    pub fn pixel_stats(x: &Canvas) -> (i64, i64) {
        let d = x.0.borrow();
        (d.captures, d.readbacks)
    }

    /// Adopts the canvas execution's completed frame texture (borrowed; the execution owns it)
    /// as the authoritative pixels and bumps the generation. CPU readers read it back lazily;
    /// CPU writers forget it.
    pub fn publish_gpu(x: &Canvas, texture: &Texture) -> Result<(), Error> {
        check("Canvas.publish_gpu", x)?;
        let mut guard = x.0.borrow_mut();
        let d = &mut *guard;
            let descriptor = backend::texture_descriptor(texture);
            if backend::texture_destroyed(texture)
                || descriptor.width != d.width
                || descriptor.height != d.height
                || !descriptor.usage.contains(&TextureUsage::TextureBinding)
            {
                return Err(err_value("Canvas.publish_gpu", ErrorKind::InvalidArgument, "GPU texture shape or usage is invalid"));
            }
            d.gpu = Some(texture.clone());
            d.cpu_stale = true;
            d.generation += 1;
            Ok(())
    }

    pub fn gpu_snapshot(x: &Canvas) -> Option<(i64, i64, i64, Texture)> {
        check("Canvas.gpu_snapshot", x).ok()?;
        let guard = x.0.borrow();
        let d = &*guard;
        d.gpu.clone().map(|tx| (d.width, d.height, d.generation, tx))
    }

    pub fn destroy(x: &Canvas) -> Result<(), Error> {
        enter("Canvas.destroy")?;
            let mut d = x.0.borrow_mut();
            if d.dead {
                return Ok(());
            }
            d.gpu = None;
            d.cpu_stale = false;
            detach_mirror(&mut d);
            d.blocked = None;
            d.spare = None;
            d.rgba = new_bytes(Vec::new());
            d.dead = true;
            Ok(())
    }
}

// ---------------------------------------------------------------------------------------------
// Audio
// ---------------------------------------------------------------------------------------------

pub mod audio {
    use super::*;
    use sdl3::mixer::{audio, channels, init, mixer, music};
    use std::cell::Cell;


    struct AudioData {
        mixer: mixer::Mixer,
        channels: channels::Channels,
        music: music::Music,
        dead: Cell<bool>,
    }

    #[derive(Clone)]
    pub struct Audio(Rc<AudioData>);


    pub struct Sample {
        owner: Audio,
        raw: audio::Audio,
        dead: bool,
    }

    fn mix_error(op: &str, e: &sdl3::mixer::Error) -> Error {
        err_value(op, ErrorKind::Decode, &e.to_string())
    }

    fn check(op: &str, x: &Audio) -> Result<(), Error> {
        enter(op)?;
        if x.0.dead.get() { Err(err_value(op, ErrorKind::Destroyed, "audio owner is destroyed")) } else { Ok(()) }
    }

    fn sample_check(op: &str, x: &Sample) -> Result<(), Error> {
        check(op, &x.owner)?;
        if x.dead { Err(err_value(op, ErrorKind::Destroyed, "audio sample is destroyed")) } else { Ok(()) }
    }

    fn attach(op: &str, max_channels: i64, mixer: mixer::Mixer) -> Result<Audio, Error> {
        let channel_bank = match channels::Channels::create(&mixer, max_channels).map_err(|e| mix_error(op, &e)) {
            Ok(c) => c,
            Err(e) => {
                let _ = mixer.destroy();
                return Err(e);
            }
        };
        match music::Music::create(&mixer).map_err(|e| mix_error(op, &e)) {
            Ok(music) => Ok(Audio(Rc::new(AudioData { mixer, channels: channel_bank, music, dead: Cell::new(false) }))),
            Err(e) => {
                let _ = channel_bank.destroy();
                let _ = mixer.destroy();
                Err(e)
            }
        }
    }

    /// Mixes to the default playback device.
    pub fn create_device(max_channels: i64) -> Result<Audio, Error> {
        let op = "Audio.create_device";
        enter(op)?;
            init::init().map_err(|e| mix_error(op, &e))?;
            let mixer = mixer::Mixer::create_device().map_err(|e| mix_error(op, &e))?;
            attach(op, max_channels, mixer)
    }

    pub fn load_sample_bytes(x: &Audio, encoded: &[u8]) -> Result<Sample, Error> {
        check("Audio.load_sample_bytes", x)?;
        let d = &x.0;
            let raw = audio::Audio::load_bytes(&d.mixer, encoded).map_err(|e| mix_error("Audio.load_sample_bytes", &e))?;
            Ok(Sample { owner: x.clone(), raw, dead: false })
    }

    fn valid_volume(x: f64) -> bool {
        x.is_finite() && (0. ..=1.).contains(&x)
    }

    pub fn play_sample(x: &Audio, loops: Option<i64>, volume: Option<f64>, sample: &Sample) -> Result<i64, Error> {
        let loops = loops.unwrap_or(0);
        let volume = volume.unwrap_or(1.);
        sample_check("Audio.play_sample", sample)?;
        let s = sample;
            if !valid_volume(volume) {
                return Err(err_value("Audio.play_sample", ErrorKind::InvalidArgument, "volume must be in 0..1"));
            }
            let channel = x.0.channels.play(None, loops, 0, &s.raw).map_err(|e| mix_error("Audio.play_sample", &e))?;
            x.0.channels.set_volume(channel, volume).map_err(|e| mix_error("Audio.play_sample", &e))?;
            Ok(channel)
    }

    pub fn destroy_sample(x: &mut Sample) -> Result<(), Error> {
        enter("Audio.destroy_sample")?;
            if !x.dead {
                x.raw.destroy().map_err(|e| mix_error("Audio.destroy_sample", &e))?;
                x.dead = true;
            }
            Ok(())
    }

    pub fn destroy(x: &Audio) -> Result<(), Error> {
        enter("Audio.destroy")?;
            if x.0.dead.get() {
                return Ok(());
            }
            x.0.music.destroy().map_err(|e| mix_error("Audio.destroy", &e))?;
            x.0.channels.destroy().map_err(|e| mix_error("Audio.destroy", &e))?;
            x.0.mixer.destroy().map_err(|e| mix_error("Audio.destroy", &e))?;
            x.0.dead.set(true);
            let _ = init::quit();
            Ok(())
    }
}

// ---------------------------------------------------------------------------------------------
// Assets
// ---------------------------------------------------------------------------------------------

pub mod assets {
    use super::*;

    pub struct Assets {
        hooks: Vec<Box<dyn Fn() -> Result<(), Error>>>,
        dead: bool,
    }

    pub fn create() -> Assets {
        Assets { hooks: Vec::new(), dead: false }
    }

    pub fn destroy(x: &mut Assets) -> Result<(), Error> {
        enter("Assets.destroy")?;
            if x.dead {
                return Ok(());
            }
            let mut first = None;
            for hook in &x.hooks {
                if let Err(e) = hook() {
                    first.get_or_insert(e);
                }
            }
            x.hooks.clear();
            x.dead = true;
            match first {
                None => Ok(()),
                Some(e) => Err(e),
            }
    }
}
