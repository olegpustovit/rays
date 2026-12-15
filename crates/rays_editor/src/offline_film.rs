//! Row-major disk staging for an offline film without a full-frame host allocation.
use std::{
    fs::{File, OpenOptions},
    io::{Read, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};

static FILM_ID: AtomicU64 = AtomicU64::new(0);

pub(crate) struct Rows {
    path: PathBuf,
    file: Option<File>,
    width: u32,
    height: u32,
    stride: usize,
}

impl Rows {
    pub fn with_stride(output: &str, width: i64, height: i64, stride: usize) -> Result<Self, String> {
        let extent = |n| u32::try_from(n).ok().filter(|n| (1..=0x7fff_ffff).contains(n));
        let (Some(width), Some(height)) = (extent(width), extent(height)) else {
            return Err("Invalid offline film dimensions.".into());
        };
        if stride == 0 || u64::from(width).checked_mul(u64::from(height))
            .and_then(|pixels| pixels.checked_mul(stride as u64)).is_none() {
            return Err("Offline film byte count exceeds the file address space.".into());
        }
        let parent = Path::new(output).parent().filter(|path| !path.as_os_str().is_empty())
            .unwrap_or_else(|| Path::new("."));
        std::fs::create_dir_all(parent).map_err(|e| e.to_string())?;
        let id = FILM_ID.fetch_add(1, Ordering::Relaxed);
        let path = parent.join(format!(".rays-film-{}-{id}.rgba", std::process::id()));
        let mut options = OpenOptions::new();
        options.create_new(true).read(true).write(true);
        #[cfg(windows)]
        {
            use std::os::windows::fs::OpenOptionsExt;
            const FILE_FLAG_DELETE_ON_CLOSE: u32 = 0x0400_0000;
            options.custom_flags(FILE_FLAG_DELETE_ON_CLOSE);
        }
        let file = options.open(&path).map_err(|e| format!("Create offline film {}: {e}", path.display()))?;
        #[cfg(unix)]
        std::fs::remove_file(&path).map_err(|e| format!("Unlink offline film {}: {e}", path.display()))?;
        Ok(Self { path, file: Some(file), width, height, stride })
    }

    pub fn size(&self) -> (usize, usize) {
        (self.width as usize, self.height as usize)
    }

    pub fn put(&mut self, x: i64, y: i64, width: i64, bytes: &[u8]) -> Result<(), String> {
        let valid_box = |offset: i64, length: i64, extent| {
            offset >= 0 && length > 0 && offset.checked_add(length).is_some_and(|end| end <= i64::from(extent))
        };
        if !valid_box(x, width, self.width) {
            return Err("Offline film row is outside the film.".into());
        }
        let row_bytes = width as usize * self.stride;
        if bytes.len() % row_bytes != 0 || !valid_box(y, (bytes.len() / row_bytes) as i64, self.height) {
            return Err("Offline film rows do not match the tile.".into());
        }
        let file = self.file.as_mut().expect("offline film");
        for (row, pixels) in bytes.chunks_exact(row_bytes).enumerate() {
            let at = (u64::from(self.width) * (y as u64 + row as u64) + x as u64) * self.stride as u64;
            file.seek(SeekFrom::Start(at)).and_then(|_| file.write_all(pixels))
                .map_err(|e| format!("Write film tile at ({x}, {y}): {e}"))?;
        }
        Ok(())
    }

    pub fn read_row(&mut self, y: usize, into: &mut [u8]) -> std::io::Result<()> {
        if y >= self.height as usize || into.len() != self.width as usize * self.stride {
            return Err(std::io::Error::new(std::io::ErrorKind::InvalidInput, "Offline film row has the wrong size."));
        }
        let file = self.file.as_mut().expect("offline film");
        file.seek(SeekFrom::Start(y as u64 * into.len() as u64))?;
        file.read_exact(into)
    }

    pub fn save_png(&mut self, output: &str) -> Result<(), String> {
        let file = self.file.as_mut().expect("offline film");
        file.rewind().map_err(|e| e.to_string())?;
        match self.stride {
            4 => rays::image::save_png_rows(output, self.width, self.height, |row| file.read_exact(row)),
            8 => runtime_resources::save_png16_rows(output, self.width, self.height, |row| file.read_exact(row)),
            _ => Err("Offline film data is not RGBA8 or RGBA16.".into()),
        }
    }

    /// Publish an exact pixel crop of the graded or otherwise resolved PNG.
    pub fn save_proof_crop(&mut self, output: &str, [x, y, width, height]: [i64; 4]) -> Result<(), String> {
        let path = Path::new(output);
        let stem = path.file_stem().and_then(|stem| stem.to_str()).ok_or("PNG needs a file name.")?;
        let crop = path.with_file_name(format!("{stem}-crop.png"));
        let crop = crop.to_str().ok_or("Invalid proof crop path.")?;
        let stride = self.stride;
        let mut row = vec![0; self.width as usize * stride];
        let start = x as usize * stride;
        let end = start + width as usize * stride;
        let mut y = y as usize;
        let read = |into: &mut [u8]| {
            self.read_row(y, &mut row)?;
            into.copy_from_slice(&row[start..end]);
            y += 1;
            Ok(())
        };
        match stride {
            4 => rays::image::save_png_rows(crop, width as u32, height as u32, read),
            8 => runtime_resources::save_png16_rows(crop, width as u32, height as u32, read),
            _ => Err("Offline film data is not RGBA8 or RGBA16.".into()),
        }
    }
}

impl Drop for Rows {
    fn drop(&mut self) {
        drop(self.file.take());
        let _ = std::fs::remove_file(&self.path);
    }
}
