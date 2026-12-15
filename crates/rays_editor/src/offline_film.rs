//! Row-major disk staging for a final PNG without a full-frame host allocation.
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
}

impl Rows {
    pub fn new(output: &str, width: i64, height: i64) -> Result<Self, String> {
        let extent = |n| u32::try_from(n).ok().filter(|n| (1..=0x7fff_ffff).contains(n));
        let (Some(width), Some(height)) = (extent(width), extent(height)) else {
            return Err("Invalid offline film dimensions.".into());
        };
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
        Ok(Self { path, file: Some(file), width, height })
    }

    pub fn put(&mut self, x: i64, y: i64, width: i64, rgba: &[u8]) -> Result<(), String> {
        let file = self.file.as_mut().expect("offline film");
        let row_bytes = width as usize * 4;
        for (row, pixels) in rgba.chunks_exact(row_bytes).enumerate() {
            let at = (u64::from(self.width) * (y as u64 + row as u64) + x as u64) * 4;
            file.seek(SeekFrom::Start(at)).and_then(|_| file.write_all(pixels))
                .map_err(|e| format!("Write film tile at ({x}, {y}): {e}"))?;
        }
        Ok(())
    }

    pub fn save_png(&mut self, output: &str) -> Result<(), String> {
        let file = self.file.as_mut().expect("offline film");
        file.rewind().map_err(|e| e.to_string())?;
        rays::image::save_png_rows(output, self.width, self.height, |row| file.read_exact(row))
    }
}

impl Drop for Rows {
    fn drop(&mut self) {
        drop(self.file.take());
        let _ = std::fs::remove_file(&self.path);
    }
}
