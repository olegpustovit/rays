use std::{
    fs::{self, File},
    hash::{DefaultHasher, Hash, Hasher},
    io::{self, Write},
    path::{Path, PathBuf},
};

pub(crate) struct Checkpoints {
    directory: PathBuf,
    prefix: String,
    pub interval: i64,
}

impl Checkpoints {
    pub fn new(output: &Path, interval: i64, identity: impl Hash) -> io::Result<Self> {
        let exe = fs::metadata(std::env::current_exe()?)?;
        let mut hash = DefaultHasher::new();
        (identity, interval, exe.len(), exe.modified()?).hash(&mut hash);
        let name = output.file_name().and_then(|n| n.to_str()).ok_or_else(|| {
            io::Error::new(io::ErrorKind::InvalidInput, "checkpoint output needs a file name")
        })?;
        let directory = output.parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(Path::new(".")).into();
        Ok(Self { directory, prefix: format!("{name}.{:016x}.", hash.finish()), interval })
    }

    fn path(&self, samples: i64) -> PathBuf {
        self.directory.join(format!("{}{samples}.accum", self.prefix))
    }

    pub fn latest(&self, target: i64) -> io::Result<Option<(i64, Vec<u8>)>> {
        let mut latest = None;
        for item in fs::read_dir(&self.directory)? {
            let name = item?.file_name();
            let samples = name.to_str().and_then(|name| name.strip_prefix(&self.prefix))
                .and_then(|name| name.strip_suffix(".accum")).and_then(|n| n.parse::<i64>().ok());
            if let Some(n) = samples.filter(|n| *n > 0 && *n < target && *n % self.interval == 0) {
                latest = latest.max(Some(n));
            }
        }
        latest.map(|samples| fs::read(self.path(samples)).map(|data| (samples, data))).transpose()
    }

    pub fn save(&self, samples: i64, data: &[u8]) -> io::Result<()> {
        let destination = self.path(samples);
        let partial = destination.with_extension(format!("{}.partial", std::process::id()));
        let mut file = File::create(&partial)?;
        file.write_all(data)?;
        file.sync_all()?;
        drop(file);
        match fs::rename(&partial, &destination) {
            Err(_) if destination.is_file() => fs::remove_file(partial),
            result => result,
        }
    }
}
