use std::{
    fs::{self, File},
    hash::{DefaultHasher, Hash, Hasher},
    io::{self, Read, Write},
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

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Stop {
    InProgress,
    Samples,
    Noise,
    Time,
}

impl Stop {
    pub fn label(self) -> &'static str {
        match self {
            Self::InProgress => "in_progress",
            Self::Samples => "samples",
            Self::Noise => "noise",
            Self::Time => "time",
        }
    }

    fn from_byte(byte: u8) -> Option<Self> {
        [Self::InProgress, Self::Samples, Self::Noise, Self::Time].get(byte as usize).copied()
    }
}

pub(crate) struct OfflineSnapshot {
    pub samples: i64,
    pub elapsed: std::time::Duration,
    pub stop: Stop,
    pub data: Vec<u8>,
}

fn checksum(bytes: &[u8]) -> u64 {
    let mut hash = DefaultHasher::new();
    hash.write(bytes);
    hash.finish()
}

impl Checkpoints {
    fn offline_paths(&self) -> io::Result<Vec<(i64, bool, PathBuf)>> {
        let mut files = Vec::new();
        for entry in fs::read_dir(&self.directory)? {
            let entry = entry?;
            let file = entry.file_name();
            let Some(name) = file.to_str().and_then(|n| n.strip_prefix(&self.prefix))
                .and_then(|n| n.strip_suffix(".film")) else { continue };
            let (count, done) = name.strip_suffix(".complete").map_or((name, false), |n| (n, true));
            if let Ok(count) = count.parse::<i64>() {
                files.push((count, done, entry.path()));
            }
        }
        files.sort_by(|a, b| b.cmp(a));
        Ok(files)
    }

    pub fn latest_offline(&self, target: i64, size: usize) -> io::Result<Option<OfflineSnapshot>> {
        for (samples, done, file) in self.offline_paths()? {
            if samples <= 0 || samples > target {
                continue;
            }
            match Self::read_offline(&file, samples, done, size) {
                Ok(snapshot) => return Ok(Some(snapshot)),
                Err(error) => eprintln!("offline checkpoint ignored {}: {error}", file.display()),
            }
        }
        Ok(None)
    }

    fn read_offline(path: &Path, samples: i64, done: bool, size: usize) -> io::Result<OfflineSnapshot> {
        const HEADER: usize = 41;
        let bad = || io::Error::new(io::ErrorKind::InvalidData, "offline checkpoint checksum or header");
        let mut file = File::open(path)?;
        if file.metadata()?.len() != (HEADER + size) as u64 {
            return Err(bad());
        }
        let mut header = [0; HEADER];
        file.read_exact(&mut header)?;
        let word = |start| u64::from_le_bytes(header[start..start + 8].try_into().unwrap());
        let stop = Stop::from_byte(header[40]).ok_or_else(bad)?;
        if &header[..8] != b"RAYSFIL1" || word(8) != samples as u64 || word(24) != size as u64
            || done != (stop != Stop::InProgress) {
            return Err(bad());
        }
        let mut data = vec![0; size];
        file.read_exact(&mut data)?;
        if checksum(&data) != word(32) {
            return Err(bad());
        }
        Ok(OfflineSnapshot { samples, elapsed: std::time::Duration::from_nanos(word(16)), stop, data })
    }

    pub fn save_offline(&self, snapshot: &OfflineSnapshot) -> io::Result<()> {
        let state = if snapshot.stop != Stop::InProgress { ".complete" } else { "" };
        let destination = self.directory.join(format!("{}{}{state}.film", self.prefix, snapshot.samples));
        let partial = destination.with_extension(format!("{}.partial", std::process::id()));
        let written = (|| {
            let mut file = File::create(&partial)?;
            file.write_all(b"RAYSFIL1")?;
            file.write_all(&snapshot.samples.to_le_bytes())?;
            file.write_all(&(snapshot.elapsed.as_nanos().min(u64::MAX as u128) as u64).to_le_bytes())?;
            file.write_all(&(snapshot.data.len() as u64).to_le_bytes())?;
            file.write_all(&checksum(&snapshot.data).to_le_bytes())?;
            file.write_all(&[snapshot.stop as u8])?;
            file.write_all(&snapshot.data)?;
            file.sync_all()?;
            drop(file);
            fs::rename(&partial, &destination)?;
            #[cfg(unix)]
            File::open(&self.directory)?.sync_all()?;
            Ok::<_, io::Error>(())
        })();
        if written.is_err() {
            let _ = fs::remove_file(&partial);
        }
        written?;
        // Keep the previous boundary as a fallback if the latest snapshot is damaged.
        for (_, _, older) in self.offline_paths()?.into_iter().skip(2) {
            fs::remove_file(older)?;
        }
        Ok(())
    }

    pub fn clean_offline(&self) -> io::Result<()> {
        for (_, _, file) in self.offline_paths()? {
            fs::remove_file(file)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn offline_checkpoint_recovers_previous_commit_after_corruption() {
        let directory = std::env::temp_dir().join(format!("rays-offline-checkpoint-{}", std::process::id()));
        fs::create_dir_all(&directory).unwrap();
        let checkpoint = Checkpoints::new(&directory.join("image.png"), 8, (32, 24)).unwrap();
        let snapshot = |samples, stop| OfflineSnapshot {
            samples, elapsed: Duration::from_secs(samples as u64), stop, data: vec![samples as u8; 64],
        };
        checkpoint.save_offline(&snapshot(8, Stop::InProgress)).unwrap();
        checkpoint.save_offline(&snapshot(16, Stop::Noise)).unwrap();
        let last = checkpoint.latest_offline(16, 64).unwrap().unwrap();
        assert_eq!((last.samples, last.stop, last.elapsed), (16, Stop::Noise, Duration::from_secs(16)));
        let (_, _, bad) = checkpoint.offline_paths().unwrap().remove(0);
        let mut bytes = fs::read(&bad).unwrap();
        *bytes.last_mut().unwrap() ^= 1;
        fs::write(bad, bytes).unwrap();
        let recovered = checkpoint.latest_offline(16, 64).unwrap().unwrap();
        assert_eq!(recovered.data, vec![8; 64]);
        assert_eq!(recovered.stop, Stop::InProgress);
        checkpoint.clean_offline().unwrap();
        assert!(fs::read_dir(&directory).unwrap().next().is_none());
        fs::remove_dir(directory).unwrap();
    }
}
