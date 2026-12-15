//! Resource admission for the synchronous headless renderer.
use std::time::{Duration, Instant};

const MIB: u64 = 1 << 20;
const WINDOWS_RESERVE: u64 = 5120 * MIB;

pub(crate) struct HostReserve {
    bytes: u64,
    next_check: Instant,
}

impl HostReserve {
    pub fn new(mib: i64) -> Self {
        let bytes = if mib > 0 {
            (mib as u64).saturating_mul(MIB)
        } else if cfg!(windows) {
            WINDOWS_RESERVE
        } else {
            (mem::physical_ram().max(0) as u64 / 8).min(WINDOWS_RESERVE)
        };
        Self { bytes, next_check: Instant::now() }
    }

    pub fn admit(&mut self, extra: u64) -> Result<(), String> {
        self.admit_with(extra, available, Duration::from_secs(30))
    }

    fn admit_with(&mut self, extra: u64, available: impl Fn() -> Option<u64>, timeout: Duration) -> Result<(), String> {
        if extra == 0 && Instant::now() < self.next_check {
            return Ok(());
        }
        let required = self.bytes.saturating_add(extra);
        let started = Instant::now();
        let mut waiting = false;
        loop {
            let free = available().ok_or("Available physical memory could not be measured.")?;
            if free >= required {
                if waiting {
                    eprintln!("offline host memory admitted available={free} required={required}");
                }
                self.next_check = Instant::now() + Duration::from_millis(500);
                return Ok(());
            }
            if !waiting {
                eprintln!("offline waiting for host memory available={free} required={required}");
                waiting = true;
            }
            if started.elapsed() >= timeout {
                return Err(format!("Offline render requires {required} bytes of available host memory; {free} bytes were available."));
            }
            std::thread::sleep(Duration::from_millis(500));
        }
    }
}

pub(crate) fn tile_extent(
    mut width: i64, mut height: i64, resident: i64, recommended: i64, requested_mib: i64,
) -> Result<(i64, i64), String> {
    let requested = requested_mib.saturating_mul(MIB as i64);
    let ceiling = match (recommended > 0, requested > 0) {
        (true, true) => recommended.min(requested),
        (true, false) => recommended,
        (false, true) => requested,
        _ => return Ok((width, height)),
    };
    let bytes = rays_pathtracer::rays_pathtracer::OFFLINE_FILM_BYTES_PER_PIXEL;
    let available = ceiling.saturating_sub(resident).saturating_sub(64 * MIB as i64);
    if available < bytes {
        return Err(format!("Offline scene needs {resident} device bytes before its film; the device ceiling is {ceiling}."));
    }
    while width.saturating_mul(height).saturating_mul(bytes) > available {
        if width >= height { width = (width / 2).max(1); } else { height = (height / 2).max(1); }
    }
    Ok((width, height))
}

#[cfg(windows)]
fn available() -> Option<u64> {
    #[repr(C)]
    struct MemoryStatus {
        length: u32,
        load: u32,
        total_physical: u64,
        available_physical: u64,
        total_page_file: u64,
        available_page_file: u64,
        total_virtual: u64,
        available_virtual: u64,
        available_extended_virtual: u64,
    }
    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn GlobalMemoryStatusEx(status: *mut MemoryStatus) -> i32;
    }
    // SAFETY: this Windows structure accepts zeroed fields and its size in bytes.
    let mut status: MemoryStatus = unsafe { std::mem::zeroed() };
    status.length = std::mem::size_of::<MemoryStatus>() as u32;
    // SAFETY: Windows fills this initialized structure synchronously.
    (unsafe { GlobalMemoryStatusEx(&mut status) } != 0).then_some(status.available_physical)
}

#[cfg(target_os = "linux")]
fn available() -> Option<u64> {
    let info = std::fs::read_to_string("/proc/meminfo").ok()?;
    let kib = info.lines().find_map(|line| line.strip_prefix("MemAvailable:"))?
        .split_whitespace().next()?.parse::<u64>().ok()?;
    Some(kib.saturating_mul(1024))
}

#[cfg(target_os = "macos")]
fn available() -> Option<u64> {
    unsafe extern "C" {
        static mach_task_self_: u32;
        fn mach_host_self() -> u32;
        fn mach_port_deallocate(task: u32, name: u32) -> i32;
        fn host_page_size(host: u32, size: *mut usize) -> i32;
        fn host_statistics64(host: u32, flavor: i32, info: *mut u32, count: *mut u32) -> i32;
    }
    const HOST_VM_INFO64: i32 = 4;
    let mut vm = [0u64; 32]; // vm_statistics64 has 8-byte alignment and starts with four 32-bit page counts.
    let mut words = (std::mem::size_of_val(&vm) / 4) as u32;
    let mut page_size = 0;
    // SAFETY: the aligned statistics buffer has room for the declared word count.
    // mach_host_self returns an owned send right, which is deallocated on return.
    let (page_status, info_status) = unsafe {
        let host = mach_host_self();
        let page = host_page_size(host, &mut page_size);
        let info = host_statistics64(host, HOST_VM_INFO64, vm.as_mut_ptr().cast(), &mut words);
        mach_port_deallocate(mach_task_self_, host);
        (page, info)
    };
    if page_status != 0 || info_status != 0 || words < 4 || page_size == 0 {
        return None;
    }
    // The free and inactive counts are the first words of the first and second 64-bit pairs.
    let free = u64::from(vm[0] as u32);
    let inactive = u64::from(vm[1] as u32);
    Some((free + inactive).saturating_mul(page_size as u64))
}

#[cfg(not(any(windows, target_os = "linux", target_os = "macos")))]
fn available() -> Option<u64> { None }

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn offline_host_reserve_counts_tile_bytes() {
        let mut reserve = HostReserve::new(1);
        let extra = 4096;
        let required = MIB + extra;
        let error = reserve.admit_with(extra, || Some(required - 1), Duration::ZERO).unwrap_err();
        assert!(error.contains(&format!("requires {required} bytes")), "{error}");
        reserve.admit_with(extra, || Some(required), Duration::ZERO).unwrap();
        assert_eq!(HostReserve::new(i64::MAX).bytes, u64::MAX);
    }

    #[test]
    fn offline_film_shrinks_or_refuses_fixed_scene() {
        let reserved = 800 * MIB as i64;
        let (w, h) = tile_extent(3840, 2160, reserved, 1024 * MIB as i64, 0).unwrap();
        assert!(w < 3840 || h < 2160);
        assert!(w * h * 120 + reserved + 64 * MIB as i64 <= 1024 * MIB as i64);
        assert!(tile_extent(3840, 2160, reserved, 1024 * MIB as i64, 800).is_err());
    }
}
