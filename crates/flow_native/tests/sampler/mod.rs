//! Opt-in in-process sampling profiler for the solver benchmark (RAYS_BENCH_SAMPLE=<path>).
//! Every millisecond it suspends each other thread of the process, unwinds its stack through the
//! x64 unwind tables (.pdata, which windows-gnu emits) and resumes it. Nothing allocates while a
//! thread is suspended. The file holds module lines (index, link-time base, path) and one line per
//! sample: thread id, then module:rva frames, innermost first. Symbolize it offline with addr2line.
#![allow(dead_code)]

#[cfg(all(windows, target_arch = "x86_64"))]
mod imp {
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;

    type Handle = *mut c_void;

    #[repr(C, align(16))]
    struct Context([u8; 1232]);
    const CONTEXT_FULL: u32 = 0x0010_000B;
    const FLAGS: usize = 0x30;
    const RSP: usize = 0x98;
    const RIP: usize = 0xF8;

    #[repr(C)]
    struct ThreadEntry { size: u32, usage: u32, thread: u32, owner: u32, base_priority: i32, delta_priority: i32, flags: u32 }

    unsafe extern "system" {
        fn GetCurrentProcessId() -> u32;
        fn GetCurrentThreadId() -> u32;
        fn CreateToolhelp32Snapshot(flags: u32, pid: u32) -> Handle;
        fn Thread32First(snapshot: Handle, entry: *mut ThreadEntry) -> i32;
        fn Thread32Next(snapshot: Handle, entry: *mut ThreadEntry) -> i32;
        fn OpenThread(access: u32, inherit: i32, id: u32) -> Handle;
        fn SuspendThread(thread: Handle) -> u32;
        fn ResumeThread(thread: Handle) -> u32;
        fn GetThreadContext(thread: Handle, context: *mut Context) -> i32;
        fn RtlLookupFunctionEntry(pc: u64, base: *mut u64, history: *mut c_void) -> *mut c_void;
        fn RtlVirtualUnwind(kind: u32, base: u64, pc: u64, entry: *mut c_void, context: *mut Context,
            handler_data: *mut *mut c_void, establisher: *mut u64, pointers: *mut c_void) -> *mut c_void;
        fn CloseHandle(handle: Handle) -> i32;
        fn GetModuleHandleExW(flags: u32, address: *const c_void, module: *mut Handle) -> i32;
        fn GetModuleFileNameW(module: Handle, name: *mut u16, size: u32) -> u32;
    }

    fn get(context: &Context, at: usize) -> u64 { u64::from_le_bytes(context.0[at..at + 8].try_into().unwrap()) }
    fn set(context: &mut Context, at: usize, value: u64) { context.0[at..at + 8].copy_from_slice(&value.to_le_bytes()) }

    fn threads(own: u32) -> Vec<(u32, Handle)> {
        let mut out = Vec::new();
        unsafe {
            let snapshot = CreateToolhelp32Snapshot(4, 0);
            if snapshot as isize == -1 { return out; }
            let mut entry = ThreadEntry { size: std::mem::size_of::<ThreadEntry>() as u32, usage: 0, thread: 0, owner: 0, base_priority: 0, delta_priority: 0, flags: 0 };
            let mut ok = Thread32First(snapshot, &mut entry);
            while ok != 0 {
                if entry.owner == GetCurrentProcessId() && entry.thread != own {
                    // THREAD_SUSPEND_RESUME | THREAD_GET_CONTEXT | THREAD_QUERY_INFORMATION
                    let handle = OpenThread(0x0002 | 0x0008 | 0x0040, 0, entry.thread);
                    if !handle.is_null() { out.push((entry.thread, handle)); }
                }
                ok = Thread32Next(snapshot, &mut entry);
            }
            CloseHandle(snapshot);
        }
        out
    }

    fn capture(handle: Handle, frames: &mut [u64; 128]) -> usize {
        let mut n = 0;
        unsafe {
            if SuspendThread(handle) == u32::MAX { return 0; }
            let mut context = Context([0; 1232]);
            context.0[FLAGS..FLAGS + 4].copy_from_slice(&CONTEXT_FULL.to_le_bytes());
            if GetThreadContext(handle, &mut context) != 0 {
                while n < frames.len() {
                    let pc = get(&context, RIP);
                    if pc < 0x10000 { break; }
                    frames[n] = pc;
                    n += 1;
                    let mut base = 0u64;
                    let entry = RtlLookupFunctionEntry(pc, &mut base, std::ptr::null_mut());
                    if entry.is_null() {
                        let sp = get(&context, RSP);
                        if sp < 0x10000 { break; }
                        set(&mut context, RIP, *(sp as *const u64));
                        set(&mut context, RSP, sp + 8);
                    } else {
                        let mut data = std::ptr::null_mut();
                        let mut frame = 0u64;
                        RtlVirtualUnwind(0, base, pc, entry, &mut context, &mut data, &mut frame, std::ptr::null_mut());
                    }
                }
            }
            ResumeThread(handle);
        }
        n
    }

    pub struct Sampler { stop: Arc<AtomicBool>, worker: Option<std::thread::JoinHandle<Vec<(u32, Vec<u64>)>>>, path: std::path::PathBuf }

    struct Send(Vec<(u32, Handle)>);
    unsafe impl std::marker::Send for Send {}

    pub fn start(path: std::path::PathBuf) -> Sampler {
        let stop = Arc::new(AtomicBool::new(false));
        let flag = Arc::clone(&stop);
        let worker = std::thread::spawn(move || {
            let own = unsafe { GetCurrentThreadId() };
            let mut samples = Vec::with_capacity(1 << 16);
            let mut targets = Send(threads(own));
            let mut tick = 0u32;
            let mut frames = [0u64; 128];
            while !flag.load(Ordering::Relaxed) {
                for &(id, handle) in &targets.0 {
                    let n = capture(handle, &mut frames);
                    if n > 0 { samples.push((id, frames[..n].to_vec())); }
                }
                tick += 1;
                if tick % 100 == 0 {
                    for (_, handle) in targets.0.drain(..) { unsafe { CloseHandle(handle); } }
                    targets = Send(threads(own));
                }
                std::thread::sleep(std::time::Duration::from_millis(1));
            }
            for (_, handle) in targets.0.drain(..) { unsafe { CloseHandle(handle); } }
            samples
        });
        Sampler { stop, worker: Some(worker), path }
    }

    fn module_of(address: u64) -> Option<(u64, String)> {
        unsafe {
            let mut module = std::ptr::null_mut();
            // FROM_ADDRESS | UNCHANGED_REFCOUNT
            if GetModuleHandleExW(0x4 | 0x2, address as *const c_void, &mut module) == 0 { return None; }
            let mut name = [0u16; 1024];
            let len = GetModuleFileNameW(module, name.as_mut_ptr(), name.len() as u32) as usize;
            Some((module as u64, String::from_utf16_lossy(&name[..len])))
        }
    }

    fn preferred_base(path: &str) -> u64 {
        let Ok(bytes) = std::fs::read(path) else { return 0 };
        let pe = u32::from_le_bytes(bytes[0x3c..0x40].try_into().unwrap()) as usize;
        let optional = pe + 24;
        if bytes.len() < optional + 32 || u16::from_le_bytes([bytes[optional], bytes[optional + 1]]) != 0x20b { return 0; }
        u64::from_le_bytes(bytes[optional + 24..optional + 32].try_into().unwrap())
    }

    impl Sampler {
        pub fn finish(mut self) -> usize {
            use std::collections::HashMap;
            use std::io::Write;
            self.stop.store(true, Ordering::Relaxed);
            let samples = self.worker.take().unwrap().join().unwrap();
            let mut modules: Vec<(u64, String)> = Vec::new();
            let mut cache: HashMap<u64, Option<usize>> = HashMap::new();
            let mut out = std::io::BufWriter::new(std::fs::File::create(&self.path).unwrap());
            let mut lines = Vec::with_capacity(samples.len());
            for (thread, frames) in &samples {
                let mut line = format!("s {thread}");
                for &pc in frames {
                    let index = *cache.entry(pc).or_insert_with(|| module_of(pc).map(|(base, path)| {
                        modules.iter().position(|(b, _)| *b == base).unwrap_or_else(|| { modules.push((base, path)); modules.len() - 1 })
                    }));
                    match index {
                        Some(i) => line.push_str(&format!(" {i}:{:x}", pc - modules[i].0)),
                        None => line.push_str(&format!(" ?:{pc:x}")),
                    }
                }
                lines.push(line);
            }
            for (i, (_, path)) in modules.iter().enumerate() {
                writeln!(out, "m {i} {:x} {path}", preferred_base(path)).unwrap();
            }
            for line in lines { writeln!(out, "{line}").unwrap(); }
            samples.len()
        }
    }
}

#[cfg(all(windows, target_arch = "x86_64"))]
pub use imp::start;

#[cfg(not(all(windows, target_arch = "x86_64")))]
pub struct Sampler;
#[cfg(not(all(windows, target_arch = "x86_64")))]
pub fn start(_: std::path::PathBuf) -> Sampler { Sampler }
#[cfg(not(all(windows, target_arch = "x86_64")))]
impl Sampler { pub fn finish(self) -> usize { 0 } }
