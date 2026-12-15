use std::{ffi::{c_void, OsString}, fmt, io, os::windows::ffi::{OsStrExt, OsStringExt}, path::{Path, PathBuf}};

const APPLICATION_DIR: u32 = 0x0200;
const SYSTEM32: u32 = 0x0800;
const LOAD_DIR: u32 = 0x0100;
const RUNTIME_DLLS: &[&str] = include!(concat!(env!("OUT_DIR"), "/runtime_dlls.rs"));

#[link(name = "kernel32")]
unsafe extern "system" {
    fn SetDefaultDllDirectories(flags: u32) -> i32;
    fn GetModuleHandleW(name: *const u16) -> *mut c_void;
    fn GetModuleFileNameW(module: *mut c_void, path: *mut u16, size: u32) -> u32;
    fn LoadLibraryExW(name: *const u16, file: *mut c_void, flags: u32) -> *mut c_void;
}

#[derive(Debug)]
pub enum Error {
    SearchPath(io::Error),
    ModulePath { name: String, source: io::Error },
    ForeignModule { name: String, path: PathBuf, expected: PathBuf },
    SdlVersion(sdl3::Error),
    ImageVersion(sdl3::image::Error),
    MixerVersion(sdl3::mixer::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::SearchPath(error) => write!(out, "could not restrict Windows DLL search: {error}"),
            Self::ModulePath { name, source } => write!(out, "cannot resolve the bundled {name}: {source}"),
            Self::ForeignModule { name, path, expected } => write!(out,
                "{name} loaded from {}. Use the matching runtime beside {}",
                path.display(), expected.display()),
            Self::SdlVersion(error) => write!(out, "{error}"),
            Self::ImageVersion(error) => write!(out, "{error}"),
            Self::MixerVersion(error) => write!(out, "{error}"),
        }
    }
}

impl std::error::Error for Error {}

fn check_module(name: &str, module: *mut c_void, executable: &Path) -> Result<(), Error> {
    let path_error = |source| Error::ModulePath { name: name.into(), source };
    let mut buffer = vec![0; 32_768];
    let size = unsafe { GetModuleFileNameW(module, buffer.as_mut_ptr(), buffer.len() as u32) } as usize;
    if size == 0 || size >= buffer.len() {
        return Err(path_error(io::Error::last_os_error()));
    }
    let path = PathBuf::from(OsString::from_wide(&buffer[..size])).canonicalize().map_err(path_error)?;
    if path.parent() != executable.parent() {
        return Err(Error::ForeignModule { name: name.into(), path, expected: executable.into() });
    }
    Ok(())
}

fn load_bundled(name: &str, executable: &Path) -> Result<(), Error> {
    let path_error = |source| Error::ModulePath { name: name.into(), source };
    let path = executable.with_file_name(name).canonicalize().map_err(path_error)?;
    if path.parent() != executable.parent() {
        return Err(Error::ForeignModule { name: name.into(), path, expected: executable.into() });
    }
    let wide: Vec<_> = path.as_os_str().encode_wide().chain([0]).collect();
    let module = unsafe { LoadLibraryExW(wide.as_ptr(), std::ptr::null_mut(), LOAD_DIR | APPLICATION_DIR | SYSTEM32) };
    if module.is_null() {
        return Err(path_error(io::Error::last_os_error()));
    }
    check_module(name, module, executable)
}

fn check_loaded(executable: &Path) -> Result<(), Error> {
    for &name in RUNTIME_DLLS {
        let wide: Vec<_> = name.encode_utf16().chain([0]).collect();
        let module = unsafe { GetModuleHandleW(wide.as_ptr()) };
        if !module.is_null() {
            check_module(name, module, executable)?;
        }
    }
    Ok(())
}

pub fn configure() -> Result<(), Error> {
    if unsafe { SetDefaultDllDirectories(APPLICATION_DIR | SYSTEM32) } == 0 {
        return Err(Error::SearchPath(io::Error::last_os_error()));
    }
    let executable = std::env::current_exe().and_then(|path| path.canonicalize())
        .map_err(|source| Error::ModulePath { name: "rays.exe".into(), source })?;
    check_loaded(&executable)?;
    for name in ["SDL3.dll", "SDL3_image.dll", "SDL3_mixer.dll"] {
        load_bundled(name, &executable)?;
    }
    sdl3::check_version(true).map_err(Error::SdlVersion)?;
    sdl3::image::check_version(true).map_err(Error::ImageVersion)?;
    sdl3::mixer::check_version(true).map_err(Error::MixerVersion)?;

    // Keep the exact bundled libjpeg available for SDL_image's lazy load.
    // Its encoder is initialized by SDL_image on the first JPEG save.
    for &name in RUNTIME_DLLS.iter().filter(|name| name.starts_with("libjpeg-")) {
        load_bundled(name, &executable)?;
    }
    check_loaded(&executable)
}
