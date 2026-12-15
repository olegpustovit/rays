use std::{collections::BTreeSet, env, fs, path::{Path, PathBuf}, process::Command};

fn main() {
    if env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("windows") {
        return;
    }

    // Windows resolves the executable's static imports before main. Use the same
    // application and System32 search set for these imports as for lazy loads.
    let gnu = env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("gnu");
    let load_flags = if gnu { "-Wl,--dependent-load-flag=0xA00" } else { "/DEPENDENTLOADFLAG:0xA00" };
    println!("cargo:rustc-link-arg-bin=rays={load_flags}");
    // The PE flag applies to direct imports. Delay SDL so its dependencies
    // are resolved by our restricted LoadLibraryExW call instead.
    for name in ["SDL3.dll", "SDL3_image.dll", "SDL3_mixer.dll"] {
        let flag = if gnu { format!("-Wl,--delayload={name}") } else { format!("/DELAYLOAD:{name}") };
        println!("cargo:rustc-link-arg-bin=rays={flag}");
    }
    if gnu {
        println!("cargo:rustc-link-arg-bin=rays=-ldelayimp");
    } else {
        println!("cargo:rustc-link-arg-bin=rays=delayimp.lib");
    }

    let output = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let executable_dir = output.ancestors().nth(3).expect("Cargo profile directory");
    let sdk = sdl_prefix().join("bin");
    stage_runtime(&sdk, executable_dir, &output);
}

fn sdl_prefix() -> PathBuf {
    println!("cargo:rerun-if-env-changed=SDL3_DIR");
    println!("cargo:rerun-if-env-changed=PKG_CONFIG");
    if let Some(prefix) = env::var_os("SDL3_DIR") {
        return prefix.into();
    }
    let pkg_config = env::var_os("PKG_CONFIG").unwrap_or_else(|| "pkg-config".into());
    if let Ok(result) = Command::new(pkg_config).args(["--variable=prefix", "sdl3"]).output()
        && result.status.success()
        && let Ok(prefix) = String::from_utf8(result.stdout)
        && !prefix.trim().is_empty()
    {
        return PathBuf::from(prefix.trim());
    }
    ["C:/msys64/mingw64", "C:/msys64/ucrt64"].into_iter().map(PathBuf::from)
        .find(|prefix| prefix.join("include/SDL3/SDL.h").is_file())
        .expect("SDL3 SDK not found. Set SDL3_DIR to its installation prefix.")
}

fn stage_runtime(sdk: &Path, executable_dir: &Path, output: &Path) {
    let mut pending = Vec::new();
    for name in ["SDL3.dll", "SDL3_image.dll", "SDL3_mixer.dll"] {
        assert!(sdk.join(name).is_file(), "{name} is missing from {}", sdk.display());
        pending.push(name.to_owned());
    }
    if sdk.join("libstdc++-6.dll").is_file() {
        pending.push("libstdc++-6.dll".into());
    }
    let mut copied = BTreeSet::new();
    while let Some(name) = pending.pop() {
        if !copied.insert(name.clone()) {
            continue;
        }
        let source = sdk.join(&name);
        println!("cargo:rerun-if-changed={}", source.display());
        let bytes = fs::read(&source).unwrap_or_else(|error| panic!("{}: {error}", source.display()));
        // Import names and SDL's optional codec names are stored as ASCII
        // basenames. Only follow files present in this SDK's bin directory.
        for token in bytes.split(|byte| !byte.is_ascii_alphanumeric() && !b"-+_.".contains(byte)) {
            if token.len() > 4 && token.len() <= 255 && token[token.len() - 4..].eq_ignore_ascii_case(b".dll") {
                let dependency = std::str::from_utf8(token).expect("ASCII DLL basename");
                if !dependency.eq_ignore_ascii_case("vulkan-1.dll")
                    && sdk.join(dependency).is_file() && !copied.contains(dependency)
                {
                    pending.push(dependency.to_owned());
                }
            }
        }
        let installed = executable_dir.join(&name);
        if fs::read(&installed).is_ok_and(|current| current == bytes) {
            continue;
        }
        fs::copy(&source, &installed).unwrap_or_else(|error| panic!("stage {}: {error}", installed.display()));
    }
    let dlls: Vec<_> = copied.into_iter().collect();
    fs::write(executable_dir.join("rays-runtime-dlls.txt"), dlls.join("\n") + "\n")
        .expect("write runtime installation manifest");
    fs::write(output.join("runtime_dlls.rs"), format!("&{dlls:?}")).expect("write runtime validation list");
}
