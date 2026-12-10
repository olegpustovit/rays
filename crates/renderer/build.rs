use std::env;
use std::path::PathBuf;
use std::process::{self, Command};

fn fail(message: &str) -> ! {
    eprintln!("renderer build.rs: {message}");
    process::exit(1);
}

fn main() {
    let manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap_or_else(|e| fail(&e.to_string())));
    let out_dir = PathBuf::from(env::var("OUT_DIR").unwrap_or_else(|e| fail(&e.to_string())));
    let workspace_root = manifest_dir.join("../..");

    for rel in [
        "shaders/volume.rays",
        "shaders/volume_light.rays",
        "../flow_shader/src/print.rs",
        "../flow_shader/src/print_shader.rs",
    ] {
        println!("cargo:rerun-if-changed={}", manifest_dir.join(rel).display());
    }

    // Separate nested target dir under the workspace target/ avoids deadlocking the outer Cargo's
    // .cargo-lock while keeping print_shader warm across rebuilds (specification/gpu-codegen.md).
    let base_target = out_dir
        .ancestors()
        .nth(4)
        .map(PathBuf::from)
        .unwrap_or_else(|| workspace_root.join("target"));
    let printer_target = base_target.join("shader-printer");

    let cargo = env::var("CARGO").unwrap_or_else(|_| "cargo".to_owned());
    let build = Command::new(&cargo)
        .current_dir(&workspace_root)
        .args(["build", "--quiet", "-p", "flow_shader", "--bin", "print_shader", "--target-dir"])
        .arg(&printer_target)
        .env_remove("CARGO_ENCODED_RUSTFLAGS")
        .env_remove("RUSTFLAGS")
        .status()
        .unwrap_or_else(|e| fail(&format!("failed to spawn cargo for print_shader: {e}")));
    if !build.success() {
        fail("building flow_shader::print_shader failed");
    }

    let printer = printer_target.join("debug").join(format!("print_shader{}", env::consts::EXE_SUFFIX));
    let print = Command::new(&printer)
        .current_dir(&manifest_dir)
        .arg("renderer")
        .arg(&out_dir)
        .args(["scene3_volume", "scene3_volume_depth", "volume_light"])
        .status()
        .unwrap_or_else(|e| fail(&format!("failed to run {}: {e}", printer.display())));
    if !print.success() {
        fail("print_shader failed for renderer volume shaders");
    }
}
