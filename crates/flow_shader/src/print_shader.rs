//! `print_shader OWNER [OUT_DIR [NAME...]]`: prints OWNER's shaders from `shaders/NAME.rays`
//! into OUT_DIR (default `.`): NAME.metal and the Vulkan modules NAME.{vert,frag,comp}.spv.
use std::fs;
use std::path::PathBuf;

fn main() {
    let mut args = std::env::args().skip(1);
    let owner = args.next().unwrap_or_else(|| {
        eprintln!("usage: print_shader OWNER [OUT_DIR [NAME...]]");
        std::process::exit(2);
    });
    let out_dir = args.next().map(PathBuf::from);
    let filter: Vec<String> = args.collect();
    let source = |name: &str| fs::read_to_string(format!("shaders/{name}.rays")).unwrap_or_else(|e| panic!("shaders/{name}.rays: {e}"));
    let wanted = |name: &str| filter.is_empty() || filter.iter().any(|f| f == name);
    match flow_shader::print::print_some(&owner, &source, &wanted) {
        Ok(files) => {
            for (name, bytes) in files {
                let path = match &out_dir {
                    Some(dir) => dir.join(&name),
                    None => PathBuf::from(&name),
                };
                if let Err(e) = fs::write(&path, bytes) {
                    eprintln!("{}: {e}", path.display());
                    std::process::exit(1);
                }
            }
        }
        Err(message) => {
            eprintln!("{message}");
            std::process::exit(1);
        }
    }
}
