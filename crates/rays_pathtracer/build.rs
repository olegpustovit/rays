use std::{env, fs, path::PathBuf};

fn main() {
    println!("cargo:rerun-if-changed=pathtrace.rays");
    let source = fs::read_to_string("pathtrace.rays").expect("read pathtrace.rays");
    let out = PathBuf::from(env::var_os("OUT_DIR").expect("OUT_DIR"));
    // Select before Lisp checking and lowering: dead branches can still affect register numbers.
    for (variant, filename) in [
        (";@base", "pathtrace.rays"),
        (";@volume", "pathtrace_volume.rays"),
    ] {
        let mut selected = false;
        let mut text = String::new();
        for line in source.split_inclusive('\n') {
            match line.trim_end() {
                ";@both" => selected = true,
                marker @ (";@base" | ";@volume") => selected = marker == variant,
                _ if selected => text.push_str(line),
                _ => {}
            }
        }
        fs::write(out.join(filename), text).expect("write pathtrace specialization");
    }
}
