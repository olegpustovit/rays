//! Embed runtime JavaScript directly and print shared WGSL helper sources once from their .rays inputs.
use flow_syntax::Diagnostic;
use flow_web::wgsl;
use std::sync::OnceLock;

const GPU: &str = include_str!("../../../crates/web_export/runtime/gpu.js");
const PRESENT: &str = include_str!("../../../crates/web_export/runtime/present.js");
const PRIMS: &str = include_str!("../../../crates/web_export/runtime/prims.js");
const REGION_BINDINGS: &str = include_str!("../../../crates/web_export/runtime/region_bindings.js");
const RESIDENT: &str = include_str!("../../../crates/web_export/runtime/resident.js");
const RUNTIME: &str = include_str!("../../../crates/web_export/runtime/runtime.js");
const SHAPE2: &str = include_str!("../../../crates/web_export/runtime/shape2.js");
const WORKERS: &str = include_str!("../../../crates/web_export/runtime/workers.js");

const COMPACT_RAYS: &str = include_str!("../../../crates/flow_gpu/shaders/compact.rays");
const DISPATCH_RAYS: &str = include_str!("../../../crates/flow_gpu/shaders/dispatch.rays");
const MARKS_RAYS: &str = include_str!("../../../crates/renderer/shaders/marks.rays");

pub struct Assets {
    pub compact: String,
    pub dispatch: String,
    pub marks: String,
}

fn compute(declarations: &str, entry: &str, size: i64, kernel: &str) -> Result<String, Diagnostic> {
    let (program, buffers) = flow_shader::raster::compute_program(size, declarations, entry)?;
    wgsl::compute(size, kernel, &buffers, &program)
}

fn marks() -> Result<String, Diagnostic> {
    let mut pipelines = Vec::new();
    for (quads, vertex, fragment) in [(true, "marks-vertex", "marks-fragment"), (false, "geometry-vertex", "geometry-fragment"), (true, "quad-vertex", "quad-fragment")] {
        let (v, f) = flow_shader::raster::stages(MARKS_RAYS, vertex, fragment)?;
        // every draw's constants are bound at 6
        let stage = |entry: &str, d: flow_shader::raster::Data| wgsl::Stage {
            entry: entry.to_owned(),
            program: d.program,
            buffers: d.buffers.into_iter().map(|(u, name, slot, words)| (u, if name == "affine" { 6 } else { slot }, words)).collect(),
            elements: d.elements,
            outputs: d.outputs,
        };
        pipelines.push((quads, stage(vertex, v), stage(fragment, f)));
    }
    wgsl::raster(&pipelines)
}

/// Print once per process.
pub fn assets() -> Result<&'static Assets, Diagnostic> {
    static CELL: OnceLock<Result<Assets, Diagnostic>> = OnceLock::new();
    CELL.get_or_init(|| {
        Ok(Assets {
            compact: compute(COMPACT_RAYS, "compact-mask", 256, "compact_mask")?,
            dispatch: compute(DISPATCH_RAYS, "dispatch-arguments", 1, "dispatch_arguments")?,
            marks: marks()?,
        })
    })
    .as_ref()
    .map_err(|d| d.clone())
}

/// Return runtime files in deterministic name order.
pub fn files(assets: &Assets) -> Vec<(String, Vec<u8>)> {
    let mut v: Vec<(&str, &str)> = vec![
        ("gpu.js", GPU),
        ("marks.wgsl", &assets.marks),
        ("present.js", PRESENT),
        ("prims.js", PRIMS),
        ("region_bindings.js", REGION_BINDINGS),
        ("resident.js", RESIDENT),
        ("runtime.js", RUNTIME),
        ("shape2.js", SHAPE2),
        ("workers.js", WORKERS),
    ];
    v.sort();
    v.into_iter().map(|(n, t)| (n.to_owned(), t.as_bytes().to_vec())).collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use flow_shader::raster;
    use std::{io::Write, process::{Command, Stdio}};

    const VOLUME_RASTER: &str = r#"
(defn vert :context value [(id : int)]
  {:position [(float id) 0.0 0.0 1.0] :uvw [(float id) 0.5 0.9]})
(defn frag :context value [(uvw : vec3)]
  (let* [sampled (gpu/sample_3d 3 uvw)
         voxel (gpu/read_3d 7 (* uvw 4.0))
         shared (gpu/read_3d 3 (* uvw 4.0))]
    {:color (+ (+ sampled voxel) shared)}))
"#;

    #[test]
    fn volume_texture_raster_printers() {
        let source = VOLUME_RASTER;
        let direct = raster::msl(false, source, "vert", "frag").unwrap();
        assert!(direct.contains("texture3d<float> texture3 [[texture(3)]]"));
        assert!(direct.contains("texture3d<float> texture7 [[texture(7)]]"));
        assert!(direct.contains("texture3.sample(sampler4,float3("));
        assert!(direct.contains("level(0.0f)"));
        assert!(direct.contains("texture7.read(uint3("));
        assert!(!direct.contains("sampler8"));
        let arguments = raster::msl(true, source, "vert", "frag").unwrap();
        assert!(arguments.contains("raster_texture3d& arguments3"));
        assert!(arguments.contains("texture3d<float> texture7=arguments7.image"));
        let (_, fragment) = raster::spirv(source, "vert", "frag").unwrap();
        let words: Vec<_> = fragment.chunks_exact(4).map(|w| u32::from_le_bytes(w.try_into().unwrap())).collect();
        let mut offset = 5;
        let mut found = [false; 3];
        while offset < words.len() {
            let op = words[offset] & 0xffff;
            let width = (words[offset] >> 16) as usize;
            if op == 25 && words[offset + 3] == 2 { found[0] = true; } // OpTypeImage Dim3D
            if op == 88 { found[1] = true; } // OpImageSampleExplicitLod
            if op == 95 && width == 7 { found[2] = true; } // OpImageFetch with image operands
            offset += width;
        }
        assert_eq!(found, [true; 3]);
        match Command::new("spirv-val").args(["--target-env", "vulkan1.1", "-"]).stdin(Stdio::piped()).spawn() {
            Ok(mut child) => {
                child.stdin.take().unwrap().write_all(&fragment).unwrap();
                assert!(child.wait().unwrap().success());
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => println!("3D raster: spirv-val unavailable"),
            Err(e) => panic!("run spirv-val: {e}"),
        }

        let web_stage = |entry: &str, d: raster::Data| wgsl::Stage {
            entry: entry.into(), program: d.program, buffers: vec![], elements: d.elements, outputs: d.outputs,
        };
        let (v, f) = raster::stages(source, "vert", "frag").unwrap();
        let wgsl = wgsl::raster(&[(false, web_stage("vert", v), web_stage("frag", f))]).unwrap();
        assert!(wgsl.contains("texture3: texture_3d<f32>"));
        assert!(wgsl.contains("texture7: texture_3d<f32>"));
        assert!(wgsl.contains("textureSampleLevel(texture3, sampler4, vec3<f32>("));
        assert!(wgsl.contains("textureLoad(texture7, vec3<i32>(vec3<f32>("));
        assert!(!wgsl.contains("sampler8"));

        let invalid = source.replace("(gpu/sample_3d 3 uvw)", "(gpu/sample_3d 9223372036854775807 uvw)");
        let error = raster::spirv(&invalid, "vert", "frag").unwrap_err();
        assert!(error.message.contains("supported binding range"), "{error:?}");

        let mixed = source.replace("(gpu/read_3d 3 (* uvw 4.0))", "(gpu/read 3 [uvw.x uvw.y])");
        assert_eq!(raster::msl(false, &mixed, "vert", "frag").unwrap_err().code, "E_GPU_FORM");
        assert_eq!(raster::spirv(&mixed, "vert", "frag").unwrap_err().code, "E_GPU_FORM");
        let (v, f) = raster::stages(&mixed, "vert", "frag").unwrap();
        assert_eq!(wgsl::raster(&[(false, web_stage("vert", v), web_stage("frag", f))]).unwrap_err().code, "E_GPU_FORM");
    }
}
