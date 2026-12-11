//! The pipelines' stages, printed from crates/renderer/shaders/NAME.rays and captured in
//! fixtures/shaders/renderer (the Rust flow_shader port must reproduce them byte for byte).
//! Volume stages are printed at build time into OUT_DIR by build.rs via flow_shader::print_shader.

pub const GEOMETRY: &str = include_str!("../../../fixtures/shaders/renderer/geometry.metal");
pub const QUAD: &str = include_str!("../../../fixtures/shaders/renderer/quad.metal");
pub const UI: &str = include_str!("../../../fixtures/shaders/renderer/ui.metal");
pub const MARKS: &str = include_str!("../../../fixtures/shaders/renderer/marks.metal");
pub const MARKS_FILL: &str = include_str!("../../../fixtures/shaders/renderer/marks_fill.metal");
pub const SCENE3: &str = include_str!("../../../fixtures/shaders/renderer/scene3.metal");
pub const SCENE3_POINTS: &str = include_str!("../../../fixtures/shaders/renderer/scene3_points.metal");
pub const SCENE3_TEXTURED: &str = include_str!("../../../fixtures/shaders/renderer/scene3_textured.metal");
pub const SCENE3_WORLD: &str = include_str!("../../../fixtures/shaders/renderer/scene3_world.metal");
pub const SCENE3_SUN_DEPTH: &str = include_str!("../../../fixtures/shaders/renderer/scene3_sun_depth.metal");
pub const SCENE3_VOLUME: &str = include_str!(concat!(env!("OUT_DIR"), "/scene3_volume.metal"));
pub const SCENE3_VOLUME_HALF: &str = include_str!(concat!(env!("OUT_DIR"), "/scene3_volume_half.metal"));
pub const SCENE3_VOLUME_PREVIEW: &str = include_str!(concat!(env!("OUT_DIR"), "/scene3_volume_preview.metal"));
pub const SCENE3_VOLUME_DEPTH: &str = include_str!(concat!(env!("OUT_DIR"), "/scene3_volume_depth.metal"));
pub const VOLUME_LIGHT: &str = include_str!(concat!(env!("OUT_DIR"), "/volume_light.metal"));

/// Vulkan's stages (``).
pub mod spirv {
    pub const MARKS_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/marks.vert.spv");
    pub const MARKS_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/marks.frag.spv");
    pub const MARKS_FILL_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/marks_fill.vert.spv");
    pub const MARKS_FILL_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/marks_fill.frag.spv");
    pub const UI_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/ui.vert.spv");
    pub const UI_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/ui.frag.spv");
    pub const SCENE3_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3.vert.spv");
    pub const SCENE3_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3.frag.spv");
    pub const SCENE3_POINTS_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_points.vert.spv");
    pub const SCENE3_POINTS_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_points.frag.spv");
    pub const SCENE3_TEXTURED_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_textured.vert.spv");
    pub const SCENE3_TEXTURED_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_textured.frag.spv");
    pub const SCENE3_SUN_DEPTH_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_sun_depth.vert.spv");
    pub const SCENE3_SUN_DEPTH_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_sun_depth.frag.spv");
    pub const SCENE3_WORLD_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_world.vert.spv");
    pub const SCENE3_WORLD_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/scene3_world.frag.spv");
    pub const GEOMETRY_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/geometry.vert.spv");
    pub const GEOMETRY_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/geometry.frag.spv");
    pub const QUAD_VERT: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/quad.vert.spv");
    pub const QUAD_FRAG: &[u8] = include_bytes!("../../../fixtures/shaders/renderer/quad.frag.spv");
    pub const SCENE3_VOLUME_VERT: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume.vert.spv"));
    pub const SCENE3_VOLUME_FRAG: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume.frag.spv"));
    pub const SCENE3_VOLUME_DEPTH_VERT: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_depth.vert.spv"));
    pub const SCENE3_VOLUME_DEPTH_FRAG: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_depth.frag.spv"));
    pub const VOLUME_LIGHT_COMP: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/volume_light.comp.spv"));
}

#[cfg(test)]
mod test_volume_shaders {
    use super::*;
    use std::io::Write;
    use std::process::{Command, Stdio};

    #[test]
    fn volume_printed_shaders_have_entries_and_pass_spirv_val() {
        assert!(SCENE3_VOLUME.contains("volume_vertex") && SCENE3_VOLUME.contains("volume_fragment"));
        assert!(SCENE3_VOLUME.contains("texture3d<float> texture4"), "volume shader must bind a 3D texture");
        assert!(SCENE3_VOLUME.contains("texture4.sample(sampler5,float3("), "volume shader must sample 3D via gpu/sample_3d");
        assert!(SCENE3_VOLUME_HALF.contains("volume_half_fragment"));
        assert!(SCENE3_VOLUME_PREVIEW.contains("volume_preview_fragment"));
        assert!(SCENE3_VOLUME_DEPTH.contains("volume_depth_vertex") && SCENE3_VOLUME_DEPTH.contains("volume_depth_fragment"));
        assert!(VOLUME_LIGHT.contains("kernel void volume_light"));

        let modules: &[(&str, &[u8])] = &[
            ("scene3_volume.vert.spv", spirv::SCENE3_VOLUME_VERT),
            ("scene3_volume.frag.spv", spirv::SCENE3_VOLUME_FRAG),
            ("scene3_volume_half.vert.spv", include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_half.vert.spv"))),
            ("scene3_volume_half.frag.spv", include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_half.frag.spv"))),
            ("scene3_volume_preview.vert.spv", include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_preview.vert.spv"))),
            ("scene3_volume_preview.frag.spv", include_bytes!(concat!(env!("OUT_DIR"), "/scene3_volume_preview.frag.spv"))),
            ("scene3_volume_depth.vert.spv", spirv::SCENE3_VOLUME_DEPTH_VERT),
            ("scene3_volume_depth.frag.spv", spirv::SCENE3_VOLUME_DEPTH_FRAG),
            ("volume_light.comp.spv", spirv::VOLUME_LIGHT_COMP),
        ];
        for (name, bytes) in modules {
            assert!(bytes.len() >= 20 && bytes.len() % 4 == 0, "{name}: invalid SPIR-V byte length {}", bytes.len());
            assert_eq!(u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]), 0x0723_0203, "{name}: bad SPIR-V magic");
        }
        let has_spirv_val = Command::new("spirv-val").arg("--version").stdout(Stdio::null()).stderr(Stdio::null()).status().is_ok();
        if !has_spirv_val {
            return;
        }
        for (name, bytes) in modules {
            let mut child = Command::new("spirv-val")
                .args(["--target-env", "vulkan1.1", "-"])
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap_or_else(|e| panic!("failed to spawn spirv-val for {name}: {e}"));
            child.stdin.take().unwrap().write_all(bytes).unwrap();
            let out = child.wait_with_output().unwrap();
            assert!(
                out.status.success(),
                "{name} failed spirv-val:
{}{}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            );
        }
    }

    /// The names in every OpEntryPoint of a SPIR-V module (opcode 15: model, id, literal name).
    fn entry_names(bytes: &[u8]) -> Vec<String> {
        let words: Vec<u32> = bytes.chunks(4).map(|c| u32::from_le_bytes([c[0], c[1], c[2], c[3]])).collect();
        let (mut at, mut names) = (5, Vec::new());
        while at < words.len() {
            let (count, opcode) = ((words[at] >> 16) as usize, words[at] & 0xffff);
            if count == 0 {
                break;
            }
            if opcode == 15 {
                let name: Vec<u8> = words[at + 3..at + count].iter().flat_map(|w| w.to_le_bytes()).take_while(|b| *b != 0).collect();
                names.push(String::from_utf8(name).expect("utf8 entry name"));
            }
            at += count;
        }
        names
    }

    /// Vulkan finds the light kernel only under the name the SPIR-V module declares; asking for
    /// "volume_light" made the first volume frame fail library creation on the RTX.
    #[test]
    fn volume_light_entry_matches_printed_modules() {
        let entry = crate::renderer_pipeline::volume_light_entry("vulkan");
        assert_eq!(entry_names(spirv::VOLUME_LIGHT_COMP), vec![entry.to_owned()]);
        assert!(VOLUME_LIGHT.contains(&format!("kernel void {}", crate::renderer_pipeline::volume_light_entry("metal"))));
    }
}
