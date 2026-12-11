//! Curve smooth / Catmull-Rom resample SOP regressions through lisp_sop.
use super::support::*;
use crate::lisp_sop;

#[test]
fn sop_curve_smooth_pins_open_ends_and_matches_across_domains() {
    let source = r#"(workspace curve_smooth_test
      (graph g :context sop
        (let* [zig (sop/curve (list [0 0 0] [1 1 0] [2 0 0] [3 1 0] [4 0 0]))
               out (sop/curve_smooth zig :iterations 12 :mode "Taubin" :step 0.5 :pin_ends true)]
          out)))"#;
    let node = lisp_sop::workspace_node(&[], source);
    let g1 = cook_once(1, &node);
    let g8 = cook_once(8, &node);
    assert_eq!(geometry_bytes(&g1), geometry_bytes(&g8));
    let base = cook_once(
        1,
        &lisp_sop::node(&[], r#"(sop/curve (list [0 0 0] [1 1 0] [2 0 0] [3 1 0] [4 0 0]))"#),
    );
    let p0 = rdk_core::geometry::positions(&base);
    let p1 = rdk_core::geometry::positions(&g1);
    let (x0, y0, z0) = rdk_core::packed::float3::get(p0, 0).unwrap();
    let (x1, y1, z1) = rdk_core::packed::float3::get(p1, 0).unwrap();
    assert_eq!((x0, y0, z0), (x1, y1, z1), "start pinned");
    let (x0e, y0e, z0e) = rdk_core::packed::float3::get(p0, 4).unwrap();
    let (x1e, y1e, z1e) = rdk_core::packed::float3::get(p1, 4).unwrap();
    assert_eq!((x0e, y0e, z0e), (x1e, y1e, z1e), "end pinned");
    let mut amp0 = 0.0_f64;
    let mut amp1 = 0.0_f64;
    for i in 0..5 {
        let (_, y, _) = rdk_core::packed::float3::get(p0, i).unwrap();
        amp0 = amp0.max(y.abs());
        let (_, y, _) = rdk_core::packed::float3::get(p1, i).unwrap();
        amp1 = amp1.max(y.abs());
    }
    assert!(amp1 + 1e-9 < amp0, "zigzag amp {amp0} -> {amp1}");
}

#[test]
fn sop_curve_resample_catmull_rom_is_deterministic_across_domains() {
    let source = r#"(workspace curve_resample_test
      (graph g :context sop
        (let* [zig (sop/curve (list [0 0 0] [1 1 0] [2 0 0] [3 1 0] [4 0 0]))
               out (sop/curve_resample zig :segments 16 :method_ "Catmull-Rom")]
          out)))"#;
    let node = lisp_sop::workspace_node(&[], source);
    let g1 = cook_once(1, &node);
    let g8 = cook_once(8, &node);
    assert_eq!(geometry_bytes(&g1), geometry_bytes(&g8));
    assert_eq!(rdk_core::geometry::point_count(&g1), 17);
    let p = rdk_core::geometry::positions(&g1);
    let (x0, y0, _) = rdk_core::packed::float3::get(p, 0).unwrap();
    let (x1, y1, _) = rdk_core::packed::float3::get(p, 16).unwrap();
    assert!((x0 - 0.0).abs() < 1e-12 && y0.abs() < 1e-12);
    assert!((x1 - 4.0).abs() < 1e-12 && y1.abs() < 1e-12);
}
