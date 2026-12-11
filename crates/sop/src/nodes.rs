//! Native SOP registry ordering is authored and pinned by flow_manifest.sexp; other node definitions live in Lisp defnodes.
use std::sync::OnceLock;

use crate::edit_graph::Factory;
use crate::{attributes, groups, shapes, sop_topology};

fn build_all() -> Vec<Factory> {
    vec![
        shapes::switch::factory(),
        attributes::image_texels::factory(),
        shapes::clip::factory(),
        sop_topology::edge_collapse::factory(),
        sop_topology::dissolve::factory(),
        sop_topology::poly_bevel::factory(),
        sop_topology::triangulate::factory(),
        shapes::pack_instances::factory(),
        sop_topology::subdivide_cracks::factory(),
        sop_topology::clean::factory(),
        sop_topology::facet::factory(),
        sop_topology::remesh::factory(),
        sop_topology::poly_extrude::factory(),
        sop_topology::file::factory(),
        sop_topology::poly_fill::factory(),
        sop_topology::join_curves::factory(),
        sop_topology::boolean_fracture::factory(),
        sop_topology::boolean::factory(),
        sop_topology::boolean_seam::factory(),
        sop_topology::boolean_detect::factory(),
        sop_topology::intersection_analysis::factory(),
        sop_topology::poly_reduce::factory(),
        sop_topology::convex_hull::factory(),
        sop_topology::fuse::factory(),
        shapes::ray::factory(),
        attributes::distance_from_geometry::factory(),
        attributes::uv_flatten::factory(),
        attributes::uv_relax::factory(),
        groups::group_transfer::factory(),
        sop_topology::poly_cut::factory(),
        attributes::attribute_mirror::factory(),
        sop_topology::triangulate_2d::factory(),
        shapes::soft_transform::factory(),
        attributes::attribute_transfer::factory(),
        attributes::attribute_transfer_surface::factory(),
        attributes::attribute_transfer_all::factory(),
        shapes::null::factory(),
        shapes::exploded_view::factory(),
        crate::volume_raster_nodes::volume_from_geometry(),
        crate::volume_raster_nodes::volume_from_points(),
        crate::curve_nodes::curve_smooth(),
        crate::curve_nodes::curve_resample(),
    ]
}

/// The registry, built once; clones share factories.
pub fn factories() -> Vec<Factory> {
    static ALL: OnceLock<Vec<Factory>> = OnceLock::new();
    ALL.get_or_init(build_all).clone()
}
