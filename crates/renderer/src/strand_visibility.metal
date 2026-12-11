// The opaque color target holds the winner until its shading replaces the tag.
struct StrandColor {
    float4 rgba [[color(0), raster_order_group(0)]];
};

uint3 strand_tag(uint primitive, uint instance) {
    uint id = instance == 0 ? primitive : (instance << 6) | (primitive & 63u);
    return uint3(id & 255u, (id >> 8) & 255u, id >> 16);
}

fragment StrandColor strand_tag_fragment(scene3_vertex_out in [[stage_in]],
                                         uint primitive [[primitive_id]]) {
    return {float4(float3(strand_tag(primitive, in.instance)) / 255.0f, 0.0f)};
}

[[early_fragment_tests]]
fragment StrandColor strand_shade_fragment(
    uint primitive [[primitive_id]],
    float4 previous [[color(0), raster_order_group(0)]],
