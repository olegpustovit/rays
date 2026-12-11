#include <metal_stdlib>
using namespace metal;

struct Params {
    uint4 shape;
    float4 metric;
    float4 detail;
    float4 gamma;
};

// Matches medium-flow-detail in rays_pathtracer/volume_transport.rays.
float flow_pattern(float3 p) {
    return sin(p.x + 0.41f * p.y) * sin(p.y + 0.63f * p.z) * sin(p.z + 0.57f * p.x);
}

kernel void volume_flow_bake(
    const device float* density [[buffer(0)]],
    const device float* offsets [[buffer(1)]],
    device float* baked [[buffer(2)]],
    constant Params& params [[buffer(3)]],
    uint2 gid [[thread_position_in_grid]])
{
    uint3 shape = params.shape.xyz;
    uint cell = gid.x + gid.y * params.shape.w;
    if (cell >= shape.x * shape.y * shape.z) {
        return;
    }
    float scaled = max(density[cell], 0.0f) * params.detail.z;
    float rho = max(scaled - params.detail.w, 0.0f);
    if (rho > 0.0f && params.gamma.x != 1.0f) {
        rho = pow(rho, params.gamma.x);
    }
    if (rho > 0.0f) {
        uint3 ijk = uint3(cell % shape.x, cell / shape.x % shape.y, cell / (shape.x * shape.y));
        float3 p = ((float3(ijk) + 0.5f) / float3(shape)) * params.metric.xyz * params.metric.w;
        uint at = 3u * cell;
        float3 offset = float3(offsets[at], offsets[at + 1u], offsets[at + 2u]) * params.metric.w;
        float a = params.detail.x;
        float b = fract(a + 0.5f);
        float ramp = 1.0f - abs(2.0f * a - 1.0f);
        float weight = ramp * ramp * (3.0f - 2.0f * ramp);
        float base = flow_pattern(p);
        float da = flow_pattern(p - a * offset) - base;
        float db = flow_pattern(p - b * offset) - base;
        float factor = 1.0f + 0.5f * params.detail.y * (weight * da + (1.0f - weight) * db);
        rho *= max(factor, 0.0f);
    }
    baked[cell] = rho;
}
