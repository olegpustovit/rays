#include <metal_stdlib>
using namespace metal;

// The dye table of volume::Dye::table on the device: params.dyes[i].rgb is dye i's absorption (density
// scale applied); a cell's RGB absorption is the dye-weighted sum, stored as binary16 (clamped to its range).
struct Params {
    uint4 shape;
    float4 dyes[3];
};

float3 absorption(const device float* dye, constant Params& params, uint cell) {
    float3 sum = float3(0.0f);
    for (uint i = 0; i < 3; ++i) {
        sum += max(dye[3u * cell + i], 0.0f) * params.dyes[i].xyz;
    }
    return float3(half3(min(sum, float3(65504.0f))));
}

// One lane writes one 8^3 brick of the table and bounds its largest channel over a one-cell halo.
kernel void dye_prepare(
    const device float* dye [[buffer(0)]],
    device half* table [[buffer(1)]],
    device float* bounds [[buffer(2)]],
    constant Params& params [[buffer(3)]],
    uint2 gid [[thread_position_in_grid]])
{
    uint index = gid.x + gid.y * params.shape.w;
    uint3 shape = params.shape.xyz;
    uint3 bricks = (shape + 7u) / 8u;
    if (index >= bricks.x * bricks.y * bricks.z) {
        return;
    }
    uint3 brick = uint3(index % bricks.x, index / bricks.x % bricks.y, index / (bricks.x * bricks.y));
    int3 first = int3(brick * 8u);
    int3 core_end = min(int3(shape), first + 8);
    int3 begin = max(first - 1, int3(0));
    int3 end = min(int3(shape), core_end + 1);
    float bound = 0.0f;
    for (int z = begin.z; z < end.z; ++z) {
        for (int y = begin.y; y < end.y; ++y) {
            uint row = shape.x * (uint(y) + shape.y * uint(z));
            for (int x = begin.x; x < end.x; ++x) {
                uint cell = row + uint(x);
                float3 value = absorption(dye, params, cell);
                int3 position = int3(x, y, z);
                if (all(position >= first) && all(position < core_end)) {
                    table[3u * cell] = half(value.x);
                    table[3u * cell + 1u] = half(value.y);
                    table[3u * cell + 2u] = half(value.z);
                }
                bound = max(bound, max(value.x, max(value.y, value.z)));
            }
        }
    }
    if (bound > 0.0f) {
        bound = max(bound * 1.0000009536743164f, 1.17549435e-38f);
    }
    bounds[index] = bound;
}
