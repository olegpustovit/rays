#include <metal_stdlib>
using namespace metal;

struct Params {
    uint4 shape;
    float4 look;
};

float binomial(const device float* density, uint3 shape, int3 position) {
    float sum = 0.0f;
    for (int z = -1; z <= 1; ++z) {
        for (int y = -1; y <= 1; ++y) {
            for (int x = -1; x <= 1; ++x) {
                int3 p = clamp(position + int3(x, y, z), int3(0), int3(shape) - 1);
                uint cell = uint(p.x) + shape.x * (uint(p.y) + shape.y * uint(p.z));
                float weight = float((2 - abs(x)) * (2 - abs(y)) * (2 - abs(z)));
                sum += max(density[cell], 0.0f) * (weight * 0.015625f);
            }
        }
    }
    return sum;
}

// One lane computes the maximum of one 8^3 brick and its interpolation halo.
kernel void volume_prepare(
    const device float* density [[buffer(0)]],
    device float* scaled [[buffer(1)]],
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
    bool prefilter = params.look.w < 0.0f;
    int halo = int(abs(params.look.w));
    int3 begin = max(first - halo, int3(0));
    int3 end = min(int3(shape), core_end + halo);
    float bound = 0.0;
    for (int z = begin.z; z < end.z; ++z) {
        for (int y = begin.y; y < end.y; ++y) {
            uint row = shape.x * (uint(y) + shape.y * uint(z));
            for (int x = begin.x; x < end.x; ++x) {
                uint cell = row + uint(x);
                float value = max(density[cell], 0.0f) * params.look.x;
                int3 position = int3(x, y, z);
                if (all(position >= first) && all(position < core_end)) {
                    scaled[cell] = prefilter ? binomial(density, shape, position) * params.look.x : value;
                }
                bound = max(bound, value);
            }
        }
    }
    if (bound > 0.0f) {
        bound = max(bound * (halo >= 2 ? 1.0000076293945312f : 1.0000009536743164f), 1.17549435e-38f);
    }
    if (params.look.y != 0.0f || params.look.z != 1.0f) {
        bound = pow(max(bound - params.look.y, 0.0f), params.look.z);
        if (bound > 0.0f) {
            bound = max(bound * 1.0000076293945312f, 1.17549435e-38f);
        }
    }
    bounds[index] = bound;
}
