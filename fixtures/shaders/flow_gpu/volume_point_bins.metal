#include <metal_stdlib>
using namespace metal;

struct Params {
    uint4 shape_phase;
    float4 origin;
    float4 size;
    uint4 extent;
};

static uint lower_bound(uint key, uint count, device const uint* keys, device const uint* order) {
    uint lo = 0;
    uint hi = count;
    while (lo < hi) {
        uint mid = lo + (hi - lo) / 2;
        if (keys[order[mid]] < key) lo = mid + 1;
        else hi = mid;
    }
    return lo;
}

kernel void volume_point_bins(
    device const float* positions [[buffer(0)]],
    device const float* weights [[buffer(1)]],
    device uint* keys [[buffer(2)]],
    device const uint* order [[buffer(3)]],
    device float* grid [[buffer(4)]],
    constant Params& p [[buffer(5)]],
    uint3 gid [[thread_position_in_grid]])
{
    uint i = gid.x + p.extent.z * gid.y;
    uint3 n = p.shape_phase.xyz;
    uint cells = n.x * n.y * n.z;
    uint points = p.extent.x;
    uint width = p.extent.y;
    if (p.shape_phase.w == 0) {
        if (i >= points) return;
        float3 position(positions[3*i], positions[3*i + 1], positions[3*i + 2]);
        uint cell = cells;
        if (all(position >= p.origin.xyz) && all(position < p.origin.xyz + p.size.xyz)) {
            uint3 c = min(uint3((position - p.origin.xyz) / (p.size.xyz / float3(n))), n - 1u);
            cell = c.x + n.x * (c.y + n.y * c.z);
        }
        keys[i] = cell;
    } else {
        if (i >= cells) return;
        uint lo = lower_bound(i, points, keys, order);
        uint hi = lower_bound(i + 1, points, keys, order);
        if (width == 0) {
            grid[i] = float(hi - lo);
            return;
        }
        for (uint c = 0; c < width; ++c) {
            float sum = 0;
            for (uint j = lo; j < hi; ++j) sum += weights[width * order[j] + c];
            grid[i * width + c] = sum;
        }
    }
}
