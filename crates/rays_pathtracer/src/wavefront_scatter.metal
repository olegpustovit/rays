#include <metal_stdlib>
using namespace metal;

struct PathState { float4 planes[6]; };

kernel void scatter_paths(
    const device float4* p0 [[buffer(0)]],
    const device float4* p1 [[buffer(1)]],
    const device float4* p2 [[buffer(2)]],
    const device float4* p3 [[buffer(3)]],
    const device float4* p4 [[buffer(4)]],
    const device float4* p5 [[buffer(5)]],
    device PathState* state [[buffer(6)]],
    device uint* alive [[buffer(7)]],
    const device uint* indices [[buffer(8)]],
    const device uint* count [[buffer(9)]],
    constant uint2& params [[buffer(10)]],
    const device uint* parent [[buffer(11)]],
    uint2 gid [[thread_position_in_grid]]) {
    // Match Flow's tiled dispatch arguments when there is more than one row.
    uint lane = gid.x + gid.y * 1048576u;
    uint capacity = params.x;
    bool compacted = (params.y & 1u) != 0u;
    if (lane >= capacity || (compacted && lane >= count[0])) return;
    if ((params.y & 4u) != 0u) {
        state[lane] = {{p0[lane], p1[lane], p2[lane], p3[lane], p4[lane], p5[lane]}};
        return;
    }
    uint slot = compacted ? indices[lane] : lane;
    if ((params.y & 2u) != 0u) slot = uint(as_type<float>(slot));
    if (slot >= capacity) return;
    if ((params.y & 2u) != 0u) slot = parent[slot];
    if (slot >= capacity) return;

    float4 last = p5[lane];
    state[slot] = {{p0[lane], p1[lane], p2[lane], p3[lane], p4[lane], last}};
    alive[slot] = last.z > 0.0f ? 1u : 0u;
}
