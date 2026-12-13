#include <metal_stdlib>
using namespace metal;

kernel void ink_flux_check(device const float* flux [[buffer(0)]], constant uint* config [[buffer(1)]],
    device uint* bad [[buffer(2)]], uint2 gid [[thread_position_in_grid]]) {
    const uint i = gid.x + gid.y * config[1];
    if (i >= config[0]) return;
    if ((as_type<uint>(flux[i]) & 0x7f800000u) == 0x7f800000u) bad[0] = 1u;
}
