#include <metal_stdlib>
using namespace metal;

static uint flatten(uint3 p, uint3 n) { return p.x + n.x * (p.y + n.y * p.z); }
static uint3 expand(uint i, uint3 n) { return uint3(i % n.x, (i / n.x) % n.y, i / (n.x * n.y)); }

kernel void active_volume_tiles(
    device const float* signal [[buffer(0)]],
    device const float* velocity [[buffer(1)]],
    device uint* flags [[buffer(2)]],
    device uint* tiles [[buffer(3)]],
    device atomic_uint* args [[buffer(4)]],
    constant uint4* params [[buffer(5)]],
    uint3 group [[threadgroup_position_in_grid]],
    uint lane [[thread_index_in_threadgroup]],
    uint3 gid [[thread_position_in_grid]])
{
    uint3 shape = params[0].xyz;
    uint phase = params[0].w & 255u;
    uint channels = params[0].w >> 8;
    uint3 tile_shape = params[1].xyz;
    uint count = tile_shape.x * tile_shape.y * tile_shape.z;
    threadgroup atomic_uint hit;
    if (phase == 0) {
        uint tile = group.x + 32768u * group.y;
        if (tile >= count) return;
        if (lane == 0) {
            atomic_store_explicit(&hit, 0u, memory_order_relaxed);
            if (tile == 0) atomic_store_explicit(&args[3], 0u, memory_order_relaxed);
        }
        threadgroup_barrier(mem_flags::mem_threadgroup);
        uint3 base = 8 * expand(tile, tile_shape);
        float threshold = as_type<float>(params[1].w);
        for (uint i = lane; i < 512; i += 64) {
            uint3 p = base + expand(i, uint3(8));
            if (any(p >= shape)) continue;
            uint j = flatten(p, shape);
            float3 v(velocity[3*j], velocity[3*j + 1], velocity[3*j + 2]);
            float activity = abs(signal[channels*j]);
            if (channels == 3u) activity = max(activity, max(abs(signal[3*j + 1]), abs(signal[3*j + 2])));
            if (activity > threshold || length(v) > threshold) {
                atomic_fetch_or_explicit(&hit, 1u, memory_order_relaxed);
                break;
            }
        }
        threadgroup_barrier(mem_flags::mem_threadgroup);
        if (lane == 0) flags[tile] = atomic_load_explicit(&hit, memory_order_relaxed);
    } else if (phase == 1) {
        uint tile = gid.x;
        if (tile >= count) return;
        int3 p = int3(expand(tile, tile_shape));
        int3 lo = max(p - 1, int3(0));
        int3 hi = min(p + 1, int3(tile_shape) - 1);
        for (int z = lo.z; z <= hi.z; z++)
            for (int y = lo.y; y <= hi.y; y++)
                for (int x = lo.x; x <= hi.x; x++)
                    if (flags[flatten(uint3(x, y, z), tile_shape)] != 0) {
                        tiles[atomic_fetch_add_explicit(&args[3], 1u, memory_order_relaxed)] = tile;
                        return;
                    }
    } else if (gid.x == 0) {
        uint active = atomic_load_explicit(&args[3], memory_order_relaxed);
        // Each tile takes two 256-thread groups. Keep each row within 32768 groups.
        atomic_store_explicit(&args[0], max(1u, 2u * min(active, 16384u)), memory_order_relaxed);
        atomic_store_explicit(&args[1], max(1u, (active + 16383u) / 16384u), memory_order_relaxed);
        atomic_store_explicit(&args[2], 1u, memory_order_relaxed);
    }
}
