#include <metal_stdlib>
using namespace metal;

// Layout as ink_schedule.comp: word 0 count, word 1 clamps, word 2 skipped steps; slot 1 the final copy, slot 2 the seed copy.
kernel void ink_schedule(device const float* extent [[buffer(0)]],
    constant uint* config [[buffer(1)]], device float* predict [[buffer(2)]],
    device float* correct [[buffer(3)]], device uint* groups [[buffer(4)]],
    device const uint* tiles [[buffer(5)]], device uint* last [[buffer(6)]],
    device const uint* flux_bad [[buffer(7)]]) {
    const uint slots = config[0];
    const float rate = max(0.0f, extent[1]);
    uint count = 0;
    for (uint i = 0; i < slots; ++i) {
        if (rate <= as_type<float>(config[8 + i * 5])) { count = i + 1; break; }
    }
    uint clamped = 0u;
    uint skipped = 0u;
    if (extent[2] != 0.0f || flux_bad[0] != 0u) { count = 0; skipped = 1u; }
    else if (count == 0u) { count = slots; clamped = 1u; }
    last[0] = count;
    last[1] += clamped;
    last[2] += skipped;
    const uint scheduled = max(1u, count);
    for (uint j = 0; j < 4; ++j) {
        float value = count == 0 ? 0.0f : as_type<float>(config[9 + (count - 1) * 5 + j]);
        predict[j] = value;
        correct[j] = value;
    }
    predict[4] = 0.0f;
    correct[4] = count == 0 ? 0.0f : 1.0f;
    groups[0] = count;
    groups[1] = as_type<uint>(rate);
    uint x = config[1] != 0 ? tiles[0] : config[2];
    uint y = config[1] != 0 ? tiles[1] : config[3];
    uint z = config[1] != 0 ? tiles[2] : config[4];
    groups[3] = (scheduled & 1u) == 0 ? config[5] : 0;
    groups[4] = config[6];
    groups[5] = config[7];
    groups[6] = count == 0 ? config[5] : 0;
    groups[7] = count == 0 ? config[6] : 0;
    groups[8] = count == 0 ? config[7] : 0;
    for (uint i = 0; i < slots; ++i) {
        uint at = 9 + i * 6;
        for (uint stage = 0; stage < 2; ++stage) {
            groups[at + stage * 3] = i < count ? x : 0;
            groups[at + stage * 3 + 1] = y;
            groups[at + stage * 3 + 2] = z;
        }
    }
}
