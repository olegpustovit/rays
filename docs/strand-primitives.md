# Strand rendering on Apple M1

## References

- [Woop et al., HPG 2014](https://doi.org/10.2312/hpg.20141092) use axis-aligned bounds high in the BVH and oriented bounds where neighbouring hair segments share a direction. The reported roughly 2× improvement compares their hybrid traversal with pre-tessellated hair on their test scenes.
- [Wald et al., HPG 2020](https://diglib.eg.org/bitstreams/dc6adb43-db34-4505-93b0-9f5f9f18ba83/download) use the instance transform to reject long thin primitives in their tight local bounds before running the analytic intersection. Their test scenes gained 1.3× to 2.1× with identical primitive intersection code on RTX.
- [Embree flat linear curves](https://github.com/RenderKit/embree/blob/master/kernels/geometry/linei_intersector.h) use ray-facing strips. [Cycles Rounded Ribbons](https://docs.blender.org/manual/en/5.0/render/cycles/render_settings/hair.html) add rounded shading normals to the flat geometry.
- [Redshift curve modes](https://help.maxon.net/c4d/2025/en-us/Content/html/TRSOBJECT-REDSHIFT_OBJECT_GROUP_CURVE.html) offer ribbons and polygonal curves. [Redshift minimum pixel width](https://help.maxon.net/c4d/2025/en-us/Content/_REDSHIFT_/html/Hair%2BMin%2BPixel%2BWidth.html) increases width in the camera footprint and reduces opacity to compensate.

## Measurement

Use the optimized debug profile with the pinned Cargo toolchain.

```sh
export CARGO_BUILD_JOBS=3 SDL3_DIR=/opt/homebrew
make build PROFILE=debug
while ! mkdir /tmp/rays-gpu.lock 2>/dev/null; do sleep 5; done
trap 'rmdir /tmp/rays-gpu.lock' EXIT
RAYS_RENDER_PROFILE=summary target/debug/rays render sketches/smoke_strands.rays --camera main --size 1920x1080 --samples 64 --frames 3 -o smoke.png
```

With `RAYS_RENDER_PROFILE=passes`, the tracer submits each pass separately so Metal can timestamp it. The trace pass fuses BVH traversal, primitive tests, shading and volume integration. Its timestamp covers all four. Keep ordinary warm frame timing separate from pass profiling, which serializes those submissions. The BVH size is Metal’s allocation, and Metal keeps the node count opaque. The overlap statistic is mean intersection over union of swept AABBs for consecutive segments sharing an endpoint.

## Baseline at c55a91fe4

The December 11, 2026 run on the 16 GB Apple M1 used `smoke_strands.rays` at 1920×1080 with 64 samples and four bounces. The sketch cooked 25,600 segments. Warm frames 1 and 2 traced in **10.376 s and 10.507 s**, excluding scene setup and PNG output. Raster’s GPU queue recorded **40.946 ms and 42.078 ms**, including the volume.

| Profiled frame 1 | Full scene | Strands only | Volume only |
| --- | ---: | ---: | ---: |
| Pack resident segments | 0.023 ms | 0.021 ms | — |
| Mesh setup on GPU, including segment pack | 3.982 ms | 3.895 ms | 0.108 ms |
| Primary geometry | 9.464 ms | 9.438 ms | 2.788 ms |
| Trace, sum of 8 dispatches | 10,023.197 ms | 7,107.512 ms | 671.832 ms |
| Resolve, sum of 8 dispatches | 13.667 ms | 13.483 ms | 12.270 ms |

For each ablation, remove the other object from `scene/merge` and render frame 1. Removing either object changes the rays and shading paths, so the columns cannot be subtracted to isolate a function’s time. Strand BVH storage was 2,253,568 bytes, mean segment AABB volume was 1.490×10⁻⁶ world units³, and mean neighbouring AABB overlap was 0.1511 across 25,440 pairs. The separately submitted profile differed from the ordinary export in 14 of 8,294,400 channel bytes, with a maximum difference of 9.
