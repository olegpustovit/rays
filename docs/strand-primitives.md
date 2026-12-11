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

## Material methods

The comparison keeps the baseline scene and shading values. A material graph
supplies the method through `sop/material`. Frames 1 and 2 are the warm pair.
Raster GPU time is the renderer's queue time. Raster plus PNG is the CLI's
wall time for those two stages, including waiting for the instance map.

| Method | Path trace warm (s) | Raster GPU warm (ms) | Raster plus PNG warm (ms) |
| --- | ---: | ---: | ---: |
| Tube | 9.598 / 9.734 | 41.18 / 42.75 | 109.97 / 111.76 |
| Ribbon | 9.948 / 10.078 | 41.15 / 40.43 | 108.28 / 107.37 |
| Instanced, 5 raster sides | 9.342 / 9.477 | 47.85 / 47.44 | 125.52 / 123.99 |
| Instanced, 3 raster sides | Same analytic cylinder | 45.98 / 47.26 | 115.39 / 116.33 |
| Instanced, 8 raster sides | Same analytic cylinder | 49.17 / 49.89 | 118.82 / 119.48 |

Removing the volume leaves the raster lines at 6.69 / 6.67 ms and the five-sided
instance draw at 9.97 / 9.97 ms on the renderer's queue. The merged sketch at
`cfb76c123` uses revised guide resampling and traces with the unassigned default
in 9.623 / 9.770 s. The warm frames remain above the one-second target.
Instanced traces about 2.7% faster than capsules in this sweep. The capsule
default preserves round joins for existing curves. Raster defaults to lines
based on the warm GPU and wall times.

Before removing the dummy triangle query, tube took 10.290 / 10.463 s and
instanced took 10.341 / 10.476 s. The strand-only specialization removes that
query for each ray on a scene with only strands and the degenerate triangle
used for initial acceleration allocation. Scenes with real triangles retain
both queries.

| Full scene, detailed frame 0 | Tube | Ribbon | Instanced |
| --- | ---: | ---: | ---: |
| Pack resident segments (ms) | 0.038 | 0.037 | 0.040 |
| Mesh setup including pack (ms) | 4.329 | 3.774 | 4.277 |
| Primary geometry (ms) | 7.751 | 6.445 | 7.524 |
| Trace, sum of 8 dispatches (ms) | 9,133.685 | 9,464.859 | 8,885.948 |
| Resolve, sum of 8 dispatches (ms) | 12.211 | 13.488 | 11.265 |
| Mean segment AABB volume (world units³) | 1.471×10⁻⁶ | 1.103×10⁻⁶ | 1.103×10⁻⁶ |
| Mean neighbouring AABB intersection over union | 0.151800 | 0.001763 | 0.001763 |
| Driver strand BVH allocation (bytes) | 2,253,568 | 2,253,568 | 2,253,568 |

The path tracer computes a tight world AABB for each flat-ended segment and
refits the procedural structure when resident positions change with stable
topology and material data. Instanced intersection uses the inverse axial row
of the unit-cylinder frame. Circular symmetry removes the need to store the
other two rotation rows. The hardware structure still uses world AABBs. The
pinned PXUI backend admits refit of a primitive structure and restricts
instance-structure refit.

Frame 1 of all three trace methods shows rounded-looking silk and the same
curtain displaced around the plume. Compared with the tube still, the whole
1920×1080 frame's mean absolute RGB error is 2.99/255 for ribbon and 0.081/255
for instanced. The raster instanced still shows wider, shaded strands with
stronger moiré, visible around the left side and the plume. The stills are in
`/Users/snowbear/projects/rays-mac-renders/strands/` under `final-*_0001.png`
and `raster-*_0001.png`.


The 320×180, 8-sample volume-only comparison produced byte-identical PNGs
from the baseline and the new renderer in both modes. Tests cover analytic
ribbon and cylinder hits in one mixed frame, tube image agreement at a lit-region
mean RGB error below 25/255, bounds reduction, one- versus four-domain cooked
strand equality, material edits with stable cooked positions, resident refit,
and the GPU raster instance matrix against the ordinary transformed cylinder
within one RGB level. The emitted SPIR-V validated with `spirv-val`. GPU images
and timings were verified on Metal.
