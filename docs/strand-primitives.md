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

## Raster and path counters

- AMD TressFX widens GPU strand positions in its vertex shader and calculates pixel coverage for the resulting strips. [TressFXRendering.hlsl](https://github.com/GPUOpen-Effects/TressFX/blob/master/src/Shaders/TressFXRendering.hlsl)
- MachineGames rasterizes one line per segment into a layered visibility atlas in *Indiana Jones and the Great Circle*, and shades once per segment. Unreal exposes a compute-raster hair visibility path. Lipp et al. generate strands on the fly, rasterize into a depth-aware compressed G-buffer, then shade in a separate pass. [MachineGames, SIGGRAPH 2025, slides 11 and 35–42](https://advances.realtimerendering.com/s2025/content/Strand%20Hair%20in%20IJGC%20-%20Final%20Slides%20%28Post-Conference%29.pdf), [Epic hair visibility controls](https://dev.epicgames.com/documentation/en-us/unreal-engine/unreal-engine-console-variables-reference), [Lipp et al., SIGGRAPH 2026](https://arxiv.org/abs/2607.04230)
- NVIDIA's Disjoint Orthogonal Triangle Strips use triangle traversal with reconstructed shading normals to approximate linear swept spheres on hardware without native curve support. This motivates testing native triangle instances on the M1. [NVIDIA RTX hair](https://developer.nvidia.com/blog/render-path-traced-hair-in-real-time-with-nvidia-geforce-rtx-50-series-gpus/)

The raster CLI issues one render per frame. The sample and bounce flags apply to the path tracer. Use `RAYS_RENDER_PROFILE=passes` and `--raster` for a separate offscreen submission per existing render pass on Metal. Queue GPU durations exclude host waits and the strand matrix map's separate queue. The shared GPU lock excludes the other rendering lanes. The warm frames created zero new pipeline entries. A frame reads back one texture after the offscreen render completes. The single-sample color target uses Metal shared storage on the M1, so that read is a synchronous CPU transfer with no separate GPU blit. The World and volume fragments apply their own tone curves. No sun-shadow pass or separate tone-map or MSAA resolve ran in this sketch.

For the direct material comparison, start with `sketches/smoke_strands.rays` from `c55a91fe4`. Add a `smoke_silk` material graph calling `material/strand` with the desired method, color `[0.85 0.87 0.9]` and roughness `0.38`. Assign it with `(sop/material sized :material (ref smoke_silk))`. Omit `plume` from `scene/merge` for isolated strand runs. Capture three frames with the command above and measure frames 1 and 2. Use the current sketch as-is for the merged default row.

| Warm full scene, 1920×1080 (ms) | Lines before | Lines after | Five-sided instances before | Five-sided instances after |
| --- | ---: | ---: | ---: | ---: |
| Volume pack and blit GPU | 0.34–0.46 | 0.67–0.68 | 0.36–0.37 | 0.64–0.72 |
| Volume light bake and blit GPU | 0.26–0.27 | 0.33–0.46 | 0.27–0.30 | 0.31–0.33 |
| Background GPU | 3.56–3.64 | 3.61–3.62 | 3.57 | 3.60–3.61 |
| Strand draw GPU | 3.07–3.08 | 2.78–2.90 | 7.28–7.84 | 6.92–7.12 |
| Strand matrix map GPU, separate queue | — | — | 0.073–0.074 | 0.088–0.097 |
| Volume-occlusion depth GPU | — | — | 0.70–0.74 | 0.70–0.74 |
| Volume march GPU | 34.10–35.58 | **11.66–17.99** | 35.72–36.64 | **12.55–19.18** |
| Profiled renderer wall | 44.29–46.05 | 23.34–28.21 | 51.55–57.38 | 28.13–36.00 |
| Readback wall | 3.57–3.83 | 3.15–3.34 | 3.95–4.05 | 3.02–3.26 |
| PNG encode and write wall | 60.82–64.24 | 30.96–32.31 | 62.24–62.99 | 27.79–33.07 |
| Editor update and cook wall | 57.12–57.39 | 53.28–58.56 | 53.15–56.03 | 54.82–56.48 |

Neutral-extinction volumes composite with premultiplied source-over in a single march in strand views. They share one transmittance calculation across RGB. Small resident grids compute occupied cell faces during packing and use those bounds for both raster coverage and empty space skipping. They retain the 64-step sample lattice. Colored extinction and strand-free views preserve the prior compositing route. Reusing the strand edge buffer eliminates a 307,200-byte warm upload while the resident matrix map still writes 4,915,200 bytes per frame. The renderer records 256 new upload bytes and five host waits for lines or six for instances in these pass runs. The PNG checksum changes retain the stored-DEFLATE file format and exact output bytes for identical RGBA pixels.

| Isolated strand draw GPU (ms) | 720×1080 before / after | 1920×1080 before / after |
| --- | ---: | ---: |
| Lines | 2.04 / 1.81–1.82 | 3.12–3.14 / 2.86–2.92 |
| Five-sided instances | 5.03–5.11 / 4.51–4.58 | 7.73–7.80 / 6.39–6.95 |

A 1×1 scissor diagnostic in portrait reduced the cylinder draw to 0.76–0.82 ms. The unlit shader drew in 0.67–0.79 ms and visibly changed the image. Direct and environment lighting over covered fragments dominate the fully lit draw. The retained optimization reduces shader math and bypasses sampling a constant white texture on untextured strands. The fully lit draw remains above 1 ms.

| Ordinary 1920×1080 raster, frames 1 / 2 (ms) | Before GPU | After GPU | After render + readback + PNG wall |
| --- | ---: | ---: | ---: |
| Tube, raster lines | 40.79 / 40.41 | **19.34 / 26.66** | 58.67 / 58.96 |
| Ribbon, raster lines | 41.15 / 40.43 | **19.69 / 25.03** | 52.01 / 56.66 |
| Instanced, 3 sides | 45.98 / 47.26 | **22.41 / 29.33** | 59.83 / 63.49 |
| Instanced, 5 sides | 46.72 / 48.79 | **19.74 / 24.03** | 53.60 / 62.58 |
| Instanced, 8 sides | 49.17 / 49.89 | **24.76 / 31.55** | 60.75 / 66.81 |
| Current merged sketch, default | — | **19.69 / 24.97** | 52.51 / 60.15 |

Tube and five-sided instances use the immediate pre-change sweep. The other baselines are from the preceding mode comparison. The normal frame combines render work in one command buffer and can run faster than the separate submissions used for pass timing. The 1080p full scene remains above the single-digit target. The two measured raster fixtures with an equivalent baseline changed at most one channel level per sample. Ordinary and pass-profile outputs matched for the measured fixtures. The viewed cylinder stills retain visible round shading and stronger moiré than the one-pixel lines. Stills are under `/Users/snowbear/projects/rays-mac-renders/strands/round2-final-*`.

For tracing, 64 samples are eight accumulation batches of eight samples per pixel. Pass profiling uses one trace dispatch per batch. Ordinary CLI rendering uses up to three bands per batch for responsiveness. Each dispatch covers the full film and only the active band traces rays. Geometry setup runs before each output frame, then all eight batches reuse retained acceleration structures and pipelines. The fused shader runs up to four path iterations, including the primary ray. It binds the acceleration structures once per dispatch. The loop samples a new camera ray for each pixel sample.

Run the strand-only scene with `RAYS_RENDER_PROFILE=passes RAYS_RENDER_PATH_STATS=1` to count Metal queries. The diagnostic replays the eight batches into scratch while the ordinary shader accumulates the image. Counts exclude the initial primary-geometry probe and Metal's opaque BVH internals. A candidate is a procedural intersection function invocation. An any-hit return is a shadow query with an occluder.

| Warm frame at 1920×1080, 64 spp | Camera rays | Bounce rays | Shadow queries | Any-hit returns | Nearest / shadow candidate calls | Mean path rays |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 132,710,400 | 32,530,292 | 42,688,331 | 1,071,988 | 66,078,669 / 17,164,852 | 1.245122 |
| 2 | 132,710,400 | 32,564,261 | 42,730,939 | 1,102,347 | 66,687,779 / 17,532,228 | 1.245378 |

This is 1.57 traversal queries per sample including shadows, about 0.40 candidate calls per query, and roughly 208 million queries per frame. The ordinary strand-only trace took 6.72 / 6.60 s wall. The two counter runs took 13.80 / 13.59 s, including 6.43 / 6.37 s GPU for the replay. The mean continuation count of 0.245 leaves little work for a lower bounce limit to save. The profiled output differed from the baseline in 21 channel bytes for each warm frame. Two baseline runs using the same executable differed in 40 and 41 byte positions, respectively, out of 8,294,400. Native triangle BLAS/TLAS instancing and instance-level refit have yet to be measured.

| Ordinary full-scene Metal path trace at 1920×1080, 64 spp | Warm before (s) | Warm after (s) |
| --- | ---: | ---: |
| Tube | 9.598 / 9.734 | 9.608 / 9.744 |
| Ribbon | 9.948 / 10.078 | 9.984 / 10.076 |
| Instanced, analytic cylinder | 9.342 / 9.477 | 9.347 / 9.480 |

These are trace wall times, excluding cook, acceleration setup and PNG output. Raster side count has no effect on the analytic intersection. The counter adds work only when enabled. The full scene stays above one second in all three modes.

The three 1080p volume-only raster frames match the pre-change binary byte for byte. Metal regressions cover neutral compositing within one RGBA level, a sparse resident grid with no CPU density read, the depth and Beer–Lambert checks, strand lighting and resident matrices, and ordinary CLI sequence export. PNG tests check CRC and Adler values of multi-block images. The emitted renderer SPIR-V passes validation. A baseline rebuild at `8621ed699` reproduces the Metal sphere and volume-free golden mismatches at the same pixel counts and peak errors. It also reproduces the `fast_trace_curves` SPIR-V digest mismatch. PXUI's focused premultiplied pipeline creation test and dependency gate pass. The pinned checkout's full validation stops on a missing menu-context fuzz argument and the prose shape gate. Native Vulkan rendering remains unverified.
