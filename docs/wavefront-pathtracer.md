# M1 wavefront path-tracing experiment

Round 4 starts from Rays merge 1d8e44754 and PXUI 1beb1213. All timings below use an Apple M1. Full-size renders are 1920×1080 at 64 spp, four maximum path iterations, and two warm frames after frame zero. The 25,600-segment fixture uses the same scene, camera and seed schedule for each path. The volume-only control keeps the smoke and removes strands.

## Fused shader counters

Xcode Instruments sampled the fused production shader at 960×540 and 8 spp. These are medians of device-wide counter samples within the trace dispatches. The spilled-byte field comes from the compiler event attached to each dispatch.

| Fixture | Trace GPU (ms) | Compute occupancy | ALU utilization | Buffer-read limiter | GPU read/write (GB/s) | Compiler spill field (B) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Strand-only, analytic | 212.0 | 14.16% | 21.88% | 2.35% | 3.95 / 0.21 | 432 |
| Strand-only, native triangles | 248.2 | 14.12% | 23.28% | 2.95% | 3.16 / 0.18 | 560 |
| Full smoke, native triangles | 341.0 | 12.15% | 21.60% | 2.28% | 3.24 / 0.82 | 672 |
| Volume-only | 25.7 | 12.45% | 45.96% | 2.45% | 0.64 / 0.41 | 640 |

The native strand pipeline permits 448 threads per group and uses SIMD width 32. The launch uses 256 threads per group. The trace shows low occupancy and compiler spills. Registers per thread, time spent spilling, SIMD divergence and native traversal cycles were unavailable. The standalone one-triangle reference processed 3,448–3,478 Mrays/s with coherent rays and a 1,536-byte acceleration structure. The extension pass below measures closest-hit queries on the actual strand scene. See [Apple’s occupancy documentation](https://developer.apple.com/documentation/xcode/finding-your-metal-apps-gpu-occupancy) and the [Round 3 triangle benchmark](strand-primitives.md).

## Stages and frame timing

The experimental kernels generate a sample, extend surviving paths, march the active medium if present, shade, and accumulate in original sample order. GPU compaction produces stable slot indices and indirect dispatch counts. Each pixel has its own RNG and film slot. On volume-free scenes, the material classifier makes two queues when the scene can contain metallic, emissive or rounded surfaces. The ordinary queue folds out all three features. Surface shading can emit visibility proposals for a separate connect pass. Medium shading uses the existing scene-wide specialization, with medium shadow tracking and bevel probes in shading. The design follows the wavefront structure studied by [Laine, Karras, and Aila, HPG 2013](https://research.nvidia.com/publication/2013-07_megakernels-considered-harmful-wavefront-path-tracing-gpus).

| 1080p/64 spp warm frames | Fused trace wall (s) | Wavefront trace wall (s) | Fused camera paths/s (M) | Wavefront camera paths/s (M) |
| --- | ---: | ---: | ---: | ---: |
| Strand-only, analytic | 6.47–6.62 | 5.14–5.15 | 20.0–20.5 | 25.8 |
| Strand-only, analytic, separate shadows | 6.47–6.62 | 5.37–5.39 | 20.0–20.5 | 24.6–24.7 |
| Strand-only, native triangles | 7.82–7.90 | 5.31–5.34 | 16.8–17.0 | 24.9–25.0 |
| Strand-only, native triangles, separate shadows | 7.82–7.90 | **5.06–5.07** | 16.8–17.0 | 26.2–26.3 |
| Volume-only | 0.738–0.743 | 3.46–3.51 | 178.6–179.9 | 37.9–38.4 |
| Full smoke, native triangles plus volume | 10.74–11.03 | 7.23–7.27 | 12.0–12.4 | 18.2–18.3 |

Camera paths count each pixel sample once. Round 3 counted 207.9–208.0 million logical queries including shadows for the analytic strands. Its equivalent fused trace rate was 33.08–33.49 Mrays/s. The staged passes below count their work independently. Rates use GPU stage times with diagnostic submissions and exclude submission waits.

| Wavefront stage | Analytic strands GPU (ms) | Work/s (M) | Volume-only GPU (ms) | Work/s (M) |
| --- | ---: | ---: | ---: | ---: |
| Generate camera rays | 359–360 | 369–370 | 359–360 | 369–370 |
| Extend (closest hit) | 546–555 | 298–303 | 304–308 | 431–437 |
| Volume march | — | — | 457–460 | 289–291 |
| Shade with visibility | 2,461–2,498 | 66–67 | 716 | 185–186 |
| Scatter path state | 1,009–1,017 | 293–295 records | 880–887 | 299–302 records |
| Compact active slots | 224 | 2,371–2,373 slots scanned | 223 | 2,377–2,379 slots scanned |
| Accumulate camera samples | 296–298 | 445–448 | 295–296 | 448–450 |
| Finish + resolve | 27–29 | — | 27–28 | — |

The strand pass extended 165.24–165.27 million paths. The volume pass extended 132.86–132.87 million. Batches write six vec4s per path during generation and shading. State scatter and compaction together take about 1.24 s on strands and 1.10 s on volume-only, which already exceed the entire fused volume frame. Shading with visibility is the largest strand stage, at about 2.5 s. These results put the measured opt-in analytic strand frame budget at about 5.2 s, and support keeping fused volume as the default. The two warm frames on both fixtures matched the fused PNG pixels exactly before shadow separation.

| Separate surface visibility | Analytic strands GPU (ms) | Native triangles GPU (ms) |
| --- | ---: | ---: |
| Extend, actual closest-hit queries | 544–552 at 299–304 Mrays/s | 705–709 at 232–233 Mrays/s |
| Shade and build visibility proposals | 1,406–1,409 | 1,445 |
| Connect visibility | 888–911 | 863–877 |
| State scatter + active compaction | 1,236–1,237 | 1,228–1,229 |

The split visibility timings correspond to about 47–48 Mrays/s on analytic cylinders and 48–49 Mrays/s on native instances when normalized by the prior fused replay's 42–43 million shadow queries. These are reference-normalized rates. The wavefront benchmark counts extensions directly. Using the full fused query count as a fixed workload, the fastest frame for each strand backend is about 40–41 million reference queries per wall second. The split path and native wavefront stills matched their fused baseline pixels on both warm frames. The native split PNG pixels also matched between ordinary and diagnostic submissions. The smoke fixtures exercise one material class. A two-material Metal regression exercises both queues.

When a medium shade kernel would exceed 31 buffer bindings, an extra GPU pass interleaves its flight records into one buffer. The full smoke fixture uses this path and matches both fused warm PNG files byte for byte. The wavefront experiment retains the fused path for scene layouts whose kernels still exceed the binding limit after packing.

## Reproduction

Start from the strand benchmark sketch at commit c55a91fe4. It has 160 strands, 160 segments per strand and a 12×16×12 smoke grid. For the strand-only fixture, assign a material/strand with method instanced, color [0.85 0.87 0.9] and roughness 0.38, then remove plume from the final scene/merge. For the volume-only control, remove strands_geo from the original final scene/merge. The full fixture uses the instanced material and retains plume. Render under the shared GPU lock.

~~~sh
while ! mkdir /tmp/rays-gpu.lock 2>/dev/null; do sleep 5; done
trap 'rmdir /tmp/rays-gpu.lock' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
RAYS_PT_ANALYTIC_STRANDS=1 RAYS_PT_WAVEFRONT=1 RAYS_RENDER_PROFILE=passes target/debug/rays render target/strand-profile/round3-instanced-only.rays --camera main --size 1920x1080 --samples 64 --frames 3 -o /tmp/wavefront.png
~~~

Use the summary profile to time the ordinary one-submission batch. Omit RAYS_PT_WAVEFRONT for fused, or set it to split for separated surface visibility. The default accumulation and camera-moving preview use the original shader. Scenes with neither strands nor volume use the original shader even with the experiment enabled. Bench logs and instrument dumps from this run are in target/strand-profile/round4-*.log and target/strand-profile/round4-counters/.

To repeat the counter capture, launch the fused render at 960×540 with 8 spp and two frames under xctrace. Record the GPU, Metal Application and Metal GPU Counters instruments. Use passes profiling to identify each trace submission and retain samples from inside those intervals. The raw Xcode data and export commands are described in the counter capture directory.
