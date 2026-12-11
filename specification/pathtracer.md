# Path tracer

`lib/rays_pathtracer/` is a progressive Monte Carlo path tracer that runs on
OGPU's ray-tracing surface (Metal backend: a primitive, instance, or motion
instance acceleration structure plus an `intersector` whose tags follow the
mesh shape inside one compute kernel). It is the foundation for real-time path-traced
demos; the demo scene is `sketches/pathtracer.rays` (Lisp; the editor's Path traced renderer).

## Scope

- Vertex colours (`Cd`) tint the material's albedo, interpolated like the normals: the `cols` table, a float3
  per corner beside `nrm`. A host mesh uploads it; a device mesh gathers it, with its positions and normals,
  from the streams registered under its key, through its `uint32` indices (host corners or the device's own),
  so an animated mesh whose topology changes is never read back: each new mesh rebuilds its structure on the
  device, and frames trace the last one built until it is installed. A lone device mesh has one material
  (`u.lone`), so its ids table has one entry. Float4 colours take the host route.
- Input: a list of `rdk_core::geometry::T` objects, each with one metallic-roughness
  material (`albedo`, `roughness`, `metallic`, `emission`), plus analytic
  `sphere`s (intersected analytically beside the triangle structure, so they
  are exact and never tessellated) and strands of constant segment thickness.
  The default tube uses native curves when available and capsule tests elsewhere.
  A `material/strand` can select ribbons, tubes, or instanced cylinders. A
  scene with only instanced strands uses a triangle BLAS per material side count and
  a TLAS with one transform per segment. Surface normals follow the circular
  cross-section along the sides and the segment axis at the caps. Scenes that
  mix strand methods share a procedural structure.
  In the editor's Path traced renderer and PNG export, an open polyline in
  `scene/geometry` becomes a strand when it has a point float attribute named
  `width`. Width is the diameter in world units. A width of 0.02 gives a
  radius of 0.01. Each segment uses the mean width of its endpoints and
  inherits its primitive material (for example from `sop/material`). Scene and
  instance transforms place the endpoints in world space. A zero mean width
  skips a segment. Closed polygons are triangulated.
- Instancing extras: `mesh_instanced ?materials` gives each instance its own
  material through the instance user id (the prototype material is index 0),
  and `?motion` gives each instance a second transform at the end of the
  shutter. Both keyframes are stored per instance; the kernel picks a shutter
  time per sample, so instances blur along their motion while the preview
  renders the shutter midpoint.
- Several objects: `scene_mesh [(transform, mesh); ...]` places prepared
  triangle meshes (flat, instanced, or earlier scenes) at world transforms in
  one trace: a TLAS whose instances reference one BLAS per input over one
  shared vertex buffer. A flat input is one instance, an instanced input one
  instance per copy with its transform premultiplied by the object's.
  Spheres, strands, and motion inputs are rejected (ponytail: scene/trace's
  analytic primitives are world-space, without a per-instance base).
- Moving objects: `move t matrices` re-places the newest `scene_mesh`'s
  objects at new world transforms without re-preparing or re-uploading
  geometry. The layout keeps each object's placement range, world matrix,
  and per-placement local matrix; only changed objects recompute
  `object * local`, then fresh instance records and shader transforms go up
  and only the TLAS rebuilds over the installed BLASes (staged like
  `queue_mesh`; a newer move supersedes a pending one, and a move behind a
  full build waits for it). On the M1, 2001 instances plus a 20k-triangle
  mesh: `move` + `flush` about 2 ms (0.4 ms on the CPU) against about 8.5 ms
  for `scene_mesh` + `queue_mesh` + `flush` (`test_scene`).
- Lighting: rectangle area lights (`rect_light`: centre, target, size, colour,
  intensity; two-sided, analytic, never visible) sampled with next-event
  estimation; `light_of` converts a raster `Rays.Light.t` (1/d²
  attenuation) to the rect of the same irradiance `pi I / d²`: radiance
  `pi I / A`, the inverse of the raster World conversion `L A / pi`; point
  and spot lights become 0.1 x 0.1 rects, a directional light a 20 x 20 rect
  100 units away. Plus a procedural dome that stands in for a studio HDRI: a
  sky/ground gradient with soft rectangular emitter panels defined by a dome
  direction, angular half-extents, edge softness, colour, and intensity.
  Emissive materials also work as BSDF-sampled lights.
- Round corners: a per-material `round` radius applies a render-time shading
  bevel in the style of Redshift's Round Corners / Cycles' Bevel node. At each
  camera-visible hit (and, with a quarter of the probes, the next bounce) short
  rays through random points of a disk of that radius, projected along the
  normal (p = 1/2) or either tangent (p = 1/4 each), gather every surface
  inside the sphere. Each hit normal is weighted by the inverse of the mixed
  projection pdf, so the blend is an unbiased estimate of the area-weighted
  mean normal within the radius, including faces parallel to the shading
  normal. The estimate is stochastic per sample and converges under
  progressive accumulation, so four probes are enough. Flat interiors are
  unchanged; hard mesh edges shade as rounded fillets without extra geometry.
- Output: a borrowed `Rays.Image.t` whose completed film is an OGPU sampled
  texture in a native Sketch. `pixels` requests an explicit RGBA8 readback for
  tests and export. Standalone tracer use without a Sketch still publishes a
  CPU image after command completion.
- Camera: `eye`/`target`/vertical `fov`, pinhole by default. The camera's
  `Camera.lens` is thin-lens depth of field: `aperture` is the lens radius in
  scene units and `focus_distance` the sharp plane along the view direction
  (`None` focuses on the target). Each
  accumulated sample starts from a uniform point of the lens disk and aims
  at the pinhole ray's focus-plane point (two random numbers per sample, no
  extra rays), so bokeh converges with the rest of the image; preview frames
  stay pinhole. A lens change is a camera change. A camera change restarts
  accumulation and renders every primary pixel as an interactive preview:
  one direct-light bounce and one round-corner probe. The preview reprojects
  the last completed linear frame by the current hit position and previous
  camera, rejects depth or normal mismatches, and resolves a 3×3 neighborhood
  only across matching surfaces. History is capped at twelve frames and reset
  on geometry changes. The first frame after the camera rests restarts
  full-quality progressive accumulation.
- Residency: the trace dispatch binds the instance structure and declares
  its bottom-level structures read (`Ogpu.Backend.compute_use_accels`);
  Metal only keeps referenced structures resident when told, and without it
  the BLASes were evicted over minutes, rays missed more and more, and the
  picture faded to the background (a fresh frame after `reset` got darker
  with every frame rendered). The library test renders a large instanced
  prototype for sixty frames and requires a fresh frame's brightness to match
  the first.
- Interaction contract: `render` never blocks. It polls the in-flight command
  buffer and, while the GPU is busy, returns without submitting, so the
  sketch loop, camera, and UI keep the display rate regardless of tracer
  cost; `flush` is the explicit synchronous wait for tests and export. This
  keeps the CPU loop decoupled from GPU frame time. Preview cost still needs
  a measured budget on the M1.
- Geometry swap: `mesh` flattens `(rdk_core::geometry::T * material)` pairs into a
  pure triangle soup that a SOP cook worker may build off the initial domain.
  `queue_mesh` uploads it and submits a replacement acceleration build without
  waiting. The previous scene remains visible until the build completes and
  all earlier renders finish; then the renderer swaps resources and resets
  accumulation. Edits received during a build coalesce to the latest mesh.
  The first frame over newly installed geometry, lights, or World renders
  as a preview, like a camera move, so a live slider drag stays interactive;
  accumulation resumes one frame after edits stop, and `reset` restarts at
  full quality (1200x1560, 4 bounces, rounded voxel scene on the M1: preview
  about 61 ms against 218 ms for a full first sample, a historical scene benchmark).
  `replace_mesh` remains a synchronous version for tests and export.

Not in scope yet: thin-lens depth of field, textures, learned denoising,
file-backed HDRIs (a baked `Rays.World` is the environment; see World path).

## Pipeline

1. The flat `create` path triangulates every object with `rdk_ops::triangulate::run`, computes
   vertex normals with a 40° cusp so subdivided/rounded surfaces stay smooth
   while boxes stay hard, and flattens everything into one unindexed
   `packed_float3` position buffer, a matching normal buffer, and one material
   index per triangle. A single primitive acceleration structure is built and
   the scratch buffer is released after the build completes. Packed geometry
   keeps one prototype triangle buffer and BLAS, uploads backend-packed
   instance descriptors (`Ogpu.Backend.pack_instances`) and shading
   transforms, and builds a TLAS. Both builds are encoded on the tracer's
   queue and polled, never waited on, unless `flush` or `replace_mesh` asks.
   Exact prototype-byte matches reuse the GPU prototype and BLAS on later
   edits; only transforms and the TLAS change. The triangle structure holds
   triangles only (a degenerate triangle, never hit, when a mesh has none):
   sphere and strand queries run beside it. Procedural strands build a
   swept-bounds BLAS. Native tubes build a curve BLAS. For instanced strands,
   the shared cylinder triangles build before their TLAS in the same command
   buffer. Resident strand positions feed the instance records and shading
   table on the GPU. Position changes refit the TLAS with the same instance
   order, count and cylinder prototypes. A scene's BLASes build side by side
   in slices of one scratch buffer. The TLAS builds in the next encoder of the same command buffer,
   uncompacted (ponytail). Every build also uploads the kernel's tables
   (`Mesh_build.tables`): float material ids (per triangle, then per strand
   segment), per-instance rows (first triangle, material or -1, the normal
   matrix, its shutter end with motion), scene/trace's instance table, the
   (centre, radius) spheres and the strand segments. Every build is
   staged: the primitive build writes its compacted size, the next poll
   compacts it into a right-sized structure, then the TLAS (user-id or motion
   instance records) builds over the compacted one and the uncompacted
   structure is released; `render` never waits on any stage. A lone device
   mesh (resident P and N, `Rays.Mesh.View.create_device`) is never read
   back: its corners are gathered on the device by a Flow-emitted kernel
   (`Lisp_kernel.gather`) into the tracer's per-corner positions and normals,
   its structure is built refittable and uncompacted, and a later mesh of the
   same topology refits it in place (`Ogpu.Backend.refit_accel`) in one
   command buffer before the next frame (specification/backend.md).
2. The kernels are Rays Lisp: `pathtrace.rays` (with `pathtrace_helpers.rays`
   and `resolve_preview.rays`, embedded by the owning Cargo build script) printed to MSL by
   `Flow_shader.Emit` (`Lisp_kernel`). A kernel set is compiled per scene shape:
   the facts (spp, bounces, round-corner probes, light and panel counts, World,
   background, map size, sun, `bsdf_only`, instanced, motion, strands native
   or in-loop, and whether any material is metallic, emissive or round) are
   literals the static stage folds; everything else is a host placeholder
   bound per dispatch: scalars and vectors (camera, previous camera, frame,
   band, sky, sun, exposure, film size) as uniform words, arrays as gather
   tables read from the tracer's own buffers. Six kernels (trace, preview,
   their primary-geometry passes and the two resolves) each map the film's
   pixel indices to one vec4 written into a tracer buffer; the tracing ones
   run over the pixels in 16 x 16 tiles of 8 x 4 SIMD groups (the films hold
   pixel p at `order[p]`), which keeps rays coherent like the handwritten
   kernel's 16 x 16 threadgroups. Four shapes stay compiled (newest first). A shape checks its
   accumulation set (trace, geometry, resolve) when first rendered and its preview set on the first camera
   move, each with `Flow.Workspace.check ~call_sites`: a declaration is typed only where a kernel calls it;
   `test_lisp` checks the declarations whole (`Private.check_library`).
   Flow's RGBA8 converter (`Emit.image_rgba8_source`) packs the resolve into
   the output texture. `test_lisp` checks the device film against the CPU
   walker (byte-identical at 16 x 12; flat and instanced dome, World), the trace kernel's static shape (no
   64-bit integer arithmetic in its loops, instanced included) and its thread limit.
3. `render` polls the previous submission and returns if it remains busy.
   Once complete, it publishes the completed GPU texture behind the borrowed
   image's stable identity without a CPU transfer or Scene re-upload. It then
   encodes the frame's dispatches into one command buffer per band: an
   accumulation band adds its rows' samples to the film (the first band of
   frame zero also records the primary hits), the last band resolves it into
   the other of three RGBA8 OGPU textures; a preview traces its primary hits,
   one centre sample reprojected onto the history (the previous preview's
   colour, or the film after accumulating) and the 3 x 3 resolve. It commits
   without waiting. The textures
   alternate even during motion, so Scene never samples the texture being
   written. `flush` makes the pending frame synchronous. A
  camera change retains valid completed preview history; an explicit reset
   marks older in-flight frames stale. The accumulation buffer is private device memory holding `float4`
   (RGB sum, sample count) per pixel; frame index zero overwrites it.
   pathtrace.metal, the handwritten kernel these replaced, is gone (P8.S4):
   film A/B tables in `cleanup/benchmarks/pathtracer-lisp.md`.

## Shading

- Per bounce: geometric normal from positions, shading normal from
  barycentric-interpolated vertex normals, both flipped to face the ray.
- BRDF: Lambert diffuse scaled by `(1 - F)` and `(1 - metallic)` plus GGX
  specular with Smith height-correlated visibility and Schlick Fresnel.
  Roughness is clamped at 0.03 so mirrors stay stable; alpha is
  roughness squared.
- Sampling: one-sample mixture between GGX NDF sampling and cosine sampling
  with the specular probability driven by metallic and the Fresnel term; the
  mixture pdf keeps the estimator unbiased.
- Direct light: one rectangle light chosen uniformly per bounce, a uniform
  point on it, one any-hit shadow ray, area-to-solid-angle pdf. Because the
  lights are not geometry, BSDF-sampled rays never double count them.
- Dome panels use multiple importance sampling. One panel is chosen uniformly
  and a direction is drawn uniformly over its angular rectangle (including
  the soft border); the solid-angle pdf of that mixture is
  `z / ((x² + z²)(y² + z²) · 4 wx wy)` per covering panel in the panel frame.
  Light samples are weighted `p_l / (p_l + p_b)` and BSDF-sampled escapes
  `p_b / (p_l + p_b)` (balance heuristic); camera rays that escape carry the
  full environment. The sky/ground gradient has no sampler of its own, which
  is unbiased because `p_b > 0` on the whole shading hemisphere. The furnace
  check in the library test verifies the estimator against the analytic
  value with and without a panel.
- Russian roulette from bounce three, per-sample luminance clamp at 8 to
  suppress fireflies (biased, documented as a `ponytail:` corner), ACES-style
  tonemap and 2.2 gamma on resolve.

## World path

`set_world t (Some baked)` replaces the procedural dome with a baked
`Rays.World` (`specification/environment.md`); `None` restores the dome,
and a sketch that never sets a World renders bit-exactly as before (the M1
qualification digests are unchanged). The upload happens only when the baked
value changes (physical equality) and restarts accumulation.

- Data: one float32 storage buffer: camera map, lighting map
  (both `w x h` RGB, the World's equirect convention), the CDF marginal
  (`h + 1`) and conditional rows (`h x (w + 1)`). Lookups are manual
  bilinear, u wrapping, v clamped, matching `World.lookup`. The uniform block
  (now 288 bytes) carries the flags, map size, background colour, and sun.
- Camera rays that miss read the camera map (sun disc and promoted emitters
  included), or `Color c` as radiance `c` (exposure and tone map still
  apply), or for `Transparent` nothing: the accumulation's `w` then counts
  covered samples, the colour is their mean (straight alpha) and the film's
  alpha is coverage. The preview resolve marks alpha 0 where the centre
  sample missed.
- Later bounces read the lighting map. Next-event estimation draws a
  direction by inverse CDF (binary search on the marginal, then the row;
  the leftover of each uniform places the direction inside the texel). Its
  solid-angle pdf is the CDF's own texel probability times `w h` over
  `2 pi^2 sin theta` at the sampled direction, so sampling and evaluation
  agree exactly. BSDF escapes are weighted against that pdf.
- Sun: a cone of `angular_radius` around `baked.sun.direction`, sampled
  uniformly (`1 - cos` carried as `2 sin^2(r/2)` so small discs keep float
  precision; pdf is one over the cone's solid angle). BSDF escapes inside
  the cone add the sun radiance. The lighting map has no disc, so nothing is
  counted twice.
- Rect lights: `baked.lights` (one-sided, emitting along their normal) join
  the `set_lights`/scene lights (two-sided) in one buffer, and become
  hittable. A camera ray stops at the nearest rect in front of the scene;
  later rays add every rect they cross before the scene hit, weighted against
  the rect NEE pdf (area to solid angle, one light of `n` picked uniformly),
  and continue. Shadow rays ignore rects, so both strategies see the same
  emitters.
- MIS: every light strategy (map, sun, rects) against BSDF sampling with the
  power heuristic; the BSDF pdf is the mixture pdf the sampler uses. The
  dome's `sample_panel` is not used on this path.
- Firefly clamp: only the indirect part (light arriving after the first hit)
  is clamped at luminance 8; direct light is MIS-sampled and unclamped.
- Exposure: the effective exposure is `2 ** baked.exposure` times `create`'s
  `exposure`.
- `~bsdf_only:true` at `create` disables all light sampling
  on the World path (debugging and the unbiasedness test).

Historical native checks: a uniform-radiance
World furnace resolves to 224 like the dome furnace (a mutation that drops
the MIS weights reads 241); a peaked map with a sun converges to the same
image with MIS as with BSDF-only sampling (mean 34.04 vs 33.93 on RGBA8) and
at 16 spp has RMSE 6.6 vs 17.7 against the converged image; a `Color`
background resolves to exactly its tone-mapped value; `Transparent` misses
have alpha 0; a rect light behind the camera appears in a mirror sphere under
BSDF-only sampling (so only by being hit) and MIS agrees.

Current audit (2026-10-11): the formerly empty `test_world.run` now renders
each of these behaviors, reads GPU pixels and checks sample counts and handle
teardown. Its executable builds, but the forced native attempt fails because
this runner has no Metal device; convergence bounds need native validation.
The formerly vacuous qualification `test_parity.run` now renders the four
built-in Worlds on matte/glossy probes through raster and pathtracer, checking
mean luminance and highlight centroids after 1,024 samples. Its explicit
20% mean-error and 8-pixel centroid bounds are provisional and need native
qualification; typechecking, builds and the dependency gate pass, while the
native attempt fails at device acquisition. The historical measurements above
do not establish current coverage. World and pathtracer checks belong to the native/qualification
aliases, rather than the window-free default `runtest`.

## Determinism and tests

The RNG is a PCG hash seeded from pixel index and frame index, so a fixed
camera and frame sequence reproduces byte-identical output. The library test
(`crates/rays_pathtracer/tests/`) renders a lit sphere over a
floor twice from reset and asserts identical bytes, a non-flat image, and
opaque alpha; it then checks a white analytic sphere in the furnace (energy
conservation), red/green per-instance materials, motion-blur coverage between
an instance's rest and end positions, a lit strand, and mismatched material
and motion counts. Under `@qualification`, `test_pathtracer_exact_m1` runs the same
test and compares the MD5 of two of its frames (the lit sphere's first four
samples and the instanced sphere) with digests recorded on an Apple M1; another
chip prints that it does not compare. The comment on `exact_m1_digests` says
when a digest may be refreshed and what has to be shown first. `crates/rays_pathtracer/tests/` checks that a `scene_mesh` of a flat box, an
instanced pair with per-instance materials, and a floor matches the same
meshes composed by hand, that translating an object moves it in the image,
that a mesh of triangles plus an analytic sphere builds and shows both, and
that `light_of` area, point, spot, and directional lights light a white matte
plane to the analytic `albedo I / d²` within 6%, with no handle leak. It skips when no ray-tracing device is present unless
`RAYS_REQUIRE_RAYTRACING` is set. `crates/rays_pathtracer/tests/` creates a native
renderer, verifies direct texture publication and explicit pixel readback,
compares its frame byte-for-byte with the standalone path, then checks teardown
has no live Metal handle delta after 30 further frames. It also renders the
GPU-backed image through an independent offscreen Canvas target. The Scene execution
Metal test checks exact sampling, zero texture-upload bytes, and rejection of
malformed, foreign, and destroyed GPU textures.

The 2026-10-11 restoration wires the formerly unused pixel counters in
`test_pathtracer` and `test_scene` to explicit GPU film readback, including
lens determinism, preview detail, instance residence and mixed-geometry
visibility. Both executables build and typecheck. Forced native runs on the
managed runner fail at Metal device acquisition, so the numerical assertions
and thresholds remain unverified here.

`test_gpu_film`'s 2026-10-11 restoration now actually captures the standalone
frame before window creation and compares complete shared-device texture,
explicit image-readback and sampled Canvas bytes. Sample counts, dimensions
and standalone lease teardown are checked as well. Its build and dependency
checks pass; the native attempt also fails at device acquisition here.

## Performance

Measure native throughput with a fixed clock, scene, sample count and seed.
Record hardware, profile, wall time, allocations, readback and owned handle deltas.
Compare like-for-like serial and parallel output before accepting a speed claim.
Dated benchmark measurements and removed commands are preserved in
[history](../docs/history/README.md).

## SOP workflow example

`sketches/voxel_wall.rays` is the Houdini-style network Grid → Wall Depth → Copy
Cubes (cube prototype), hosted in the `Rays_editor.Editor` workspace. Its
`wall_depth` definition is written in Rays Lisp; its typed parameters
(frequency, amplitude, base depth, octaves, seed) drive the inspector and it
writes the per-point `scale` attribute, the equivalent of an Attribute
Wrangle. `copy_cubes` uses the built-in `sop/copy_to_points` with a "Pack and
instance" choice, Houdini's Copy to Points pack toggle. Packed, its
cook is O(prototype + targets): the prototype polygons followed by one loose
point per copy carrying `scale`; there are no fake packed primitives inside
`rdk_core::geometry::T`, and `prepare` splits referenced points (prototype) from
loose points (instance transforms) on the cook worker. The rasterizer draws
that with one indexed Metal instance batch through `Scene.D3.instances_array`;
the tracer uses `mesh_instanced` to keep a single prototype BLAS and build a
top-level instance structure. Materialized, the node calls
`rdk_ops::instance_copy::materialize_instances`. A "Renderer" choice in the inspector's camera panel
(the `~inspector` hook) switches between the path tracer, filled Scene3 raster,
and a Scene3 wireframe made from indexed Metal lines along unique RDK topology
edges. The Box catalog defaults to six quads, so the wireframe follows the
modeled faces without triangulation diagonals. The wireframe uses the Metal
scene path and preserves packed instancing. Native `Scene.D3.Wireframe` also
supports triangle meshes, where it follows the mesh's triangle edges.
The renderer is a sketch `Settings` choice: switching it is one undo step and
recooks, since `prepare` receives the settings. All
graph and parameter edits go through the workspace's shared undo stack.
Each background preparation now builds only the selected renderer's derived
mesh: the traced prototype, filled mesh, or unique-edge wire mesh. Switching
modes requests a fresh preparation; the prior displayed scene remains valid
until that work completes.
`RAYS_VOXEL_RENDERER=wireframe|raster` selects a mode for finite native
smoke runs; the default remains path traced.
After this selection change, a 90-frame finite orbit on the same M1 reported
19.6 ms/application frame. The earlier 24.3 ms run was a separate measurement;
the difference is not an isolated preparation-speed measurement.

## Dependency direction

`rays_pathtracer` depends on `rays`, `ogpu`, `rdk`,
`runtime_resources`, and `rays_execution`. Every GPU object is an
`Ogpu.Backend` handle on a device leased through
`Rays_execution.acquire_gpu`: the presenting window's device when a
window exists (so Scene samples the film directly), otherwise a shared
headless device released with the last lease. The tracer owns its own queue on
that device so its frames never serialize behind presentation. It imports no
Metal module, and no underlying library imports the tracer.
