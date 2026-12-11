# Volumes fleet (2026-12-10)

Plan: Microapps artifact `aptx919zyxps` (`art read aptx919zyxps --markdown`), revision 2. Sections 3-9 are the
design and the lane table. Prototype: `h644dxdakab4`. The design contract is `specification/volume.md`. This file is
the working contract. Delete it when the fleet closes. `docs/fleet-zero.md` set the conventions and stays the authority
where this file is silent.

## Gates

- V0 lands first: `Payload::Volume` (`crates/sop/src/volume.rs`, `payload.rs`), the Lisp sampling helpers
  (`crates/flow_sop/nodes/volume.rays`), the fixtures (`fixtures/volume/volumes.rays`) and the stencil finding below.
  Every Wave 1 lane builds on those and needs no other lane's work.
- Each lane's gate is its row in the plan's section 9.2 table. Restated per lane in "Ownership".
- CPU evaluation is the reference. A device result matches it within the approximate tier's bound
  (`specification/volume.md`, "Tiers"); exact-tier results match it bit for bit at one and eight domains.
- Scenes, frames and kernels without a volume keep identical bytes and timings. Never raise a ceiling or deadline,
  never weaken an assertion.
- Machines without a GPU (the WSL2 box: no Vulkan device, no Metal) cannot run GPU or window tests. Verify device code
  there by its printed MSL/SPIR-V tests and `spirv-val`, keep a CPU reference the tests run against, and record every
  gate not run in your Status row. The Mac and the Windows box run them before a lane closes.

## Rules

- Each lane works in its own worktree: `git worktree add ../rays-<lane> dev -b <branch>`, then
  `git submodule update --init` (`--reference <main checkout>/pxui` saves the fetch). The main checkout belongs to the
  coordinator. Never stash, reset, check out or restore another lane's files.
- AGENTS.md applies, and pxui/AGENTS.md inside `pxui/`. Edit only your lane's files (below). Need a change
  elsewhere: add a line under the owner's heading in "Requests" and work around it.
- On the shared Linux box: `export CARGO_BUILD_JOBS=2 SDL3_DIR=$HOME/.local/sdl3-nix` before cargo, and
  `ulimit -s 262144` in the shell that runs tests.
- Inner loop `cargo check -p <crate>`; tests `cargo t -p <crate> [filter]`, never raw `cargo test`. GPU/window
  tests: `lockf /tmp/rays-gpu.lock cargo t ...`. Crate-boundary edits: `cargo run -q -p gate -- deps`.
- Lisp is the public surface. New Lisp syntax ships with graph projection, direct editing gestures and a regression.
  Library helpers are plain `defn`s (no new syntax) in a node file, as `volume.rays` is.
- Commit each finished item with explicit paths (`git commit <paths>`, never `git add -A` or `-a`). The message
  names the lane ("V3: ..."). `git diff --check` before each commit. Before finishing: `git merge dev`, rerun your
  focused tests, `cargo check --workspace --all-targets`.
- PXUI: a branch off PXUI `origin/dev`, `pxui/tools/validate.sh`, land on PXUI dev, then move the pointer here and
  run `cargo run -p gate -- pxui`.
- Every fix keeps a regression. Mark deliberate shortcuts with `ponytail:` and an upgrade trigger.

## Ownership

| Lane | Owns | Needs first | Gate |
|---|---|---|---|
| V0 contract | `specification/volume.md`, `crates/sop/src/{volume,payload}.rs`, `crates/flow_sop/nodes/volume.rays`, `crates/flow_sop/src/lisp_sop/test_volume.rs`, `crates/flow_sop/src/volume_doc.rs`, `fixtures/volume/`, this file | nothing | A baked linear field samples to its analytic value; equal bytes at one and eight domains; the stencil finding |
| V1 SOP nodes | volume node files in `crates/sop`, `crates/flow_sop` (`nodes/volume_*.rays`, not `volume.rays`), `crates/flow_sop_catalog`; op registrations in `crates/flow_check/src/op.rs` (V1 is that file's owner for this fleet); the cooked-volume to Lisp-record bridge | V0 | Each node has a Lisp test through `lisp_sop`. Points moved through a constant velocity move by exactly velocity times time |
| V2 graph and editor | `crates/rays_graph`, `crates/flow_graph` projection, the volume parts of `crates/rays_editor` (port type, slice preview, inspector rows, function zones, gestures) | V0; fixtures until V1 lands nodes | A projection round trip for every V1 node. Zero warm allocations stay at their ceilings |
| V3 solvers | new `fluid.rays`, `smoke.rays`, `ink.rays` and their tests | V0 | Mean absolute divergence after projection under a fixed bound. A closed box conserves dye within tolerance. One V-cycle leaves a smaller residual than 40 Jacobi sweeps |
| V4 device execution | `crates/flow_gpu`, `crates/flow_shader`, grid lowering in `crates/flow_ir`; PXUI open tier if OGPU needs a change | V0 | A 64x96x64 tier A step under 4 ms on the M1 with no readback. Device matches CPU within the approximate bound. SPIR-V passes `spirv-val` |
| V5 raster volume | `crates/renderer`, scene object code in `crates/scene_core` and `crates/rays` (`scene/volume`, light volume, raster stage) | V0; V4's 3D `gpu/sample` to finish | Golden image of the fixture sphere. A homogeneous box matches Beer-Lambert per channel. Frames without a volume unchanged |
| V6 path-traced volume | `crates/rays_pathtracer` | V0 | The three tests of plan 7.3. Scenes without volumes give identical bytes and timings |
| V7 geometry to volume | a new module in `crates/rdk_ops`, its node files in `crates/sop`/`crates/flow_sop` (`volume_from_geometry`, `volume_from_points`) | V0; V4 for device point binning | A sphere mesh's inside count matches the analytic volume within 1 percent. Mesh to volume to `sop/iso_surface` within one cell |
| V8 high resolution | additions inside V3's and V4's files after those lanes close | V3 tier B, V4 | 512^3 dye over 256^3 velocity on the RTX 2080 Ti within the memory table. Sparse and dense agree where both are active |
| V9 showcase | `sketches/` (figure_strands, smoke_strands, ink_drop, plume), goldens under `fixtures/` (not `fixtures/volume/`), `docs/` (not this file) | any lane's output | Each sketch passes `rays check`, renders a golden frame, exports with `rays render` |

## Status

All lanes (V0-V9, SV) are merged into `dev`. Open work is in `OPEN_ISSUES.md`, "Volumes fleet (2026-12-10)".

| Lane | State |
|---|---|
| V0 | done (`vol-v0`). Landed: this contract; `specification/volume.md`; `Payload::Volume` (`sop::volume`, `E_PAYLOAD`/`E_VOLUME`, per-grid accounting); `volume.rays` helpers (`volume_sample`, `volume_sample_vec3`, `volume_gradient`, `grid_map`, `grid_cell`, `grid_neighbour`, `grid_index`, `grid_position`, `grid_count`, `volume_shape`) listed by `rays doc`; fixtures ramp and sphere; finding F1. Tests: `cargo t -p sop` 58/58, `cargo t -p flow_sop` 506/506 (26 s wall), `flow_sop_catalog` 14/14, gate deps passed, workspace `--all-targets` check. Not run, no GPU here: `resident_state_stencil` (V4 request), GPU/window suites. Not run: `rays doc volume_sample` through the binary, because the `rays` link needs `SDL3_image`, which this box lacks; a `flow_sop` test covers the doc entries and their examples. Left: the payload to record bridge and the volume pool (V1). |
| V1 | done (`vol-v1`). Landed: canonical volume type (`ty::volume()`, `PortType::Volume`, single-arm `projection.rs`); cooked-volume bridge ops (`sop/volume_shape`, `sop/volume_grid`, `sop/volume_has_grid`, `sop/volume_grid_type`, `sop/volume_grid_names`, `sop/volume_pack`, `sop/volume_with_grid`, `sop/volume_slice_image`), `defnode :output volume\|image`, `VolumeCapture` on function kernels; bounded `sop::volume_pool::Pool` (LRU, `lru::cache("sop.volume_pool")`, shared `data_id` dedup) and `volume_graph` entry in `specification/memory-budgets.sexp`; all 8 SOP nodes (`sop/volume`, `sop/volume_map`, `sop/volume_mix`, `sop/volume_resample`, `sop/volume_slice`, `sop/attribute_from_volume`, `sop/volume_advect_points`, and `sop/iso_surface` volume input) registered in `flow_sop_catalog` and `flow_manifest.sexp`, with 11 Lisp regressions in `test_volume_nodes.rs` including the exact constant-velocity RK2 advection gate. Tests: `sop` 59/59 (0.19s), `flow_check` 47/47 (0.17s), `flow_sop_catalog` 14/14 (0.20s), `flow_graph` 38/38 (2.39s), `flow_sop` 517/517 (32.56s; `test_volume_nodes` 11/11 0.42s, `test_manifest_golden` 5/5 1.36s), `gate -- deps` passed, `cargo check --workspace --all-targets` passed. Not run: GPU/window suites (no GPU on WSL2), `rays` binary / `rays mem` / `rays doc` CLI (missing `SDL3_image`). Left open: V3 solver embedding and `sop/smoke_solve` / `sop/ink_solve` wrappers (waiting on `vol-v3` landing on `dev`); any V7 node registration requests once `vol-v7` files them. |
| V2 | Increment on `vol-v2`: canonical cooked-volume and V0 record wire colour, selected-card slice and inspector X/Y/Z + cell index, grid types/ranges, resolution, bounds, and grid memory. Existing function zones provide typed `p` rails for volume field/map functions. Tests: `cargo t -p flow_graph` 40/40 (0.23 s warm; slowest `maps_probe_one_call` 0.110 s), V0 fixture edit and eight planned V1 call shapes via a synthetic catalog; editor CPU slice regression 1/1 (0.21 s warm, case 0.011 s; Linux/WSL via Nix SDL and a locally `patchelf`-adjusted test artifact); workspace `--all-targets` check and deps gate passed. Left: repeat projection and preview with actual V1 nodes after integration, route previews through the shared V1 slice helper if available, card-local controls and solver body zones. Not run: native paint/gestures, GPU/window and `zero_alloc` suites (no device/window); ceilings unchanged. |
| V3 | CPU solvers on `vol-v3`. Tier A smoke and ink, masked face projection, obstacle-aware scalar and velocity backtraces, conservative three-channel ink transport, clamped MacCormack for smoke scalars and both velocity steps, and one three-level pressure V-cycle for obstacle-free boxes. Six focused cases pass bit for bit at one and eight domains (2.79 s wall). Mean absolute face divergence < 0.01, per-channel dye mass error < 1e-10, and one V-cycle beats 40 Jacobi sweeps on the low-frequency case. Fixed the intermittent V0 probe by retaining mock placeholder allocations (20 repeated volume suites passed). Full `flow_sop` 513/513 in 29.72 s. Workspace all-targets check passed. See V1's request for the integration API. Open: catalog and state wrappers, a deeper/masked hierarchy, sharp conservative ink transport and a separate dye resolution (V8). No solver MSL/SPIR-V qualification, real-device tests, or window tests on WSL2. |
| V4 | Device increment on vol-v4. Four-frame headless stencil proof and native timing case, stable point radix order, mip-zero 3D sampling and texel reads across the three printers, Rgba16Float/Rgba32Float volume textures with host upload or resident blit, and packed binary16 word buffers with a Lisp reader. Shader suite 28/28, 3D raster printer regression and both volume-storage mock cases passed, stencil/radix/3D raster/half-reader SPIR-V validated. The wider evaluator/IR failures also occurred before these changes. Native GPU/window suites, M1 tier A timing, full 512³ launch/address proof, and point-binning integration remain open. |
| V5 | 3D texture path landed (`vol-v5`, merged `vol-v4`). Landed: `scene_core::volume` (`Volume`, `Medium`, `Emission`, `smoke`/`ink` presets, 3D `Rgba16Float` `pack_rgba16f_3d`/`sample_rgba16f_3d`, light-volume & Hillaire-2016 CPU reference ray marcher, `fixture_sphere`/`homogeneous_box`); `crates/renderer/shaders/volume.rays` (back-face ray marcher sampling 3D `Rgba16Float` via `gpu/sample_3d` + 24-bit scene-depth prepass) and `volume_light.rays` (compute kernel), printed at build time into `OUT_DIR` by `crates/renderer/build.rs` via `flow_shader::print_shader` (no checked-in printed shaders, 2D slice atlas removed); `PipelineFamily::Scene3Volume` with 3D texture upload/single-slice duplication, lazy `render_volume_depth`, and cached `render_volume_lights` compute dispatch in `crates/renderer`; `rays::volume`, `scene3::Node::Volume`, `scene3::volume`, `scene3::walk::iter_volumes`, native lowering (back-face `Blend::Multiply` + `Blend::Add` per-channel Beer-Lambert compositing), and `gpu_rays_volume_sphere_and_beer_lambert` GPU test in `crates/rays`. Tests run: `cargo t -p scene_core` 5/5 (Beer-Lambert per-channel exact, step-count invariance, light-volume Beer-Lambert, 3D `Rgba16Float` within 4e-3 filtered tier + single-slice check, fixture sphere CPU render & HG normalization); `cargo t -p flow_shader` 28/28 (existing renderer shader fixtures byte-identical); `cargo t -p renderer --lib` 13/13 (via patchelf on test binary; `volume_printed_shaders_have_entries_and_pass_spirv_val` confirms `texture3d<float>` + `sample(sampler4,float3(...))` and `spirv-val --target-env vulkan1.1` on all 5 build-printed modules; `prepared_scene3_validation_and_ownership` covers 3D and single-slice `Scene3Volume`); `cargo t -p rays --lib` 29/30 (via patchelf on test binary; `scene3_volume_lowering_abi_and_light_cache_reuse` passed; 1 pre-existing `dev` failure at `test_scene3_native_lowering.rs:129` from commit `6cbdb1d5`); `cargo run -q -p gate -- deps` passed; `cargo check --workspace --all-targets` passed. Not run here: GPU/window suites and fixture sphere GPU golden (`gpu_rays_volume_sphere_and_beer_lambert`, no Vulkan/Metal device on WSL2). Lisp/editor follow-up: `scene/volume` is now a typed scene object with a SOP volume input, medium/transform controls, a `rays doc` entry, and new/existing-volume editor gestures. The cook shares scalar `density` and optional scalar `temperature` grid Arcs with `rays::volume`; composition emits the existing `scene3::Node::Volume` API with the authored medium. Verified `rays check` on `crates/rays_editor/tests/fixtures/scene_volume.rays`, `rays doc scene/volume`, `editor_document` 110/110, `flow_check` 47/47, `flow_sop test_manifest_golden` 5/5, `scene_core` 5/5, `renderer --lib` 13/13 (including SPIR-V validation), `rays_editor --lib` 100/100, and `rays --lib` 29/30 (same known failure above). Workspace all-targets and deps gate passed. Left: native raster golden, mixed surface/volume rendering and no-volume parity, native editor gestures and zero-allocation gates on Mac/Windows (no GPU/window runs on WSL2). |
| V6 | Production accumulation on `vol-v6`: one axis-aligned volume, separate density, 8³ majorants and optional temperature tables. Scalar delta-tracked scattering, RGB ratio-tracked absorption and shadows, HG phase, and temperature emission along the traced segment. `cargo t -p rays_pathtracer --test volume` passed 12/12 (2.56 s warm, slowest `volume_trace_shader` 2.20 s). The CPU tracer covers homogeneous transmission, white furnace, rect-light shadows, emission and three-frame bitwise determinism. The volume shader passes `spirv-val`, and all six volume-free MSL and SPIR-V fingerprints match the pre-volume kernel set. Workspace all-targets and dependency checks passed. The viewport and PNG export convert V5 scene volumes through `from_scene` and call `set_volume`. The editor CPU regression confirms a volume-only scene prepares a tracer mesh and medium. The adapter accepts translated and positively scaled boxes, applies density scaling and the V5 emission threshold, and returns typed refusals for unsupported transforms, multiple boxes or colored scattering. The shared viewport and PNG scene adapter also traces open polylines with a point float width as world-space strands, with primitive materials. The editor scene regressions passed 2/2 (0.10 s warm) and the bridge passed 10/10 (0.09 s warm). The updated tracer suite passed 13/13 (2.44 s warm), including native-curve and capsule MSL, capsule SPIR-V validation, and all six strand-free and volume-free kernel fingerprints. Open: spectral scattering and moving-camera volume preview. Native curve and capsule execution, timing, viewport paint, and PNG rendering were not run on this GPU-less host. |
| V7 | CPU increment: `rdk_ops::volume_raster::{from_mesh, from_points}` and native factories in `sop::volume_raster_nodes`. Mesh uses a three-axis parity vote and exact closest-point seeds with jump flooding for SDF. Points sort by cell then input index and gather counts or float/vec3 sums. Both CPU gates pass: sphere occupancy within 1% and bidirectional vertex-to-surface distances within one cell using `sop/iso_surface :field` with CPU-sampled input. Tests: `cargo t -p rdk_ops -p sop -p flow_sop` 804/804 (56.6 s wall; slowest `cooked_folds_traverse_inventory`, 2.525 s); `cargo t -p flow_sop --test volume_raster` 2/2 (0.97 s wall; sphere, 0.387 s); deps gate and workspace all-targets check passed. Left: global catalog, payload bridge, and volume graph port (V1/V2 requests); GPU mesh conversion and device point sort/gather (V4 contract). No GPU/window execution, device shader printing, or `spirv-val` run: this increment ships CPU code only. |
| V8 | CPU reference on `vol-v8`. Refined 2–4× dye with cubic velocity sampling, clamped MacCormack, per-channel mass repair and block-averaged buoyancy. RK2 dye particles and stable CPU cell gathers. Sparse 8³ packing and lookup agree with dense on a partial edge brick. 512³ dye over 256³ velocity estimates 872,415,232 bytes for one channel or 1,946,157,056 for three under the proposal's half-float model. Refined grids over 2²⁴ cells return `E_GPU_FLOAT_RANGE` before allocation. Left: qualified half-float/device execution, integer index transport, device particle gather, sparse transport, and flow maps. Tests: 10/10 focused (4.31 s wall), `flow_sop` 517/517 (57.10 s wall including the cold lib-test build), workspace all targets checked. No GPU or window tests on WSL2. |
| V9 | Increment on `vol-v9`. Landed: `sketches/figure_strands.rays` (blobby figure from smooth-min ellipsoids baked by `sop/volume` [48 72 36], `sop/volume_map` noise ripple; 220 strands x 160 segments displaced in one `map` over P by `volume_sample` (lift) and `volume_gradient` (relief); `sop/polywire` tubes; area key + rim light over a near-black studio world, path traced 720x1080). Graph parameters: `form` `soft` `ripple` `grain`; `strands` `count` `segments` `push` `relief` `radius`. `sketches/smoke_strands.rays` (96 x 120 strands displaced by density, gradient and velocity of `sop/smoke_solve :tier_b true` on a 12x16x12 box; `smoke` `steps` `buoyancy` `confinement` `sweeps`; `strands` `count` `segments` `push` `spread` `drift` `radius`). Both pass `rays check` and are `rays fmt` fixed points. Goldens refreshed with their generators for these two files only: `fixtures/e2e/{check,fmt}`, `fixtures/e2e/index.tsv`, `crates/flow_eval/golden/sketch_checks.txt`. Regression `crates/flow_sop/tests/showcase.rs`: cooks each `strands` graph on the CPU; figure bit-identical at 1 and 8 domains and lifted (zmax > 0.3); smoke (4 solver steps in the test) lifted. Tests: `cargo t -p flow_sop --test showcase` 2/2 (3.7 s wall; slowest smoke 3.28 s, figure 2.88 s); `cargo t -p web_export --test e2e` passes for both, also with `RAYS_SLOW=1` (smoke 1.67 s, figure 0.42 s). Not run (no GPU): any `rays render`, golden frames, clips, `rays mem`. Left open: `ink_drop.rays` and `plume.rays` (need `scene/volume`, see below); native strands in the traced scene (V6 request); a smoke clip needs per-frame stepping (V1 request). Not V9's, seen while refreshing: on dev `sketches/hero_ui.rays`, `procedural_city.rays`, `procedural_city_sop.rays` have no e2e/sketch-check goldens and `fixtures/cli/doc.json` lacks the Wave 1 volume entries; the generators add them, V9 left them out for Integration. |
| SV | `vol-sv`. `sop/smoke_solve` and `sop/ink_solve` take a seed volume and a source of rates, cook one step per requested frame, and reuse the carried grids. The cooked source resolves each frame. Timeline seeks, resets, and reloads restart from the seed. The exact CPU tests compare two frames to direct calls at one and eight domains and assert one step per new frame and zero on a repeat. Tests: `flow_sop` + `sop` + `flow_graph` 632/632 (55.0 s wall, smoke regression 3.35 s), solver e2e 2/2 (10.5 s wall), editor reset and two existing cook cases 3/3 (reset case 1.48 s, generated test binary patched for Nix SDL), and the stencil MSL/SPIR-V print and `spirv-val` check. Workspace all targets and deps gate passed. No native GPU/window tests on WSL2. Solver device residency and timing, and a device-only volume payload, remain open. |
| Integration | All lanes merged into `dev` (V1, V2, V3, V8, V4, V7, then SV, V5, V6, V9; no reverts); fixes: allocation-free `ty::is_volume` (port hover), editor catalog inventory 104→110→114, e2e goldens for the fleet sources, solvers embedded with `sop/smoke_solve`/`sop/ink_solve` (initially used `:steps`, superseded by SV), V7 nodes global with a volume output. Pre-existing failures unchanged (flow_eval 3, flow_syntax 1, flow_ir 12, rays 1, web_export 6, rays_editor 180 incl. no-GPU and `sopcat_membership`); GPU suites not run (no device).. Final pass: bare `+`/`-` in the solver library replaced by lambdas so tier B steps lower to kernels (`tier_b_solver_steps_lower_to_kernels`); `figure_strands`/`smoke_strands` trace open polylines by point `width` (2× the former radius), and `smoke_strands` steps once per frame and shows the plume through `scene/volume`; `doc.json` and the e2e goldens for the V5/V6 sources were refreshed. New known failure: `smoke_strands_bend_through_the_plume` (E_EVAL_BUDGET: a cooked-state step without a device is interpreted). Other failure sets are unchanged (`rays_editor` the same 180 names). |

## Findings

### F1 (V0): a stencil map over a 64^3 grid in `state` stays on the device, as far as the executor and the printers decide

Case: `(state [prev (exact <64^3 floats>)] (map (fn [(i : int)] <mean of six clamped array/nth neighbours of prev>)
(array/range 262144 :type int)))`, fast precision. It is the inlined form of `grid_neighbour`.

Established without a device:

- **Executor.** `crates/flow_sop/src/lisp_sop/test_volume.rs` `stencil::a_stencil_step_over_a_state_grid_stays_held_between_frames`
  runs the real `core_exec::execute` with a `Resident` that computes on the CPU and counts what crosses. Over 4 frames
  the stencil step is one region per frame and is invoked on the device. From frame 1 on, its only array argument is
  the previous frame's kept placeholder, with no host array. `finish` is never called and the kept state's host
  reader is never called, so no array is read back. The result is device-held (`flow_eval::device::held_by_device`),
  and it equals the CPU reference bit for bit each frame. Making `keep` decline fails the test, so the test does catch
  a readback.
- **Printers.** That region prints to one compute kernel (`emit::kernel`, fast). The previous grid is the single gather
  table `gather0`, and the six neighbour reads are six clamped `gather0[...]` loads. The index source is `input0`, the
  shared `array/range` buffer. MSL is 4,008 bytes with 7 bindings. SPIR-V is 9,364 bytes with 7 bindings and passes
  `spirv-val --target-env vulkan1.1`. These numbers come from a scratch example that was not committed. V4 is asked to
  keep it as a test.
- **Host binding, read from code only.** `flow_gpu::host` binds a gather table that is a held or adopted placeholder as
  its device buffer (`bound_table_of` → `held_or_adopted` → `adopt` of the state registered by `keep`). That is the
  path `gpu_resident.rs` `resident_state` exercises for a pointwise `map` over the same 64^3 state, where the array is a
  source and not a table.

Not established, because there is no GPU here:

- That `HostResident` accepts this region (no `E_GPU_FORM` decline) and binds the adopted buffer as `gather0` with
  `payload_readback_bytes == 0`.
- The cost of `keep`. `retain_float` calls `settle_inner`, so each frame waits for the GPU to finish the step. That is
  a sync, not a readback. It matters for V4's 4 ms gate.
- Device time.

V4 closes this with `resident_state`'s twin: the same loop with the stencil body. See V4's Requests.
Known ceiling: cell indices travel between kernels as floats, exact to 2^24 cells (256^3). A 512^3 grid needs integer
index sources (`specification/volume.md`, "Tiers").

## Requests

### V0
- (V6) Expose a finite-position trilinear sampler in `volume.rays` so the path tracer can share the entire interpolation body. The shader printer rejects the nonfinite constants in the public `volume_sample` fallback.
- (V4) Fix the flaky fake residency test in flow_sop/src/lisp_sop/test_volume.rs. Cpu::hold stores a bare placeholder address and Cpu::actual returns the first matching address. Keep the placeholder allocation in the table and compare Arc identity so address reuse cannot return the seed at frame 2. The failure occurred in the initial test_volume run and passed in isolation on retry.
  Satisfied by V3 (`9cee61e67`, the probe keeps the placeholder `Arc` and compares identity).
### V1
- (V9) Driving `sop/smoke_solve` `:steps` from `(frame/index)` (checked: `:steps (+ 2 (frame/index))` in the `smoke_strands` graph) or `t` fails at cook time with `E_KERNEL_FORM` ("Numeric node bodies must compile to packed kernels"), contradicting `volume_solve_smoke.rays`'s comment to wire the frame number into `:steps`. `sketches/smoke_strands.rays` keeps `:steps` static until stateful per-frame stepping or dynamic `iterate` trip counts work.
- (V0) The payload to Lisp record bridge, and a volume pool and memory budget (`specification/volume.md` section 7).
  Satisfied by V1 (bridge ops, `sop::volume_pool::Pool`, `volume_graph` budget).
- (V2) Confirm the checked type for cooked volume ports, V1 call signatures, and a reusable Rust slice helper (with axis/index mapping) for the editor thumbnail.
  Partly satisfied by V1 (integration): the type is `ty::volume()` / `PortType::Volume` and the 8 node signatures are in
  `flow_manifest.sexp`. Open: no shared Rust slice helper; V1 slices through the Lisp op `sop/volume_slice_image`, the
  editor keeps its own `editor_volume.rs` slicing.
- (V3) Embed `crates/flow_sop/solvers/{fluid,smoke,ink}.rays` in the catalog and register the two stateful nodes over the volume bridge. The solver files stay in `solvers/` until the catalog can embed them, so the existing embedded-directory parity test stays green. The regression includes their sources directly.
  - `(smoke_solve v source solid dt buoyancy confinement sweeps tier_b)` returns a V0 volume record with centre `:velocity` (vec3), `:density` and `:temperature` (float). `source` supplies those same three grids as rates per second. Positive buoyancy accelerates warm smoke along +Y. Confinement is scaled by the cell size (`confinement * dx * (N x omega)`, specification/volume.md section 6; RTX solver round 5, e57087dd5): before that fix the force had no `dx`, so its per-step gain on grid noise grew with resolution and overflowed to NaN at 128^3+. Old values convert as `new = old / dx` at the sketch's resolution (plume 1.8 -> 28.8, smoke_strands 1.4 -> 8.4).
  - `(ink_solve v source solid dt weight sweeps tier_b)` uses `:velocity` and `:dye` (both vec3) in state and source, returns both grids plus `:density` (the channel sum). Seed `:density` in the state for a stable record shape. Positive dye weight accelerates along -Y. There is no confinement force in the ink step.
  - Each array has one element per cell of the input shape. `solid` is a scalar occupancy grid (0 fluid, 1 solid). Supply zero-valued rate grids for absent emissions. Use finite inputs, a nonnegative timestep in seconds and a positive Jacobi sweep budget. `tier_b` selects one V-cycle for boxes without internal solids whose dimensions are each 1 or a multiple of 4, with Jacobi elsewhere. It also selects clamped MacCormack for velocity in both solvers and density and temperature in smoke. In unmasked boxes those passes sample cubically. With internal solids they sample trilinearly, stop on a blocked face and fall back to the last fluid centre if a donor is solid.
  Satisfied by integration and SV. `(sop/volume_pack (state ...))` with cooked captures runs during the pack,
  after the input volumes have cooked. The nodes use `:dt` for the duration of a single step and take no `:steps` field.
  The editor resets the simulation on seek, reset, and reload. A headless caller can change
  `sop::context::Options::state_epoch` to restart a simulation at an explicit frame.
  ponytail: the fast executor can retain supported grids for the next step, while the pack materializes
  the host-facing `Payload::Volume`. Introduce a resident payload when the next stage consumes grids on the device.
- (V8) The same solver library adds `(ink_refined_solve flow volume source dt weight sweeps tier_b)` for a closed box without interior obstacles. The V0 records share bounds and the dye grid refines each axis independently by 2, 3 or 4. Source grids `:velocity` and `:dye` match their respective resolutions and hold rates per second. Feed the returned `:flow` and `:volume` records back into the next step. Mass repair stays between the old and limited advected value at each cell. It treats the box as a single fluid region. Export `:volume`, whose `:density` is the sum of the three `:dye` components. `(ink_half_budget flow volume channels)` computes the proposal's half-float model and excludes the CPU reference's f64 arrays and scratch.
  `sop/ink_solve_refined` wraps `ink_refined_step` and carries both grids in one state. Its four volume inputs are
  the coarse and fine seeds and their respective source-rate grids. Each source must match its seed's shape and bounds.
  The output defaults to fine dye and density, with a coarse velocity output selected by `:show_velocity`.
  The limited transport mode uses a divergence-preserving refinement of the coarse face fluxes and conserves dye before
  source injection. The linear mode retains the cubic velocity sampler and per-channel mass repair.
- (V7) Register `sop::volume_raster_nodes::{volume_from_geometry, volume_from_points}()` in the native SOP registry and regenerate the manifest. Set their output to volume in the checker/catalog and use the V1 payload bridge for consumers; these are catalog-backed operators and need no separate duplicate op if the catalog supplies their signatures. A direct `:field (fn [(p : vec3)] (volume_sample shape grid p))` over a typed packed graph input checked, but returned `E_UNKNOWN: Unknown function volume_sample` at iso-surface cook on V0; verify function scope in the direct volume bridge. The V7 gate samples with `sop::volume::sample` and feeds that lattice through the shipped Lisp extractor.
  Satisfied by integration (`d18f56468`): native factories declare `output: Some("volume")`, kinds and the manifest
  carry `(output "vol" volume)`.
### V2
- (V7) Project `sop/volume_from_geometry` and `sop/volume_from_points` with a geometry input and a volume output once the catalog carries their output type. Both use native scalar/vec3 parameter fields and no function zones.
  Catalog side satisfied by integration (`d18f56468`); the editor projection of these two cards is not verified.
### V3
### V4
- (V5) Note: V5 registered `scene3_volume`, `scene3_volume_depth`, `volume_light` under owner `"renderer"` in `crates/flow_shader/src/print.rs` and optional `[OUT_DIR [NAME...]]` args in `crates/flow_shader/src/print_shader.rs` so `crates/renderer/build.rs` prints volume shaders at build time. Optional OGPU upgrades that simplify V5: allow `TextureUsage::TextureBinding` on `Depth32Float` (removes `volume_depth` prepass) and add `Blend::Premultiplied` / dual-source blend (collapses `Multiply`+`Add` draws).
- (V0, F1) Add `resident_state_stencil` to `crates/flow_gpu/tests/gpu_resident.rs`. It is `resident_state` with the body
  `STEP` from `crates/flow_sop/src/lisp_sop/test_volume.rs`. Assert `held_by_device` and `payload_readback_bytes == 0` each
  frame, and assert equality with the CPU reference. Keep the printed stencil kernel as a `spirv-val` test, as `gpu_raster.rs` does.
  Addressed by V4 (`c84e3e9fd`, `cc7e2a9d9`): two resident stencil sweeps and a four-frame headless proof, SPIR-V
  validated; the native GPU run is still open (no device on the integration box).
- (V0) Measure the per-frame `settle_inner` wait in `keep` against the 4 ms tier A gate.
  Open: V4 added the native timing case; it has not run on the M1.
- (V8) Device particle binning should match `(ink_bin_particles shape points mass)`. Sort validated x-fastest cell IDs with `flow_gpu::run::encode_cell_order`, gather each cell in stable input order, and divide the channel sums by cell volume. `(ink_particles_step flow shape points mass dt)` returns advected `:points` plus a V0 `:volume`. Particles on the high boundary bin into the last cell.
- (V4) R16Float storage and explicit one-slice Texture3d creation are available in PXUI (060eae80 and 9901c1ae).
  Rays keeps one-slice solver grids resident without duplicating slices.
- (V7) The fast `sop/volume_from_points` path takes resident positions and resident float or vec3
  weights, or counts points when no attribute is selected. It bins a half-open box, with x-fastest
  cell keys and stable input order within each cell. The cooked volume keeps the packed f32 result
  on the device until a CPU consumer asks for it. Host inputs use `rdk_ops::volume_raster::from_points`.
### V5
- (V6) Scene-command integration can install or clear one medium through `rays_pathtracer::rays_pathtracer::set_volume(&mut PathTracer, Option<&Volume>)`. Pass V0 bounds and x-fastest density, RGB absorption, scalar scattering, HG `anisotropy`, and optional `Temperature { grid, emission }`. For V5, use `from_scene` to preserve the `max(0, temperature - threshold) * emission` law. Direct tracer callers can set the temperature threshold to `None` for `density * temperature * emission`.
- (V4) The fragment intrinsics are `(gpu/sample_3d texture uvw)` and `(gpu/read_3d texture texel)`. The first takes normalized vec3 coordinates and samples mip zero. The second takes a vec3 of in-bounds texel coordinates and loads mip zero. Both return vec4. A sampled texture t needs sampler t + 1 in the direct binding model, or resource IDs 0 (texture) and 1 (sampler) in the Metal argument buffer.
- (V4) Use `flow_gpu::volume_grid::VolumeTexture::create(device, [nx, ny, nz], format)` with Rgba16Float or Rgba32Float. `upload(device, queue, channels, values)` uploads interleaved host samples, zero-padding missing channels. `encode_copy(blit, source)` accepts resident RGBA in the same format, using the row pitch, image pitch and bytes returned by `copy_layout()`. Bind `texture()` and hold the owner through command completion.
### V6
- (V9) `editor_renderer::traced_scene` currently passes `strands: vec![]` to `rays_pathtracer::mesh` and triangulates scene geometry through `to_trace_mesh`. `sketches/figure_strands.rays` and `sketches/smoke_strands.rays` work around this with `sop/polywire` tubes until `scene/geometry` bridges `OpenPolyline`/`ClosedPolyline` primitives to native `rays_pathtracer::Strand` curves.
### V7
- (V4) The native order primitive is `flow_gpu::run::encode_cell_order(encoder, pipelines, cell_count, (keys, point_count), sorted, scratch, blocks)`. Give it validated uint32 keys in `0..cell_count`. Binary-search `keys[sorted[i]]` to find a cell's interval, then gather attributes in the resulting original point order. Scratch requires one u32 per point, and blocks requires `run::compact_blocks(point_count) + 4` bytes. All four buffers are distinct. Encode gathers after the sort in the same compute encoder to avoid a host wait.
### V8
- Sparse CPU reference in `crates/flow_sop/solvers/ink.rays`. `(ink_pack_sparse_dye shape dye)` emits sorted x-fastest brick IDs in `:active` and contiguous padded 512-cell bricks in `:tiles`. `(ink_sparse_dye_at shape sparse cell_ids)` queries linear indices and gives zero for inactive bricks.
  `flow_gpu::run::encode_active_volume_tiles` selects 8³ tiles, expands a one-tile halo and emits
  compact IDs and indirect group counts. The smoke and ink transport kernels still need to consume that list.
- (V4) `PackedHalfGrid::create(device, samples)` allocates raw storage for a device writer, and `PackedHalfGrid::upload(device, values)` creates initialized storage. Read the buffer as uint32 words. Sample 2i is in the low lane of word i, 2i+1 in the high lane. Include `flow_gpu::volume_grid::PACKED_HALF_RAYS` and call `(packed_half_get words index)` over an integer gather with 32-bit word storage. Values must be finite half floats, and index must be in bounds. Device-side repacking from f32 and solver integration remain open.
### V9

## Showcase render commands (Mac GPU, not run on WSL2)

Not run on WSL2: `rays render` stops at `Ogpu_vulkan.create_device: VkResult -9`. On the Mac, from the repo root after
`make lib` and `cargo build --release -p rays_bin` (or `make install`), with `R=target/release/rays`:

```sh
# figure_strands: static, one golden still (camera "main", 720x1080, 128 spp) and a fast preview
$R render sketches/figure_strands.rays --camera main --size 720x1080 --samples 128 -o /tmp/figure_strands.png
$R render sketches/figure_strands.rays --camera main --size 480x720 --samples 32 -o /tmp/figure_strands_preview.png

# smoke_strands: golden still. Every frame is the same today (:steps is static, V1 request);
# the clip below becomes meaningful once sop/smoke_solve steps per frame.
$R render sketches/smoke_strands.rays --camera main --size 720x1080 --samples 128 -o /tmp/smoke_strands.png
mkdir -p /tmp/smoke_strands
for f in $(seq 0 119); do
  $R render sketches/smoke_strands.rays --camera main --frame "$f" --size 720x1080 --samples 64 -o "$(printf /tmp/smoke_strands/%04d.png "$f")"
done
ffmpeg -y -framerate 60 -i /tmp/smoke_strands/%04d.png -c:v libx264 -pix_fmt yuv420p /tmp/smoke_strands.mp4
```

Check each still for: strands separate and readable (no merging into a sheet), the figure's silhouette (head,
shoulders, hips) legible from the lift alone, glossy highlights along the ridges from the key, a near-black background.
Tune with the graph parameters (`push`, `relief`, `count`, `radius`, `soft`) and commit the chosen defaults.

## Follow-ups: ink_drop and plume (need `scene/volume` on dev)

Not written: `scene/volume` is on `vol-v5`/`vol-v6`, not on dev. Intended graphs, once it lands:

- `sketches/ink_drop.rays`: `sop/ink_solve` seeded by `sop/volume` of a small sphere of dye near the top
  (`(if (< (length (- p [0 0.6 0])) 0.05) 1.0 0.0)`), velocity 64x96x64 with 2x dye, dye buoyancy pointing down,
  no confinement; `scene/volume` with `:absorption [2.1 6.0 0.4]`, `:scattering 0.05`, back-lit by an area light
  over a white studio world, path traced. Render: `$R render sketches/ink_drop.rays --camera main --frame N --size 1080x1080 --samples 128`
  for N in 0..239, then ffmpeg as above.
- `sketches/plume.rays`: the `smoke` graph of `smoke_strands.rays` at 32x48x32 with a temperature emitter,
  `scene/volume` with grey scattering `:scattering [0.8 0.8 0.8]`, `:phase 0.3`, a key light, both renderers
  (raster preview, path traced export). Same render loop, 1080x1350.
- Both need per-frame solver stepping (V1 request) for a clip; a still works with static `:steps`.
- Each ships with `rays check`, e2e and sketch-check goldens and a `showcase.rs` cook case like the strand sketches.

## RTX qualification (vol-rtx, Windows 11 + RTX 2080 Ti, Vulkan, 2026-12-10)

Lanes (worktrees rays-vol-<lane>, branches vol-rtx-<lane>), merged into vol-rtx: sketch (ink_drop, plume), solver
r1-r5, pt, raster r1-r4, device r1-r4c, lead. Records: rays-vol-out/report.md (summary, quiet-machine perf and test
tables, renders, open issues) and rays-vol-out/<lane>/perf.md.

- Solver: red-black multigrid, fused projection, trilinear MacCormack default, two 1+1 V-cycles meeting the 0.01
  divergence bound at 64-256^3; resolution-consistent confinement `confinement * dx * (N x omega)` (r5).
- Device: per-dispatch Vulkan timestamps, R16Float/Rg16Float (pxui), zero warm uploads and zero warm readback for
  smoke and ink (GPU extent fold for ink's CFL count), pure host regions reused, residual hashes memoised, MRU region
  sites. Release 256^3 smoke tier A: 76 ms wall / 65 ms GPU per step (round 1: 955 / 71).
- Raster: the solver's device grids feed `scene/volume` directly (half-float textures, GPU brick skipping); 1080p
  frame including a 256^3 step 90.5 ms (base data path 683 ms).
- Path tracer: decomposition walk, shared NEE, legs between crossed lights; 128^3 smoke 1080p 1 spp 28.9 ms GPU
  (base 60.8 ms), films byte-identical across the kept stages.
- `rays render`: `--frame N` cooks frames 0..N, `--frames COUNT` writes sequences from one session (one canvas
  and one tracer), `--raster` for the viewport renderer; editor cook budget 4 GiB.
