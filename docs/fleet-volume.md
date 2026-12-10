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

| Lane | State |
|---|---|
| V0 | done (`vol-v0`). Landed: this contract; `specification/volume.md`; `Payload::Volume` (`sop::volume`, `E_PAYLOAD`/`E_VOLUME`, per-grid accounting); `volume.rays` helpers (`volume_sample`, `volume_sample_vec3`, `volume_gradient`, `grid_map`, `grid_cell`, `grid_neighbour`, `grid_index`, `grid_position`, `grid_count`, `volume_shape`) listed by `rays doc`; fixtures ramp and sphere; finding F1. Tests: `cargo t -p sop` 58/58, `cargo t -p flow_sop` 506/506 (26 s wall), `flow_sop_catalog` 14/14, gate deps passed, workspace `--all-targets` check. Not run, no GPU here: `resident_state_stencil` (V4 request), GPU/window suites. Not run: `rays doc volume_sample` through the binary, because the `rays` link needs `SDL3_image`, which this box lacks; a `flow_sop` test covers the doc entries and their examples. Left: the payload to record bridge and the volume pool (V1). |
| V1 | not started |
| V2 | not started |
| V3 | not started |
| V4 | Device increment on vol-v4. Four-frame headless stencil proof and native timing case, stable point radix order, mip-zero 3D sampling and texel reads across the three printers, Rgba16Float/Rgba32Float volume textures with host upload or resident blit, and packed binary16 word buffers with a Lisp reader. Shader suite 28/28, 3D raster printer regression and both volume-storage mock cases passed, stencil/radix/3D raster/half-reader SPIR-V validated. The wider evaluator/IR failures also occurred before these changes. Native GPU/window suites, M1 tier A timing, full 512³ launch/address proof, and point-binning integration remain open. |
| V5 | 3D texture path landed (`vol-v5`, merged `vol-v4`). Landed: `scene_core::volume` (`Volume`, `Medium`, `Emission`, `smoke`/`ink` presets, 3D `Rgba16Float` `pack_rgba16f_3d`/`sample_rgba16f_3d`, light-volume & Hillaire-2016 CPU reference ray marcher, `fixture_sphere`/`homogeneous_box`); `crates/renderer/shaders/volume.rays` (back-face ray marcher sampling 3D `Rgba16Float` via `gpu/sample_3d` + 24-bit scene-depth prepass) and `volume_light.rays` (compute kernel), printed at build time into `OUT_DIR` by `crates/renderer/build.rs` via `flow_shader::print_shader` (no checked-in printed shaders, 2D slice atlas removed); `PipelineFamily::Scene3Volume` with 3D texture upload/single-slice duplication, lazy `render_volume_depth`, and cached `render_volume_lights` compute dispatch in `crates/renderer`; `rays::volume`, `scene3::Node::Volume`, `scene3::volume`, `scene3::walk::iter_volumes`, native lowering (back-face `Blend::Multiply` + `Blend::Add` per-channel Beer-Lambert compositing), and `gpu_rays_volume_sphere_and_beer_lambert` GPU test in `crates/rays`. Tests run: `cargo t -p scene_core` 5/5 (Beer-Lambert per-channel exact, step-count invariance, light-volume Beer-Lambert, 3D `Rgba16Float` within 4e-3 filtered tier + single-slice check, fixture sphere CPU render & HG normalization); `cargo t -p flow_shader` 28/28 (existing renderer shader fixtures byte-identical); `cargo t -p renderer --lib` 13/13 (via patchelf on test binary; `volume_printed_shaders_have_entries_and_pass_spirv_val` confirms `texture3d<float>` + `sample(sampler4,float3(...))` and `spirv-val --target-env vulkan1.1` on all 5 build-printed modules; `prepared_scene3_validation_and_ownership` covers 3D and single-slice `Scene3Volume`); `cargo t -p rays --lib` 29/30 (via patchelf on test binary; `scene3_volume_lowering_abi_and_light_cache_reuse` passed; 1 pre-existing `dev` failure at `test_scene3_native_lowering.rs:129` from commit `6cbdb1d5`); `cargo run -q -p gate -- deps` passed; `cargo check --workspace --all-targets` passed. Not run here: GPU/window suites and fixture sphere GPU golden (`gpu_rays_volume_sphere_and_beer_lambert`, no Vulkan/Metal device on WSL2). Left: register `scene/volume` Lisp op (V1) and kind schema/bridge in `editor_document`/`flow_native` (V2); run GPU golden on Mac/Windows. |
| V6 | not started |
| V7 | not started |
| V8 | not started |
| V9 | not started |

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
- (V4) Fix the flaky fake residency test in flow_sop/src/lisp_sop/test_volume.rs. Cpu::hold stores a bare placeholder address and Cpu::actual returns the first matching address. Keep the placeholder allocation in the table and compare Arc identity so address reuse cannot return the seed at frame 2. The failure occurred in the initial test_volume run and passed in isolation on retry.
### V1
- (V0) The payload to Lisp record bridge, and a volume pool and memory budget (`specification/volume.md` section 7).
- (V5) Register `scene/volume` in `crates/flow_check/src/op.rs` taking a volume input and optional medium keywords (`:absorption`, `:scattering`, `:phase`, `:emission_color`, `:emission_scale`, `:emission_threshold`, `:density_scale`, `:steps`, `:light_steps`).
### V2
- (V5) Add `scene/volume` kind schema in `crates/editor_document/src/{objects,kinds,scene_sync}.rs`, graph projection in `crates/rays_graph`, and bridge `sop::volume::T` (`density` + optional `temperature` `Arc<Vec<f64>>`) to `rays::scene3::volume(Some(medium), rays::volume::create(...))` in `crates/flow_native`.
### V3
### V4
- (V0, F1) Add `resident_state_stencil` to `crates/flow_gpu/tests/gpu_resident.rs`. It is `resident_state` with the body
  `STEP` from `crates/flow_sop/src/lisp_sop/test_volume.rs`. Assert `held_by_device` and `payload_readback_bytes == 0` each
  frame, and assert equality with the CPU reference. Keep the printed stencil kernel as a `spirv-val` test, as `gpu_raster.rs` does.
- (V0) Measure the per-frame `settle_inner` wait in `keep` against the 4 ms tier A gate.
- (V5) Note: V5 registered `scene3_volume`, `scene3_volume_depth`, `volume_light` under owner `"renderer"` in `crates/flow_shader/src/print.rs` and optional `[OUT_DIR [NAME...]]` args in `crates/flow_shader/src/print_shader.rs` so `crates/renderer/build.rs` prints volume shaders at build time. Optional OGPU upgrades that simplify V5: allow `TextureUsage::TextureBinding` on `Depth32Float` (removes `volume_depth` prepass) and add `Blend::Premultiplied` / dual-source blend (collapses `Multiply`+`Add` draws).
- (V4) PXUI request remains open for R16Float and explicit one-slice Texture3d creation. The Rays backer duplicates a one-slice volume using the ordinary constructor and keeps the logical resolution.
### V5
- (V4) The fragment intrinsics are `(gpu/sample_3d texture uvw)` and `(gpu/read_3d texture texel)`. The first takes normalized vec3 coordinates and samples mip zero. The second takes a vec3 of in-bounds texel coordinates and loads mip zero. Both return vec4. A sampled texture t needs sampler t + 1 in the direct binding model, or resource IDs 0 (texture) and 1 (sampler) in the Metal argument buffer.
- (V4) Use `flow_gpu::volume_grid::VolumeTexture::create(device, [nx, ny, nz], format)` with Rgba16Float or Rgba32Float. `upload(device, queue, channels, values)` uploads interleaved host samples, zero-padding missing channels. `encode_copy(blit, source)` accepts resident RGBA in the same format, using the row pitch, image pitch and bytes returned by `copy_layout()`. Bind `texture()` and hold the owner through command completion.
### V6
### V7
- (V4) The native order primitive is `flow_gpu::run::encode_cell_order(encoder, pipelines, cell_count, (keys, point_count), sorted, scratch, blocks)`. Give it validated uint32 keys in `0..cell_count`. Binary-search `keys[sorted[i]]` to find a cell's interval, then gather attributes in the resulting original point order. Scratch requires one u32 per point, and blocks requires `run::compact_blocks(point_count) + 4` bytes. All four buffers are distinct. Encode gathers after the sort in the same compute encoder to avoid a host wait.
### V8
- (V4) `PackedHalfGrid::create(device, samples)` allocates raw storage for a device writer, and `PackedHalfGrid::upload(device, values)` creates initialized storage. Read the buffer as uint32 words. Sample 2i is in the low lane of word i, 2i+1 in the high lane. Include `flow_gpu::volume_grid::PACKED_HALF_RAYS` and call `(packed_half_get words index)` over an integer gather with 32-bit word storage. Values must be finite half floats, and index must be in bounds. Device-side repacking from f32 and solver integration remain open.
### V9
