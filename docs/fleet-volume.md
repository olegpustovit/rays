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
| V4 | not started |
| V5 | not started |
| V6 | not started |
| V7 | CPU increment: `rdk_ops::volume_raster::{from_mesh, from_points}` and native factories in `sop::volume_raster_nodes`. Mesh uses a three-axis parity vote and exact closest-point seeds with jump flooding for SDF. Points sort by cell then input index and gather counts or float/vec3 sums. Both CPU gates pass: sphere occupancy within 1% and bidirectional vertex-to-surface distances within one cell using `sop/iso_surface :field` with CPU-sampled input. Tests: `cargo t -p rdk_ops -p sop -p flow_sop` 804/804 (56.6 s wall; slowest `cooked_folds_traverse_inventory`, 2.525 s); `cargo t -p flow_sop --test volume_raster` 2/2 (0.97 s wall; sphere, 0.387 s); deps gate and workspace all-targets check passed. Left: global catalog, payload bridge, and volume graph port (V1/V2 requests); GPU mesh conversion and device point sort/gather (V4 contract). No GPU/window execution, device shader printing, or `spirv-val` run: this increment ships CPU code only. |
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
### V1
- (V0) The payload to Lisp record bridge, and a volume pool and memory budget (`specification/volume.md` section 7).
- (V7) Register `sop::volume_raster_nodes::{volume_from_geometry, volume_from_points}()` in the native SOP registry and regenerate the manifest. Set their output to volume in the checker/catalog and use the V1 payload bridge for consumers; these are catalog-backed operators and need no separate duplicate op if the catalog supplies their signatures. A direct `:field (fn [(p : vec3)] (volume_sample shape grid p))` over a typed packed graph input checked, but returned `E_UNKNOWN: Unknown function volume_sample` at iso-surface cook on V0; verify function scope in the direct volume bridge. The V7 gate samples with `sop::volume::sample` and feeds that lattice through the shipped Lisp extractor.
### V2
- (V7) Project `sop/volume_from_geometry` and `sop/volume_from_points` with a geometry input and a volume output once the catalog carries their output type. Both use native scalar/vec3 parameter fields and no function zones.
### V3
### V4
- (V0, F1) Add `resident_state_stencil` to `crates/flow_gpu/tests/gpu_resident.rs`. It is `resident_state` with the body
  `STEP` from `crates/flow_sop/src/lisp_sop/test_volume.rs`. Assert `held_by_device` and `payload_readback_bytes == 0` each
  frame, and assert equality with the CPU reference. Keep the printed stencil kernel as a `spirv-val` test, as `gpu_raster.rs` does.
- (V0) Measure the per-frame `settle_inner` wait in `keep` against the 4 ms tier A gate.
- (V7) Device point binning should match `rdk_ops::volume_raster::from_points`: half-open box, x fastest, stable input order within each cell, float/vec3 sums or counts when no attribute is selected.
### V5
### V6
### V7
### V8
### V9
