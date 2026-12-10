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
| V0 | in progress |
| V1 | not started |
| V2 | not started |
| V3 | not started |
| V4 | not started |
| V5 | not started |
| V6 | not started |
| V7 | not started |
| V8 | not started |
| V9 | not started |

## Findings

## Requests

### V0
### V1
### V2
### V3
### V4
### V5
### V6
### V7
### V8
### V9
