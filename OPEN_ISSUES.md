# Open issues

Left open by the PXUI stable ABI work (plan: artifact `5y36bm8pvvg9`, section 15; merged 2026-11-12, PXUI `b37e8df`).

- A7 frame-build targets met by the median on the pages of 100 nodes or more (static +0.6%/+0.7%, target 1%; dynamic +1.1%/+2.6%, target 3%), but one run moves by up to 0.8% on the loaded Mac, so those gates are the worst run + 25% (static 1.75%, dynamic 4.1%). Beside them, a retired-instruction gate (macOS) holds the plan's 1% and 3% on every page: met everywhere except static Kit (+1.04 to +1.21% over builds, gate 1.3%: the value field's and text area's owned results, copied once more than the engine's) and dynamic Layout (+3.74%, was +4.20%; gate 3.8%, was 4.3%), which stay open: a dynamic node call is 106 instructions over the engine (was 128; its check 45, was 61), and with the check removed the page is still +2.70% (401 library calls a frame at about 15 fixed each, labels' UTF-8 test, a cell callback 45), so the last 0.74% needs the node's scattered flags (optional tags, look flags) gathered into one word, an API change of `Node`/`Look`/`Shadow`/`Font` worth about 0.47% (`pxui/docs/abi-baseline.md`, "Dynamic Layout, second pass"). Dynamic first frame met: library cost over static is -0.75 to +1.78 ms in 14 runs, median +0.57 (exec and dyld load a steady +0.55 ms, main to first frame without the window about 0; paired medians, gate 2.5 ms, target 2; `pxui/docs/abi-baseline.md`). Not met, gates at measured + headroom, targets beside them in `abi_bench.rs` and the same doc ("Deferred performance work"): dynamic 2.9-5.6 us per 1000 nodes (target 5, gate 8.7; Layout 2.9 and 4.2 after the second pass, noise-dominated); dynamic memory: private +272 KiB, shared code pages up to +1392 KiB (second OGPU copy, by design).
- Fails under load, passes alone and on a quiet rerun: `rays_editor::native_holder_frames` (Mac; again 2026-11-12 at load 14, then 3 of 3 alone and the full suite), `pxui_core::layout_scaling` (Windows, and once on the Mac at load 10), `pxui_gallery::abi_bench_start` (its first-frame timing gate).
- Sketch text (`crates/rays/src/font.rs`) keeps its own per-thread text engine, as before this work.
- The engine's picker and inspector header allocate about 14 times per frame while open (engine behaviour; the wrapper adds one).
- Not run: AT-SPI client walk, a real portal file dialog, the slow renderer suite, `abi_bench` timing on Windows/WSL, Asahi and native-Linux NVIDIA.
- `painter: dirty ranges ... instance count` after several builds before a first draw was reported once and could not be reproduced; `shared_skipped_draws` covers it.
- Dynamic `libpxui` packaging: run on Linux (WSL2) and Windows (`make install`, `$ORIGIN/../lib` and DLLs beside the exe, from another directory) and on macOS; macOS signing with a real identity was not run in the agent session (keychain locked: `errSecInternalComponent`); the app is not notarized. Linux needs a system SDL3 (`libSDL3*.so.0`) at run time; none is bundled.
- WSL2/lavapipe: `rays::window_sketch_retained_view` and `rays_bin::gpu_cli_render_canvas_fixed_clock_and_diagnostics` exceed the 5 s case limit under validation (pass with `RAYS_SLOW=1`).
- Qualified on `a5036801e` / PXUI `cd374db` (Mac, Windows RTX 2080 Ti, WSL2 lavapipe): `RAYS_SLOW=1 cargo t -p rays_editor` 495/495 on all three. The unfiltered `cargo t -p rays_editor` without `RAYS_SLOW=1` exceeds the 60 s whole-run cap on all three (no case fails; the suite is qualification-sized, use a filter in the edit loop).
- WSL2 skips two PXUI cases for what the environment lacks, not for a fault: `pxui_sdl` visibility (no SDL window under its x11 driver) and the Vulkan `sync_file` fences (lavapipe has no `VK_KHR_external_semaphore_fd` SYNC_FD; the CPU wait and its fallback ran). Both need a native Linux GPU session (the Asahi / NVIDIA runs above).
- `make install` signing with the Developer ID identity is unverified: `codesign` returns `errSecInternalComponent` from an agent shell (login keychain locked to it). Run `make install` from a terminal session and check `spctl -a -vv /Applications/Rays.app`.
- Widget bodies (plan xrfmqv01n00q), deferred performance work (budgets deferred by the user 2026-11-12; zero warm-frame allocations and byte-identical default bodies stay enforced):
  - Dynamic Layout time: the wrapper is +5.3 to +5.9% over the direct engine since `Ui` holds its body table in a `Box` (was +2.2 to +2.5%), with retired instructions identical (ratio 1.03788). Gates raised: `GATE_DYNAMIC_RATIO` 1.041 to 1.074, `GATE_DYNAMIC_US_PER_1000_NODES` 8.7 to 15.4. Unresolved whether it is the box or memory placement; needs alternating runs on a quiet machine.
  - `Ui` field placement: done 2026-11-12 (PXUI `ea25f36`): the theme is the last field of a `repr(C)` `Ui`, hot fields are under offset 4.7K (were 61.5K to 62K); 0.1 to 0.4% fewer instructions on every page. Not tried: the theme behind a `Box`.
  - The gallery's Layout page copied the whole theme 10 times a frame: fixed 2026-11-12 (PXUI `1c0e1a9`), about 118k instructions a frame. `abi_bench_bodies` still compares Layout with its before-B1 constant measured with the copies (974,424; now 855,357), so that page's 1% gate is loose until the constant is measured again without the bodies work.
  - Default bodies against before B1 (final, `abi_bench_bodies`, 40 kinds): Kit +0.73%, Controls +0.78%, Collections +0.42%, Overlays +0.03%, Layout +0.23% (plan: under 1%, gated); every kind overridden by a copy of its default costs at most +0.44% over the default (plan: under 2%, gated).
  - ABI-wide risks of the B5 safety review: fixed 2026-11-12 (PXUI `4a19b74`): only the innermost callback's handle is usable in a frame (`Shared::current`, one compare per call; a stale outer handle, the owner mid-frame and any `PxuiUi` handle during a renderer's prepare or draw are refused with `PXUI_ERR_STATE`); scratch buffers are a pool (nested registered bodies allocate nothing once settled); a body name has one id per process. Left: the renderer refusals have no test (they need a GPU session in the ABI tests); the aliasing fix in the body trampolines has no failing-before test (no Miri here); a handle kept past its callback's return still dangles (nothing can check it). The check costs dynamic Layout +0.18% instructions (gate 3.9% to 4.1%) and static Overlays about 118 instructions (gate 1% to 1.1%).
  - Not run on Windows or WSL2: the handle check, pooled scratch, process-wide body ids and the `Ui` reorder (PXUI `d8ff378..8dd52ac`) were qualified on the Mac only; Rays' own suites have not run on either against any widget-bodies pointer.
  - The handle check changes behaviour: a call on the owner or an outer handle inside a frame now returns `PXUI_ERR_STATE` or a zero value. Rays' suites pass; a path they do not cover would show as an empty result, not a crash.
  - A poisoned `Ui` (a caught library panic, until its next frame): fixed 2026-11-12 (PXUI `59d6f45`) where it crashed or looked like success: `Ui::theme()` and `output()` panic with the library's message instead of reading null, `view_size()` checks its status, `pxui_text_add_font`/`quads`/`rasterize_rgba` answer their error value, not 0. Left: getters that answer zero there without panicking (`font_size`, `row_height`, `frame_index`, `captured`, `text_input_focused`, `verifying`, `text_undo_bytes`, `inspector_width`, `inspector_label_x`, `platform`, `passed_undo`, `text_width`, `box_of_key`, `part_box`, `Renderer::draw_calls`): no memory risk; a check costs a library call on hot getters.
  - Body names are numbered per process and never released, by design (a `Theme` is plain data that may still hold an id, so an id is never reused; reviewed 2026-11-12): at most 65,535 names a kind, refused cleanly past that; registering a name again keeps its id. Each `Ui`'s tables are indexed by id, so a `Ui` that registers a late name holds a slot for every earlier id (at most about 1.5 MB a kind); a compact per-`Ui` list would fix that if names are ever made at run time.
  - `pxui/AGENTS.md` cites `specification/abi.md`, which does not exist.
  - Dynamic Layout retired instructions: the wrapper is 37,676 over the engine's 855,031 (4.41%; gate 4.5%, plan 3%). The ratio rose because the engine frame lost the theme copies; the wrapper's cost over it was 39,201 with the handle check and about 37,400 before it.
  - Static Layout time: +2.4 to +2.7% since the text bodies (was +0.9 to +1.4%), instructions unchanged (ratio 1.0016); `GATE_STATIC_RATIO` 1.0175 to 1.034. `Slot` lost 24 bytes (the hit closure); padding it back fixed one run and not another, so the cause is not pinned down.
  - Tabs with a registered body: the previously selected tab keeps its selected look for the frame of the click (`ponytail:` in the engine).

## Marks: what the 2026-11-13 pass left (on dev since `18599264c`)

Measured with `rays mem FILE --frames N` on an M1, a million marks, (301 − 61 frames) / 240. `rays render`
lowers with `reference: true` and never offers the device: it does not measure this path.

- **A kernel's error arrives one frame late.** A mark set no longer waits for its kernel
  (`Flow_gpu.Host.output_shown`); the status is read once the queue has passed it. The frame that drew the
  bad values is shown first. No test covers the late error itself, only that the borrow does not wait.
- **Tried and reverted: colours as two flat floats.** Unpacking them in the fragment cost about 5 ms for a
  million marks, more than the varyings saved.
- **Lines** are unchanged (25.8 ms a frame): they keep the generic fragment and its 18 floats.
- **The antialias margin** is a whole logical point on each side. Three quarters of a device pixel is enough
  (a 2-point mark at density 2 would shade 30 pixels, not 64), but `Replace` and `Multiply` also write the
  margin, and `crates/renderer/tests/cases/gpu_draw.rs` compares the two routes under `Replace`. Tried and
  reverted.
- **A per-frame `filter` feeding a mark set** still reads back and cooks its consumers on the CPU (36 ms a
  frame, 29 ms of it CPU, for 400,000 cells). Its memory is bounded now. A kernel that writes size 0 for a
  hidden mark costs nothing to draw and is the shape to use.
- **Unordered device sets.** A kernel's marks are drawn in index order; scattered ones cost the tiler about
  twice what coherent ones do. Only host sets of one colour are reordered.
- **Windows and Vulkan were not run.** The SPIR-V stages pass `spirv-val`; the frame times are Metal only.

## Draw residency: what the 2026-11-14 pass left

Left over from the GPU-residency work on draw graphs (commits `4940b7338` through `825bdf7b0` on
`dev`). Numbers come from `RAYS_SLOW=1 cargo t -p flow_native full_table_budget`, run against the
real `_out/source_atlas` tables at 1440×1000 on Metal.

### Atlas still copies 768 B back per moving frame

The 96 file-label slots in `sketches/source_atlas.rays` (`labels`, around line 411) each read
`(array/nth owners slot)` twice on the host, because the label text needs the owner there:
96 × 2 × 4 B. A still frame reads nothing back.

- **Cheap fix:** read each slot's owner once. That halves it to 384 B.
- **Real fix:** read the label slots in one batched read of the owners array, or look the label up
  on the device, so the host only receives text.

### Drawings with a resident loop store integers as 32-bit floats

Loop-free drawings keep integer arrays exact as signed 32-bit words (`Resident::exact`). Drawings
with a resident fold loop keep the float scope, so an integer array in them is a float32. Since
`825bdf7b0`, a value past 2^24 there is a typed error (`E_GPU_FLOAT_RANGE`) rather than silently
rounded. It is still not exact.

- **Blocker:** `crates/flow_gpu/src/host.rs` `compact()` refuses a float mask in the uint32 scope
  (`if self.uint32 && !p.uint32`). Putting loop drawings on the exact scope broke
  `frame_alloc_recursive_signals`: 340 buffers and 11 MB per frame.
- **Fix:** let the uint32 scope compact by a float mask (convert the mask in the kernel), then
  choose the exact scope for every drawing.
- **Watch for:** the float32 range check applies to every float32 integer output, so an existing
  drawing that held integers past 2^24 now errors where it used to round.

### Some fused regions still go through the CPU

A fused sibling group is kept resident only when its members already read kept arrays. Fused
groups over arrays that are not kept still take the old host-forced path (readback, then upload).
The tails loop in `crates/flow_ir/src/core_exec.rs` `prepare` skips every fused region.

- **Design:** allow tails for at-first, non-mark fused groups, and have the reuse wrapper clear
  `fused_done` for the members it skipped.
- **Missing first:** a test that actually shows the effect. A trial of this design compiled and
  passed, but no test showed it doing anything, so it was reverted.

### Netwerk uploads 49–55 KB and dispatches 3 kernels per frame, untraced

Even in the budget test's still phase, `source_netwerk` uploads 6–8 buffers (48,756 B still,
54,699 B moving) and runs 3 resident dispatches per frame. Atlas and Ledger upload 0 B. Not
traced yet. Suspects:

- per-frame host tables under the 65,536-element adoption cache threshold
  (`crates/flow_gpu/src/host.rs` `adopt`);
- the camera still easing during the "still" frames;
- the deep-lattice `origin`/`index` arrays.

### Integer storage is only verified on Metal

Signed 32-bit word storage (`signed_words` in `crates/flow_shader/src/emit.rs` and `spirv.rs`,
`pack_word` in `crates/flow_gpu/src/run.rs`) is implemented for SPIR-V but has only run on
macOS/Metal. Run the suites on the Windows/Vulkan box and on WSL/lavapipe
(`pxui/tools/validate.sh --windows` and `--linux` print the commands).

### Frame budget

`source_atlas_full_table_budget` (60 Hz, 16.7 ms) still fails, and it already failed before this
work.

| Sketch | ms per frame (still / moving) | Over budget |
|---|---|---|
| Netwerk | 53.0 / 51.3 | yes |
| Atlas | 14.5 / 16.7 | sometimes |
| Ledger | about 4.6 | no |

Netwerk's cost breakdown:

- about 20 ms for the old sheet (grid, frames, branches, labels);
- about 17 ms for the atlas stipple (nodes, coarse level, three slot levels);
- about 12 ms for the deep levels (about 860k marks in 32-point blocks).

**First frame:** about 1 s of kernel compile, about 0.16 s per stipple level. A merged single-kernel
stipple compiled slower (2.6 s), so the five levels stay separate calls.

### A map reused while its inputs repeat can't be cached by the host memo

Resident results are held while their inputs repeat (`reuse_device` in
`crates/flow_ir/src/core_exec.rs`). The host loop memo (`remember`) still skips any statement that
reads or writes a kept array. Anything new kept on the device has to go through `reuse_device`, or
it reruns every frame.

### Older and unrelated

- `flow_check` `declarations_match_owned_schema` fails against `golden/ops.txt` on `dev`.
- `cargo t -p rays_editor` exceeds the 60 s whole-run limit, with no failing case.
- Netwerk's margin ticks (`tick_at`, `tick_size`) are interpreted on the CPU: "a capture still reads
  a state after binding". The netwerk fixture test excludes them.
- `tools/source_atlas_index` still writes `lines.tsv` and `chars.tsv` (about 450k rows), which no
  sketch reads any more.

## Volumes fleet (2026-12-10)

All lanes (V0-V9, SV) are merged into `dev`; `docs/fleet-volume.md` has each lane's record. The
integration box was WSL2 without a GPU. Open or unverified:

- **Windows/Vulkan qualified on an RTX 2080 Ti (vol-rtx, see "RTX qualification" below).** Mac/Metal
  vol-cpu (2026-12-11): ran volume-related native gates — `gpu_volume_frame_stays_resident` 3.61 s,
  `scope_gestures_*` 0.23 s, `graph_budget_*` 2.08 s, `zero_alloc_a_isogrid` 1.38 s,
  `alloc_budget_paint_storage` 0.01 s, `cooked_volume_state_resets` 2.28 s.
  `native_isogrid_viewport_render_modes` PASS on Metal at c45426725 (2.608 s case / 6.59 s wall): render-mode
  tabs now stay when look/frame do not fit. `sopcat_manifest` default path is native-only (~1.1 s); full
  library inventory stays on `RAYS_SLOW` exhaustive. `source_vocabulary_refresh` asserts `lisp_vocab`
  table presence (not repeated `lisp_completions`, which blew the 5 s cap after reload); one completions
  probe remains under `RAYS_SLOW=1`.
- **`smoke_strands` CPU cook (vol-cpu):** `smoke_strands_bend_through_the_plume` passes without a
  device (3.67 s). Strand guide is density/velocity based (no raw 1/dx gradient);
  `smoke_strands_bend_is_resolution_consistent` compares two guide resolutions (4.38 s).
- **One-slice volumes use Texture3d.** PXUI `9901c1ae` adds explicit volume texture creation.
  The editor and path-tracer tests compare resident one-slice rendering with a host upload. (R16Float /
  Rg16Float landed on vol-rtx, pxui 060eae80; Metal mapping not exercised.)
- **512^3 solver qualification is open.** Dense and refined solver shape checks now allow up to
  1,431,655,765 cells for uint32 packed vec3 addressing, subject to device memory and buffer limits.
  See "Smoke looks pass" below for the previous 2^24 limit.
- Fixed on vol-rtx: solver nodes keep state and output on the device (zero warm readback), and `scene/volume`
  consumes the device grids directly.
- `161dc51a1` traces volumes in the moving-camera preview and resets accumulation on camera changes.
- **Opt-in sparse smoke and ink transport.** Set `:sparse_threshold` on `sop/smoke_solve` or
  `sop/ink_solve`, or edit **Sparse threshold** in the inspector. The default `-1` keeps dense
  stepping. A nonnegative cutoff classifies the previous resident density or dye and velocity on the GPU,
  expands active 8³ tiles by one tile in every direction, and dispatches transport and confinement
  indirectly. Inactive outputs are cleared and pressure remains dense. The initial step is dense.
  The one-tile halo defines where sources contribute on a warm step. Refined ink still uses its
  separate coarse and fine grids.
- On the RTX 2080 Ti (Vulkan), the 256³ smoke fixture took a median 22.213 ms dense and 10.137 ms
  sparse on the GPU, and 27.507 ms dense and 15.128 ms sparse in wall time. The median covers ten
  steps after frames zero and one warmed the pipelines. The sparse run issued three indirect passes
  per measured step. The initial plume and its halo occupy at most 10³ of 32³ tiles.
- Wave 2 adds opt-in three-band spectral tracking and flow-map density detail to the path tracer.
  Raster and path tracing bake flow detail into a device grid at the solver resolution.
  The path tracer can evaluate sub-voxel detail per sample. The flow-map SOP still materializes
  the displacement grid on the host. A colorimetric spectral pipeline for emitters and surfaces
  remains open.
- Fast `sop/volume_from_points` bins resident positions and resident float or vec3 attributes on the
  device. The separate `ink_particles_step` Lisp helper still needs a device gather.
- Sketches `ink_drop` and `plume` were written on vol-rtx.
- **Cases near the 5 s cap (vol-cpu remeasure):** `tier_b_smoke_linear` 2.58 s, `tier_b_ink_linear`
  3.65 s, `smoke_solve_node_matches_direct_steps` 4.69 s, `ink_solve_node_matches_direct_steps`
  match helpers restore sweeps 3; domains=1 fast + full domain matrix under RAYS_SLOW (showcase
  plume/ink still assert domain equality in the edit loop). CPU smoke_solve step regressions:
  12x16x12 ~132 ms, 32^3 ~798 ms (core_exec / RTX cpu_state; no interpreter fallback).
- **Lane worktrees that shared `target/` left stale absolute paths** in build-script and `env!`
  outputs: the pxui link search path pointed at `rays-v4/target`, and `gate` at the `rays-v4`
  workspace. Touching `pxui/crates/public/pxui/build.rs` and `tools/gate/src/main.rs` rebuilt them.
  On WSL with nix SDL, SDL-linked test binaries need `patchelf` (nix loader, forced RPATH) before
  `cargo t` can run them.

### RTX qualification (vol-rtx, 2026-12-10; full record in rays-vol-out/report.md)

Fixed on vol-rtx: `rays render --frame N` now steps stateful solvers N times; smoke confinement is
resolution-consistent (`confinement * dx * (N x omega)`, old values convert as `old / dx`; it overflowed to NaN at
128^3+); warm smoke/ink steps read nothing back (release 256^3 smoke A 76 ms wall / 65 ms GPU, was 955 / 71);
`rays render` steps at bench speed (editor cook budget 4 GiB, MRU region sites, offline renders skip the viewport);
Vulkan ICB re-encoding rebinds its slot. Open:
- **flow_sop CPU-reference cases (vol-cpu):** showcase and solve-node match fixtures cheapened; plume 3.97 s,
  ink_drop 4.28 s (retry), smoke/ink solve-node match 4.69 / 4.15 s on M1 debug.
- **Run caps on Windows:** `flow_sop --lib` and `rays_editor` exceed the 60 s run. `rays_editor` also fails ~20 grouped
  UI/inspector cases (run_ui_frames, run_movers, inspector/spreadsheet/text cases) at base 41e69474a on Windows.
- **Solver host preparation.** `d7fb693ea` reuses fixed-size count cells and skips reading
  counts already known to the host. On M1 the median host gap fell from 67.7 to 48.8 ms for donor and
  from 161.2 to 71.2 ms for limited ink on the animated 192×336×192 fixture. The Windows table below predates device-selected ink transport.
  Windows RTX 2080 Ti measurements, debug-optimized, from frame 4 onward. CPU is mean active cook-thread
  time from the coarse Windows thread clock. Allocation counts and process allocation bytes are medians.

  | Fixture | Cook CPU ms before → after | Thread allocations before → after | Process MiB before → after | Submissions / waits |
  |---|---:|---:|---:|---:|
  | Smoke A 128³ | 9.9 → 9.0 | 47,013 → 46,702 | 5.27 → 5.25 | 2 / 2 |
  | Smoke B 128³ | 21.4 → 16.4 | 69,614 → 68,695 | 10.36 → 10.31 | 2 / 2 |
  | Donor ink 128³ | 8.2 → 10.7 | 33,600 → 33,243 | 4.52 → 4.50 | 3 / 3 |
  | Limited ink 128³ | 14.0 → 9.0 | 35,600 → 35,213 | 5.64 → 5.62 | 3 / 3 |
  | Animated donor ink 192×336×192 | 23.4 → 27.3 | 62,018 → 60,912 | 11.15 → 11.09 | 2 / 2 |
  | Animated limited ink 192×336×192 | 23.4 → 27.3 | 65,228 → 64,071 | 12.87 → 12.81 | 2 / 2 |

  Borrowing uniform bytes and using stack storage for dispatch type checks and fill arguments
  cuts some allocations. The Lisp cook now retains its body across frame changes when the frame
  affects execution only. Explicit context specialization and observed shape projections still
  revalidate. The 128³ benchmarks cover both an explicit zero device obstacle mask and an omitted
  mask with identical submission counts. A constant device fill retains its known extent. For a
  general immutable device mask the first reduction is still synchronous, and later steps reuse its
  result for that grid. A newly produced nonconstant mask still needs device-side selection of the
  masked solver path to avoid the extra submission.

  Obstacle-free 128³ Vulkan warm medians use `Instant` and exclude the instrumented device waits.
  The allocation counter covers Rust allocations on the cook thread. The limited ink profile hit
  the 5 s cap after frame 21. Its after column uses the 18 completed warm samples.

  | Fixture | Host prep ms before → after | Rust allocations before → after | Submissions / waits |
  |---|---:|---:|---:|
  | Smoke A | 8.48 → 2.76 | 46,424 → 3,382 | 1 / 1 |
  | Smoke B | 17.46 → 7.32 | 68,447 → 9,440 | 1 / 1 |
  | Donor ink | 8.28 → 3.30 | 33,413 → 3,570 | 1 / 1 |
  | Limited ink | 9.22 → 3.49 | 35,381 → 3,731 | 1 / 1 |

  Enable `RAYS_BENCH_HOST_PHASES=1` with `RAYS_BENCH=1` for exclusive per-phase samples and
  `RAYS_BENCH_HOST_SITES=1` for per-dispatch allocation attribution. Planned volume captures and
  reusable dispatch scratch bring Smoke A to 1,087 allocations and 2.66 ms of preparation, including
  1.21 ms of command encoding. All 47 dispatches use the binding plan. Set
  `RAYS_BENCH_BINDING_REJECTION=1` to diagnose a plan miss.

  Fixed command replay also needs stable buffer identities. A diagnostic run that kept scratch
  local to each site cut the number of Smoke A dispatches changing output bindings between frames
  from 33 to 3. Those remaining outputs feed the next step. Growing a publication ring when a reader
  pins an output changes which prior buffer feeds the next slot, so a replay needs stable solver
  state separate from publication or recordings keyed by both predecessor and destination.
  Disabling cross-site scratch reuse also raises the 32³ tier-B residency fixture's scratch peak
  from 2,264,920 to 3,575,640 bytes, exceeding its 3,145,728-byte ceiling. A fixed layout must
  assign nonoverlapping scratch lifetimes to shared buffers to preserve that ceiling. Feeding
  one 32³ tier-B dispatch trace into `core_exec::arena_buffers` produced a 2,022,144-byte
  assignment for the 51 traced kernel outputs, before status, counts, publication pins and
  other commands. Two copies of that assignment would cost 4,044,288 bytes. Replay needs to
  distinguish queue-ordered transient scratch from state and publication storage that overlap
  between frames.

  Resident submissions now lease their own status buffers, and scratch retirement
  is gated by queue completion. Nonblocking verdict polling and a detached lazy state journal are
  tested together. The solver still validates before publishing its device grids. Connecting that
  path to deferred verdicts, removing warm allocations, and bringing preparation under 1 ms remain
  open. An experimental deferred publication path reached zero smoke waits in some runs, but it
  overran the solver rollback case cap and allocated GPU buffers on some warm frames. The branch
  retains synchronous solver publication.
- **Warm ink submissions fixed on Metal (`f3dea2a9d`).** The GPU selects the dye substep count from the
  projected-flux extent and enables the passes with indirect arguments. Shared-grid ink went from two
  warm submissions to one, with zero new device buffers from frame 4. Output retention still waits once
  and reads a four-byte schedule verdict. The RTX 2080 Ti Vulkan donor and limited schedule cases
  also pass bit-for-bit parity through forced overflow replay. The standard residency case recorded
  one submission, one wait, and zero new buffers on frames 4–5.

  M1 Metal debug, animated 192×336×192, two runs per mode with frames 3–22 of `solver_grid scene FILE ink 23`.
  Before and after use the same build with and without `RAYS_INK_HOST_TRANSPORT=1`. Times are milliseconds.

  | Transport | GPU median/p90 before | GPU median/p90 after | Wall median/p90 before | Wall median/p90 after |
  |---|---:|---:|---:|---:|
  | Donor | 280.0 / 317.0 | 265.6 / 296.0 | 337.9 / 386.7 | 314.0 / 364.4 |
  | Limited | 377.1 / 427.1 | 354.0 / 403.0 | 440.2 / 552.2 | 416.0 / 503.0 |

  With the original pass layout, comparing caps of 16 and 32 at the same live counts added about 0.26 ms
  GPU per disabled donor substep and 0.31 ms per disabled limited substep, estimated from the median
  differences. Warm encoding now uses the last count plus three, up to 32. The ping-pong schedule copies
  the final buffer once on even counts and publishes it directly on odd counts.

  The animated scene needed 8–14 donor and 11–15 limited substeps. The compact `sketches/ink_drop.rays`
  stayed at 2 for 120 frames. The 256×448×256 refined hero plume reached 28 over 120 frames. The device
  schedule allows 32 substeps. A step that exceeds its adaptive bound rolls back and retries with the host count.
  The donor and limited Metal regressions compare all dye bits for three changing counts and one forced replay.
  The standalone compact sketch verified one submission, one wait, and zero allocations on frames 4–7.
  The capped residency case stalls during Metal device creation in Foundation bundle-directory enumeration
  on the shared M1 build tree. Its assertions were not reached in the capped run.
- **Refined warm ink submissions fixed on Metal (`a0ceceaf8`).** The refined tank has no internal
  solids. Its empty mask keeps the closed-face stencil and removes the host extent reduction over a
  zero-filled mask. The existing device Courant schedule now runs with projection and fine dye
  transport in one warm submission. Both hero scenes allocate zero new device buffers from frame 4.
  The refined residency case compares every dye and density word over seven frames against the GPU
  host-counted loop. It passed with a 2-to-3 substep change and a forced overflow replay, which also
  allocated zero buffers. Case time was 1.07 s on Metal. The capped runner staged the test binary in
  a small directory to avoid Foundation enumeration of the shared build directory.

  M1 Metal debug, frames 4–9 of two 10-frame runs per variant using `solver_grid scene FILE ink 10`.
  Both builds used the adaptive device schedule. Times are milliseconds.

  | Refined scene, fine dye grid | GPU median/p90 before | GPU median/p90 after | Wall median/p90 before | Wall median/p90 after |
  |---|---:|---:|---:|---:|
  | Dark hero, 160×280×160 | 51.88 / 55.53 | 50.28 / 55.07 | 81.27 / 85.72 | 77.96 / 83.27 |
  | White plume, 256×448×256 | 842.16 / 873.70 | 825.04 / 861.78 | 994.02 / 1097.87 | 965.85 / 983.31 |

  The dark hero timing used half the authored dimensions on each axis. The refined parity case also
  passes on RTX 2080 Ti Vulkan. Frames 4 and 5 record one submission and one wait. The forced overflow
  frame records three submissions and three waits with no new buffers. All seven frames match the
  host-counted GPU loop bit for bit. Full-grid Vulkan timings remain open.
- **Resident path-tracer volumes.** `eb017fd37` prepares supported device grids and builds
  their majorants on the GPU. The CLI regression checks the resident route and zero volume readback
  for each of three written solver frames. A separate three-frame case covers host-backed scenes,
  which use CPU preparation.
- **Session accounting:** resident volume grids are charged by the device allocator. On cache
  insertion, the host cook budget includes any materialised float64 planes. The editor cook ceiling is 2 GiB.
  The Vulkan solver budget regression retains a resident grid above the host ceiling and checks
  `E_ARRAY_MEMORY` when a device allocation exceeds its ceiling.
- **Solver lowering is 2.73 s for smoke and 3.36 s for ink**, above the 1.5 s target.
  Measured on Windows with `cargo t -p flow_native --test solver_bench gpu_lowering_profile`
  at `b7607c841` (debug-optimized test profile, 32^3 smoke and 16^3 ink).

  | Phase (seconds) | Smoke | Ink |
  |---|---:|---:|
  | Total | 2.732 | 3.362 |
  | Evaluate (3 calls) | 0.673 | 1.106 |
  | Check functions | 0.526 | 0.758 |
  | Qualification index | 0.242 | 0.450 |
  | Seal terms (source, import, output) | 0.336 | 0.371 |
  | Packed compile | 0.143 | 0.035 |

  The table lists selected phases. The three evaluations cover the authored graph, the solver header
  predicates, and the generated SOP call with explicit parameter and cooked-slot bindings. Header
  validation rounded to zero. Smoke and ink MSL, SPIR-V, and WGSL dumps matched byte for byte before
  and after the checking changes. The merged `gpu_lowering_shader_hash_{smoke,ink}` values include
  the earlier pressure and transport fixes. Substituting the original PTDEV solver files on Metal
  reproduced both original fingerprints.

  **Upgrade path.** A persistent cache for checked lowering inputs needs a sealed-term codec.
  It must rebuild process-local symbols and arena IDs, validate references before use, and rebind
  operator implementations in the loading process. This can skip checking and sealing. The authored
  and generated graph evaluations would still cost about 0.67 s for smoke and 1.07 s for ink combined
  in the instrumented run, so reaching a warm target under 0.2 s also requires reusing their results.
- **Ink centre-line streak at 192×272×192.** `71c17ac0d` removes the red-black phase bias in the
  closed tier-B pressure solve. Isolated projection of the compact seed then had 1.07e-6 reflected speed
  error. The remaining bias came from the MacCormack clamp. On a cell plane it included a neighbour
  on the positive side whose interpolation weight was zero. `71246fb66` excludes these neighbours
  from the unmasked limiter. The four-step regression checks dye and reflected velocity within 1e-5.
  In the 24×34×24 advection probe, reflected speed error fell from 0.0809 to 2.98e-7.
  The compact Metal render at frame 32 shows no visible wake streak at 640×360 and 96 samples.
  Peak reflected density error was 1.69e-5 after one step and 8.05e-6 after four steps. At frame 32 it
  fell from 0.04319 to 7.80e-4. The remaining long-run numerical error and Vulkan qualification are open.
- **GPU parity fail-fast (vol-cpu):** asserts after materialise + host close; forced mismatch exits in <5 s
  (`RAYS_TEST_FORCE_PARITY_FAIL=1`). Parse errors: typed diagnostics + regression in `84035029a`.
- **smoke_strands' strand bend uses the density gradient (scales with 1/dx)**; at 192^3 `spread` needs x dx ratio.
- **Warm solver device allocations** fixed on M1 by `d7fb693ea`. The animated 192×336×192 ink case
  went from 13–15 new buffers per warm frame to 0 from frame 4 onward, including as the substep count changed.
  The smoke and ink residency regressions also enforce zero warm allocations.

## Smoke looks pass (vol-smoke, 2026-12-11; record in rays-vol-out/smoke/smoke-report.md)

- **Dense solvers past 2^24 cells.** Before the guard these grids corrupted silently or crashed:
  ink 256x448x256 rendered half garbage (chevron artifacts), smoke 224x464x224 and 240x464x240 exited -1.
  `a7f961b66` added the `E_GPU_FLOAT_RANGE` guard before either solver read a grid. Earlier
  256x384x256 solver timings measured dispatch on invalid data. The GPU range now uses uint32
  indices and splits large dispatches across X and Y. On M1 Metal, a full step passed at 256³
  and 320³ for smoke and at 256×448×256 for limited ink, with finite output and conserved density
  after sources. Large showcase sequences and 512³ steps remain open.
- **Open-top outlet divergence**: scene-scale mean |div| ~0.077 at the outlet vs the 0.01 bound (the manufactured
  rising-puff test meets it). Looks right; numerically open.
- **Limited ink GPU cost** fixed on M1 in `d7fb693ea`. The donor cap is computed during reconstruction and
  exactly empty stencils skip it. The two unsplit RK2 stages retain transverse coupling, checked by the
  mixed-gradient and native transport parity regressions. Requalify the original 91.4/36.1 ms ratio on Vulkan.
- **Strand look sequences are slow**: 8.6 s per 1080p 64 spp frame (120 frames in 17 min).
- **sketches/ still carry the old look.** The vol-smoke final scenes live in rays-vol-out/smoke/scenes; porting them to
  sketches/plume.rays, ink_drop.rays, smoke_strands.rays needs the fmt fixtures and showcase tests updated with them.
- **Debug-profile ink timings** recorded by `d7fb693ea`. Mac mini M1, Metal, animated 192×336×192 drop,
  three warm-up frames and 20 samples. `solver_grid scene FILE ink 23` records GPU and wall ms, submissions,
  and allocations. The same donor and limited scenes differ only in `:dye_advection`.

  | Transport | Before GPU median/p90 | After GPU median/p90 | Before wall median/p90 | After wall median/p90 |
  |---|---:|---:|---:|---:|
  | Donor | 244.1 / 276.3 | 253.4 / 276.0 | 307.5 / 349.3 | 300.5 / 354.0 |
  | Limited | 561.1 / 787.4 | 336.4 / 405.9 | 734.1 / 1005.8 | 411.1 / 475.9 |

  Limited/donor moved from 2.30× to 1.33× by GPU median (1.47× at p90). The full limited-ink solver
  parity and 256³ pressure cases still hit the 5 s timeout before they report an assertion result. On M1,
  prepacking the 256³ RHS and deferring its graph setup got the pressure case to its cook at 1.71 s, but
  the cook still exceeded the deadline. The 6³ limited parity fixture still timed out when reusing one
  lowered graph for CPU and Metal execution. The focused Metal transport parity case passes, and the
  128³ Metal pressure gate reports mean absolute divergence 0.00334.

## RTX 2080 Ti Vulkan follow-up (vol-rtx2)

- Fixed in PXUI `971dfd1b`, pinned by Rays `2748c5541`: the Vulkan Rust validator accepts
  premultiplied rendering. Before the fix, Vulkan rejected mode 6 and both raster and
  path-traced PNG export failed with an invalid pipeline descriptor. The blend-pixel test and
  path-traced image emission passed after the fix.
- Qualified in `e2f6e9f29`: GPU-authored native triangle strands traced and refit on Vulkan
  after a geometry change. The focused case passed in 1.687 s, including host/device pixel
  parity and zero geometry readback. The standalone smoke-strand cook passed in 4.013 s.
  Ribbon/tube parity and forced procedural instancing passed. The resident editor cook
  parity case and the resident raster display case still time out at 5 s when run alone.
- Qualified in `e2f6e9f29`: open-top projection at 192x512x192 executed 229 GPU dispatches
  with 18,874,368 cells, mean absolute divergence 0.007582671 and top-layer mean
  0.003151832 (both below 0.01). GPU time was 34.657 ms. The 512^3 uint32 index test passed
  in 0.238 s and sampled across 2^24 and at the tail.
- Open: the same pressure fixture at 192x464x192 and physical size [2.6, 6.2833, 2.6]
  produced whole-grid mean absolute divergence 0.073553321 while its outlet layer stayed
  below the bound at 0.003135970. The reason for the resolution sensitivity is unisolated.
  Reproduce by adding that dimension and size to `open_pressure_projection_native` in
  `solver_bench`. The real scene's outlet divergence remains open as well.
- Open: a full 512^3 tier-A smoke probe using `workload("smoke", [512; 3], false)` with
  `RAYS_BENCH=1` and `RAYS_BENCH_PROBE=1` timed out before it reported a completed step.
  The command took 252.9 s including build, and the runner recorded 160.0 s for the
  timed-out process. VRAM fit and finite solver output remain unverified.
- Fixed in `5ff8fdef6`: on Vulkan, automatic mode uses fused tracing for isolated
  native triangle strands. At 1080p and 64 spp, warm fused/wavefront mean times were
  529/757 ms for native strands, 307/754 ms for smoke only, and 1914/949 ms for
  native strands plus smoke. All nine benchmark PNG pairs matched byte for byte.
  Auto-selection and wavefront determinism passed under the existing 5 s case limit.
- Fixed in `e2f6e9f29`: the Windows `run_movers` test clicks the actual accessibility
  button and passed in 0.265 s. Other Windows editor UI, inspector, and allocation
  failures remain open. The unsharded `gpu_editor` and `flow_sop --lib` runs hit the
  60 s cap. PXUI `a40c2fd1`, pinned by Rays `40ace9b12`, adds `cargo t --shard N/M`
  to run the same cases across capped invocations. All 536 Flow SOP library cases were
  reached in three shards. Two shards passed, and the smoke/ink direct-step cases
  exceeded 5 s in the first shard. The editor covered 590 cases with shards 1/4, 3/4,
  4/4, 2/8 and 6/8. The original 2/4 shard timed out at the whole-run cap. All editor
  shards still had individual failures or case timeouts, including inspector gestures,
  viewport rendering and allocation budgets. Full failure output is in the shard logs.
- Fixed in `68bbaeb4b`: regenerated the flow manifest with the shipped
  `sop/material` strand reference. `node_goldens_3` passed after regeneration.
- Three consecutive frames per checked-in sketch (plume 22-24, ink_drop 60-62,
  smoke_strands 30-32) completed at 1080p in raster and at 256 spp path traced.
  The 18 verified JPEG copies, PNGs, per-frame measurements, and NVIDIA telemetry
  are in `D:\rays-vol-out\final\vol-rtx2`.

## RTX odd-grid and Windows follow-up (vol-rtx3)

- Fixed in `785c84add`. Odd Y stops coarsening at 29 layers for 192x464x192, so
  the coarsest grid is 3x29x3. The 192x512x192 control reaches 3x8x3. The fixed
  16-sweep red-black SOR solve underconverged on the longer axis. The new
  budget is max(16, coarsest Ny + 4). Whole-grid divergence fell from
  0.073553321 to 0.007290353, outlet divergence from 0.003135970 to
  0.003103925, and GPU time changed from 31.757 to 32.345 ms. The full case
  passed in 3.044 s, and the 48x116x48 regression passed in 1.20 s with the
  same 3x29x3 coarse shape. All six pressure probes passed.
- The standalone release `solver_grid smoke 512 512 512` reached 10,904 MiB
  device usage and 32.87 GB process private bytes. It spent more than 42
  minutes paging and the machine restarted before a step completed. There is
  no valid per-step timing from that run.
- Windows `origin/dev` at `afe0b4b8c` reproduced the graph picker, nested
  inspector and split-size test failures. They passed on this lane in 0.326,
  0.261 and 0.881 s, respectively, after locating visible controls in
  `509c73b96`, `a49f7cece` and `378f4a7e1`. The assertions are unchanged.
- Windows `origin/dev` also timed out in the smoke direct-step test, and ink
  timed out under contention then passed on retry. `275c46a1f` checks the
  smoke reference and stateful node against the same bit patterns in separate
  cases (4.139 and 2.654 s). Ink passed in 4.838 s. All four showcase checks
  passed, the slowest in 4.262 s. The full Windows `cargo t -p flow_sop --lib`
  run passed all 537 cases, with 65.461 s command wall including the build.
  Windows origin/dev and the lane both reproduced
  the run_ui_frames allocation failure (3,928 scrub allocations per frame
  versus 3,915 for host edits), which remains open. `cf190b7d5` moved the empty
  workspace assertions to their own case and selects the visible camera label.
  The isolated case passed in 0.279 s. The run_values timeout was fixed
  in `8a47a63cd` by splitting the same checks into three cases (1.071, 2.099
  and 2.360 s).
  The Vulkan viewport case passed in 3.434 s on this lane after `41c8ce0af`
  sized the fixture to expose the mode controls. On Windows origin/dev it
  failed during raster setup with an invalid Vulkan pipeline descriptor.
  The strand raster-residency case timed out on Windows origin/dev (5.048 s)
  and before the Vulkan fix (5.094 s). `38a31e80a` computes the strand instance
  matrices on Vulkan. The original zero-readback and pixel-parity case now
  passes in 1.510 s.
- A guarded 512^3 retry initialized the fixture on the device. It reached
  14.53 GB process private memory and 4,784 MiB NVIDIA device usage before
  the guard stopped it at 8.482 s with 0% sampled GPU utilization. No full
  step completed. The 32^3 control produced finite output and expected
  density in 1.914 GPU ms and 204.255 ms step wall, then hit a Windows
  access violation at teardown. The experimental fixture was reverted.
  A follow-up backtrace identified `volume_kernel::resolve` materializing the
  entire seed volume to read a grid. `e8e6cb22a` resolves device handles before
  using the host reader and releases the benchmark's keepalive explicitly.
  The new 8^3 case passed with zero payload readback in 3.946 s. A 32^3 release
  control passed finite/density checks and teardown (3.602 GPU ms, 1,241.219 ms
  step wall, 6,671,216 device bytes). A guarded 512^3 run with validation off
  progressed to 9,945 MiB sampled VRAM usage and 31% utilization but stopped
  at 11.611 s with 17.79 GB private and 6.41 GB working set. Its full-step
  resource requirement and GPU timing remain open. The next retry was canceled
  while another lane held the GPU and available physical RAM was below 3 GiB.
- Rendered all 720 frames for the three checked-in sketches in both raster and
  64-spp path-traced modes. The 1080p PNGs, six verified 30 fps H.264 MP4s,
  and per-frame timings are under `D:\rays-vol-out\final\seq`.

### RTX follow-up (vol-rtx4)

- `5d2b61449` holds the inspector's status text steady during a numeric drag
  and reports the written value on release. The document scrub test fixes its
  edit-phase clock so a cache miss for a new timing label cannot change the gate.
  Five Windows runs measured 3,724 scrub allocations vs. 3,903 host-edit
  allocations per frame. With the fixed clock and original status, the same
  check measured 3,929 vs. 3,903. The allocation bound is unchanged.
- `a32f7eca5` removed a constant-map shortcut allocating a full f64 host array.
  The Windows allocator backtrace caught 1,073,741,824 bytes at 512^3 and
  134,217,728 at 256^3. A second 512^3 backtrace caught the device-to-host state
  read after a device-memory refusal retried the step on the CPU. Memory
  refusal now returns its original diagnostic. The 32^3 smoke fixture bounds
  host allocations during device seeding and checks residency, readback and
  density on cold and warm cooks. A focused literal-map test bounds host
  allocations through device dispatch and extent evaluation.
- **The full 512^3 step remains open.** Before stepping, 4,294,967,296 bytes of
  device-born grids corresponded to 4,836,077,568 process private bytes on this
  driver, with about 0.5 GB working set. The requested allocation pushed the
  device ledger to 11.27 GB against its 10.98 GB budget. The instrumented run
  reached that diagnostic without a Rust allocation of 256 MiB or more. The
  2 GB private-memory target and full-grid warm timing remain unqualified.
  The 256^3 control with the same backtrace probe threshold scaled by grid
  size (64 MiB) completed three steps with no payload readback. Its warm GPU
  times were 37.815 and 34.967 ms, with 76.426 and 73.822 ms step wall.

## Ink hero studies, first pass (vol-ink-hero)

- `sketches/ink_dark.rays` and `sketches/ink_plume.rays` use a 256×448×256 closed tank,
  a textured dye jet, limited transport, and confinement. A 120-frame RTX 2080 Ti Vulkan
  density probe saw distinct folds and rolls by frame 96. Editor cook wall time was 37.5 s
  on frame 0, then 667 ms median and 819 ms p90 over frames 4–119. These cook times exclude
  the diagnostic readback and slice export. At about 2.38 s of simulation, the jet's peak raw
  density gradient was 206 per world unit. The earlier finite-drop study measured 87 per world
  unit at the same age and had fewer overlapping rolls in the mid-plane slice. The peak
  includes the nozzle and uses forward differences where all three neighbors exist.
- The path tracer accepts RGB absorption and a shared scattering coefficient. The scenes use
  blue-channel albedo 0.95 and RGB absorption for the color. Raster uses its three-octave
  shadowed scattering approximation. At this stage the refined node had no limited face-flux
  transport or confinement controls. A two-frame Vulkan probe exported at 2× dye refinement
  with a 64×112×64 fine grid.
- The Vulkan PNG export of traced frames requires PXUI `971dfd1b` or later with the
  premultiplied pipeline fix. The earlier PXUI pin completes tracing and then fails the
  canvas copy with an invalid render pipeline descriptor.
- The 1920×1080, 256 spp dark and white stills trace in 128.2 s and 31.8 s, respectively,
  after cooking and uploading the frame. The white plume has a narrower core and more
  translucent outer sheets than the reference photograph. The 480×270 raster preview
  preserves the major creases, with a darker result than the traced dark still.
- The white plume's 120-frame, 1920×1080 sequence at 64 spp took 643 s wall time.
  Warm editor cook median/p90 was 659/847 ms and trace median/p90 was 3.74/5.47 s.
  The Windows artifact directory `D:/rays-vol-out/hero` has the JPEGs, comparisons,
  iterations, density slices, and per-frame CSVs.

## Ink hero studies, refined dye

- Both hero scenes used 128×224×128 velocity and 256×448×256 dye in this pass on the RTX 2080 Ti.
  The refined limited solver preserves the coarse divergence in the fine cells and
  conserves dye under closed-wall transport. The renderer still read back the density
  for traced frames. The Vulkan full-grid smoke render exported two frames.
- The dark scene uses a steeper density curve and a narrower side light with lower fill.
  The white scene uses a tighter frame and more saturation. On an eight-pixel sampling
  grid, pixels with blue minus red greater than 40 span 89% of the image height in the
  refined white still, up from 82% in the first pass.
- The refined white still traced in 9.9 s at 256 spp. Its 120-frame sequence at 64 spp
  completed in 404 s wall time, with 490 ms median warm cook and 2.05 s median trace.
- The refined dark still traced in 184.0 s at 1024 spp. The comparison shows darker
  creases and less grain. The largest lobes remain rounder and softer than the
  tight sheets in the reference.
- The dark 120-frame sequence at 64 spp took 502 s wall time, with 526 ms median warm cook
  and 2.63 s median trace. Both 1080p sequences, stills, reference comparisons and timing
  CSVs are under `D:/rays-vol-out/hero/round2`.

### RTX 2080 Ti resident solver memory

- `246de30a7` avoids dense solid and face grids when the domain has no
  obstacles. Coarse multigrid levels compute their box boundary weights
  during restriction. The odd-grid regression compares explicit and
  analytic weights for both closed and open-top domains.
- `b9a65fc75` releases dead resident locals and reuses their device
  buffers across dispatched regions. Buffer reuse requires all value
  handles to be released. The 32^3 cold/warm zero host-grid-allocation
  regression also gates peak resident scratch at 3,145,728 bytes and
  measured 2,658,760 bytes.
- The 256^3 RTX three-step run dropped from 3,336,278,040 to
  2,080,556,088 device bytes after the cold step and from 4,007,366,680
  to 2,684,535,864 bytes after the last warm step. All grids were finite
  with density 1.060000. On kyiv-win the before and after per-buffer
  ledgers are in the vol-rtx5-grid256-before and vol-rtx5-grid256-final
  output directories under D:/rays-vol-out.
- Windows qualification still has open test results. The confined-smoke
  Vulkan parity case hit the existing 5 s cap. The flow_ir library suite
  reported 12 failures. The stateful-slice failure independently
  reproduced with the vol-rtx4 executor and the same expected and
  observed values.
- **512^3 remains open.** The committed path reached full-resolution
  pressure correction, then refused an allocation that would have taken
  the ledger to 11.03 GB against the 10.98 GB budget. The driver reported
  4.83 GB of process private memory before stepping and sampled private
  memory reached 11.73 GB. An additional experiment that freed idle
  current-scope buffers advanced through the next red pressure pass.
  The black pass still needed another full-resolution scalar and was
  refused at 11.50 GB requested. The experiment is recorded in
  D:/rays-vol-out/vol-rtx5-grid512-idle. Cold and warm 512^3 timings and
  the private-memory target remain open.

### RTX 2080 Ti pressure allocation follow-up

- `603df7d44` reclaims idle scratch in a stable size and buffer-ID order
  before widening an output allocation under pressure. It waits for the
  queue before destruction and checks live aliases before reclaiming a
  current-scope output. The 32^3 cold/warm resident gate passed in 3.198 s.
- The 512^3 probe completed its first pressure cycle and reached the
  final full-resolution correction in the second cycle. The next
  allocation would have brought the ledger to 11.11 GB against 10.98 GB.
  The step returned a budget diagnostic. Peak sampled private bytes
  were 13.17 GB. The completed step, warm timings, and half-precision
  solver storage with parity coverage remain open. R16F volume textures
  are available to rendering. The solver's resident array bindings still
  use f32 for scalar fields.
- Windows private bytes were 230 MB before the fixtures, 2.40 GB after
  device seed allocation, 4.55 GB after device source allocation, and
  4.78 GB after lowering. The two fixture fills added 4.32 GB private and
  4.29 GB Vulkan allocation. The driver creates those buffers device
  local and initializes them through vkCmdFillBuffer. Lowering added
  221 MB after both fixtures already existed.
- The 256^3 instrumented run measured warm GPU steps from 33.4 to
  158.4 ms with the same 147 dispatches and one wait at every step.
  The per-dispatch GPU times accounted for the increase. Warm pipeline
  compilations stayed at zero. NVIDIA samples showed P0 at 7,000 MHz
  memory in the early warm steps and P5 at 810 MHz in the late slow steps.
  The control without per-buffer logging completed eight steps with
  warm GPU times of 26.8-33.7 ms and final density 1.160000.
- The confined-smoke Vulkan parity case also timed out at the unchanged
  5 s cap on origin/vol-rtx4.

### RTX 2080 Ti binary16 smoke storage

- `b12c2624f`, `33cf5e3db`, and `2277413df` add opt-in
  `:storage :half` for smoke density and temperature. The default is
  f32. Vulkan binary16 buffers use two bytes per scalar and widen on
  reads. The shared buffer pool now caps reuse by the requested capacity
  class for compact buffers. Metal smoke cooks return `E_ARRAY_STORAGE` for `:half`.
- A standalone Vulkan 32^3 run completed three confined multigrid
  steps, with uniform density 1.058594 against the 1.060000 f32
  reference. Its warm GPU times were 3.132 and 3.141 ms, and the
  full invocation took 7.278 s. The two automated cases compare each
  density and temperature cell against the same three-step analytic
  reference, using absolute tolerances of 0.0025 for half and 0.00001
  for f32. Both cases exceeded the 5 s cap on Windows. The automated
  parity gate remains open.
- The guarded 512^3 Tier A run used 40 pressure sweeps and zero
  confinement, with three planned steps and timing-only output. Step 0
  completed in 662.542 ms GPU and 2423.994 ms wall. Its post-step
  allocation was 9,126,811,448 bytes. The highest observed allocation
  sample was 10,737,424,952 bytes. Step 1 requested 11.01 GB against
  the 10.98 GB budget and returned E_ARRAY_MEMORY. The process took
  10.706 s and peaked at 11,941,466,112 sampled private bytes.
  Both fixture scalars had 268,435,456-byte buffers, while the
  retained step scalars showed 536,870,912-byte buffers. Retaining
  binary16 output at this scale and completing warm steps remain
  open. The earlier confined Tier B probe also hit the device budget.
- Benchmark logs and allocation samples are in
  D:/rays-vol-out/vol-rtx7-grid512-pool and
  D:/rays-vol-out/vol-rtx7-grid32-scalars.

### RTX binary16 retention on cold and warm cooks

- 3d79b56ef fixes cold retention. Binary16 conversion now uses the known
  dense length while the producer is still queued. A dynamic producer
  must settle before its count cell is read. In the 512^3 ledger, both
  published scalar buffers fell from 536,870,912 to 268,435,456 bytes.
- The guarded Tier A invocation planned five steps at 40 pressure
  sweeps and zero confinement. Step 0 completed in 798.431 ms GPU and
  3897.148 ms wall. It ended with 9,663,682,360 device bytes. The
  highest observed device allocation sample was 10,468,988,728 bytes
  and peak sampled private bytes were 12,800,221,184. Step 1 requested
  11.01 GB against the 10.98 GB budget while allocating a full-size
  scalar transport buffer. The process exited after 11.737 s.
  Both retained scalar buffers are compact. Warm steps and the
  full-grid finite scan remain open because step 1 did not complete.
  The confined Tier B run was not repeated.
- The two storage parity cases now use 16^3 over two steps, check
  retained format on both frames, and keep the 0.0025 absolute half
  tolerance. Both still hit the 5 s cap on the first run. The fixture
  was calling complete_through even for an already completed epoch,
  which the backend rejects. The revised wait compiles and still
  needs a Vulkan rerun. No caps changed.
- Logs are under D:/rays-vol-out/vol-rtx8-grid512-tier-a and
  D:/rays-vol-out/vol-rtx8-parity16.log.

### RTX 2080 Ti final 512^3 qualification

- `bc4d60f8d` releases previous cook locals, recycles returned holders
  at the cook boundary, and trims idle pool and slot buffers before
  refusing an allocation. The GPU pool regression passed in 0.452 s
  and all five focused resident IR cases passed. The smoke manifest
  golden and default f32 direct-step comparison also passed.
- The guarded Vulkan Tier A run used five planned steps, 40 pressure
  sweeps and zero confinement. Step 0 was 687.461 ms GPU and 3792.458 ms
  wall. Step 1 was 745.952 ms GPU and 1116.128 ms wall. Both ended
  at 9,663,682,360 device bytes. On step 1 the allocator reclaimed
  536,870,912 and 1,610,612,736 bytes of idle scratch in two trims.
  Both retained scalars stayed binary16 at 268,435,456 bytes apiece.
  Scalar transport still produces a 536,870,912-byte f32 working
  buffer before narrowing. The final finite scan and confined run
  did not run.
- Step 2 reclaimed another 536,870,912 bytes and then refused the next
  536,870,912-byte request. Exactly 10,737,424,184 bytes were resident
  and attributed before that request, against a 10,980,319,232-byte
  budget. The request would have reached 11,274,295,096 bytes, a gap
  of 293,975,864. Device owners were flow_gpu.held 8,053,063,680,
  flow_gpu.resident 2,684,355,640, and flow_gpu.slots 4,864 bytes.
  The held total equals the fixed fixtures (3,758,096,384 bytes)
  plus two state records (2,147,483,648 bytes each). Volume cooking
  checkpoints both state maps before the frame advances, so the old
  input can still be retained for rollback after the next input has
  become current. Idle reclamation cannot discard that live holder.
  Peak sampled private bytes were 12,233,105,408. Whole-run wall
  time was 12.423 s.
- The cold command had one submit and one wait, as did the rtx7 cold
  reference. Two rtx8 cold timings with the conversion were about
  2.24 s and 3.90 s wall. The longer cold time varies between runs
  and does not correspond to an additional queue wait. The RTX
  samples moved from P8 at startup through P5 to P0 during this run.
  No persistent conversion-specific cold sync was identified.
- Both 16^3 Vulkan parity cases still reached the unchanged 5 s cap
  on a rerun. Device and fixture setup took 0.21-0.25 s. Workspace
  checking and lowering consumed roughly 4.4-4.5 s before the first
  cook. The tested reduction to just the smoke library did not
  materially cut that cost. The production fixture and its existing
  assertions remain in place. The automated parity gate is open.
- Qualification remains 256^3 and 192x512x192. The current 512^3
  workload requires a 12 GB or larger device class for further
  qualification. Exact loss-of-admission logs and GPU clock samples
  are in D:/rays-vol-out/vol-rtx9-grid512-final.

### Binary16 smoke parity gate

- The edit-loop case bypasses workspace lowering. It runs the
  resident scalar update on an 8^3 grid for two steps in f32 and
  binary16, checks the native two-byte output layout, and compares
  every cell at 0.0025 absolute tolerance. The full workspace
  parity pair is registered only with RAYS_SLOW=1. The RTX case
  passed in 0.362 s under the default cap. The opt-in f32 and
  binary16 workspace cases passed in 6.018 s and 6.393 s.
- The volume transaction's rollback checkpoint retains a second
  full state on the device while advancing the frame. A lazy
  or host-side checkpoint for resident solvers would release about
  1 GB of device pressure at 512^3. The binary16 path still uses
  f32 transport scratch before narrowing.

## Dark ink close-up, shear-driven ribbon

- The dark scene now injects two thin ribbons into a 1.12×1.88×1.08 tank, with opposing
  transverse acceleration across the slit and confinement reduced from 14 to 0.8.
  The portrait and landscape cameras look into the lower folds. One large upper-left
  key provides the illumination, and the density contrast and film saturation isolate
  the steel-blue creases.
- Merged `vol-ptdev` at `eb017fd37` with its published PXUI pin `f6009130`.
  The resident tracer exported frame 0 at 384×672×384 dye. Windows memory pressure
  still stopped the next solver cook. A smaller 352×616×352 trial passed 13 cooks,
  then hit the memory guard later in the simulation. The renderer readback fix
  alone is insufficient to qualify that grid on this machine.
- The final dark scene uses 160×280×160 velocity and 320×560×320 dye. The smaller
  tank brings the dye cell spacing to 3.35–3.50 mm. The high-coverage 1080p crops
  use fused tracing with `RAYS_RENDER_MAX_BATCH=1`. The full-frame wavefront
  scratch exceeded the memory headroom, and fused batches of eight lost the Vulkan
  device. The native resident-volume and one-sample batch regressions passed.
- At frame 122 and 1024 spp, the 1080×1920 portrait traced in 750 s and the
  1920×1080 landscape traced in 687 s. The portrait fills the frame. The landscape
  retains some background along the left edge, and the folds remain softer than
  the reference photograph. The white plume scene stays unchanged.

## Dark ink close-up, viscous rolled sheets

- Two steady offset slit jets feed counter-rotating currents in the existing tank.
  The refined limited solve uses 160×280×160 velocity, 320×560×320 dye,
  kinematic viscosity 0.0015, and zero vorticity confinement. The projected
  smoothstep maps display density from 0.095 to 0.195 on the device while preserving
  the carried dye. The viscosity, graph projection, and scene source checks passed.
- At frame 270, the long-lens portrait separates overlapping opaque sheets. A single
  cool soft key and chromatic albedo give the folds their blue shadows. Widening the
  density transition and reducing extinction suppressed the most visible stair
  bands in the 540×960, 256 spp preview. Its blue foreground luma percentiles 15,
  50 and 95 are `#223247`, `#33547C`, and `#5687B2`. The trace took 226 s.
  The preview and comparison are under `D:/rays-vol-out/hero/round4`.
- The first 1024 spp portrait still showed contour banding on the broad faces.
  The 256 spp camera-shift and detail crops are in `banding-diagnostic.jpg`.
  The transport already samples random free-flight distances and uses ratio
  tracking for shadow transmittance. Applying the cutoff to interpolated dye
  reduced the bands in the detail crop. The final scene uses the sample-time
  density floor and gamma and frames farther from the left slab. The new
  transport regression checks a nonuniform two-cell field against its analytic
  transmittance to distinguish sample-time cutoff from a baked ramp.
- After host memory pressure interrupted both long stills, the offline exporter
  gained optional sample checkpoints. `RAYS_RENDER_CHECKPOINT_EVERY=256` saves
  ungraded film accumulation between chunks of a single still. Rerunning the
  render with the same output, scene, settings and executable resumes from the
  latest completed chunk with the next random stream. The new CLI regression
  compares resumed and uninterrupted output byte for byte.
- Fine voxel checker texture remains on thin edges, particularly at the upper
  right of the approved round 4 landscape. Round 5 uses cubic reconstruction
  with the sample-time remap, as measured below.
- The reference has more and smaller folds at the same framing. A larger dye
  grid or flow-map detail using the new bake are candidates for the next pass.
- At frame 270, the final 1920×1080 landscape and 1080×1920 portrait used
  1024 spp and traced in 79.7 and 68.4 minutes respectively. Both saved the
  three 256-sample checkpoints. The 640×360 sequence has 120 frames at 64 spp
  (220–339), with median output-frame cook and trace times of 975 ms and
  36.9 s. The verified JPEGs, comparisons and timing CSVs are under
  `D:/rays-vol-out/hero/round4`. The approved white plume artifacts are under
  `D:/rays-vol-out/hero/round2`.

## Folded ink cubic reconstruction

- The opt-in `:interpolation "Cubic"` reconstructs the density before the
  cutoff and gamma, with a conservative two-cell majorant halo. On the
  two-cell diagonal slab the cell-frequency edge energy falls from
  0.00257062 to 0.00000975. The analytic transmission check passed at
  extinction 1, 2 and 4.
- The 270x480 portrait preview at frame 270, 96 spp, on the RTX 2080 Ti took
  29.81 ms/spp with linear reconstruction and 83.08 ms/spp with Vulkan
  hardware cubic (2.79x). Software cubic took 96.51 ms/spp on the same
  shot. If cost becomes a priority, consider a per-frame GPU bake of
  cubic-upsampled density into a filterable texture, with a majorant
  that bounds the baked samples.

- At 336x588x336 dye cells, the constant zero seed allocated 1,593,188,352
  Rust heap bytes on each cook through the reference evaluator. Opening a
  residency scope for stateless volume packs also lets procedural seeds and
  sources stay on the device. Changing the hero zero seed to a procedural grid
  removed those recurring allocations. At frame 3, Rust live bytes fell from
  6,926,603,094 to 202,738,261 and private commit after tracer installation
  fell from 15,621,906,432 to 9,137,545,216 bytes. Private commit includes
  driver allocations. The resident buffer ledger reached 7.90 GB at frame 3.
  Tracer creation added 44 MB of private commit. Volume installation added
  534 MB, consistent with the scaled f32 density grid and its R32Float
  texture at about 266 MB each plus the brick tables. The seeded full-grid
  preview stayed above the 5 GiB free-memory floor on kyiv-win.
- The GPU regression checks that a deferred procedural source and both
  refined dye grids stay resident through a cubic path-traced frame, with no
  payload readbacks or materializations. The fixture also bounds private
  footprint growth and Rust heap growth.

- Refined frame 127 exposed bands with a 10.4-11.7 px period on the
  1080x1920 portrait (about 0.0052-0.0058 world units at the target plane).
  Raw density planes contained one- or two-cell sheet boundaries. The
  one-cell binomial prefilter before reconstruction and remap reduced the
  9-13 px band's peak power by at least 87% on each of three matched
  transects. Median width on five matched 10-90% fold transects at 270x480
  was 2.20 px without the prefilter and 2.25 px with it. The hero uses
  `:prefilter 1` with cubic reconstruction. At 540x960, 128 spp and the
  same frame 127, trace cost was 193.61 ms/spp for linear, 378.52 ms/spp
  for hardware cubic, and 412.57 ms/spp for cubic with the prefilter.
  These timings exclude the solver cook and installation.
- The selected frame 112 preview at 270x480 and 128 spp uses 21 staggered
  releases and three initial sheets. It measured 71.60% coverage using
  the blue-channel threshold, 11.32 blurred edge crossings and 2.60 px
  median normal edge width. The reference measures 88.96%, 12.70 and
  2.95 px by the same measures. The rear releases increased coverage
  from 66.14% over the previous preview while keeping the fold edges
  crisp. Coverage and edge count remain below the look targets.
- The final 256 spp frame 112 portrait still has a faint stripe train on
  the upper fold behind the hanging ribbon. On the native crop
  `final-upper-fold-100pct.png` (portrait bounds x=635..886, y=294..566),
  Hann-windowed luma transects after a 12 px Gaussian high-pass peak
  near 16.4 and 17.8 px. Variance in the 14-20 px band is 1.19e-4 and
  8.24e-5 for luma normalized to [0,1] (2.78 and 2.31 code values RMS),
  versus 3.13e-6 (0.45 RMS) on a neighbouring unstriped patch. The
  remaining pattern is wider than the 10-12 px bands reduced by the
  prefilter. Its sampling or transport origin remains open.
- In the final frame 112 portrait, the blue-channel coverage proxy is
  71.27%, the blurred edge score is 10.89, and median normal edge width
  is 2.51 px. At 256 spp, the 1920x1080 landscape traced in 214.65 s
  (0.838 s/spp), and the 1080x1920 portrait in 283.83 s (1.109 s/spp).
  Both completed all seven 32-spp checkpoints on the RTX 2080 Ti.
  The 640x360 sequence covers frames 50-169 at 64 spp, encoded as a
  verified 120-frame H.264 MP4 at 30 fps. Median output-frame cook and
  trace times were 209.28 ms and 7.329 s. The stills, comparisons,
  encoded sequence and timing CSVs are under
  `D:/rays-vol-out/hero/round5`.
- On kyiv-win, one full-grid fused 1080x1920 export at eight samples per
  batch was stopped after free RAM fell from 11.72 GB to 2.85 GB in about
  one second. Renderer working set stayed near 2.15 GB. The one-sample
  retry traced with 6.48 GB dedicated and 1.68 GB shared GPU memory, and
  stayed near 8.8 GB available RAM through startup. A matched 32-spp
  repro at 1080x1920 completed with batch 1. Its tracing counters stayed
  near 7.29 GB dedicated and 1.68 GB shared. Batch 8 completed its first
  dispatch with 7.19 GB dedicated and 0.88 GB shared. Available memory
  later fell from 13.55 GB to 6.72 GB in one poll while renderer private
  commit (8.52 GB), GPU residency and WSL working set (8.34 GB) held
  steady. A compiler was active, so the guard stopped at its 8 GiB
  overlap floor. No new per-process GPU spill was observed during the
  drop. The allocation responsible for the system-wide transient
  remains unowned.

## Windows/Vulkan atlas fixtures

These five failures reproduce on pre-volume `afe0b4b8c` with the atlas cases run separately.

- `source_atlas_fixture_overview` and `source_atlas_fixture_zoom` each read back
  139,376 payload bytes across four warm frames. The expected total is 3,072 bytes.
- `source_atlas_fixture_strata` differs from its golden by more than 4/255 in
  14,165 pixels. The fixture allows less than 0.5% of pixels to differ by that amount.
- `source_netwerk_fixture_overview` and `source_netwerk_fixture_zoom` each
  dispatch four extra regions across the still-camera frames. The expected count is zero.

## Windows/Vulkan inherited hangs

These three `flow_native` cases hang on Windows and exceed the 60 s per-test limit when run alone with `RAYS_SLOW=1`, including the retry. The same hang occurs on the Windows-compilable base `5cd9651c9` (checked 2026-12-13 05:4x, locked run, base and branch both 60 s per attempt), so they are inherited, not introduced by the ink work. Each process blocks with almost no CPU time.

- `int_intermediate_is_exact`
- `loop_integer_array_is_exact`
- `resident_int_map_is_reused`

## Resident solver validation

- ponytail: ink transport steps never replay; they always evaluate (`volume_kernel`: a step that ran ink plans
  is not published). Measured on `a4df667e2` (`RAYS_INK_SUBSTEPS=1`): the 256 bench case needs 45 to 204 substeps
  at its outward rates (`ceil(dt * rate)`, dt 0.04), above the 32-slot device schedule, so the host retries those steps
  with their exact count. Upgrade path: a device-side indirect substep loop with a large slot count, or a multi-dispatch
  chain. Replaying those steps needs that, since a replayed step must not depend on a host-retried count.
- Retracted: an earlier design clamped the substep count to the slot count and called the donor (upwind) transport
  stable under the clamp. It is not: per substep the CFL number stays above 1, and the dye went non-finite (`E_KERNEL`)
  on the 256 case. The exact count with the host retry is the only correct form for these steps.
- The ramp regression (`ink_replay_courant_ramp`, constant source) mismatched at frame 4 before this change; it passes
  now because ink steps evaluate. Its root cause (replayed dye residue 6.8e-22 against 5.2e-36 evaluated) was never found.
- On macOS, `cargo t -p flow_sop` timed out after four minutes. A separate `--list` run was still compiling `rdk_geom` and `flow_ir` under the runner's build subprocess. No test case had started.
- Session close hooks (`mem::session_hooks`): the solver registers `release_scratch` for its host, and the Lisp node registers its per-node evaluator and graph close, both with the session being cooked. Counted in one run: hooks registered and run at each session close, the evaluator closed, the host found and released. The arena is freed at session close.
- Still held after both sessions close: 27 buffers, 6 from the test's fixtures and 21 from the device and reference runs' last state (`kept_value` in `flow_ir`). Clearing the Lisp body cache does not release them. The owner is not identified. The ink test therefore asserts only the arena is freed; the budget and held-count regression is not yet in place.
- `gpu_ink_refined_keeps_state_resident` failed in about 1 of 10 runs with one 24576 B invoke output allocated at a source-transition frame (warm frames 52 and 54). Fix: `recycled_at_most` now waits (serving the owner's requests) for holders that another thread is still reading, then drains, before a miss creates a buffer. 30 consecutive passes after the change.

## Solver scratch ownership (open before merge)

- The solver scratch (`host::release_scratch`: arena, rings, spares, 104 MiB at 128^3) is still released only by an explicit call or at `host::close`. Nothing ties it to the session or node that owns it.
- Attempted: release when the host's last scope ends (`Guard` drop). It fires between frames of an open session (`gpu_smoke_replay_held_payload_bit_exact` loses its replay state), so it is wrong.
- Held outputs after the device session closes: 15 buffers (about 370 KB) stay charged until `host::close`. Their acquisition stacks come from `run::hold` (retain from `flow_ir` `kept_value` in the last cook's state). Ruled out: the solver arena and rings, the slot caches, the node root drop, `flow_eval` thread arenas (`RECENT_ARENAS`, `HELD`, `SPARE`), the scope retirements, `resident_values`. Not yet found: the holder that keeps the last cook's state values alive.
- Needed: an owner hook that a session or node drop reaches (for example a close hook in `sop::session`, registered by the solver's `gpu::Config`), then a regression that held is 0 and the budget returns to the post-fixture baseline after the session closes.

## Inherited test failures

- `flow_native` `source_atlas_fixture_strata`, `source_atlas_fixture_overview`, `source_atlas_fixture_zoom`, `source_netwerk_fixture_overview` and `source_netwerk_fixture_zoom` fail under `RAYS_SLOW=1 RAYS_BENCH=1` (payload readback, warm resident dispatch or golden pixels at `source_atlas.rs:53/57/62`). They fail the same way at the merge base `19da8c305`, so they predate the branch; not investigated on this branch.
- `flow_eval` `test_op::every_operator_shape_and_arithmetic` asserts `op::all().len() == 204`, but the table has 205. The extra entry is `ink/transport_plan`, added by `f3dea2a9d` ("Schedule warm ink transport in one GPU submission") without updating the count. Not edited here: the count should change only with a review that the operator is intended for the sweep. Reproduces alone with `cargo t -p flow_eval every_operator_shape_and_arithmetic`.
- `flow_native` `loop_integer_array_is_exact`, `int_intermediate_is_exact`, `resident_int_map_is_reused` (`source_atlas`), `source_atlas_full_table_budget` and `test_workspace_gpu_service::a_worker_cook_selects_cpu_when_slower_and_reads_back_when_cheaper` fail at the merge base `19da8c305` (dev), run under the GPU lock with `RAYS_BENCH=1 RAYS_SLOW=1`, so they predate this branch. Observed: `loop_integer_array_is_exact` and the two integer resident cases differ from the reference picture; `source_atlas_full_table_budget` reads a wrong integer intermediate (`source_atlas.rs:313`); the worker case counts 6/2/2/2 cost/prepare/run/readback against one dispatch and one readback. Not investigated further on this branch.

## Heavy ink

- Heavy ink (volumetrics): E_VOLUME_SCATTERING requires the same scattering coefficient in every channel, so the renderer only takes grey scattering. Per-channel absorption works, but an inky material cannot get a per-channel albedo, so its blue hue has to come from absorption alone. Chromatic scattering would be the proper renderer fix. ponytail: revisit when the volume path accepts a per-channel scattering vector (trigger: an ink look that needs a saturated steel-blue albedo).

## Path-traced dye: what vol-multidye left (`1af65c9d5`..`b9c47ddae`)

- **ponytail: the dye lookup costs +47% on the trace pass.** Measured on an M1 with Metal at 640x360,
  median of an 8-spp batch, same optics: 44.4 ms with dyes, 30.3 ms with one global colour. With the
  lookup removed the batch drops to 28-34 ms, so the lookup itself costs about 14 ms per 8-spp batch:
  8 trilinear taps of the binary16 RGB table next to the 8 density taps. Storing dye and density together
  as one 4-wide binary16 table did not help (44.0 vs 30.0 ms), because each sample still does about
  32 loads. Upgrade path: sample the dye (and density) from an RGBA16F 3D texture, one hardware trilinear
  fetch per event. That loosens exact CPU/GPU parity to a tolerance (hardware filter weights) and needs
  Metal sampled-texture plumbing (today the sampled density path is Vulkan-only). Upgrade when dyed
  interactive or preview renders need the speed; +47% is accepted for offline hero renders (2026-12-13).

### Vulkan path tracer cubic parity

- Fixed the CPU oracle's density binding for host-backed media using
  Vulkan's sampled cubic density texture. Vulkan drops the redundant
  dense GPU array once the texture exists. The array-based oracle was
  then handed the brick majorants as if they were per-cell density.
  It now reconstructs the uploaded f32 samples from the host volume,
  with the same optional prefilter, without retaining a second GPU copy.
- Both cubic_slab_transmission and prefilter_tilted_sheet reproduced
  E_ARRAY_RANGE on 5cd9651c9 before multi-dye and on 9692e3534.
  Fallback tracing printed no preceding device error. The two
  existing walker/device comparisons now pass with their original
  assertions. The cubic slab uses a 24x24 film for case-cap margin.
- RTX 2080 Ti Vulkan cargo t -p rays_pathtracer results were 84/86
  at 5cd9651c9 (44.894 s), 91/93 at 9692e3534 (59.146 s), and
  93/93 after the fix (43.086 s). The volume wavefront selector passed
  all three runs. The coordinator's Metal baseline was 93/93.
- The private CPU walker needs host-accessible volume tables. Native
  device-resident scene rendering continues to run its own parity case.

## Windows/Vulkan process exit after a GPU case

Fixed: a case that returns or fails while a GPU workspace is still open used to hang or abort at process exit.
The workspace's Vulkan device stayed in the thread's service table and was dropped at thread-local teardown, after
the C++ runtime had destroyed its mutex statics. `rv_device_destroy` then threw `std::system_error` through a Rust
frame (abort 0xC0000409). `release_keepalive` now closes the thread's workspaces first
(`workspace_gpu::close_owned_services`). Regression, validation on, each under 5 s:
`exit_within_cap_after_ws_return`, `_ws_panic`, `_panic_inside_backend`, `_bare_panic`.

Not in this branch: the loop and failed-cook exit children (`child_loop_then_return`, `child_loop_then_panic`,
`child_failed_cook`). They call the integer-range checks, which come with the codegen change; without it they run
past the 5 s cap on Windows.
