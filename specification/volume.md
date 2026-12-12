# Volumes

Status: contract for the volumes fleet (`docs/fleet-volume.md`, plan `aptx919zyxps`). V0 owns this file. Section 7
lists what is specified here and not built yet.

## 1. The value

A volume is a box of `nx * ny * nz` cells and a set of named grids that share it.

```text
Payload = Geometry | Image | Kernel | Volume

Volume
  resolution  [nx ny nz]   cells per axis, each >= 1
  origin      vec3         world position of the box's low corner, finite
  size        vec3         world extent of the box, finite and > 0 on every axis
  grids       name -> grid, in insertion order; names are Lisp names ([a-z][a-z0-9_]*), unique
  grid        components (1: float, 3: vec3) and nx * ny * nz * components finite values
```

- **Layout.** Cell `(i j k)` is element `i + nx * (j + ny * k)`: x fastest, then y, then z. A vec3 grid stores
  its three components per element, as a packed vec3 array does.
- **World mapping.** A cell's value sits at its centre. Cell `(i j k)` has centre
  `origin + ([i j k] + 0.5) * size / [nx ny nz]`. The box `[origin, origin + size]` covers the cells' extent, so the
  outer centres sit half a cell inside it.
- **Two forms.** The cooked form is `sop::payload::T::Volume(sop::volume::T)` (Rust, `crates/sop/src/volume.rs`).
  It travels on SOP wires and in caches. The Lisp form is a record that kernels read (section 3). A node that cooks a
  volume converts the record it computed to the payload, and a node that reads a volume input converts it back.
  That bridge is V1's (section 6).

## 2. The payload

`crates/sop/src/volume.rs`:

| Item | Meaning |
|---|---|
| `grid(components, values) -> Result<Grid>` | 1 or 3 components, every value finite, else `E_VOLUME` |
| `create(resolution, origin, size, grids) -> Result<T>` | Validates the box and every grid's name and length (`E_VOLUME`); a cell count past native storage is `E_ARRAY_MEMORY` |
| `resolution`, `origin`, `size`, `grids`, `find(v, name)`, `cells` | Readers. `find` returns `None` for a missing grid |
| `sample(v, name, p) -> Option<f64>` | The CPU reference of `volume_sample` for a float grid, the same operations in the same order |
| `position(v, index)` | A cell centre in world space, as `grid_position` |
| `ramp(resolution)`, `sphere(resolution)` | The fixture volumes (section 5), equal value for value to the Lisp ones |

`sop::payload`: `T::Volume(volume::T)`. `payload::volume(&T)` returns it and every other case returns
`E_PAYLOAD`, and `payload::geometry`, `image` and `kernel` refuse a volume with `E_PAYLOAD`, as images do. A node
that wants geometry and receives a volume therefore fails at its input with `E_PAYLOAD`. `element_count` is the cell
count. `ptr_eq` is physical identity.

**Accounting.** A volume is immutable and shared by `Arc`. Each grid has its own data ID from
`rdk_core::geometry::fresh_data_id` and is one accounting component of `values * 8` bytes. A volume that keeps a grid
from its input (a node that rewrites only `density`) shares the grid's ID, so the session charges it once.

## 3. Lisp sampling

The helpers are plain `defn`s in `crates/flow_sop/nodes/volume.rays`, part of the embedded node library, so every
workspace can call them, the checker types them and `rays doc` lists them (`crates/flow_sop/src/volume_doc.rs`).
They inline into the kernel that calls them, as `noise.rays` inlines into device kernels. Defn names cannot carry a
namespace (`volume/sample` is `E_NAME`), so the plan's `volume/sample` is spelled `volume_sample` and `grid/map`
is `grid_map`.

A volume is a record: `{:nx int :ny int :nz int :origin vec3 :size vec3}`, the *shape*, plus one packed array per
grid: `:density (array float)`, `:velocity (array vec3)`. Every helper takes the shape and the grid separately, so
the volume record itself passes as the shape: `(volume_sample v v.density p)`.

| Helper | Result |
|---|---|
| `(volume_shape resolution origin size)` | The shape record. `resolution` is a vec3 of whole numbers |
| `(grid_count s)` | `nx * ny * nz` |
| `(grid_index s i j k)` | The element of cell `(i j k)`, each index clamped into the grid |
| `(grid_cell s g i j k)` | `g` at cell `(i j k)`, clamped: reads past the border repeat the border cell |
| `(grid_neighbour s g index di dj dk)` | `g` at the cell `(di dj dk)` away from element `index`, clamped. One stencil read |
| `(grid_position s index)` | The world centre of element `index`'s cell |
| `(grid_map s f)` | Macro. `f` at every cell centre in element order: one `map`, one kernel. The result type is `f`'s |
| `(volume_sample s g p)` | Trilinear sample of a float grid at world position `p` |
| `(volume_sample_vec3 s g p)` | The same for a vec3 grid |
| `(volume_gradient s g p)` | Central differences of `volume_sample` one cell apart per axis |

**Sampling.** Per axis, `u = (p - origin) * n / size - 0.5`, clamped to `[0, n - 1]`. The low cell is `floor(u)`,
the high cell `min(low + 1, n - 1)` and the weight `u - low`. The value is `lerp(a, b, w) = a + w * (b - a)` along
x, then y, then z. So:

- At a cell centre the sample is that cell's value. Between centres it is trilinear, so a linear field baked by
  `grid_map` samples back to its analytic value anywhere between the outer centres (to rounding).
- Outside the outer centres the coordinate clamps: the sample is the border value, constant outward (clamp to edge,
  never zero and never wrapping).
- A position that is not finite gives NaN (each component NaN for `volume_sample_vec3`).
- `volume_gradient` is exact for a linear field a cell or more inside the outer centres. Within a cell of the border
  the clamped samples make it smaller, and outside the box it is zero.

## 4. Tiers

| Tier | What | Agreement with the CPU reference |
|---|---|---|
| Exact | CPU evaluation (`:precision "exact"`, `(exact x)`, SOP cooks), binary64 gathers in `volume.rays` | Bit for bit, equal at one and eight domains |
| Approximate, f32 | Fast-precision device kernels running the same `volume.rays` gathers in float32 | `|device - cpu| <= 1e-5 * max(1, max |g|)` per sample |
| Approximate, filtered | Half-float storage, 3D textures with hardware trilinear filtering (V5), fixed-point filter weights | `|device - cpu| <= 4e-3 * max(1, max |g|)` per sample |

Integer solver ranges and stencil addresses stay exact through device kernels. Large dispatches
use two dimensions and reconstruct the linear, x-fastest lane in the shader. Dense smoke and ink,
including refined ink, require three packed words per cell. They refuse grids greater than
floor((2^32 - 1) / 3) cells with `E_GPU_INDEX_RANGE`. Device buffer and memory limits may be lower.
ponytail: the f32 bound above is a target V4 must measure; tighten it to the
measured worst case plus a margin when V4 lands.

Anything that leaves the device for a cache key, an export, a catalog parameter or a state seed needs `(exact x)`
(`E_APPROX_SINK`), as for any packed array. Rasterized volumes (V5) are approximate only.

## 5. Fixtures

`fixtures/volume/volumes.rays` holds the two fixture volumes as `defn`s to splice into a test workspace. Their Rust
twins are `sop::volume::ramp` and `sphere`. A test pins the two equal bit for bit.

| Fixture | Box | Grids |
|---|---|---|
| `(volume_fixture_ramp resolution)` | origin `[-1 -0.5 0.25]`, size `[2 1.5 3]` | `:density` = `(volume_fixture_ramp_field p)` = `2x - y + 0.5z`; `:velocity` = `[1 0.5 -0.25]` |
| `(volume_fixture_sphere resolution)` | origin `[-1 -1 -1]`, size `[2 2 2]` | `:sdf` = distance to the sphere of radius 0.6 at the origin, negative inside; `:density` = 1 inside, 0 outside, a linear edge 0.1 wide |

The regression is `crates/flow_sop/src/lisp_sop/test_volume.rs` (`cargo t -p flow_sop test_volume`) and
`crates/sop/src/volume.rs`'s tests (`cargo t -p sop volume`).

## 6. Node catalog

| Node | Input | Output | Owner |
|---|---|---|---|
| `sop/volume` | field function `(fn [(p : vec3)] ...)`, `:resolution`, bounds | volume | V1 |
| `sop/volume_map` | volume, function of position and grid values | volume | V1 |
| `sop/volume_mix` | two volumes; add, max, min, blend | volume | V1 |
| `sop/volume_resample` | volume, resolution; also crops and pads | volume | V1 |
| `sop/volume_slice` | volume, axis, index | image | V1 |
| `sop/attribute_from_volume` | geometry, volume | geometry | V1 |
| `sop/volume_flow_map` | density volume, solver volume, `:cycle` (seconds) | volume with a vec3 flow map at the density grid resolution | Wave 2 |
| `sop/volume_advect_points` | geometry, volume; RK2 through `velocity` | geometry | V1 |
| `sop/iso_surface` volume input | a grid wrapped as `:field` | mesh | V1 |
| `sop/volume_from_geometry` | closed mesh; ray parity (density) or jump flooding (sdf) | volume | V7 |
| `sop/volume_from_points` | points with attributes; sort by cell, then gather | volume | V7 (device binning V4) |
| `sop/smoke_solve`, `sop/ink_solve` | sources, obstacles; stateful | volume | V3 |
| `sop/ink_solve_refined` | coarse flow and fine dye with separate sources; stateful | volume | V8 |
| `scene/volume` | volume, medium parameters | scene object | V5 (raster), V6 (path tracer) |

`sop/smoke_solve` vorticity confinement adds `confinement * dx * (N x omega)` per unit time, with `omega` the
centre curl, `N` the normalised gradient of `|omega|` (faded to zero where `|omega|` changes by less than 2% of itself
per cell) and `dx` the cell size, so one `confinement` value gives the same look at every resolution. Derivatives at
the box walls are one-sided over one cell. A step writes zero for any non-finite velocity, density or temperature.

With `:open_top true`, the +Y face of each fluid cell at the top enforces a zero-pressure
boundary on the top domain face (`p = 0` half a cell above the top cell centre, weight `2 / hy^2`).
The pressure stencil, residual, prolongation and projected face gradient use the same boundary
at every multigrid level, and the coarsest level solves with red-black SOR.
The other walls and solid cells stay closed. The outlet permits flow in either direction. Density and temperature sample an empty ghost layer on inflow, and the scalar
advection skips its MacCormack correction for round trips crossing that layer.

`:cooling` and `:dissipation` are nonnegative rates per second for temperature and density,
respectively. After transport, the solver multiplies the carried concentration by
`exp(-rate * dt)` before adding the step's source. `:turbulence` scales a deterministic two-band
curl field weighted by local density and animated at the cooked frame times the step duration.
`:turbulence_scale` sets its primary wavelength in world units. The outlet is closed by default,
and the two decay rates and the turbulence amplitude default to zero.

`sop/ink_solve` accepts the same confinement force through `:confinement`, which defaults to zero.
The default donor-cell dye transport and `:dye_advection "limited"` both move dye through shared
face fluxes, conserving each channel in a closed domain. The limited transport reconstructs
each channel with a monotonized-central slope and advances it with SSP RK2. It subdivides the
step until the sum of outgoing Courant numbers is at most 0.95 at every cell. Each outward
reconstruction is also capped by the donor concentration divided by its total outgoing Courant
number, so an Euler stage can move at most the available dye out of a cell.

`sop/ink_solve_refined` uses aligned velocity and dye grids with the same bounds and an
integer refinement of 2 to 4 on each axis. `:dye_advection "limited"` uses the same
conservative face-flux scheme on the fine grid. Each fine face interpolates between the
two coarse faces along its normal, with constant values across the transverse directions
inside each coarse face. This preserves the coarse divergence in every child cell and keeps
the closed walls impermeable. `:confinement` acts on the coarse velocity grid.
`:dye_advection "donor"` uses the same refined face fluxes with first-order
upwind transport. It conserves each dye channel and is more diffusive than the
limited scheme.
The optional `:viscosity` is kinematic viscosity in squared world units per second.
It diffuses the forced coarse velocity before confinement and pressure projection using
eight Jacobi iterations of a backward Euler step with zero diffusive flux at the walls.
Its default of zero skips diffusion, leaving the dye transport unchanged.
With a positive `:density_transition`, the refined solver maps display density through
smoothstep between `:density_threshold` and `:density_threshold + :density_transition`.
The remap runs in the output kernel and leaves the carried dye unchanged. A zero
transition preserves the summed dye density.
For `"limited"` and `"donor"`, a positive `:detail_strength` adds seeded
curl noise to the fine dye face velocities. Its scalar potential is weighted
by the interpolated magnitude of coarse vorticity. `:detail_scale` sets the
noise lattice spacing in fine cells measured along the widest cell axis,
and `:detail_seed` selects the field. This adds a discrete curl with zero
normal velocity at the box walls. The solver includes the detail in its
Courant limit and leaves the coarse pressure and velocity step untouched.
The default strength is zero. The default `:dye_advection "linear"`
retains the semi-Lagrangian transport and mass correction.
`:dye_advection "maccormack"` uses a forward sample and a reverse correction,
clamped to the original donor stencil. It adds no diffusion or post-filtering.
Like other semi-Lagrangian schemes, its dye mass can drift. Use `"limited"`
or `"donor"` when conservative dye mass is required.
A positive `:flow_cycle` attaches displacements from the same coarse velocity step to the fine density output.

Graph projection of these nodes (the volume port type and colour, the slice preview, function zones with a typed
`p` rail, inspector rows listing grids, resolution, bounds, value range and memory) is V2's.

For a reusable density ramp on a cooked grid, pass a scalar function to `sop/volume_map`. This example
maps densities below 0.1 to zero and those above 0.3 to one, with a cubic transition between them.

```lisp
(sop/volume_map volume
  :grid "density"
  :function (fn [(p : vec3) (density : float)]
    (let* [u (min 1.0 (max 0.0 (/ (- density 0.1) 0.2)))]
      (* (* u u) (- 3.0 (* 2.0 u))))))
```

For appearance alone, `scene/volume` applies `density_scale`, then `density_floor` and
`density_gamma` at sample time. This keeps the solver's carried dye and density intact.

`scene/volume :interpolation "Cubic"` reconstructs path-traced density with a
positive cubic B-spline before the density floor and gamma. It smooths cell-scale
edges and can soften features narrower than two cells. The default `"Linear"`
retains trilinear density sampling. Cubic uses a two-cell halo on the brick
majorants to cover every spline tap. Flow detail still applies after density
reconstruction and uses the per-sample flow path with cubic. The raster preview
and temperature samples retain linear reconstruction.

Set `:prefilter 1` to apply a positive one-cell binomial filter along each
axis when the path tracer installs the density grid. The default `:prefilter 0`
preserves the original cells. The filter suppresses near-cell-period bands
where a steep remap sharpens a thin oblique sheet, at the cost of smoothing
some fine detail. It leaves the simulation, raster preview and temperature
untouched. The brick majorants include one additional cell around their
linear or cubic support. Prefiltering precedes per-sample flow modulation.

On Vulkan, cubic groups the positive spline weights into eight trilinear
samples of an R32Float volume texture. The texture and majorants come from the
same scaled density. The storage-buffer spline remains available when the
texture path is unavailable or `RAYS_PT_VOLUME_TEXTURE=0` is set. On an RTX 2080 Ti,
the 270x480 folded-ink preview at 96 spp took 29.81 ms/spp with linear
reconstruction and 83.08 ms/spp with Vulkan cubic (2.79x). If cubic cost
becomes a priority, consider baking cubic-upsampled density into a
filterable texture on the GPU each frame and sampling that texture
trilinearly. The majorants would also need to bound the baked texture.

The path tracer's optional `:spectral true` treats absorption and scattering as smooth,
nonnegative spectra across three 80 nm bands from 420 to 660 nm. One uniformly drawn
hero wavelength sets the sample locations in all three bands for the whole path.
Spectral MIS balances the bands' scattering proposals at each candidate event, and
box-filter band averages resolve to linear RGB. Lights, surfaces and emission supply
band-constant RGB. Neutral coefficients use the RGB tracker. Spectral tracking supports
chromatic scattering. RGB remains the default.

`sop/volume_flow_map` samples the second volume's velocity at density-grid centres and stores
cycle displacements in `flow_map`. `:flow_strength` enables a bounded density modulation
at `:flow_frequency` radians per local unit. The fractional part of `:flow_phase` advances
two backtraced coordinates whose resets are half a cycle apart. Each coordinate has zero
blend weight when it resets, and the phase can be driven by the timeline. Stationary
velocity preserves the original density.

Raster and path tracing bake the remapped extinction density on the device at the density
grid resolution. Both renderers interpolate that grid throughout the frame. The bake
leaves the solver grids and emission heat unchanged. `:flow_per_sample true` evaluates
flow detail at path-traced ray samples and preserves frequencies finer than the baked
grid can resolve. Raster always uses the baked grid.

## 7. Not built yet

- Device-side repacking of solver state into half-float grids and qualification of a
  512³ refined dye grid on the RTX 2080 Ti.
- Sparse smoke and ink transport dispatch and device binning for the V8 Lisp particle step.
- Spectral volume scattering and flow maps. See `OPEN_ISSUES.md` for current status.
