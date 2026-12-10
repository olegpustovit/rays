//! `rays doc` entries for the volume helpers in `nodes/volume.rays` (specification/volume.md). They are plain
//! library defns, which the registry does not list, so each one is described here; a test checks every name is a
//! library definition and every example checks.
use flow_check::registry::Entry;
use flow_syntax::context;

const S: &str = "(volume_shape [4 4 4] [0 0 0] [1 1 1])";

/// (name, signature, doc, example); `$S` in an example is a 4x4x4 unit shape.
pub const HELPERS: [(&str, &str, &str, &str); 10] = [
    ("volume_shape", "(volume_shape (resolution : vec3) (origin : vec3) (size : vec3))", "A volume's shape record {:nx :ny :nz :origin :size}; assoc packed grids onto it to make a volume.", "$S"),
    ("grid_count", "(grid_count s)", "The cell count nx * ny * nz of a volume shape.", "(grid_count $S)"),
    ("grid_index", "(grid_index s (i : int) (j : int) (k : int))", "The element of cell (i j k), x fastest, each index clamped into the grid.", "(grid_index $S 1 2 3)"),
    ("grid_cell", "(grid_cell s (g : (array float)) (i : int) (j : int) (k : int))", "A float grid at cell (i j k); reads past the border repeat the border cell.", "(grid_cell $S (array/float 64 0.5) 1 2 3)"),
    ("grid_neighbour", "(grid_neighbour s (g : (array float)) (index : int) (di : int) (dj : int) (dk : int))", "A float grid at the cell (di dj dk) away from element index, clamped at the border: one stencil read.", "(grid_neighbour $S (array/float 64 0.5) 21 1 0 0)"),
    ("grid_position", "(grid_position s (index : int))", "The world-space centre of element index's cell.", "(grid_position $S 21)"),
    ("grid_map", "(grid_map s f)", "Bake a field: f at every cell centre in element order, one map, one kernel.", "(grid_map $S (fn [(p : vec3)] p.x))"),
    ("volume_sample", "(volume_sample s (g : (array float)) (p : vec3))", "Trilinear sample of a float grid at a world position, clamped to the border cells; NaN at a position that is not finite.", "(volume_sample $S (array/float 64 0.5) [0.5 0.5 0.5])"),
    ("volume_sample_vec3", "(volume_sample_vec3 s (g : (array vec3)) (p : vec3))", "Trilinear sample of a vec3 grid such as velocity, clamped to the border cells.", "(volume_sample_vec3 $S (array/vec3 64 [0 1 0]) [0.5 0.5 0.5])"),
    ("volume_gradient", "(volume_gradient s (g : (array float)) (p : vec3))", "The gradient of a float grid at a world position: central differences one cell apart.", "(volume_gradient $S (array/float 64 0.5) [0.5 0.5 0.5])"),
];

pub fn entries() -> Vec<Entry> {
    HELPERS.iter().map(|(name, signature, doc, example)| Entry {
        name: (*name).into(), context: Some(context::value()), signature: (*signature).into(), doc: (*doc).into(),
        example: example.replace("$S", S), hidden: false,
    }).collect()
}
