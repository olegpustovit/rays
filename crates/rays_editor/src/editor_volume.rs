//! One selected volume preview per graph pane; its image is shared with the inspector.
//! ponytail: keep a single preview until side-by-side inspection warrants a bounded visible-card cache.
use std::cell::RefCell;
use std::rc::Rc;

use flow_check::workspace::Path;
use flow_graph::{probe::Summary, projection as p};
use flow_syntax::{
    symbol::Symbol,
    value::{Record, Value},
};
use pxui::{Paint, Rect, Ui};
use rays::image;
use sop::volume;

use crate::{
    cook::SourceValue,
    editor_inspect,
    editor_model::{ModelView, pane_laid, pane_view},
};

#[derive(Clone)]
enum Input {
    Cooked(volume::T),
    Record(Record),
}

impl Input {
    fn same(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Cooked(a), Self::Cooked(b)) => volume::ptr_eq(a, b),
            (Self::Record(a), Self::Record(b)) => a
                .field_at(0)
                .zip(b.field_at(0))
                .is_some_and(|(a, b)| std::ptr::eq(a, b)),
            _ => false,
        }
    }
}

struct Grid<'a> {
    name: &'a str,
    width: usize,
    values: &'a [f64],
}

struct Data<'a> {
    resolution: [usize; 3],
    origin: [f64; 3],
    size: [f64; 3],
    grids: Vec<Grid<'a>>,
}

impl<'a> Data<'a> {
    fn new(input: &'a Input) -> Option<Self> {
        let resolution;
        let origin;
        let size;
        let grids: Vec<_>;
        match input {
            Input::Cooked(v) => {
                resolution = volume::resolution(v);
                origin = volume::origin(v);
                size = volume::size(v);
                grids = volume::grids(v)
                    .iter()
                    .map(|(name, g)| Grid {
                        name,
                        width: g.components,
                        values: &g.values,
                    })
                    .collect();
            }
            Input::Record(v) => {
                let int = |key| match v.get_str(key)? {
                    Value::Int(n) => Some(*n),
                    _ => None,
                };
                let vec = |key| match v.get_str(key)? {
                    Value::Vec3(x, y, z) => Some([*x, *y, *z]),
                    _ => None,
                };
                resolution = [int("nx")?, int("ny")?, int("nz")?];
                origin = vec("origin")?;
                size = vec("size")?;
                let cells = volume::cell_count(resolution).ok()?;
                if !origin.iter().all(|n| n.is_finite())
                    || !size.iter().all(|n| n.is_finite() && *n > 0.0)
                {
                    return None;
                }
                grids = v
                    .iter()
                    .filter(|(k, _)| !matches!(k.as_str(), "nx" | "ny" | "nz" | "origin" | "size"))
                    .map(|(k, value)| {
                        let Value::Floats(width @ (1 | 3), values) = value else {
                            return None;
                        };
                        let width = *width as usize;
                        (values.len() == cells * width).then(|| Grid {
                            name: k.as_str(),
                            width,
                            values,
                        })
                    })
                    .collect::<Option<_>>()?;
            }
        }
        Some(Self {
            resolution: resolution.map(|n| n as usize),
            origin,
            size,
            grids,
        })
    }

    fn slice_grid(&self) -> Option<usize> {
        self.grids
            .iter()
            .position(|g| g.name == "density")
            .or_else(|| self.grids.iter().position(|g| g.name == "sdf"))
            .or_else(|| (!self.grids.is_empty()).then_some(0))
    }
}

fn ranges(g: &Grid<'_>) -> [[f64; 2]; 3] {
    let mut bounds = [[f64::INFINITY, f64::NEG_INFINITY]; 3];
    for cell in g.values.chunks_exact(g.width) {
        for (pair, &v) in bounds.iter_mut().zip(cell) {
            if v.is_finite() {
                *pair = [pair[0].min(v), pair[1].max(v)];
            }
        }
    }
    bounds
}

fn pixels(
    data: &Data<'_>,
    grid: usize,
    range: [[f64; 2]; 3],
    axis: usize,
    index: usize,
) -> (usize, usize, Vec<u8>) {
    let g = &data.grids[grid];
    let (u, v) = [(1, 2), (0, 2), (0, 1)][axis];
    let dims = data.resolution;
    // ponytail: bounded nearest-neighbour thumbnails; use filtered downsampling if sparsely occupied volumes alias.
    let stride = dims[u].max(dims[v]).div_ceil(192);
    let (w, h) = (dims[u].div_ceil(stride), dims[v].div_ceil(stride));
    let mut rgba = Vec::with_capacity(w * h * 4);
    let mut cell = [0; 3];
    cell[axis] = index;
    for y in (0..dims[v]).step_by(stride) {
        cell[v] = y;
        for x in (0..dims[u]).step_by(stride) {
            cell[u] = x;
            let [i, j, k] = cell;
            let n = g.width * (i + dims[0] * (j + dims[1] * k));
            for channel in 0..3 {
                let c = channel % g.width;
                let [lo, hi] = range[c];
                let value = g.values[n + c];
                // Scale before subtracting so a finite grid spanning both signs cannot overflow.
                let scale = lo.abs().max(hi.abs());
                let gray = if !value.is_finite() {
                    0.0
                } else if lo == hi {
                    value.clamp(0.0, 1.0)
                } else {
                    (value / scale - lo / scale) / (hi / scale - lo / scale)
                };
                rgba.push((gray.clamp(0.0, 1.0) * 255.0).round() as u8);
            }
            rgba.push(255);
        }
    }
    (w, h, rgba)
}

#[derive(Default)]
pub(crate) struct Preview {
    input: Option<Input>,
    path: Path,
    pub(crate) revision: u64,
    resolution: [usize; 3],
    rows: Vec<(String, String)>,
    ranges: Vec<[[f64; 2]; 3]>,
    axis: usize,
    index: usize,
    image: Option<(usize, usize, image::Image)>,
    pub(crate) card: Option<Rc<rays_graph::scope_state::VolumeCard>>,
}

impl Preview {
    fn clear(&mut self) {
        if self.input.is_some() {
            *self = Self {
                revision: self.revision.wrapping_add(1),
                ..Self::default()
            };
        }
    }

    fn prepare(&mut self, path: &[Symbol], input: Input) {
        let same_path = self.path == path;
        if !(same_path && self.input.as_ref().is_some_and(|old| old.same(&input))) {
            let Some(data) = Data::new(&input) else {
                self.clear();
                return;
            };
            let vec3 = |a: [f64; 3]| {
                format!(
                    "[{}, {}, {}]",
                    param::float_text(a[0]),
                    param::float_text(a[1]),
                    param::float_text(a[2])
                )
            };
            let hi = std::array::from_fn(|i| data.origin[i] + data.size[i]);
            let [x, y, z] = data.resolution;
            let bytes: usize = data
                .grids
                .iter()
                .map(|g| std::mem::size_of_val(g.values))
                .sum();
            self.rows = vec![
                ("Resolution".into(), format!("{x} × {y} × {z}")),
                ("Bounds min".into(), vec3(data.origin)),
                ("Bounds max".into(), vec3(hi)),
                ("Grid memory".into(), format!("{bytes} B")),
            ];
            if let Some(grid) = data.slice_grid() {
                self.rows
                    .push(("Slice grid".into(), data.grids[grid].name.into()));
            }
            self.ranges = data.grids.iter().map(ranges).collect();
            for (g, range) in data.grids.iter().zip(&self.ranges) {
                let values = range[..g.width]
                    .iter()
                    .map(|&[lo, hi]| {
                        if lo.is_finite() {
                            format!("{} … {}", param::float_text(lo), param::float_text(hi))
                        } else {
                            "no finite values".into()
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(" / ");
                self.rows.push((
                    g.name.into(),
                    format!("{} · {values}", if g.width == 1 { "float" } else { "vec3" }),
                ));
            }
            self.resolution = data.resolution;
            if !same_path {
                self.axis = 2;
                self.index = z / 2;
                self.path = path.to_vec();
            }
            self.index = self.index.min(self.resolution[self.axis] - 1);
            self.revision = self.revision.wrapping_add(1);
            self.input = Some(input);
            self.image = None;
            self.card = None;
        }
        if self.image.is_none() {
            let data = Data::new(self.input.as_ref().unwrap()).expect("validated volume");
            if let Some(grid) = data.slice_grid() {
                let (w, h, rgba) = pixels(&data, grid, self.ranges[grid], self.axis, self.index);
                if let Ok(im) = image::upload_rgba(None, w as i64, h as i64, &rgba) {
                    self.image = Some((w, h, im));
                }
            }
        }
        if self.card.is_none()
            && let Some((w, h, image)) = &self.image
            && let Some(texture) = rays_shell::host::image(image)
        {
            let (w, h) = (*w as f32, *h as f32);
            self.revision = self.revision.wrapping_add(1);
            self.card = Some(Rc::new(rays_graph::scope_state::VolumeCard {
                path: self.path.clone(),
                paint: Box::new(move |paint, rect| paint_image(paint, rect, w, h, &texture)),
            }));
        }
    }
}

fn input(value: &ModelView<'_>, path: &[Symbol]) -> Option<Input> {
    let pane = pane_view(value);
    let placed = &pane.geo.items[*pane.geo.slot.get(path)?].0;
    let p::Item::Item(n) = &placed.item else {
        return None;
    };
    if !p::is_volume(&n.ty) {
        return None;
    }
    let laid = pane_laid(value)?;
    let records = laid.records.as_ref()?;
    let probes = editor_inspect::probes_of(value, &pane_view(value).chains, path);
    let id = records.borrow().plan_node(Some(&n.ty), path, &probes);
    if let Some(id) = id {
        let node = *value.doc.workspace.lowered.compiled.get(&id)?;
        let owner = editor_inspect::node_owner(value, node)?;
        value
            .cook
            .sources
            .iter()
            .find_map(|(key, data)| match data {
                SourceValue::Volume(v) if *key == (owner, node) => Some(Input::Cooked(v.clone())),
                _ => None,
            })
    } else {
        match records.borrow_mut().at(path, &probes)? {
            Summary::Value(Value::Record(record)) => Some(Input::Record(record)),
            _ => None,
        }
    }
}

/// Resolve before frame construction, like the image preview. No cache allocation on a non-volume pane.
pub(crate) fn prepare(value: &ModelView<'_>) {
    if let [path] = rays_graph::scope_state::selected(pane_view(value))
        && let Some(input) = input(value, path)
    {
        value
            .pane
            .volume_preview
            .get_or_init(|| Rc::new(RefCell::new(Preview::default())))
            .borrow_mut()
            .prepare(path, input);
    } else if let Some(preview) = value.pane.volume_preview.get() {
        preview.borrow_mut().clear();
    }
}

pub(crate) fn paint_image(paint: &mut Paint, rect: Rect, w: f32, h: f32, texture: &pxui::Image) {
    let scale = (rect.w / w).min(rect.h / h);
    let _ = paint.image(
        Rect::new(rect.x, rect.y, w * scale, h * scale),
        texture,
        &pxui::ImageStyle::DEFAULT,
    );
}

pub(crate) fn inspect(value: &ModelView<'_>, ui: &mut Ui, width: f32, path: &[Symbol]) {
    let Some(preview) = value.pane.volume_preview.get() else {
        return;
    };
    let mut p = preview.borrow_mut();
    if p.path != path {
        return;
    }
    for (i, (label, text)) in p.rows.iter().enumerate() {
        pxui::ext::inspector_readout(ui, Some(width), &format!("volume-readout-{i}"), label, text);
    }
    if p.ranges.is_empty() {
        return;
    }
    let axis = ui
        .dropdown(
            "volume-axis",
            "Slice axis",
            &[
                pxui::Segment::new("X"),
                pxui::Segment::new("Y"),
                pxui::Segment::new("Z"),
            ],
            Some(p.axis),
            &pxui::Dropdown::DEFAULT,
        )
        .chosen
        .unwrap_or(p.axis);
    let max = p.resolution[axis] - 1;
    let index = if axis == p.axis {
        p.index
    } else {
        p.resolution[axis] / 2
    };
    let mut step = index;
    let (row, x, y, w) =
        pxui::ext::inspector_row(ui, Some(width), None, "volume-index", "Slice index");
    ui.within(&row, &mut |ui| {
        if let Some(text) = rays_graph::scope_frame::num_field(
            ui,
            (x.into(), y.into()),
            w.into(),
            20.0,
            None,
            Some(param::number::Kind::Int),
            None,
            false,
            "Slice index",
            &index.to_string(),
            None,
        ) {
            step = text
                .parse::<i64>()
                .map_or(index, |n| n.clamp(0, max as i64) as usize);
        }
    });
    if let Some((w, h, _)) = &p.image
        && let Some(card) = p.card.clone()
    {
        let height = 160.0f32.min(width * *h as f32 / *w as f32);
        let bx = ui.node(
            "volume-thumbnail",
            pxui::Node::DEFAULT
                .w(pxui::ui::Size::Px(width))
                .h(pxui::ui::Size::Px(height)),
        );
        ui.canvas(&bx, move |paint, rect| (card.paint)(paint, rect));
    } else if !rays_shell::host::ready() {
        ui.request_frame();
    }
    if p.axis != axis || p.index != step {
        (p.axis, p.index) = (axis, step);
        (p.image, p.card) = (None, None);
        p.revision = p.revision.wrapping_add(1);
        ui.request_frame();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn volume_slice_uses_axis_and_x_fastest_cells() {
        let input = Input::Cooked(volume::ramp([2, 3, 4]).unwrap());
        let data = Data::new(&input).unwrap();
        let grid = data.slice_grid().unwrap();
        let range = ranges(&data.grids[grid]);
        assert_eq!(data.grids[grid].name, "density");
        assert_eq!(range[0], [-1.4375, 2.6875]);
        for (axis, size) in [(0, (3, 4)), (1, (2, 4)), (2, (2, 3))] {
            let (w, h, lo) = pixels(&data, grid, range, axis, 0);
            let (_, _, hi) = pixels(&data, grid, range, axis, data.resolution[axis] - 1);
            assert_eq!((w, h), size);
            assert_eq!(lo.len(), 4 * w * h);
            assert_ne!(lo, hi);
            assert_eq!(
                lo[0].cmp(&hi[0]),
                if axis == 1 {
                    std::cmp::Ordering::Greater
                } else {
                    std::cmp::Ordering::Less
                }
            );
        }
        let sphere = Input::Cooked(volume::sphere([1, 1, 1]).unwrap());
        let sphere = Data::new(&sphere).unwrap();
        let grid = sphere.slice_grid().unwrap();
        assert_eq!(
            pixels(&sphere, grid, ranges(&sphere.grids[grid]), 2, 0),
            (1, 1, vec![255; 4])
        );
    }
}
