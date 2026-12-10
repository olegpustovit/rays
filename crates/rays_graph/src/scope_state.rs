// the graph pane's immutable view state, layout and culling
// queries. The pane draws one `Projection::Scope` with its zones, rails, iteration selectors, chips and
// output rows on the shared PXUI handle and returns typed requests; it never edits.
use flow_syntax::symbol::Symbol;
use crate::scope_wires::{self as w, Geo, Wire};
use flow_check::workspace::Path;
use flow_graph::edit_tree::ArgKey;
use flow_graph::flow_edit as e;
use flow_graph::probe::{self, Probe};
use flow_graph::projection as p;
use flow_graph::projection::{Item, Level, Placed};
use flow_syntax::syntax::{Node as SNode, Syntax};
use flow_syntax::ty::Ty;
use pxui::theme::{self, Tokens as Theme};
use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap};
use std::rc::Rc;

pub type S = Syntax;

/// A set of paths in order that keeps its storage: a path taken out keeps its buffer past the end
/// for the next one put in, so a selection that changes on a press allocates nothing once warm.
#[derive(Default, Debug)]
pub struct PathSet {
    v: Vec<Path>,
    n: usize,
}

impl PathSet {
    pub fn new() -> PathSet {
        PathSet::default()
    }
    pub fn len(&self) -> usize {
        self.n
    }
    pub fn is_empty(&self) -> bool {
        self.n == 0
    }
    pub fn as_slice(&self) -> &[Path] {
        &self.v[..self.n]
    }
    pub fn iter(&self) -> std::slice::Iter<'_, Path> {
        self.as_slice().iter()
    }
    fn find(&self, p: &[Symbol]) -> Result<usize, usize> {
        self.as_slice().binary_search_by(|q| q.as_slice().cmp(p))
    }
    pub fn contains(&self, p: &[Symbol]) -> bool {
        self.find(p).is_ok()
    }
    pub fn clear(&mut self) {
        self.n = 0;
    }
    /// `false` when it was there
    pub fn insert(&mut self, p: &[Symbol]) -> bool {
        let Err(k) = self.find(p) else { return false };
        if self.n == self.v.len() {
            self.v.push(p.to_vec());
        } else {
            let spare = &mut self.v[self.n];
            spare.clear();
            spare.extend_from_slice(p);
        }
        self.v[k..=self.n].rotate_right(1);
        self.n += 1;
        true
    }
    /// `false` when it was not there
    pub fn remove(&mut self, p: &[Symbol]) -> bool {
        let Ok(k) = self.find(p) else { return false };
        self.v[k..self.n].rotate_left(1);
        self.n -= 1;
        true
    }
    /// Holds what `other` holds (in the buffers it has).
    pub fn assign(&mut self, other: &PathSet) {
        self.clear();
        for p in other.iter() {
            self.insert(p);
        }
    }
    /// Keeps the paths `keep` says to.
    pub fn retain(&mut self, keep: &mut dyn FnMut(&Path) -> bool) {
        let mut k = 0;
        while k < self.n {
            if keep(&self.v[k]) {
                k += 1;
            } else {
                self.v[k..self.n].rotate_left(1);
                self.n -= 1;
            }
        }
    }
}

impl Clone for PathSet {
    fn clone(&self) -> PathSet {
        PathSet { v: self.as_slice().to_vec(), n: self.n }
    }
}

impl PartialEq for PathSet {
    fn eq(&self, other: &PathSet) -> bool {
        self.as_slice() == other.as_slice()
    }
}

impl PathSet {
    pub fn of(paths: &[Path]) -> PathSet {
        let mut s = PathSet::new();
        for p in paths {
            s.insert(p);
        }
        s
    }
}
pub type Frame3 = (String, (f64, f64), (f64, f64));

#[derive(Clone, Debug, PartialEq)]
pub enum Change {
    SyntaxEdit(e::Op),
    /// a click on a layout of an editor graph's switch: the host makes it the active one
    LayoutActive { graph: String, index: i64 },
    ProbeSet { zone: Path, index: i64 },
    ZoneCollapsed { zone: Path, collapsed: bool },
    /// the pane's selection changed: `selected` reads it
    Selected,
    Moved(Vec<(Path, f64, f64)>),
    /// nodes opened or pointed: their new level (`None`: back to the default, `Card`) and whether it is pinned
    LevelSet(Vec<(Path, Option<Level>, bool)>),
    /// the host puts these bindings' text on the clipboard
    CopyRequested(Vec<Path>),
    /// the host adds the clipboard's bindings here
    PasteRequested,
    /// a right-click on empty canvas: the host opens its add menu there
    MenuRequested(f64, f64),
    OpenImport(String),
    /// the host opens the make-macro dialog over these nodes
    MacroRequested(Vec<Path>),
    /// the host types the outside names and writes the `defn`
    DefnRequested(Vec<Path>),
    /// the frames of one scope after a gesture (create, resize, retitle, delete)
    FramesSet { scope: Path, frames: Vec<Frame3> },
    DisplaySet(Path),
    Activated(Path),
    DropOver { path: Path, kind: String, value: String },
    Dropped { path: Path, kind: String, value: String },
    Notice(String),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Direction {
    Left,
    Down,
    Up,
    Right,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Command {
    Delete,
    FoldInto,
    Unfold,
    /// every call written in a row of the selected card becomes its own card
    UnfoldAll,
    Hoist,
    Bypass,
    WrapRepeat,
    WrapIterate,
    WrapIf,
    WrapMap,
    WrapFilter,
    InlineFn,
    AddArm,
    DeleteArm,
    MakeFn,
    MakeMacro,
    MakeDefn,
    Collapse,
    ProbeStep(i64),
    FrameAll,
    Tidy,
    ToggleTags,
    Walk(Direction),
    /// rename the selected node, or edit the default of a selected graph input
    EditName,
    ItemUp,
    /// move the hovered list item
    ItemDown,
    /// a titled frame around the selected nodes
    MakeFrame,
    Duplicate,
    Display,
    Copy,
    Cut,
    Paste,
    /// `f`: pan and zoom to the selected nodes (all, with none selected)
    FrameSelection,
    /// `o`: the selection one level more detailed, pinned
    OpenLevel,
    /// `p`: the selection to points, or back to its previous level
    PointLevel,
    /// every node to card
    OpenAll,
    /// every node to a point, or every node back
    PointAll,
    /// letter hints; a letter connects the selected node's output
    ShowHints,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Stats {
    pub nodes: i64,
    pub zones: i64,
    pub rows: i64,
    pub drawn_items: i64,
    pub drawn_zones: i64,
}

/// `lift`: the inputs an Alt-drag picked the wire up from; letting go takes it off them.
#[derive(Clone, Debug, PartialEq)]
pub struct Wiring {
    pub src: String,
    pub ty: Option<Ty>,
    pub iter: bool,
    pub from: (f64, f64),
    pub lift: Vec<(Path, ArgKey)>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Drag {
    /// the cards' views move, those inside a zone it carries with them (the cards it carries are the
    /// pane's `moving`)
    Moving { dx: f64, dy: f64, moved: bool, narrow: bool },
    Wiring(Wiring),
    /// from the canvas press point to the pointer, screen space
    /// (what it adds to is the pane's `marquee_base`)
    Marquee {},
    /// a frame's corner
    Sizing { scope: Path, index: i64, dw: f64, dh: f64 },
    /// a frame by its title, with the nodes inside it (the pane's `moving`): their views move
    Carrying { scope: Path, index: i64, dx: f64, dy: f64 },
}

/// The text field open over the pane: a node's name, a graph input's default, a frame's title.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Editing {
    Name(Path),
    Default(Path),
    Title(Path, i64),
    /// the name of a new output, over the `+ output` row of a `values`
    Output(Path),
}

pub type Fr = Frame3;

/// Letter hints (flow.md 7.5).
#[derive(Clone, Debug, PartialEq)]
pub struct HintTarget {
    pub label: String,
    pub node: Path,
    pub key: Option<ArgKey>,
    pub pos: (f64, f64),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Hinting {
    pub src: String,
    pub src_ty: Ty,
    pub typed: String,
    pub targets: Vec<HintTarget>,
    pub stage: Option<Path>,
    pub armed: bool,
}

/// What the host keeps of each node by path: its saved layout (position, level, pinned rows, folds,
/// frames), the iteration each zone shows, and the imported files that define graphs. The pane only
/// asks; a host that keeps none of it uses `Nothing`.
pub trait Saved {
    /// Stable identity of the immutable layout held by this owner. A host may opt out.
    fn layout_identity(&self) -> Option<*const ()> {
        None
    }

    fn at(&self, _path: &[Symbol]) -> Option<(f64, f64)> {
        None
    }
    /// a node's saved level and whether it is pinned
    fn level(&self, _path: &[Symbol]) -> Option<(Level, bool)> {
        None
    }
    /// a node's row pinned onto (or off) its card, by label
    fn pin(&self, _path: &[Symbol], _label: &str) -> Option<bool> {
        None
    }
    fn collapsed(&self, _path: &[Symbol]) -> bool {
        false
    }
    fn probe(&self, _path: &[Symbol]) -> i64 {
        0
    }
    fn frames(&self, _path: &[Symbol]) -> Vec<Frame3> {
        Vec::new()
    }
    fn imported(&self, _path: &[Symbol]) -> Option<String> {
        None
    }
}

pub struct Nothing;
impl Saved for Nothing {}

/// The nodes upstream and downstream of the selection, by their slots in the geometry they were
/// found in; `rev` changes with every selection or geometry they were found for (they are worked out
/// again in place when nothing else holds them).
#[derive(Default)]
pub struct Chains {
    pub up: Vec<bool>,
    pub down: Vec<bool>,
    pub slot: Rc<HashMap<Path, usize>>,
    pub rev: u64,
    todo: Vec<usize>,
    /// the wires' (matched end, joined end) slots, sorted (kept buffer)
    ends: Vec<(usize, usize)>,
}

impl Chains {
    fn has(&self, side: &[bool], path: &Path) -> bool {
        self.slot.get(path).is_some_and(|&k| side[k])
    }
    /// the paths of each side
    pub fn paths(&self, items: &[w::Item3]) -> (Vec<Path>, Vec<Path>) {
        let side = |s: &[bool]| items.iter().enumerate().filter(|(k, _)| s[*k]).map(|(_, (pl, _, _))| pl.path.clone()).collect();
        (side(&self.up), side(&self.down))
    }
}

/// One slot: the chains of the last selection over the last wires.
#[derive(Default)]
pub struct ChainCache {
    sel: PathSet,
    wires: Option<Rc<Vec<Wire>>>,
    chains: Option<Rc<Chains>>,
}

/// A preview provided by the host. The painter holds the texture alive while a card is retained.
pub struct VolumeCard {
    pub path: Path,
    pub paint: Box<dyn Fn(&mut pxui::Paint, pxui::Rect)>,
}

#[derive(Clone)]
pub struct Pane {
    pub x: i64,
    pub y: i64,
    pub width: i64,
    pub height: i64,
    pub theme: Theme,
    pub guide: bool,
    pub key: Symbol,
    pub scope: Option<Rc<p::Scope>>,
    /// what the host keeps per node: saved layout, probes, imported files
    pub saved: Rc<dyn Saved>,
    /// macro calls whose expansion panel is open, and its step
    pub lens: Vec<(Path, i64)>,
    pub records: Option<Rc<RefCell<Probe>>>,
    pub volume_card: Option<Rc<VolumeCard>>,
    /// the iterating zones around each node
    pub chains: Rc<HashMap<Path, Vec<Path>>>,
    /// a wired row (node, row index) whose one source can fold into it: that node
    pub folds: Rc<HashMap<(Path, usize), Path>>,
    /// iterations each zone ran, under the probes
    pub counts: Rc<HashMap<Path, i64>>,
    /// bumped by a cook a patch cannot show: the content builds again
    pub cook: u64,
    /// the node the viewport shows instead of the graph's result
    pub display: Option<Rc<[Symbol]>>,
    pub framed: bool,
    /// B19: the pan and zoom each graph the pane left was at, by key
    pub cameras: Rc<RefCell<HashMap<Symbol, (f64, f64, f64)>>>,
    pub layout: Rc<p::Layout>,
    switches_cache: Rc<RefCell<Vec<GraphLayout>>>,
    pub geo: Geo,
    /// the font size point names were measured at
    pub geo_fs: i64,
    /// a point name was laid out with a guessed width (no frame had measured it yet)
    pub geo_cold: bool,
    pub pan_x: f64,
    pub pan_y: f64,
    pub zoom: f64,
    /// the frame time of the last zoom step: the zoom rests 0.1 s after it
    pub zoom_t: f64,
    /// the frame time of the last frame whose canvas input or keys the cached view's build takes
    pub busy_t: f64,
    pub selected: PathSet,
    pub selected_wire: Option<(Path, ArgKey, Option<S>)>,
    pub panning_grab: bool,
    /// the row under the pointer: its item's slot in `geo.items` and its index (`hovered_row`)
    pub hovered_at: Option<(usize, usize)>,
    pub drag: Option<Drag>,
    /// what the left press of the gesture in progress is on (`scope_hover::classify`)
    pub press: Option<crate::scope_hover::On>,
    /// a move of cards by their views' offsets let go, until the geometry has them where it put
    /// them: the cards (slots), the move and the frame it ended
    pub dropped: Option<(Vec<usize>, f64, f64, u64)>,
    /// the rubber band's hits (kept: a band frame allocates nothing)
    pub marquee: Vec<usize>,
    /// the selection a rubber band adds to, and the cards a move carries (kept buffers)
    pub marquee_base: PathSet,
    pub moving: PathSet,
    pub editing: Option<Editing>,
    pub context: Option<((f64, f64), Path)>,
    pub stats: Stats,
    /// the `ui/switch` nodes and their active layout
    pub switches: Vec<(Path, i64)>,
    /// the places a carried payload can be put, with their letters
    pub carry_lit: Vec<(Path, String)>,
    /// the place under the pointer, and whether it takes the payload
    pub carry_hot: Option<(Path, bool)>,
    /// nodes a cook or the checker refused, with the diagnostic's code
    pub failed: Vec<(Path, String)>,
    pub hinting: Option<Hinting>,
    /// the level a node had before `p` pointed it
    pub back: Vec<(Path, Level)>,
    /// text width in points, from the last built frame
    pub measure: Rc<dyn Fn(i64, &str) -> f64>,
    /// widths measured by the last built frames (a pane outside a frame has no `Ui` to ask)
    /// (by the size and a hash of the text: asking allocates nothing)
    pub measured: Rc<RefCell<HashMap<(i64, u64), f64>>>,
    /// a long wire is a named tag at its use site, unless its chain is lit (flow.md 6.4)
    pub tags: bool,
    /// one slot: the chains of the last selection over the last wires
    pub chain: Rc<RefCell<ChainCache>>,
    /// the pane as its last content build left it (what the views over it paint from), and that
    /// build's revision: `revision` bumps it when the pane differs from it in anything the content
    /// reads (shared by clones of the pane)
    pub built: Rc<RefCell<Option<(Rc<Pane>, u64)>>>,
    /// what the last content build left for the hover between builds (`scope_hover`)
    pub hovers: Rc<RefCell<crate::scope_hover::Hovers>>,
}

/// The canonical layout of a graph at entry. Gesture state belongs to the live pane.
#[derive(Clone)]
struct GraphLayout {
    scope: Rc<p::Scope>,
    saved: Rc<dyn Saved>,
    foot: bool,
    zoom: f64,
    layout: Rc<p::Layout>,
    geo: Geo,
    geo_fs: i64,
    geo_cold: bool,
    chains: Rc<HashMap<Path, Vec<Path>>>,
    folds: Rc<HashMap<(Path, usize), Path>>,
}

/// A drag the content builds: a frame's corner; a move of cards (zones with what they hold) and a
/// frame carried by its title are their views' offsets (`scope_hover::place_cards`).
pub fn content_drag(d: &Option<Drag>) -> Option<&Drag> {
    match d {
        Some(Drag::Sizing { .. }) => d.as_ref(),
        _ => None,
    }
}

/// Whether two panes build the same content but for the pan and zoom (a cached pane's view moves its
/// content for them): the same graph, layout, geometry, records and settings (shared parts by
/// identity; the last build's copy keeps them alive, so an address is never reused under it), and the
/// same marks and content drag (open text fields live outside the content view). The selection, the selected wire, a move of plain cards, a
/// wire or rubber band being dragged, the context menu and the hover are drawn over the content
/// (`scope_hover`); the pan's pointer grab is no part of what it shows. Text measurements, the
/// chain memo and the stats are caches or outputs, not inputs.
pub fn builds_same(a: &Pane, b: &Pane) -> bool {
    Rc::ptr_eq(&a.geo.items, &b.geo.items) && a.scope.as_ref().map(Rc::as_ptr) == b.scope.as_ref().map(Rc::as_ptr) && Rc::ptr_eq(&a.layout, &b.layout) && same_but_arguments(a, b)
}

/// `builds_same` but for the arguments `with_arguments` wrote (the scope, layout and items it
/// replaces one for one): what a kept build can follow by patches.
pub fn same_but_arguments(a: &Pane, b: &Pane) -> bool {
    let (g, h) = (&a.geo, &b.geo);
    let geo = Rc::ptr_eq(&g.wires, &h.wires) && Rc::ptr_eq(&g.origins, &h.origins) && Rc::ptr_eq(&g.inside, &h.inside)
        && Rc::ptr_eq(&g.slot, &h.slot) && Rc::ptr_eq(&g.tiles, &h.tiles) && Rc::ptr_eq(&g.reach, &h.reach) && Rc::ptr_eq(&g.read, &h.read);
    geo && (a.x, a.y, a.width, a.height, a.guide, a.framed, a.geo_fs, a.geo_cold, a.tags) == (b.x, b.y, b.width, b.height, b.guide, b.framed, b.geo_fs, b.geo_cold, b.tags)
        && a.theme == b.theme && a.key == b.key && Rc::ptr_eq(&a.saved, &b.saved) && a.records.is_some() == b.records.is_some() && a.cook == b.cook
        && Rc::ptr_eq(&a.chains, &b.chains) && Rc::ptr_eq(&a.folds, &b.folds) && Rc::ptr_eq(&a.counts, &b.counts)
        && a.lens == b.lens && a.display == b.display && content_drag(&a.drag) == content_drag(&b.drag) && a.switches == b.switches
        && a.volume_card.as_ref().map(Rc::as_ptr) == b.volume_card.as_ref().map(Rc::as_ptr)
        && a.carry_lit == b.carry_lit && a.carry_hot == b.carry_hot && a.failed == b.failed && a.hinting == b.hinting && a.back == b.back
}

/// The pane's revision for a cached view of it: the same number while it builds the same content as
/// the last build (compared in place, copied only after a build, `keep_built`).
pub fn revision(t: &Pane) -> u64 {
    match &*t.built.borrow() {
        Some((last, rev)) if builds_same(last, t) => *rev,
        Some((_, rev)) => rev + 1,
        None => 0,
    }
}

/// The pane as the last content build left it: what the views over the content paint from.
pub fn kept(t: &Pane) -> Option<Rc<Pane>> {
    t.built.borrow().as_ref().map(|(p, _)| p.clone())
}

/// The row under the pointer: its node's path and the row's key.
pub fn hovered_row(t: &Pane) -> Option<(Path, ArgKey)> {
    match t.hovered_at.and_then(|(slot, i)| t.geo.items.get(slot).map(|it| (&it.0.item, i))) {
        Some((Item::Item(n), i)) if i < n.rows.len() => Some((n.path.clone(), n.rows[i].key.clone())),
        _ => None,
    }
}

/// After a build at `rev`: the pane as it left it.
pub fn keep_built(t: &Pane, rev: u64) {
    let kept = Pane { built: Rc::new(RefCell::new(None)), ..t.clone() };
    *t.built.borrow_mut() = Some((Rc::new(kept), rev));
}


/// A measured width's key: the text size and a hash of the text.
pub fn text_key(size: i64, text: &str) -> (i64, u64) {
    use std::hash::{Hash, Hasher};
    let mut h = std::hash::DefaultHasher::new();
    text.hash(&mut h);
    (size, h.finish())
}

/// The font size a zoom draws text in.
pub fn font_of(zoom: f64) -> i64 {
    5.max((13.0 * zoom).round() as i64)
}

pub fn regeo(t: &mut Pane, scope: &p::Scope, layout: &Rc<p::Layout>, shift: &dyn Fn(&[Symbol]) -> (f64, f64)) {
    let fs = font_of(t.zoom);
    let measured = t.measured.clone();
    let zoom = t.zoom;
    let cold = std::cell::Cell::new(false);
    let geo = w::compute(
        &|s: &str| match measured.borrow().get(&text_key(fs, s)) {
            Some(v) => *v / zoom,
            None => {
                cold.set(true);
                0.6 * (fs * s.len() as i64) as f64 / zoom
            }
        },
        &w::shown_of,
        scope,
        layout,
        shift,
        &t.geo,
    );
    (t.geo_fs, t.geo, t.geo_cold) = (fs, geo, cold.get());
}

pub fn create(width: Option<i64>, height: Option<i64>) -> Pane {
    let measured: Rc<RefCell<HashMap<(i64, u64), f64>>> = Rc::new(RefCell::new(HashMap::new()));
    let shared = measured.clone();
    Pane {
        x: 0,
        y: 0,
        width: width.unwrap_or(640),
        height: height.unwrap_or(360),
        theme: theme::Tokens::default(),
        guide: false,
        key: "".into(),
        scope: None,
        saved: Rc::new(Nothing),
        lens: Vec::new(),
        records: None,
        volume_card: None,
        chains: Rc::new(HashMap::new()),
        folds: Rc::new(HashMap::new()),
        counts: Rc::new(HashMap::new()),
        cook: 0,
        display: None,
        framed: true,
        cameras: Rc::new(RefCell::new(HashMap::new())),
        layout: Rc::new(p::Layout { placed: Vec::new(), w: 0.0, h: 0.0 }),
        switches_cache: Rc::default(),
        geo: w::empty_geo(),
        geo_fs: 13,
        geo_cold: false,
        pan_x: 12.0,
        pan_y: 12.0,
        zoom: 1.0,
        zoom_t: f64::NEG_INFINITY,
        busy_t: 0.0,
        selected: PathSet::new(),
        selected_wire: None,
        panning_grab: false,
        hovered_at: None,
        drag: None,
        press: None,
        dropped: None,
        marquee: Vec::new(),
        marquee_base: PathSet::new(),
        moving: PathSet::new(),
        editing: None,
        context: None,
        stats: Stats::default(),
        switches: Vec::new(),
        carry_lit: Vec::new(),
        carry_hot: None,
        failed: Vec::new(),
        hinting: None,
        back: Vec::new(),
        measure: Rc::new(move |size, s| match shared.borrow().get(&text_key(size, s)) {
            Some(v) => *v,
            None => 0.6 * (size * s.len() as i64) as f64,
        }),
        measured,
        tags: true,
        chain: Rc::new(RefCell::new(ChainCache::default())),
        built: Rc::new(RefCell::new(None)),
        hovers: Rc::new(RefCell::new(Default::default())),
    }
}

/// The nodes upstream and downstream of the selection (it included), along the wires; `None` with
/// nothing selected. A wire is lit when both its ends are in the same side.
pub fn chains_of(t: &Pane) -> Option<Rc<Chains>> {
    if t.selected.is_empty() {
        return None;
    }
    let mut c = t.chain.borrow_mut();
    if let (Some(wires), Some(r)) = (&c.wires, &c.chains) {
        if c.sel == t.selected && Rc::ptr_eq(wires, &t.geo.wires) {
            return Some(r.clone());
        }
    }
    let rev = c.chains.as_ref().map_or(0, |r| r.rev + 1);
    let mut r = match c.chains.take() {
        Some(r) if Rc::strong_count(&r) == 1 && Rc::weak_count(&r) == 0 => r,
        _ => Rc::new(Chains::default()),
    };
    let ch = Rc::get_mut(&mut r).expect("a chain no one else holds");
    (ch.rev, ch.slot) = (rev, t.geo.slot.clone());
    let n = t.geo.items.len();
    let slot = |q: &Option<Path>| q.as_ref().and_then(|q| t.geo.slot.get(q).copied());
    // the wires sorted by the end the walk matches: each step reads the ones at its node, O(w log w) a walk
    let reach = |upstream: bool, seen: &mut Vec<bool>, todo: &mut Vec<usize>, ends: &mut Vec<(usize, usize)>| {
        ends.clear();
        // the first of the pair is matched against the node, the second joins the side
        ends.extend(t.geo.wires.iter().filter_map(|wi| {
            let (first, second) = if upstream { (slot(&wi.into), slot(&wi.from)) } else { (slot(&wi.from), slot(&wi.into)) };
            Some((first?, second?))
        }));
        ends.sort_unstable();
        seen.clear();
        seen.resize(n, false);
        todo.clear();
        todo.extend(t.selected.iter().filter_map(|q| t.geo.slot.get(q).copied()));
        for &k in todo.iter() {
            seen[k] = true;
        }
        while let Some(k) = todo.pop() {
            for &(_, b) in ends[ends.partition_point(|e| e.0 < k)..].iter().take_while(|e| e.0 == k) {
                if !seen[b] {
                    seen[b] = true;
                    todo.push(b);
                }
            }
        }
    };
    reach(true, &mut ch.up, &mut ch.todo, &mut ch.ends);
    reach(false, &mut ch.down, &mut ch.todo, &mut ch.ends);
    c.sel.assign(&t.selected);
    c.wires = Some(t.geo.wires.clone());
    c.chains = Some(r.clone());
    Some(r)
}

pub fn wire_lit(c: &Chains, wi: &Wire) -> bool {
    match (&wi.from, &wi.into) {
        (Some(f), Some(i)) => (c.has(&c.up, f) && c.has(&c.up, i)) || (c.has(&c.down, f) && c.has(&c.down, i)),
        _ => false,
    }
}

pub fn node_lit(c: &Chains, pth: &Path) -> bool {
    c.has(&c.up, pth) || c.has(&c.down, pth)
}

/// A wire longer than three columns reads as a name tag at its use site unless its chain is lit (flow.md 6.4).
pub fn tagged(t: &Pane, wi: &Wire) -> bool {
    tagged_in(t.tags, &chains_of(t), wi)
}

/// `tagged` with the chains in hand.
pub fn tagged_in(tags: bool, chain: &Option<Rc<Chains>>, wi: &Wire) -> bool {
    tags && wi.target.is_some() && (wi.b.0 - wi.a.0).abs() > w::TAG_SPAN && !matches!(chain, Some(c) if wire_lit(c, wi))
}

pub fn with_bounds(x: i64, y: i64, width: i64, height: i64, t: &mut Pane) {
    (t.x, t.y, t.width, t.height) = (x, y, width, height);
}

/// The pane is not drawn this frame: nothing it began stays open, and the pointer is given back.
pub fn suspend(t: &mut Pane) {
    if t.panning_grab && rays::sketch::running() {
        let _ = rays::sketch::set_relative_mouse(false);
    }
    t.editing = None;
    t.hinting = None;
    t.drag = None;
    t.press = None;
    t.context = None;
    t.hovers.borrow_mut().lit.clear();
    t.panning_grab = false;
}

pub fn with_guide(guide: bool, t: &mut Pane) {
    t.guide = guide;
}

pub fn with_theme(theme: Theme, t: &mut Pane) {
    t.theme = theme;
}

pub fn with_failed(failed: Vec<(Path, String)>, t: &mut Pane) {
    if t.failed != failed { t.failed = failed; }
}

pub fn with_carry(lit: Vec<(Path, String)>, hot: Option<(Path, bool)>, t: &mut Pane) {
    if t.carry_lit != lit || t.carry_hot != hot { t.carry_lit = lit; t.carry_hot = hot; }
}

pub fn selected(t: &Pane) -> &[Path] {
    t.selected.as_slice()
}

pub fn editing(t: &Pane) -> bool {
    t.editing.is_some() || t.hinting.is_some()
}

pub fn select(paths: Vec<Path>, t: &mut Pane) {
    t.selected = PathSet::of(&paths);
    t.selected_wire = None;
}

pub fn clear_selection(t: &mut Pane) {
    t.selected.clear();
    t.selected_wire = None;
}

pub fn stats(t: &Pane) -> Stats {
    t.stats
}

pub fn zoom(t: &Pane) -> f64 {
    t.zoom
}

/// A screen point as a position inside `scope`, snapped to the 24-point dot lattice (where a node
/// added from the menu opened there goes).
pub fn scope_point(t: &Pane, scope: &[Symbol], mx: f64, my: f64) -> Option<(f64, f64)> {
    let (ox, oy) = t.geo.origins.iter().find(|(pth, _)| pth.as_slice() == scope).map(|(_, o)| *o)?;
    Some((p::snap(((mx - t.x as f64 - t.pan_x) / t.zoom) - ox), p::snap(((my - t.y as f64 - t.pan_y) / t.zoom) - oy)))
}

pub fn count_scope(s: &p::Scope) -> (i64, i64, i64) {
    let mut n = 0;
    let mut z = 0;
    let mut r = 0;
    for node in &s.nodes {
        let (n2, z2, r2) = match &node.zone {
            Some(zn) => count_scope(&zn.scope),
            None => (0, 0, 0),
        };
        n += 1 + n2;
        z += (if node.zone.is_some() { 1 } else { 0 }) + z2;
        r += node.rows.len() as i64 + r2;
    }
    (n, z, r)
}

pub fn frame_all(t: &mut Pane) {
    if t.layout.placed.is_empty() {
        return;
    }
    let wd = 1.0f64.max(t.layout.w);
    let ht = 1.0f64.max(t.layout.h);
    let zoom = 0.25f64.max(1.0f64.min((t.width as f64 / wd).min(t.height as f64 / ht)));
    // whole points, so the hairlines of the cards land on pixels
    let pan_x = ((t.width as f64 - (wd * zoom)) / 2.0).round();
    let pan_y = 8.0f64.max((t.height as f64 - (ht * zoom)) / 2.0).round();
    (t.zoom, t.pan_x, t.pan_y) = (zoom, pan_x, pan_y);
}

pub fn count_of(t: &Pane, path: &[Symbol]) -> i64 {
    t.counts.get(path).copied().unwrap_or(0)
}

/// The iteration counts follow the scope, the probes and what was recorded.
pub fn refresh(t: &mut Pane) {
    match (&t.scope, &t.records) {
        (Some(scope), Some(records)) => {
            let counts: HashMap<Path, i64> = records.borrow_mut().counts(scope, &|path: &[Symbol]| t.saved.probe(path)).into_iter().collect();
            // kept when equal: the content builds again only for counts that changed
            if *t.counts != counts {
                t.counts = Rc::new(counts);
            }
        }
        _ => { t.counts = Rc::new(HashMap::new()); },
    }
}

pub fn no_shift(_: &[Symbol]) -> (f64, f64) {
    (0.0, 0.0)
}

pub fn lens_of(t: &Pane, path: &[Symbol]) -> Option<i64> {
    t.lens.iter().find(|(pth, _)| pth.as_slice() == path).map(|(_, s)| *s)
}

/// The cards reserve a footer row once the host has probe records to show.
pub fn lay(t: &Pane, saved: &Rc<dyn Saved>, sticky: bool, scope: &p::Scope) -> p::Layout {
    // the cards stay where they were (flow.md 6.1): an edit places only the nodes it adds; a card whose
    // saved position was dropped (an undone drag) is a full layout again
    let sticky = sticky && !t.layout.placed.iter().any(|b| t.saved.at(&b.path).is_some() && saved.at(&b.path).is_none());
    let prev: Rc<dyn Fn(&[Symbol]) -> Option<(f64, f64, f64, f64)>> = if !sticky || t.layout.placed.is_empty() {
        Rc::new(|_| None)
    } else {
        let mut h: HashMap<Path, (f64, f64, f64, f64)> = HashMap::new();
        for b in &t.layout.placed {
            h.insert(b.path.clone(), (b.x, b.y, b.w, b.h));
        }
        Rc::new(move |pth: &[Symbol]| h.get(pth).copied())
    };
    let lens = t.lens.clone();
    let mut o = p::LayoutOptions::new();
    o.foot = t.records.is_some();
    let s = saved.clone();
    o.at = Rc::new(move |pth: &[Symbol]| s.at(pth));
    o.prev = prev;
    let s = saved.clone();
    o.collapsed = Rc::new(move |pth: &[Symbol]| s.collapsed(pth));
    o.lens = Rc::new(move |pth: &[Symbol]| lens.iter().find(|(x, _)| x.as_slice() == pth).map(|(_, s)| *s));
    let s = saved.clone();
    o.level = Rc::new(move |pth: &[Symbol]| s.level(pth).map_or(Level::Card, |(l, _)| l));
    let s = saved.clone();
    o.pin = Rc::new(move |pth: &[Symbol], label: &str| s.pin(pth, label));
    p::layout(&o, scope)
}

fn drop_last(v: &[Symbol]) -> Path {
    if v.is_empty() { Vec::new() } else { v[..v.len() - 1].to_vec() }
}

/// The rows a fold button is drawn on (flow.md 7.7): a row wired from one named node of its scope or an
/// enclosing one, read nowhere else. The edit checks again and says why when it refuses.
/// ponytail: uses are counted by name over the whole graph, so a name shadowed in another scope gets no
/// button (the context menu still folds it); count per scope if that bites.
pub fn fold_sources(scope: &p::Scope) -> HashMap<(Path, usize), Path> {
    let mut uses: HashMap<String, i64> = HashMap::new();
    let mut binders: BTreeSet<Path> = BTreeSet::new();
    fn add(uses: &mut HashMap<String, i64>, name: &str) {
        *uses.entry(w::root_name(name).to_owned()).or_insert(0) += 1;
    }
    fn count(s: &p::Scope, uses: &mut HashMap<String, i64>, binders: &mut BTreeSet<Path>) {
        if let p::ScopeResult::Link(target) = &s.result {
            add(uses, target);
        }
        for n in &s.nodes {
            if n.binds.len() == 1 && n.binds[0] == n.name && !n.synthetic && !e::nested(&n.name) {
                binders.insert(n.path.clone());
            }
            for r in &n.rows {
                for name in p::sources(r) {
                    add(uses, &name);
                }
            }
            if let Some(z) = &n.zone {
                for r in &z.rail {
                    if let Some(ex) = &r.expr {
                        for name in e::free_names(ex) {
                            add(uses, &name);
                        }
                    }
                }
                count(&z.scope, uses, binders);
            }
        }
    }
    count(scope, &mut uses, &mut binders);
    fn binder(binders: &BTreeSet<Path>, sc: &[Symbol], name: &str) -> Option<Path> {
        let mut sc: Path = sc.to_vec();
        loop {
            if sc.is_empty() {
                return None;
            }
            let mut cand = sc.clone();
            cand.push(name.into());
            if binders.contains(&cand) {
                return Some(cand);
            }
            sc = drop_last(&sc);
        }
    }
    let mut out: HashMap<(Path, usize), Path> = HashMap::new();
    fn mark(s: &p::Scope, uses: &HashMap<String, i64>, binders: &BTreeSet<Path>, out: &mut HashMap<(Path, usize), Path>) {
        for n in &s.nodes {
            for (i, r) in n.rows.iter().enumerate() {
                if let p::Chip::Name(_) = &r.chip {
                    let srcs = p::sources(r);
                    if srcs.len() == 1 && !r.head && uses.get(&srcs[0]) == Some(&1) {
                        if let Some(b) = binder(binders, &drop_last(&n.path), &srcs[0]) {
                            out.insert((n.path.clone(), i), b);
                        }
                    }
                }
            }
            if let Some(z) = &n.zone {
                mark(&z.scope, uses, binders, out);
            }
        }
    }
    mark(scope, &uses, &binders, &mut out);
    out
}

/// A switch's rows read as the names of its layouts; these are its nodes with the active input.
pub fn switch_nodes(scope: &p::Scope) -> Vec<(Path, i64)> {
    scope
        .nodes
        .iter()
        .filter(|n| n.head == "ui/switch" && n.zone.is_none())
        .map(|n| {
            let active = n
                .rows
                .iter()
                .find(|r| r.key == ArgKey::Kw("active".to_owned()))
                .and_then(|r| match r.expr.as_ref().map(|x| &x.node) {
                    Some(SNode::Num(s)) => r.expr.as_ref().unwrap().name(*s).parse::<i64>().ok(),
                    _ => None,
                })
                .unwrap_or(0);
            (n.path.clone(), active)
        })
        .collect()
}

/// The optional arguments of `with_scope`.
#[derive(Clone)]
pub struct ScopeOpts {
    pub saved: Rc<dyn Saved>,
    pub display: Option<Path>,
    pub layouts: Vec<String>,
}

impl Default for ScopeOpts {
    fn default() -> ScopeOpts {
        ScopeOpts { saved: Rc::new(Nothing), display: None, layouts: Vec::new() }
    }
}

pub fn with_scope(o: ScopeOpts, key: &str, scope: Rc<p::Scope>, t: &mut Pane) {
    let ScopeOpts { saved, display, layouts } = o;
    let switched = t.key.as_str() != key;
    let cache_key = (switched && layouts.is_empty() && t.lens.is_empty()).then(|| saved.layout_identity()).flatten();
    let scope: Rc<p::Scope> = if layouts.is_empty() {
        scope
    } else {
        let mut sc = (*scope).clone();
        for n in sc.nodes.iter_mut() {
            let inputs = n.rows.iter().filter(|r| matches!(r.key, ArgKey::Pos(_)) && r.kind != p::RowKind::Add).count();
            if n.head != "ui/switch" || inputs != layouts.len() {
                continue;
            }
            for r in n.rows.iter_mut() {
                if let ArgKey::Pos(i) = r.key {
                    if r.kind != p::RowKind::Add {
                        r.label = layouts[i as usize].clone();
                    }
                }
            }
        }
        Rc::new(sc)
    };
    // letter hints, an open context menu and the hover name nodes and wires of the scope they were made over
    let same = matches!(&t.scope, Some(previous) if Rc::ptr_eq(previous, &scope));
    if !same {
        (t.hinting, t.context) = (None, None);
        t.hovers.borrow_mut().lit.clear();
    }
    let foot = t.records.is_some();
    let cached = cache_key.and_then(|identity| {
        t.switches_cache.borrow().iter().find(|entry| {
            Rc::ptr_eq(&entry.scope, &scope) && entry.saved.layout_identity() == Some(identity) && entry.foot == foot
        }).cloned()
    });
    let layout = cached.as_ref().map_or_else(|| Rc::new(lay(t, &saved, !switched, &scope)), |entry| entry.layout.clone());
    let earlier = (!switched).then(|| t.layout.clone());
    let (n, z, r) = count_scope(&scope);
    let stats = Stats { nodes: n, zones: z, rows: r, ..t.stats };
    let chains = cached.as_ref().map_or_else(|| Rc::new(probe::chains(&scope)), |entry| entry.chains.clone());
    let folds = cached.as_ref().map_or_else(|| Rc::new(fold_sources(&scope)), |entry| entry.folds.clone());
    let switches = switch_nodes(&scope);
    (t.scope, t.saved, t.display, t.layout, t.switches, t.chains, t.folds, t.stats) = (Some(scope.clone()), saved, display.map(Rc::from), layout.clone(), switches, chains, folds, stats);
    if let Some(entry) = cached.as_ref().filter(|entry| {
        entry.zoom == t.zoom || entry.geo.items.iter().all(|(placed, _, _)| placed.shown != Level::Point)
    }) {
        (t.geo, t.geo_fs, t.geo_cold) = (entry.geo.clone(), entry.geo_fs, entry.geo_cold);
    } else {
        regeo(t, &scope, &layout, &no_shift);
    }
    if cache_key.is_some() && cached.is_none() {
        let mut cache = t.switches_cache.borrow_mut();
        // ponytail: keep two entry layouts per pane, enough for entering a definition and going up.
        cache.retain(|entry| entry.saved.layout_identity() == cache_key);
        cache.truncate(1);
        cache.insert(0, GraphLayout { scope, saved: t.saved.clone(), foot, zoom: t.zoom, layout: layout.clone(),
            geo: t.geo.clone(), geo_fs: t.geo_fs, geo_cold: t.geo_cold, chains: t.chains.clone(), folds: t.folds.clone() });
    }
    // a card an edit added (an unfolded call lands a column left of its owner) that falls outside the view
    // brings the pane to it, nothing else moves
    if let Some(earlier) = earlier.filter(|old| !old.placed.is_empty() && layout.placed.len() > old.placed.len() && t.width != 0) {
        let known: std::collections::HashSet<&Path> = earlier.placed.iter().map(|b| &b.path).collect();
        if let Some(b) = layout.placed.iter().find(|b| !known.contains(&b.path)) {
            // the pan that puts [lo, hi] (graph units) inside [0, size] with a 24-point margin
            let zoom = t.zoom;
            let fit = |pan: f64, size: f64, lo: f64, hi: f64| -> f64 {
                if pan + (lo * zoom) < 8.0 {
                    24.0 - (lo * zoom)
                } else if pan + (hi * zoom) > size - 8.0 {
                    size - 24.0 - (hi * zoom)
                } else {
                    pan
                }
            };
            let pan_x = fit(t.pan_x, t.width as f64, b.x, b.x + b.w);
            let pan_y = fit(t.pan_y, t.height as f64, b.y, b.y + b.h);
            (t.pan_x, t.pan_y) = (pan_x, pan_y);
        }
    }
    // an edit that removed or moved a node drops it from the selection
    refresh(t);
    let slots = t.geo.slot.clone();
    t.selected.retain(&mut |pth| {
        slots.contains_key(pth)
            // a row of a node (the inspector's subject, `holder @ [":b"]`) lives while its holder does
            || match pth.split_last() {
                Some((last, holder)) if !holder.is_empty() => last.starts_with(':') && slots.contains_key(holder),
                _ => false,
            }
    });
    let keep_wire = match &t.selected_wire {
        Some((sp, sk, _)) => t.geo.wires.iter().any(|wi| matches!(&wi.target, Some((tp, tk, _)) if sp == tp && sk == tk)),
        None => false,
    };
    if !keep_wire {
        t.selected_wire = None;
    }
    if let Some(Editing::Name(pth) | Editing::Default(pth) | Editing::Output(pth)) = &t.editing {
        if !t.geo.slot.contains_key(pth) {
            t.editing = None;
        }
    }
    if switched {
        suspend(t);
        if t.framed && !t.key.is_empty() {
            // ponytail: a handful of graphs a session; bound it if graph names are generated
            t.cameras.borrow_mut().insert(t.key, (t.pan_x, t.pan_y, t.zoom));
        }
        t.key = key.into();
        t.framed = false;
        if let Some((x, y, z)) = t.cameras.borrow().get(&t.key).copied() {
            (t.pan_x, t.pan_y, t.zoom, t.framed) = (x, y, z, true);
        }
        t.selected.clear();
        t.selected_wire = None;
    }
}

/// The panel of a macro call opened or stepped: its card changes size; `sticky = false` (Tidy) puts every
/// card back to the computed layout, dragged ones too.
pub fn relayout(sticky: Option<bool>, t: &mut Pane) {
    if let Some(scope) = t.scope.clone() {
        let layout = Rc::new(lay(t, &t.saved, sticky.unwrap_or(true), &scope));
        t.layout = layout.clone();
        regeo(t, &scope, &layout, &no_shift);
    }
}

pub fn tidy(t: &mut Pane) {
    relayout(Some(false), t)
}

pub fn with_display(display: Option<Path>, t: &mut Pane) {
    t.display = display.map(Rc::from);
}

pub fn with_arguments(changes: &[(Path, ArgKey, S)], t: &mut Pane) {
    if let Some(scope) = &t.scope {
        let scope = Rc::new(p::with_arguments(changes, scope));
        with_patched(changes, scope, t);
    }
}

/// `with_arguments` with the scope those changes already patched (`p::with_arguments`): the host's
/// projection, so a scrub frame copies the scope once.
pub fn with_patched(changes: &[(Path, ArgKey, S)], scope: Rc<p::Scope>, t: &mut Pane) {
    if t.scope.is_none() || !changes.iter().any(|(pth, _, _)| t.geo.slot.contains_key(pth)) {
        return;
    }
    let mut nodes: HashMap<&[Symbol], &p::Node> = HashMap::new();
    fn index<'s>(sc: &'s p::Scope, nodes: &mut HashMap<&'s [Symbol], &'s p::Node>) {
        for node in &sc.nodes {
            nodes.insert(&node.path, node);
            if let Some(z) = &node.zone {
                index(&z.scope, nodes);
            }
        }
    }
    index(&scope, &mut nodes);
    let mut places: HashMap<Path, Placed> = HashMap::new();
    fn patch_layout(layout: &p::Layout, nodes: &HashMap<&[Symbol], &p::Node>, places: &mut HashMap<Path, Placed>) -> p::Layout {
        let placed: Vec<Placed> = layout
            .placed
            .iter()
            .map(|pl| {
                let item = match &pl.item {
                    Item::Item(node) => match nodes.get(node.path.as_slice()) {
                        Some(next) if *next != node => Item::Item((*next).clone()),
                        _ => pl.item.clone(),
                    },
                    other => other.clone(),
                };
                let lines = match (&pl.item, &item) {
                    (Item::Item(old), Item::Item(node)) if old.rows != node.rows => pl
                        .lines
                        .iter()
                        .map(|l| match l {
                            p::Line::Row(i, _) => p::Line::Row(*i, node.rows[*i].clone()),
                            other => other.clone(),
                        })
                        .collect(),
                    _ => pl.lines.clone(),
                };
                let inner = pl.inner.as_ref().map(|l| patch_layout(l, nodes, places));
                let np = Placed { item, lines, inner, ..pl.clone() };
                places.insert(np.path.clone(), np.clone());
                np
            })
            .collect();
        p::Layout { placed, ..layout.clone() }
    }
    let layout = patch_layout(&t.layout, &nodes, &mut places);
    // the changed nodes in the items as the geometry shows them (their level's size kept)
    let items: Vec<w::Item3> = t
        .geo
        .items
        .iter()
        .map(|(pl, x, y)| match places.get(&pl.path) {
            Some(np) => (Rc::new(Placed { item: np.item.clone(), lines: np.lines.clone(), inner: np.inner.clone(), ..(**pl).clone() }), *x, *y),
            None => (pl.clone(), *x, *y),
        })
        .collect();
    let items = Rc::new(items);
    crate::scope_hover::same_slots(t, &items);
    let geo = Geo { items, ..t.geo.clone() };
    drop(nodes);
    (t.scope, t.layout, t.geo) = (Some(scope), Rc::new(layout), geo);
}

/// A cook's records. The cards' values follow by patches (`scope_hover::cook`): the content builds
/// again only when what a patch cannot show changed (iteration counts, the tiers the marks show, the
/// arms the branches took).
pub fn with_records(records: Rc<RefCell<Probe>>, t: &mut Pane) {
    let first = t.records.is_none();
    let same = t.records.as_ref().is_some_and(|previous| previous.borrow().same_eval(&records.borrow()));
    let fixed = if first || same { Vec::new() } else { crate::scope_hover::fixed(t) };
    t.records = Some(records);
    if !same {
        let counts = t.counts.clone();
        refresh(t);
        if first {
            relayout(None, t);
        } else if !Rc::ptr_eq(&counts, &t.counts) || crate::scope_hover::fixed(t) != fixed || !crate::scope_hover::cook(t) {
            t.cook += 1;
        }
    }
}

// ------------------------------------------------------------- lookups

pub fn node_of<'t>(t: &'t Pane, path: &[Symbol]) -> Option<&'t p::Node> {
    t.scope.as_ref().and_then(|s| p::find_ref(s, path))
}

pub fn collapsed_zone(t: &Pane, path: &[Symbol]) -> bool {
    t.saved.collapsed(path) && matches!(node_of(t, path), Some(n) if n.zone.is_some())
}

impl Pane {
    pub fn item_at(&self, path: &[Symbol]) -> Option<&w::Item3> {
        self.geo.slot.get(path).map(|i| &self.geo.items[*i])
    }
}

/// An item's box in graph units, and where it sits inside its scope.
pub fn box_at(t: &Pane, path: &[Symbol]) -> Option<(f64, f64, f64, f64)> {
    t.item_at(path).map(|(pl, ax, ay)| (*ax, *ay, pl.w, pl.h))
}

pub fn rel_at(t: &Pane, path: &[Symbol]) -> Option<(f64, f64)> {
    t.item_at(path).map(|(pl, _, _)| (pl.x, pl.y))
}

pub fn selected_nodes(t: &Pane) -> Vec<&p::Node> {
    t.selected.iter().filter_map(|pth| node_of(t, pth)).collect()
}
