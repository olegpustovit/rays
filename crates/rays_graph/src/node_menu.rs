// the node menu (leader `/ a`, the sheet's [01]): a search field
// over the kinds, the likeliest first, typed search over the whole catalog by name, key or category.
// Pure state plus one PXUI popup; the host decides what a picked key adds.
use flow_check::op::{self, Op};
use flow_syntax::context::{self, Context};
use flow_syntax::ty::{self, ColorKind, Ty};
use pxui::theme::{Tokens as Theme};
use pxui::ui::{fuzzy_match, Axis, Pick, Size, Ui};
use pxui::{Rgba as Color, Rect};
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

#[derive(Clone, Debug, PartialEq)]
pub struct Entry {
    pub key: String,
    pub label: String,
    pub category: Vec<String>,
    pub arity: i64,
    /// the graph the kind is for: "sop", "value", "scene" ...
    pub context: String,
    /// what the node makes: the colour of its square in the rows
    pub output: Ty,
    /// why the kind cannot be placed in this graph, if it cannot
    pub off: Option<String>,
}

#[derive(Clone)]
struct Item {
    entry: Entry,
    lower_key: String,
    lower_label: String,
    lower_category: String,
}

#[derive(Clone)]
pub struct Menu {
    /// shared: the frame and the popup hold copies of the menu
    items: Rc<Vec<Item>>,
    x: i64,
    y: i64,
    query: String,
    /// the node the new one goes after: the title says so
    after: Option<String>,
}


const MENU_WIDTH: i64 = 320;
const MENU_LIMIT: i64 = 10;

/// Entries for the context's immutable operator declarations.
pub fn of_ops(extra: &[Op], context: &Context) -> Vec<Entry> {
    op::of_context(extra, context)
        .into_iter()
        .filter(|o| o.ctx == *context)
        .map(|o| {
            let tys: Vec<Ty> = o.signature.pos.iter().map(|(_, t)| t.clone()).collect();
            Entry {
                key: format!("={}", o.name),
                label: o.name.clone(),
                category: vec![o.category.clone()],
                arity: 0,
                context: context::name(*context).to_owned(),
                output: (o.out)(&tys).unwrap_or(Ty::Any),
                off: None,
            }
        })
        .collect()
}

pub fn position(menu: &Menu) -> (i64, i64) {
    (menu.x, menu.y)
}

/// A menu open at a screen point (clamped inside the bounds it is drawn in).
pub fn create(after: Option<&str>, x: i64, y: i64, entries: Vec<Entry>) -> Menu {
    let mut seen: HashSet<String> = HashSet::new();
    let mut items = Vec::new();
    for entry in entries {
        if entry.key.trim().is_empty()
            || entry.label.trim().is_empty()
            || entry.category.is_empty()
            || entry.category.iter().any(|p| p.trim().is_empty())
            || entry.arity < 0
            || seen.contains(&entry.key)
        {
            continue;
        }
        seen.insert(entry.key.clone());
        items.push(Item {
            lower_key: entry.key.to_ascii_lowercase(),
            lower_label: entry.label.to_ascii_lowercase(),
            lower_category: entry.category.join(" / ").to_ascii_lowercase(),
            entry,
        });
    }
    Menu { items: Rc::new(items), x, y, query: String::new(), after: after.map(|s| s.to_owned()) }
}

fn search_rank(query: &str, item: &Item) -> i64 {
    if item.lower_label.starts_with(query) {
        0
    } else if item.lower_label.split(' ').any(|w| w.starts_with(query)) {
        1
    } else if item.lower_label.contains(query) || item.lower_key.contains(query) {
        2
    } else if fuzzy_match(query, &item.lower_label) || fuzzy_match(query, &item.lower_key) {
        3
    } else {
        4
    }
}

/// The rows: every match of the query, or, before anything is typed, every kind that can be placed here.
fn rows<'m>(menu: &'m Menu, query: &str) -> Vec<&'m Entry> {
    if !query.is_empty() {
        let q = query.to_ascii_lowercase();
        // the kinds that cannot be placed here follow the ones that can
        let mut found: Vec<&Item> = menu
            .items
            .iter()
            .filter(|i| fuzzy_match(&q, &i.lower_label) || fuzzy_match(&q, &i.lower_category) || fuzzy_match(&q, &i.lower_key))
            .collect();
        let off = |i: &Item| if i.entry.off.is_none() { 0 } else { 1 };
        found.sort_by(|l, r| {
            off(l)
                .cmp(&off(r))
                .then_with(|| search_rank(&q, l).cmp(&search_rank(&q, r)))
                .then_with(|| l.entry.label.as_bytes().cmp(r.entry.label.as_bytes()))
        });
        found.into_iter().map(|i| &i.entry).collect()
    } else {
        let fits = |e: &Entry| if menu.after.is_some() && e.arity == 0 { 1 } else { 0 };
        // the host lists the graph's own kinds first: a graph's kinds keep that order, by name within
        let mut contexts: Vec<&str> = Vec::new();
        for i in menu.items.iter() {
            if !contexts.contains(&i.entry.context.as_str()) {
                contexts.push(&i.entry.context);
            }
        }
        let context = |e: &Entry| contexts.iter().position(|c| *c == e.context).unwrap_or(contexts.len());
        let mut v: Vec<&Entry> = menu.items.iter().filter(|i| i.entry.off.is_none()).map(|i| &i.entry).collect();
        v.sort_by(|a, b| fits(a).cmp(&fits(b)).then_with(|| context(a).cmp(&context(b))).then_with(|| a.label.as_bytes().cmp(b.label.as_bytes())));
        v
    }
}

/// What a row says on the right: the graph the kind is for and its category, or why it cannot go here.
fn entry_detail(entry: &Entry) -> String {
    match &entry.off {
        Some(reason) => reason.clone(),
        None => match entry.category.last() {
            Some(last) => format!("{} / {}", entry.context, last.to_ascii_lowercase()),
            None => entry.context.clone(),
        },
    }
}

fn entry_label(entry: &Entry) -> String {
    match entry.off {
        Some(_) => format!("{}/{}", entry.context, entry.key),
        None => entry.label.clone(),
    }
}

/// Resolve a declaration's color role through the current kit palette.
pub fn color(theme: &Theme, role: ColorKind) -> Color {
    let ports = crate::scope_paint::ports(theme);
    match role {
        ColorKind::Geometry => ports.geometry,
        ColorKind::Float => ports.float,
        ColorKind::Int => ports.int,
        ColorKind::Bool => ports.bool,
        ColorKind::Vec3 => ports.vec3,
        ColorKind::Text => ports.text,
        ColorKind::Fn => ports.fn_,
        ColorKind::Record => ports.record,
        ColorKind::Output => ports.output,
        ColorKind::Compound => ports.compound,
    }
}

/// The colour of a type's port: a kind's square here, the ports, squares and wires of the graph pane.
/// A list is its elements' colour.
pub fn port_color(theme: &Theme, ty: &Ty) -> Color {
    if flow_graph::projection::is_volume(ty) {
        return crate::scope_paint::volume_port(theme);
    }
    let ports = crate::scope_paint::ports(theme);
    match ty {
        Ty::Named(_) => color(theme, ty::color(ty)),
        Ty::Float => ports.float,
        Ty::Int => ports.int,
        Ty::Vec2 | Ty::Vec3 | Ty::Vec4 => ports.vec3,
        Ty::Bool => ports.bool,
        Ty::Text | Ty::Color => ports.text,
        Ty::Fn(_) => ports.fn_,
        Ty::Record(_) => ports.record,
        Ty::List(e) | Ty::Array(e) => port_color(theme, e),
        Ty::Any => ports.output,
    }
}

/// The node menu: returns the menu while it stays open and the key of the entry picked this frame.
pub fn update(menu: Menu, ui: &mut Ui, bounds: (i64, i64, i64, i64)) -> (Option<Menu>, Option<String>) {
    let (bx, by, bw, bh) = bounds;
    let row = ui.row_height().round() as i64;
    let shown = rows(&menu, "").len() as i64;
    // the edge, the title (4 above its row), the search row, the rows and the foot (a hairline under 4,
    // then a bar)
    let height = 2 + (4 + row) + 28 + (MENU_LIMIT.min(shown) * row) + (5 + row);
    let width = MENU_WIDTH;
    let x = bx.max(menu.x.min(bx + bw - width));
    let y = by.max(menu.y.min(by + bh - height));
    let result: Rc<RefCell<Option<(String, Pick, Option<String>)>>> = Rc::new(RefCell::new(None));
    let out = result.clone();
    let m = menu.clone();
    let overlay = pxui::Overlay::DEFAULT.at(pxui::Point::new(x as f32, y as f32))
        .w_px(width as f32).h_px(height as f32).stroke(ui.tokens().foreground.with_alpha(77));
    let open = ui.popup("pxui-graph-menu", &overlay,
        &mut |ui: &mut Ui| {
            let theme = ui.tokens();
            // the title row: the label at 12 and, right-aligned 8 from the edge in ink-2 at the label
            // size, the node the new one goes after
            let title = ui.node("pxui-graph-menu-title", pxui::Node::DEFAULT.w(Size::Grow).h(Size::Px(((4 + row) as f64) as f32)));
            let after = m.after.clone();
            ui.canvas(&title, move |paint, Rect { x, y, w, h }| { let (x, y, w, h) = (x as f64, y as f64, w as f64, h as f64);
                let size = paint.tokens().label_size;
                let top = f64::from(((y + 4.0) as f32) + ((((h - 4.0) as f32) - (size) as f32) / 2.0).floor());
                { paint.text_chars(pxui::Point::new((x + 12.0) as f32, top as f32), pxui::Label::BODY.size((paint.tokens().font_size - 2.0).max(8.0)).caps(true).tracking(0.08), "Add node"); };
                if let Some(name) = &after {
                    let text = format!("after {}", name);
                    let tw = f64::from(paint.text_service().width(&text, pxui::Label::BODY.size((size) as f32), None).unwrap_or(0.0));
                    { let text = &text; let span = pxui::TextSpan::new(0, text.len() as u32).color(theme.foreground.blend(theme.ink_ground.get().unwrap_or(theme.panel), 0.32)); let _ = paint.text_spans(pxui::Point::new((x + w - 8.0 - tw) as f32, top as f32), pxui::Label::BODY.size((size) as f32), 0.0, text, &[span]); };
                }
            });
            let listed = RefCell::new(Vec::new());
            let mark = |index: usize| listed.borrow().get(index).map(|entry: &&Entry| port_color(&theme, &entry.output));
            let disabled = |index: usize| listed.borrow().get(index).is_some_and(|entry: &&Entry| entry.off.is_some());
            let style = pxui::Picker::DEFAULT.limit(MENU_LIMIT as usize).mark(&mark).off(&disabled);
            let response = ui.picker("pxui-graph-menu-search", "type to search", &m.query, &style, &mut |query, target| {
                let hits = rows(&m, query);
                for entry in &hits {
                    target.push(pxui::PickRow::new(&entry_label(entry)).detail(&entry_detail(entry)));
                }
                *listed.borrow_mut() = hits;
            });
            let pick = response.pick;
            let mut query = response.query.to_owned();
            let key = match pick {
                Pick::Pick(index) => listed.borrow().get(index as usize).map(|entry| entry.key.clone()),
                _ => None,
            };
            // The clear button sits in the popup's own coordinates.
            let clear = ui.node("pxui-graph-menu-clear", pxui::Node::DEFAULT.flags(pxui::Flags::CLICKABLE | pxui::Flags::BLOCKING)
                .w_px(20.0).h_px(20.0).at((width - 25) as f32, (1 + row + 4 + 4) as f32));
            if !query.is_empty() {
                ui.set_role(&clear, pxui::Role::Button, pxui::A11yStates::NONE);
                ui.a11y_name(&clear, "Clear search");
                let muted = theme.foreground.blend(theme.ink_ground.get().unwrap_or(theme.panel), 0.32);
                ui.canvas(&clear, move |paint, Rect { x: cx, y: cy, w: _, h: _ }| { let (cx, cy) = (cx as f64, cy as f64);
                    let ty = f64::from((cy as f32) + (((20.0) - (paint.tokens().font_size) as f32) / 2.0).floor());
                    { let text = "\u{d7}"; let span = pxui::TextSpan::new(0, text.len() as u32).color(muted); let _ = paint.text_spans(pxui::Point::new((cx + 6.5) as f32, ty as f32), pxui::Label::BODY, 0.0, text, &[span]); };
                });
            }
            let count = if ui.signal(&clear).clicked {
                query.clear();
                shown as usize
            } else {
                listed.borrow().len()
            };
            let right = format!("{count} of {}", m.items.len());
            pxui::ext::footer(
                ui, Some(&right),
                &[("\u{2191}\u{2193}", "move"), ("\u{21b5}", "place")],
            );
            *out.borrow_mut() = Some((query, pick, key));
        },
    ).open;
    let _ = Axis::Column;
    let (next, picked) = if !open {
        (None, None)
    } else {
        match result.borrow_mut().take() {
            None => (None, None),
            Some((query, pick, key)) => {
                let menu = Menu { query, ..menu };
                match pick {
                    Pick::Cancel => (None, None),
                    Pick::Pick(_) => (None, key),
                    _ => (Some(menu), None),
                }
            }
        }
    };
    if next.is_none() {
        ui.dismiss_popup();
    }
    (next, picked)
}

/// The entry keys the query lists, in order.
pub fn keys(menu: &Menu, query: &str) -> Vec<String> {
    rows(menu, query).into_iter().map(|e| e.key.clone()).collect()
}
