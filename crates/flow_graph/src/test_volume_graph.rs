use crate::{
    flow_edit::{self, ArgKey, Op},
    projection as p,
    test_support::*,
};
use flow_syntax::{ty::Ty, value::Value};

#[test]
fn volume_catalog_shapes_keep_typed_wires_and_field_rails_after_edits() {
    use flow_check::{
        catalog::{Kind, Slot},
        port_type::PortType,
        workspace as w,
    };
    use flow_syntax::{
        context,
        ty::{self, FnSignature},
    };

    // V1's declared call shapes, independent of cooking. Verify the projection and gestures
    // without a GPU, a window or the embedded SOP node library.
    let v = ty::volume();
    let g = ty::geometry();
    let function = |params| {
        Ty::Fn(Some(Box::new(FnSignature {
            params,
            result: Ty::Float,
        })))
    };
    let slot = |name: &str, ty, required| Slot {
        name: name.into(),
        ty: Some(ty),
        required,
        rest: false,
    };
    let vol = |name| slot(name, v.clone(), true);
    let geo = || slot("geometry", g.clone(), true);
    let kind = |name, slots, output| Kind {
        qualified: format!("sop/{name}"),
        description: String::new(),
        context: context::sop(),
        slots,
        parameters: vec![],
        outputs: vec![("out".into(), output)],
        facts: None,
    };
    let catalog = flow_check::catalog::Catalog {
        version: 1,
        kinds: vec![
            kind(
                "volume",
                vec![slot("field", function(vec![Ty::Vec3]), true)],
                PortType::Volume,
            ),
            kind(
                "volume_map",
                vec![
                    vol("volume"),
                    slot("function", function(vec![Ty::Vec3, Ty::Float]), true),
                ],
                PortType::Volume,
            ),
            kind(
                "volume_mix",
                vec![vol("volume_a"), vol("volume_b")],
                PortType::Volume,
            ),
            kind("volume_resample", vec![vol("volume")], PortType::Volume),
            kind("volume_slice", vec![vol("volume")], PortType::Image),
            kind(
                "iso_surface",
                vec![slot("volume", v.clone(), false)],
                PortType::Geometry,
            ),
            kind(
                "attribute_from_volume",
                vec![geo(), vol("volume")],
                PortType::Geometry,
            ),
            kind(
                "volume_advect_points",
                vec![geo(), vol("volume")],
                PortType::Geometry,
            ),
        ],
    };
    let mut forms = parse(
        "(workspace volume_graph (graph g :context sop
        (let* [baked (sop/volume :field (fn [p] (* p.x 1.0)))
               seed baked
               mapped (sop/volume_map baked :function (fn [p d] (+ p.y d)))
               mixed (sop/volume_mix baked baked)
               resampled (sop/volume_resample mixed)
               sliced (sop/volume_slice resampled)
               meshed (sop/iso_surface :volume resampled)
               sampled (sop/attribute_from_volume meshed resampled)
               advected (sop/volume_advect_points sampled resampled)]
          advected)))",
    );
    let check = |forms: &[flow_syntax::syntax::Syntax]| {
        let (ws, diagnostics) = w::check(&[], false, false, None, &catalog, forms);
        ws.unwrap_or_else(|| panic!("{}", show(&diagnostics)))
    };
    let project =
        |forms: &[flow_syntax::syntax::Syntax]| p::of_graph(&catalog, &check(forms), "g").unwrap();
    let scope = project(&forms);
    let consumer = [
        ("mapped", ArgKey::Pos(0), v.clone()),
        ("mixed", ArgKey::Pos(1), v.clone()),
        ("resampled", ArgKey::Pos(0), v.clone()),
        ("sliced", ArgKey::Pos(0), ty::image()),
        ("meshed", ArgKey::Kw("volume".into()), g.clone()),
        ("sampled", ArgKey::Pos(1), g.clone()),
        ("advected", ArgKey::Pos(1), g),
    ];
    for (name, key, output) in &consumer {
        let node = p::find_ref(&scope, &path(&["g", name])).unwrap();
        assert_eq!(&node.ty, output);
        assert_eq!(row(node, key).ty, Some(v.clone()));
    }
    let set = Op::SetArg {
        node: path(&["g", "baked"]),
        key: ArgKey::Kw("field".into()),
        sub: vec![],
        value: form("(fn [p] (* p.z 2.0))"),
    };
    forms = flow_edit::apply_checked(&catalog, &forms, &set).unwrap().0;
    for (name, key, _) in &consumer {
        let src = if *name == "mapped" { "seed" } else { "mapped" };
        let wire = Op::Connect {
            node: path(&["g", name]),
            key: key.clone(),
            src: src.into(),
            iter: false,
        };
        forms = flow_edit::apply_checked(&catalog, &forms, &wire).unwrap().0;
    }
    let loaded = project(&parse(&text_of(&forms)));
    for (name, key, _) in &consumer {
        let card = p::find_ref(&loaded, &path(&["g", name])).unwrap();
        let src = if *name == "mapped" { "seed" } else { "mapped" };
        assert_eq!(row(card, key).chip, p::Chip::Name(src.into()));
    }
    for name in ["baked#:field", "mapped#:function"] {
        let zone = p::find_ref(&loaded, &path(&["g", name]))
            .unwrap()
            .zone
            .as_ref()
            .unwrap();
        assert_eq!(zone.kind, p::ZoneKind::Fn);
        assert_eq!(
            (zone.rail[0].name.as_str(), &zone.rail[0].ty),
            ("p", &Some(Ty::Vec3))
        );
    }
    let wrong = Op::Connect {
        node: path(&["g", "advected"]),
        key: ArgKey::Pos(1),
        src: "sliced".into(),
        iter: false,
    };
    assert_eq!(
        flow_edit::apply_checked(&catalog, &forms, &wrong)
            .err().expect("an image cannot feed a volume port")
            .code,
        "E_TYPE"
    );
}

#[test]
fn volume_fixture_projection_round_trips_a_field_edit() {
    let helpers = include_str!("../../flow_sop/nodes/volume.rays");
    let fixtures = include_str!("../../../fixtures/volume/volumes.rays");
    let src = parse(&format!(
        "(workspace preview {helpers} {fixtures}
          (graph g :context host
            (let* [v (volume_fixture_ramp [2 3 4])
                   sampled (map (fn [(p : vec3)] (* 1.0 (volume_sample v v.density p)))
                                (array/vec3 1 [0.5 0.25 1.375]))]
              sampled)))"
    ));
    let checked = check(&src);
    let scope = pane(&checked);
    let v = p::find_ref(&scope, &path(&["g", "v"])).unwrap();
    assert!(p::is_volume(&v.ty), "{:?}", v.ty);
    let field = find_head("fn", &scope).unwrap();
    let zone = field.zone.unwrap();
    assert_eq!(zone.kind, p::ZoneKind::Fn);
    assert_eq!(zone.rail[0].name, "p");
    assert_eq!(zone.rail[0].ty, Some(Ty::Vec3));
    let mul = find_head("*", &zone.scope).unwrap();
    let edit = Op::SetArg {
        node: mul.path,
        key: ArgKey::Pos(0),
        sub: vec![],
        value: form("2.0"),
    };
    let (edited, _) = flow_edit::apply_checked(&catalog(), &src, &edit).unwrap();
    let reloaded = check(&parse(&text_of(&edited)));
    let Value::Floats(1, values) = result(&reloaded, 0.0) else {
        panic!("expected a float array")
    };
    assert_eq!(&*values, &[2.875]);
}
