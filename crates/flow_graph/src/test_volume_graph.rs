use crate::{
    flow_edit::{self, ArgKey, Op},
    projection as p,
    test_support::*,
};
use flow_syntax::{ty::Ty, value::Value};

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
