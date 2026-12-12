//! First-use capture requests and the resolved slots of a checked body.

use crate::artifact::NumberLocals;
use crate::plan::{BindingPlace, Place, Plan};
use crate::types::{Progress, Resolved, Solution, Solved, Substitution, TypeRef};
use k::builtin::{Bool, Int, List, Map, kequal, list, map};
use starstream_typed_ast::effect::{Capture, CaptureSource};

k::sorts! { CaptureUse; BodySlots; }

#[k::constructors(sort = CaptureUse, result = k::KResult, internal)]
pub enum Use {
    #[k::syntax("#captureUse({origin}, {ty}, {mutable})")]
    Binding {
        origin: Place,
        ty: TypeRef,
        mutable: Bool,
    },
}

#[k::constructors(sort = BodySlots, result = k::KResult, internal)]
pub enum Slots {
    #[k::syntax("#checkedBodySlots({locals}, {site}, {parameters}, {uses}, {layout})")]
    Frame {
        locals: Map<Int, Int>,
        site: Int,
        parameters: Int,
        uses: List<CaptureUse>,
        layout: Map<Int, List<CaptureUse>>,
    },
}

#[k::function(partial, internal)]
pub fn NoteCapture(
    place: k::Term<Place>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for NoteCapture;
    used_capture: (BindingPlace::CaptureAt(site, origin), ty, Solved::Yes(types, Progress::Body(used, warnings, layout, schemes))) =>
        Solved::Yes(types, Progress::Body(used, warnings, RecordCapture(site, origin, ty, false, layout), schemes));
    used_mutable_capture: (BindingPlace::MutableAt(site, origin), ty, Solved::Yes(types, Progress::Body(used, warnings, layout, schemes))) =>
        Solved::Yes(types, Progress::Body(used, warnings, RecordCapture(site, origin, ty, true, layout), schemes));
    #[k::equation(owise)]
    no_capture_use: (_, _, solution) => solution;
}

#[k::function(partial)]
fn RecordCapture(
    site: k::Term<Int>,
    origin: k::Term<Place>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    layout: k::Term<Map<Int, List<CaptureUse>>>,
) -> k::Term<Map<Int, List<CaptureUse>>> {
    RecordHere(
        site,
        origin,
        ty,
        mutable,
        ForwardCapture(origin, ty, layout),
    )
}

#[k::function(partial)]
fn ForwardCapture(
    origin: k::Term<Place>,
    ty: k::Term<TypeRef>,
    layout: k::Term<Map<Int, List<CaptureUse>>>,
) -> k::Term<Map<Int, List<CaptureUse>>>;

k::equations! {
    for ForwardCapture;
    forward_ancestor: (BindingPlace::CaptureAt(parent, origin), ty, layout) => RecordCapture(parent, origin, ty, false, layout);
    forward_mutable_ancestor: (BindingPlace::MutableAt(parent, origin), ty, layout) => RecordCapture(parent, origin, ty, true, layout);
    #[k::equation(owise)]
    origin_in_parent: (_, _, layout) => layout;
}

#[k::function(partial)]
fn RecordHere(
    site: k::Term<Int>,
    origin: k::Term<Place>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    layout: k::Term<Map<Int, List<CaptureUse>>>,
) -> k::Term<Map<Int, List<CaptureUse>>> {
    map::update(
        layout,
        site,
        AppendCapture(CaptureUses(layout, site), origin, ty, mutable),
    )
}

#[k::function(partial)]
fn CaptureUses(
    layout: k::Term<Map<Int, List<CaptureUse>>>,
    site: k::Term<Int>,
) -> k::Term<List<CaptureUse>> {
    map::get_or_default(layout, site, [])
}

#[k::function(partial)]
fn AppendCapture(
    uses: k::Term<List<CaptureUse>>,
    origin: k::Term<Place>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
) -> k::Term<List<CaptureUse>> {
    if UsesOrigin(uses, origin) {
        uses
    } else {
        list::concat(uses, list::item(Use::Binding(origin, ty, mutable)))
    }
}

#[k::function(partial)]
fn UsesOrigin(uses: k::Term<List<CaptureUse>>, origin: k::Term<Place>) -> k::Term<Bool>;

k::equations! {
    for UsesOrigin;
    #[k::requires(kequal::eq(origin, candidate))]
    origin_present: ([Use::Binding(candidate, _, _), ..], origin) => true;
    #[k::requires(!kequal::eq(origin, candidate))]
    check_later_capture: ([Use::Binding(candidate, _, _), rest @ ..], origin) => UsesOrigin(rest, origin);
    no_origin: ([], _) => false;
}

#[k::function(partial, internal)]
pub fn LocalSlot(slots: k::Term<BodySlots>, site: k::Term<Int>) -> k::Term<Int>;

k::equations! {
    for LocalSlot;
    numbered_local: (Slots::Frame(locals, _, _, _, _), site) => map::get(locals, site);
}

#[k::function(partial, internal)]
pub fn HandlerSlots(
    site: k::Term<Int>,
    parameters: k::Term<Int>,
    body: k::Term<Plan>,
    parent: k::Term<BodySlots>,
) -> k::Term<BodySlots>;

k::equations! {
    for HandlerSlots;
    handler_frame: (site, parameters, body, Slots::Frame(_, _, _, _, layout)) =>
        Slots::Frame(NumberLocals(body, map::empty()), site, parameters, CaptureUses(layout, site), layout);
}

#[k::function(partial, internal)]
pub fn CaptureSlot(slots: k::Term<BodySlots>, capture: k::Term<Place>) -> k::Term<Int>;

k::equations! {
    for CaptureSlot;
    same_handler: (Slots::Frame(_, site, parameters, uses, _), BindingPlace::CaptureAt(site, origin)) =>
        CaptureOrdinal(uses, origin, parameters);
    same_mutable_handler: (Slots::Frame(_, site, parameters, uses, _), BindingPlace::MutableAt(site, origin)) =>
        CaptureOrdinal(uses, origin, parameters);
}

#[k::function(partial)]
fn CaptureOrdinal(
    uses: k::Term<List<CaptureUse>>,
    origin: k::Term<Place>,
    index: k::Term<Int>,
) -> k::Term<Int>;

k::equations! {
    for CaptureOrdinal;
    #[k::requires(kequal::eq(origin, candidate))]
    own_argument_ordinal: ([Use::Binding(candidate, _, _), ..], origin, index) => index;
    #[k::requires(!kequal::eq(origin, candidate))]
    next_argument_ordinal: ([Use::Binding(candidate, _, _), rest @ ..], origin, index) => CaptureOrdinal(rest, origin, index + 1);
}

#[k::function(partial, internal)]
pub fn HandlerCaptures(
    slots: k::Term<BodySlots>,
    types: k::Term<Substitution>,
    parent: k::Term<BodySlots>,
) -> k::Term<List<CaptureSource>>;

k::equations! {
    for HandlerCaptures;
    publish_handler_captures: (Slots::Frame(_, _, _, uses, _), types, parent) => CaptureSources(uses, types, parent);
}

#[k::function(partial)]
fn CaptureSources(
    uses: k::Term<List<CaptureUse>>,
    types: k::Term<Substitution>,
    parent: k::Term<BodySlots>,
) -> k::Term<List<CaptureSource>>;

k::equations! {
    for CaptureSources;
    publish_next_use: ([Use::Binding(origin, ty, mutable), rest @ ..], types, parent) =>
        list::concat(list::item(CaptureFrom(origin, ty, mutable, types, parent)), CaptureSources(rest, types, parent));
    all_uses_published: ([], _, _) => [];
}

#[k::function(partial)]
fn CaptureFrom(
    origin: k::Term<Place>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    types: k::Term<Substitution>,
    parent: k::Term<BodySlots>,
) -> k::Term<CaptureSource>;

k::equations! {
    for CaptureFrom;
    argument_source: (BindingPlace::Argument(slot), ty, false, types, _) => Capture::Argument(slot, Resolved(ty, types));
    public_argument_source: (BindingPlace::PublicArgument(slot), ty, false, types, _) => Capture::Argument(slot, Resolved(ty, types));
    local_source: (BindingPlace::Local(site), ty, false, types, parent) => Capture::Local(LocalSlot(parent, site), Resolved(ty, types));
    public_local_source: (BindingPlace::PublicLocal(site), ty, false, types, parent) => Capture::Local(LocalSlot(parent, site), Resolved(ty, types));
    inherited_source: (origin @ BindingPlace::CaptureAt(_, _), ty, false, types, parent) =>
        Capture::Inherited(CaptureSlot(parent, origin), Resolved(ty, types));
    mutable_local_source: (BindingPlace::Local(site), ty, true, types, parent) =>
        Capture::LocalPlace(LocalSlot(parent, site), Resolved(ty, types));
    mutable_public_local_source: (BindingPlace::PublicLocal(site), ty, true, types, parent) =>
        Capture::LocalPlace(LocalSlot(parent, site), Resolved(ty, types));
    inherited_place_source: (origin @ BindingPlace::MutableAt(_, _), ty, true, types, parent) =>
        Capture::InheritedPlace(CaptureSlot(parent, origin), Resolved(ty, types));
}
