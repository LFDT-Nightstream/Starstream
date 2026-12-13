//! Pure lexical type-scheme operations over the checker's inference types.

use k::builtin::{Int, List, Map, Set, list, map, set, string};
#[cfg(typecheck_mode = "schemes")]
use starstream_typed_ast::value_type::ValueType;

#[cfg(typecheck_mode = "schemes")]
use crate::types::Resolved;
use crate::types::{
    CheckProgress, Expected, Progress, RefMembers, Solution, Solved, Substitution, TypeRef,
    TypeRefs, Types,
};

k::sorts! { TypeScheme; TypeRewrite; LexicalCheckState; LexicalSchemeScope; SchemeUseKind; PendingSchemeUse; }

#[cfg(typecheck_mode = "schemes")]
k::sorts! { CheckedSchemeUse; CheckedSchemeDeclaration; }

#[k::constructors(sort = TypeScheme, result = k::KResult, internal)]
pub enum Scheme {
    #[k::syntax("#lexicalTypeScheme({template}, {quantified})")]
    Lexical {
        template: TypeRef,
        quantified: Map<Int, Int>,
    },
}

#[k::constructors(sort = TypeRewrite, result = k::KResult)]
enum Rewrite {
    #[k::syntax("#zonkLexicalType({bindings})")]
    Zonk { bindings: Map<Int, TypeRef> },
    #[k::syntax("#instantiateLexicalType({quantified}, {site})")]
    Instantiate {
        quantified: Map<Int, Int>,
        site: Int,
    },
}

#[k::function(partial, internal)]
pub fn ZonkType(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<TypeRef>;

k::equations! {
    for ZonkType;
    zonk_type_representatives: (ty, Types::Substitution(bindings, _)) =>
        RewriteType(ty, Rewrite::Zonk(bindings));
}

#[k::function(partial)]
fn RewriteType(ty: k::Term<TypeRef>, rewrite: k::Term<TypeRewrite>) -> k::Term<TypeRef>;

#[k::function(partial)]
fn RewriteMembers(members: k::Term<TypeRefs>, rewrite: k::Term<TypeRewrite>) -> k::Term<TypeRefs>;

k::equations! {
    for RewriteType;
    #[k::requires(map::in_keys(id, bindings))]
    follow_zonk_binding: (Expected::Inferred(id), rewrite @ Rewrite::Zonk(bindings)) =>
        RewriteType(map::get(bindings, id), rewrite);
    #[k::requires(!map::in_keys(id, bindings))]
    keep_zonk_representative: (ty @ Expected::Inferred(id), Rewrite::Zonk(bindings)) => ty;
    #[k::requires(map::in_keys(id, quantified))]
    rename_quantified_variable: (Expected::Inferred(id), Rewrite::Instantiate(quantified, site)) =>
        Expected::Inferred(InstanceVariable(site, map::get(quantified, id)));
    #[k::requires(!map::in_keys(id, quantified))]
    share_unquantified_variable: (ty @ Expected::Inferred(id), Rewrite::Instantiate(quantified, _)) => ty;
    rewrite_product_types: (Expected::Product(members), rewrite) =>
        Expected::Product(RewriteMembers(members, rewrite));
    rewrite_prelude_arguments: (Expected::PreludeEnum(kind, arguments), rewrite) =>
        Expected::PreludeEnum(kind, RewriteMembers(arguments, rewrite));
    keep_closed_value_type: (ty @ Expected::Fixed(_), _) => ty;
    keep_closed_declared_enum: (ty @ Expected::DeclaredEnum(_, _, _), _) => ty;
    keep_closed_record_declaration: (ty @ Expected::NamedRecord(_, _), _) => ty;
}

k::equations! {
    for RewriteMembers;
    rewrite_next_member: (RefMembers::More(head, rest), rewrite) =>
        RefMembers::More(RewriteType(head, rewrite), RewriteMembers(rest, rewrite));
    rewrite_empty_members: (RefMembers::End(), _) => RefMembers::End();
}

#[k::function(partial, internal)]
pub fn FreeTypeRepresentatives(
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<Set<Int>> {
    set::from_list(TemplateVariables(ZonkType(ty, types)))
}

#[k::function(partial)]
fn TemplateVariables(ty: k::Term<TypeRef>) -> k::Term<List<Int>>;

#[k::function(partial)]
fn MemberVariables(members: k::Term<TypeRefs>) -> k::Term<List<Int>>;

k::equations! {
    for TemplateVariables;
    representative_id: (Expected::Inferred(id)) => list::item(id);
    product_variables: (Expected::Product(members)) => MemberVariables(members);
    prelude_variables: (Expected::PreludeEnum(_, arguments)) => MemberVariables(arguments);
    closed_fixed_type: (Expected::Fixed(_)) => [];
    closed_declared_enum_type: (Expected::DeclaredEnum(_, _, _)) => [];
    closed_record_type: (Expected::NamedRecord(_, _)) => [];
}

k::equations! {
    for MemberVariables;
    next_member_variables: (RefMembers::More(head, rest)) =>
        list::concat(TemplateVariables(head), MemberVariables(rest));
    no_member_variables: (RefMembers::End()) => [];
}

// Remove template-bound variables before walking the current substitution.
// A free leaf that later becomes an alias still belongs to the environment.
#[k::function(partial, internal)]
pub fn FreeSchemeRepresentatives(
    scheme: k::Term<TypeScheme>,
    types: k::Term<Substitution>,
) -> k::Term<Set<Int>>;

k::equations! {
    for FreeSchemeRepresentatives;
    free_scheme_representatives: (Scheme::Lexical(template, quantified), types) =>
        CurrentRepresentatives(TemplateVariables(template), quantified, types);
}

#[k::function(partial)]
fn CurrentRepresentatives(
    ids: k::Term<List<Int>>,
    quantified: k::Term<Map<Int, Int>>,
    types: k::Term<Substitution>,
) -> k::Term<Set<Int>>;

k::equations! {
    for CurrentRepresentatives;
    #[k::requires(map::in_keys(id, quantified))]
    skip_quantified_representative: ([id, rest @ ..], quantified, types) =>
        CurrentRepresentatives(rest, quantified, types);
    #[k::requires(!map::in_keys(id, quantified))]
    refresh_next_representative: ([id, rest @ ..], quantified, types) =>
        set::union(FreeTypeRepresentatives(Expected::Inferred(id), types), CurrentRepresentatives(rest, quantified, types));
    no_representatives_to_refresh: ([], _, _) => set::empty();
}

// `environment` consists of the current free representatives of all active
// lexical schemes. The solver already propagates integer constraints to
// representatives during unification.
#[k::function(partial, internal)]
pub fn GeneralizeType(
    ty: k::Term<TypeRef>,
    environment: k::Term<Set<Int>>,
    types: k::Term<Substitution>,
) -> k::Term<TypeScheme>;

k::equations! {
    for GeneralizeType;
    generalize_solved_type: (ty, environment, types @ Types::Substitution(_, integers)) =>
        Quantify(ZonkType(ty, types), set::union(environment, integers));
}

#[k::function(partial)]
fn Quantify(template: k::Term<TypeRef>, excluded: k::Term<Set<Int>>) -> k::Term<TypeScheme> {
    Scheme::Lexical(
        template,
        QuantifierOrdinals(TemplateVariables(template), excluded, map::empty()),
    )
}

#[k::function(partial)]
fn QuantifierOrdinals(
    ids: k::Term<List<Int>>,
    excluded: k::Term<Set<Int>>,
    quantified: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for QuantifierOrdinals;
    #[k::requires(set::contains(id, excluded) || map::in_keys(id, quantified))]
    skip_unquantified_or_known_representative: ([id, rest @ ..], excluded, quantified) =>
        QuantifierOrdinals(rest, excluded, quantified);
    #[k::equation(owise)]
    add_first_occurrence_ordinal: ([id, rest @ ..], excluded, quantified) =>
        QuantifierOrdinals(rest, excluded, map::update(quantified, id, map::size(quantified)));
    complete_quantifier_ordinals: ([], _, quantified) => quantified;
}

// A caller supplies a unique nonnegative site for each lexical read or write.
// Renaming is simultaneous, so an occurrence is never renamed twice.
#[k::function(partial, internal)]
pub fn InstantiateType(scheme: k::Term<TypeScheme>, site: k::Term<Int>) -> k::Term<TypeRef>;

k::equations! {
    for InstantiateType;
    #[k::requires(site >= 0)]
    instantiate_at_use_site: (Scheme::Lexical(template, quantified), site) =>
        RewriteType(template, Rewrite::Instantiate(quantified, site));
}

// Reserve negative IDs for scheme instances. On each diagonal s = site + ordinal,
// s² + site lies between s² and s² + s, disjoint from every other diagonal.
#[k::function(total)]
fn InstanceVariable(site: k::Term<Int>, ordinal: k::Term<Int>) -> k::Term<Int> {
    let diagonal = site + ordinal;
    0 - 1 - diagonal * diagonal - site
}

#[k::function(total, internal)]
pub fn ActiveLexicalSchemes(solution: k::Term<Solution>) -> k::Term<Map<Int, TypeScheme>>;

#[k::function(total)]
fn ProgressSchemes(progress: k::Term<CheckProgress>) -> k::Term<Map<Int, TypeScheme>>;

#[k::function(total, internal)]
pub fn SaveLexicalSchemes(solution: k::Term<Solution>) -> k::Term<LexicalSchemeScope>;

#[k::function(total)]
fn ProgressSchemeScope(progress: k::Term<CheckProgress>) -> k::Term<LexicalSchemeScope>;

k::equations! {
    for ActiveLexicalSchemes;
    schemes_after_success: (Solved::Yes(_, progress)) => ProgressSchemes(progress);
    schemes_after_error: (Solved::Error(_, progress)) => ProgressSchemes(progress);
}

k::equations! {
    for ProgressSchemes;
    active_body_schemes: (Progress::Body(_, _, _, SchemeProgress::Active(schemes, _, _))) => schemes;
}

k::equations! {
    for SaveLexicalSchemes;
    save_schemes_after_success: (Solved::Yes(_, progress)) => ProgressSchemeScope(progress);
    save_schemes_after_error: (Solved::Error(_, progress)) => ProgressSchemeScope(progress);
}

k::equations! {
    for ProgressSchemeScope;
    active_body_scheme_scope: (Progress::Body(_, _, _, SchemeProgress::Active(schemes, order, _))) =>
        SchemeScope::Snapshot(schemes, order);
}

// Both hidden outer bindings and visible bindings contribute free variables.
// The environment is indexed by declaration slot, independent of source names.
#[k::function(partial)]
fn FreeLexicalSchemes(
    order: k::Term<List<Int>>,
    schemes: k::Term<Map<Int, TypeScheme>>,
    types: k::Term<Substitution>,
) -> k::Term<Set<Int>>;

k::equations! {
    for FreeLexicalSchemes;
    next_scheme_environment_free: ([slot, rest @ ..], schemes, types) =>
        set::union(FreeSchemeRepresentatives(map::get(schemes, slot), types), FreeLexicalSchemes(rest, schemes, types));
    no_scheme_environment_free: ([], _, _) => set::empty();
}

// Push only after collecting the initializer or preceding pattern constraints.
// Lexical slots are unique within a body.
#[k::function(partial, internal)]
pub fn PushLexicalScheme(
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for PushLexicalScheme;
    generalize_lexical_declaration: (slot, ty, Solved::Yes(types, Progress::Body(used, warnings, captures,
            SchemeProgress::Active(schemes, order, uses)))) =>
        Solved::Yes(types, Progress::Body(used, warnings, captures, SchemeProgress::Active(
            map::update(schemes, slot, GeneralizeType(ty, FreeLexicalSchemes(order, schemes, types), types)),
            list::concat(list::item(slot), order), uses)));
    do_not_push_after_problem: (_, _, failure @ Solved::Error(_, _)) => failure;
}

// A read or write already resolved to a known declaration slot supplies its
// unique syntax site. The place remains the original declaration slot.
#[k::function(partial, internal)]
pub fn InstantiateLexicalSlot(
    slot: k::Term<Int>,
    site: k::Term<Int>,
    solution: k::Term<Solution>,
) -> k::Term<TypeRef>;

k::equations! {
    for InstantiateLexicalSlot;
    #[k::requires(map::in_keys(slot, schemes))]
    instantiate_active_declaration: (slot, site, Solved::Yes(_, Progress::Body(_, _, _, SchemeProgress::Active(schemes, _, _)))) =>
        InstantiateType(map::get(schemes, slot), site);
}

// Exit a lexical scope with the entry snapshot. Keep the substitutions and
// all checking effects collected by the scoped continuation.
#[k::function(total, internal)]
pub fn RestoreLexicalSchemes(
    entry: k::Term<LexicalSchemeScope>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for RestoreLexicalSchemes;
    restore_successful_scope: (SchemeScope::Snapshot(schemes, order),
            Solved::Yes(types, Progress::Body(used, warnings, captures, SchemeProgress::Active(_, _, uses)))) =>
        Solved::Yes(types, Progress::Body(used, warnings, captures, SchemeProgress::Active(schemes, order, uses)));
    restore_rejected_scope: (SchemeScope::Snapshot(schemes, order),
            Solved::Error(reason, Progress::Body(used, warnings, captures, SchemeProgress::Active(_, _, uses)))) =>
        Solved::Error(reason, Progress::Body(used, warnings, captures, SchemeProgress::Active(schemes, order, uses)));
}

#[k::constructors(sort = LexicalSchemeScope, result = k::KResult, internal)]
pub enum SchemeScope {
    #[k::syntax("#schemeScope({schemes}, {order})")]
    Snapshot {
        schemes: Map<Int, TypeScheme>,
        order: List<Int>,
    },
}

#[k::constructors(sort = LexicalCheckState, result = k::KResult, internal)]
pub enum SchemeProgress {
    #[k::syntax("#schemeProgress({schemes}, {order}, {uses})")]
    Active {
        schemes: Map<Int, TypeScheme>,
        order: List<Int>,
        uses: List<PendingSchemeUse>,
    },
}

#[k::constructors(sort = SchemeUseKind, result = k::KResult, internal)]
pub enum SchemeUse {
    #[k::syntax("#schemeRead")]
    Read(),
    #[k::syntax("#schemeWrite")]
    Write(),
}

#[cfg(typecheck_mode = "schemes")]
#[k::constructors(sort = PendingSchemeUse, result = k::KResult, internal)]
pub enum PendingUse {
    #[k::syntax("#pendingSchemeDeclaration({slot}, {name}, {ty})")]
    Declaration {
        slot: Int,
        name: string::String,
        ty: TypeRef,
    },
    #[k::syntax("#pendingSchemeUse({slot}, {site}, {kind}, {ty})")]
    Use {
        slot: Int,
        site: Int,
        kind: SchemeUseKind,
        ty: TypeRef,
    },
}

#[cfg(typecheck_mode = "schemes")]
#[k::constructors(sort = CheckedSchemeDeclaration, result = k::KResult, internal)]
pub enum ObservedDeclaration {
    #[k::syntax("#checkedSchemeDeclaration({slot}, {name}, {ty})")]
    Declaration {
        slot: Int,
        name: string::String,
        ty: ValueType,
    },
}

#[k::function(total, internal)]
pub fn NoteSchemeDeclaration(
    slot: k::Term<Int>,
    name: k::Term<string::String>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for NoteSchemeDeclaration;
    record_scheme_declaration: (slot, name, ty, Solved::Yes(types, Progress::Body(used, warnings, captures,
            SchemeProgress::Active(schemes, order, observations)))) =>
        Solved::Yes(types, Progress::Body(used, warnings, captures, SchemeProgress::Active(schemes, order,
            list::concat(observations, list::item(PendingUse::Declaration(slot, name, ty))))));
    no_scheme_declaration_after_error: (_, _, _, error @ Solved::Error(_, _)) => error;
}

#[cfg(not(typecheck_mode = "schemes"))]
k::equations! {
    for NoteSchemeDeclaration;
    omit_scheme_declaration_outside_observer: (_, _, _, solution) => solution;
}

#[cfg(typecheck_mode = "schemes")]
#[k::constructors(sort = CheckedSchemeUse, result = k::KResult, internal)]
pub enum ObservedUse {
    #[k::syntax("#checkedSchemeUse({slot}, {site}, {kind}, {ty})")]
    Use {
        slot: Int,
        site: Int,
        kind: SchemeUseKind,
        ty: ValueType,
    },
}

#[k::function(total, internal)]
pub fn NoteSchemeUse(
    slot: k::Term<Int>,
    site: k::Term<Int>,
    kind: k::Term<SchemeUseKind>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for NoteSchemeUse;
    append_checked_lexical_use: (slot, site, kind, ty, Solved::Yes(types, Progress::Body(used, warnings, captures,
            SchemeProgress::Active(schemes, order, uses)))) =>
        Solved::Yes(types, Progress::Body(used, warnings, captures, SchemeProgress::Active(schemes, order,
            list::concat(uses, list::item(PendingUse::Use(slot, site, kind, ty))))));
    no_use_after_failure: (_, _, _, _, failure @ Solved::Error(_, _)) => failure;
}

#[cfg(not(typecheck_mode = "schemes"))]
k::equations! {
    for NoteSchemeUse;
    omit_use_receipt_outside_observer: (_, _, _, _, solution) => solution;
}

#[cfg(typecheck_mode = "schemes")]
#[k::function(partial, internal)]
pub fn CheckedSchemeUses(solution: k::Term<Solution>) -> k::Term<List<CheckedSchemeUse>>;

#[cfg(typecheck_mode = "schemes")]
#[k::function(partial)]
fn ResolveSchemeUses(
    uses: k::Term<List<PendingSchemeUse>>,
    types: k::Term<Substitution>,
) -> k::Term<List<CheckedSchemeUse>>;

#[cfg(typecheck_mode = "schemes")]
#[k::function(partial, internal)]
pub fn CheckedSchemeDeclarations(
    solution: k::Term<Solution>,
) -> k::Term<List<CheckedSchemeDeclaration>>;

#[cfg(typecheck_mode = "schemes")]
#[k::function(partial)]
fn ResolveSchemeDeclarations(
    observations: k::Term<List<PendingSchemeUse>>,
    types: k::Term<Substitution>,
) -> k::Term<List<CheckedSchemeDeclaration>>;

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for CheckedSchemeDeclarations;
    resolve_successful_scheme_declarations: (Solved::Yes(types, Progress::Body(_, _, _, SchemeProgress::Active(_, _, observations)))) =>
        ResolveSchemeDeclarations(observations, types);
    no_resolved_declarations_on_failure: (Solved::Error(_, _)) => [];
}

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for ResolveSchemeDeclarations;
    resolve_next_scheme_declaration: ([PendingUse::Declaration(slot, name, ty), rest @ ..], types) =>
        list::concat(list::item(ObservedDeclaration::Declaration(slot, name, Resolved(ty, types))),
            ResolveSchemeDeclarations(rest, types));
    skip_scheme_use_at_declaration_projection: ([PendingUse::Use(_, _, _, _), rest @ ..], types) =>
        ResolveSchemeDeclarations(rest, types);
    no_scheme_declarations_to_resolve: ([], _) => [];
}

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for CheckedSchemeUses;
    resolve_successful_scheme_uses: (Solved::Yes(types, Progress::Body(_, _, _, SchemeProgress::Active(_, _, uses)))) =>
        ResolveSchemeUses(uses, types);
    no_resolved_uses_on_failure: (Solved::Error(_, _)) => [];
}

#[cfg(typecheck_mode = "schemes")]
k::equations! {
    for ResolveSchemeUses;
    resolve_next_scheme_use: ([PendingUse::Use(slot, site, kind, ty), rest @ ..], types) =>
        list::concat(list::item(ObservedUse::Use(slot, site, kind, Resolved(ty, types))),
            ResolveSchemeUses(rest, types));
    skip_scheme_declaration_at_use_projection: ([PendingUse::Declaration(_, _, _), rest @ ..], types) => ResolveSchemeUses(rest, types);
    no_scheme_uses_to_resolve: ([], _) => [];
}
