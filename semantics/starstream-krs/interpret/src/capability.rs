//! Check unsupported features before lowering executable guest bodies.

use k::builtin::{Bool, List, kequal};
use starstream_typed_ast::aggregate::{Arm, TypedVariantArm};
use starstream_typed_ast::effect::{Handler, TypedHandler};
use starstream_typed_ast::module_graph::{Module, TypedModule};
use starstream_typed_ast::token::{Member, TypedTokenMember};
use starstream_typed_ast::utxo::{ResourceMethod, TypedResourceMethod, TypedUtxoPart, UtxoPart};
use starstream_typed_ast::{
    Body, Definition, Expr, Program, TypedBody, TypedDefinition, TypedExpression,
};

k::sorts! { FeatureQuery; }

#[k::constructors(sort = FeatureQuery, result = k::KResult, internal)]
pub enum Probe {
    #[k::syntax("#findFunctionValue")]
    FunctionValue(),
    #[k::syntax("#findClauseYield")]
    ClauseYield(),
    #[k::syntax("#insideClause")]
    InsideClause(),
}

// A protected subject may suspend. A clause would also need to save the
// pending raiser and its result destination, which snapshots cannot encode.
#[k::function(total)]
fn EnterClause(query: k::Term<FeatureQuery>) -> k::Term<FeatureQuery> {
    if kequal::eq(query, Probe::FunctionValue()) {
        query
    } else {
        Probe::InsideClause()
    }
}

#[k::function(total, internal)]
pub fn ModulesContain(
    modules: k::Term<List<TypedModule>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn DefinitionsContain(
    definitions: k::Term<List<TypedDefinition>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn DefinitionContains(
    definition: k::Term<TypedDefinition>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn UtxoPartsContain(
    parts: k::Term<List<TypedUtxoPart>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn UtxoPartContains(part: k::Term<TypedUtxoPart>, query: k::Term<FeatureQuery>) -> k::Term<Bool>;

#[k::function(total)]
fn ResourceMethodsContain(
    methods: k::Term<List<TypedResourceMethod>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn TokenMembersContain(
    members: k::Term<List<TypedTokenMember>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn BodyContains(body: k::Term<TypedBody>, query: k::Term<FeatureQuery>) -> k::Term<Bool>;

#[k::function(total)]
fn ArmsContain(arms: k::Term<List<TypedVariantArm>>, query: k::Term<FeatureQuery>)
-> k::Term<Bool>;

#[k::function(total)]
fn HandlersContain(
    handlers: k::Term<List<TypedHandler>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn ExpressionContains(
    expr: k::Term<TypedExpression>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

#[k::function(total)]
fn ExpressionsContain(
    expressions: k::Term<List<TypedExpression>>,
    query: k::Term<FeatureQuery>,
) -> k::Term<Bool>;

k::equations! {
    for ModulesContain;
    no_modules: ([], _) => false;
    source_module: ([Module::Module(_, Program::Definitions(definitions), _), rest @ ..], query) =>
        DefinitionsContain(definitions, query) || ModulesContain(rest, query);
    linked_module: ([Module::Linked(_, Program::Definitions(definitions), _, _), rest @ ..], query) =>
        DefinitionsContain(definitions, query) || ModulesContain(rest, query);
    wasm_module: ([Module::Wasm(_, _), rest @ ..], query) => ModulesContain(rest, query);
}

k::equations! {
    for DefinitionsContain;
    no_definitions: ([], _) => false;
    next_definition: ([definition, rest @ ..], query) =>
        DefinitionContains(definition, query) || DefinitionsContain(rest, query);
}

k::equations! {
    for DefinitionContains;
    script_body: (Definition::Script(_, _, _, body), query) => BodyContains(body, query);
    helper_body: (Definition::Helper(_, _, _, body), query) => BodyContains(body, query);
    test_body: (Definition::Test(_, body), query) => BodyContains(body, query);
    utxo_parts: (Definition::Utxo(_, _, parts), query) => UtxoPartsContain(parts, query);
    token_members: (Definition::Token(_, _, members), query) => TokenMembersContain(members, query);
    #[k::equation(owise)]
    no_executable_body: (_, _) => false;
}

k::equations! {
    for UtxoPartsContain;
    no_utxo_parts: ([], _) => false;
    next_utxo_part: ([part, rest @ ..], query) =>
        UtxoPartContains(part, query) || UtxoPartsContain(rest, query);
}

k::equations! {
    for UtxoPartContains;
    constructor_body: (UtxoPart::Constructor(_, _, body), query) => BodyContains(body, query);
    private_method: (UtxoPart::PrivateMethod(_, ResourceMethod::Method(_, _, _, body)), query) => BodyContains(body, query);
    public_method: (UtxoPart::PublicMethod(ResourceMethod::Method(_, _, _, body)), query) => BodyContains(body, query);
    abi_methods: (UtxoPart::AbiImplementation(_, methods, _), query) => ResourceMethodsContain(methods, query);
}

k::equations! {
    for ResourceMethodsContain;
    no_resource_methods: ([], _) => false;
    next_resource_method: ([ResourceMethod::Method(_, _, _, body), rest @ ..], query) =>
        BodyContains(body, query) || ResourceMethodsContain(rest, query);
}

k::equations! {
    for TokenMembersContain;
    no_token_members: ([], _) => false;
    next_token_member: ([Member::Member(_, _, _, _, body), rest @ ..], query) =>
        BodyContains(body, query) || TokenMembersContain(rest, query);
}

k::equations! {
    for BodyContains;
    bind_value: (Body::LetValue(_, _, _, _, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    bind_primitive: (Body::Let(_, _, _, _, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    bind_resource: (Body::LetResource(_, _, _, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    call_statement: (Body::Call(_, args, _, _, next), query) =>
        ExpressionsContain(args, query) || BodyContains(next, query);
    storage_write: (Body::StorageWrite(_, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    assign_capture: (Body::AssignCapture(_, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    assign_local: (Body::Assign(_, value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    discard: (Body::Discard(value, next), query) =>
        ExpressionContains(value, query) || BodyContains(next, query);
    yield_continuation: (Body::Yield(_, next), query) =>
        kequal::eq(query, Probe::InsideClause()) || BodyContains(next, query);
    resume: (Body::Resume(), _) => false;
    tail_value: (Body::Tail(value), query) => ExpressionContains(value, query);
    return_value: (Body::Return(value), query) => ExpressionContains(value, query);
    terminal: (Body::UnreachableSuffix(terminal, _), query) => BodyContains(terminal, query);
    branches: (Body::If(condition, yes, no), query) =>
        ExpressionContains(condition, query) || BodyContains(yes, query) || BodyContains(no, query);
    branches_and_next: (Body::IfThen(condition, yes, no, next), query) =>
        ExpressionContains(condition, query) || BodyContains(yes, query) ||
        BodyContains(no, query) || BodyContains(next, query);
    match_arms: (Body::MatchVariants(subject, arms), query) =>
        ExpressionContains(subject, query) || ArmsContain(arms, query);
    loop_body: (Body::While(condition, body, next), query) =>
        ExpressionContains(condition, query) || BodyContains(body, query) || BodyContains(next, query);
    try_body: (Body::TryWith(subject, handlers, next), query) =>
        BodyContains(subject, query) || HandlersContain(handlers, query) || BodyContains(next, query);
}

k::equations! {
    for ArmsContain;
    no_arms: ([], _) => false;
    case_arm: ([Arm::Case(_, _, body), rest @ ..], query) => BodyContains(body, query) || ArmsContain(rest, query);
    default_arm: ([Arm::Default(body), rest @ ..], query) => BodyContains(body, query) || ArmsContain(rest, query);
}

k::equations! {
    for HandlersContain;
    no_handlers: ([], _) => false;
    scoped_handler: ([Handler::Clause(_, _, _, body), rest @ ..], query) =>
        BodyContains(body, EnterClause(query)) || HandlersContain(rest, query);
    capturing_handler: ([Handler::CapturingClause(_, _, _, _, body), rest @ ..], query) =>
        BodyContains(body, EnterClause(query)) || HandlersContain(rest, query);
}

k::equations! {
    for ExpressionContains;
    function_reference: (Expr::FunctionReference(_, _, _), query) => kequal::eq(query, Probe::FunctionValue());
    block_value: (Expr::Block(body, _), query) => BodyContains(body, query);
    resource_upcast: (Expr::ResourceUpcast(value, _), query) => ExpressionContains(value, query);
    record: (Expr::Record(fields, _), query) => ExpressionsContain(fields, query);
    record_field: (Expr::RecordField(receiver, _, _), query) => ExpressionContains(receiver, query);
    tuple: (Expr::Tuple(members, _), query) => ExpressionsContain(members, query);
    tuple_element: (Expr::TupleElement(tuple, _, _), query) => ExpressionContains(tuple, query);
    variant: (Expr::Variant(_, fields, _), query) => ExpressionsContain(fields, query);
    call: (Expr::Call(_, arguments, _, _), query) => ExpressionsContain(arguments, query);
    method_call: (Expr::MethodCall(receiver, _, arguments, _, _), query) =>
        ExpressionContains(receiver, query) || ExpressionsContain(arguments, query);
    abi_probe: (Expr::HasAbi(receiver, _, _), query) => ExpressionContains(receiver, query);
    abi_narrowing: (Expr::NarrowedAbi(source, _), query) => ExpressionContains(source, query);
    conditional: (Expr::If(condition, yes, no, _), query) =>
        ExpressionContains(condition, query) || ExpressionContains(yes, query) || ExpressionContains(no, query);
    emit: (Expr::Emit(_, arguments), query) => ExpressionsContain(arguments, query);
    raise: (Expr::Raise(_, arguments, _), query) => ExpressionsContain(arguments, query);
    disclose: (Expr::Disclose(value), query) => ExpressionContains(value, query);
    negate: (Expr::Negate(_, value), query) => ExpressionContains(value, query);
    binary: (Expr::Binary(_, _, left, right), query) => ExpressionContains(left, query) || ExpressionContains(right, query);
    #[k::equation(owise)]
    leaf: (_, _) => false;
}

k::equations! {
    for ExpressionsContain;
    no_expressions: ([], _) => false;
    next_expression: ([value, rest @ ..], query) => ExpressionContains(value, query) || ExpressionsContain(rest, query);
}
