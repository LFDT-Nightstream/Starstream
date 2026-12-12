//! Check for function values before preparing executable guest bodies.

use k::builtin::{Bool, List};
use starstream_typed_ast::aggregate::{Arm, TypedVariantArm};
use starstream_typed_ast::effect::{Handler, TypedHandler};
use starstream_typed_ast::module_graph::{Module, TypedModule};
use starstream_typed_ast::token::{Member, TypedTokenMember};
use starstream_typed_ast::utxo::{ResourceMethod, TypedResourceMethod, TypedUtxoPart, UtxoPart};
use starstream_typed_ast::{
    Body, Definition, Expr, Program, TypedBody, TypedDefinition, TypedExpression,
};

#[k::function(total, internal)]
pub fn ModulesNeedFunctionValues(modules: k::Term<List<TypedModule>>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn DefinitionsNeedFunctionValues(definitions: k::Term<List<TypedDefinition>>) -> k::Term<Bool>;

#[k::function(total)]
fn DefinitionNeedsFunctionValues(definition: k::Term<TypedDefinition>) -> k::Term<Bool>;

#[k::function(total)]
fn UtxoPartsNeedFunctionValues(parts: k::Term<List<TypedUtxoPart>>) -> k::Term<Bool>;

#[k::function(total)]
fn UtxoPartNeedsFunctionValues(part: k::Term<TypedUtxoPart>) -> k::Term<Bool>;

#[k::function(total)]
fn ResourceMethodsNeedFunctionValues(methods: k::Term<List<TypedResourceMethod>>) -> k::Term<Bool>;

#[k::function(total)]
fn TokenMembersNeedFunctionValues(members: k::Term<List<TypedTokenMember>>) -> k::Term<Bool>;

#[k::function(total)]
fn BodyNeedsFunctionValues(body: k::Term<TypedBody>) -> k::Term<Bool>;

#[k::function(total)]
fn ArmsNeedFunctionValues(arms: k::Term<List<TypedVariantArm>>) -> k::Term<Bool>;

#[k::function(total)]
fn HandlersNeedFunctionValues(handlers: k::Term<List<TypedHandler>>) -> k::Term<Bool>;

#[k::function(total)]
fn ExpressionNeedsFunctionValues(expr: k::Term<TypedExpression>) -> k::Term<Bool>;

#[k::function(total)]
fn ExpressionsNeedFunctionValues(expressions: k::Term<List<TypedExpression>>) -> k::Term<Bool>;

k::equations! {
    for ModulesNeedFunctionValues;
    no_modules: ([]) => false;
    source_module: ([Module::Module(_, Program::Definitions(definitions), _), rest @ ..]) =>
        DefinitionsNeedFunctionValues(definitions) || ModulesNeedFunctionValues(rest);
    linked_module: ([Module::Linked(_, Program::Definitions(definitions), _, _), rest @ ..]) =>
        DefinitionsNeedFunctionValues(definitions) || ModulesNeedFunctionValues(rest);
    wasm_module: ([Module::Wasm(_, _), rest @ ..]) => ModulesNeedFunctionValues(rest);
}

k::equations! {
    for DefinitionsNeedFunctionValues;
    no_definitions: ([]) => false;
    next_definition: ([definition, rest @ ..]) =>
        DefinitionNeedsFunctionValues(definition) || DefinitionsNeedFunctionValues(rest);
}

k::equations! {
    for DefinitionNeedsFunctionValues;
    script_body: (Definition::Script(_, _, _, body)) => BodyNeedsFunctionValues(body);
    helper_body: (Definition::Helper(_, _, _, body)) => BodyNeedsFunctionValues(body);
    test_body: (Definition::Test(_, body)) => BodyNeedsFunctionValues(body);
    utxo_parts: (Definition::Utxo(_, _, parts)) => UtxoPartsNeedFunctionValues(parts);
    token_members: (Definition::Token(_, _, members)) => TokenMembersNeedFunctionValues(members);
    #[k::equation(owise)]
    no_executable_body: (_) => false;
}

k::equations! {
    for UtxoPartsNeedFunctionValues;
    no_utxo_parts: ([]) => false;
    next_utxo_part: ([part, rest @ ..]) =>
        UtxoPartNeedsFunctionValues(part) || UtxoPartsNeedFunctionValues(rest);
}

k::equations! {
    for UtxoPartNeedsFunctionValues;
    constructor_body: (UtxoPart::Constructor(_, _, body)) => BodyNeedsFunctionValues(body);
    private_method: (UtxoPart::PrivateMethod(_, ResourceMethod::Method(_, _, _, body))) => BodyNeedsFunctionValues(body);
    public_method: (UtxoPart::PublicMethod(ResourceMethod::Method(_, _, _, body))) => BodyNeedsFunctionValues(body);
    abi_methods: (UtxoPart::AbiImplementation(_, methods, _)) => ResourceMethodsNeedFunctionValues(methods);
}

k::equations! {
    for ResourceMethodsNeedFunctionValues;
    no_resource_methods: ([]) => false;
    next_resource_method: ([ResourceMethod::Method(_, _, _, body), rest @ ..]) =>
        BodyNeedsFunctionValues(body) || ResourceMethodsNeedFunctionValues(rest);
}

k::equations! {
    for TokenMembersNeedFunctionValues;
    no_token_members: ([]) => false;
    next_token_member: ([Member::Member(_, _, _, _, body), rest @ ..]) =>
        BodyNeedsFunctionValues(body) || TokenMembersNeedFunctionValues(rest);
}

k::equations! {
    for BodyNeedsFunctionValues;
    bind_value: (Body::LetValue(_, _, _, _, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    bind_primitive: (Body::Let(_, _, _, _, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    bind_resource: (Body::LetResource(_, _, _, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    call_statement: (Body::Call(_, args, _, _, next)) =>
        ExpressionsNeedFunctionValues(args) || BodyNeedsFunctionValues(next);
    storage_write: (Body::StorageWrite(_, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    assign_capture: (Body::AssignCapture(_, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    assign_local: (Body::Assign(_, value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    discard: (Body::Discard(value, next)) =>
        ExpressionNeedsFunctionValues(value) || BodyNeedsFunctionValues(next);
    yield_continuation: (Body::Yield(_, next)) => BodyNeedsFunctionValues(next);
    resume: (Body::Resume()) => false;
    tail_value: (Body::Tail(value)) => ExpressionNeedsFunctionValues(value);
    return_value: (Body::Return(value)) => ExpressionNeedsFunctionValues(value);
    terminal: (Body::UnreachableSuffix(terminal, _)) => BodyNeedsFunctionValues(terminal);
    branches: (Body::If(condition, yes, no)) =>
        ExpressionNeedsFunctionValues(condition) || BodyNeedsFunctionValues(yes) || BodyNeedsFunctionValues(no);
    branches_and_next: (Body::IfThen(condition, yes, no, next)) =>
        ExpressionNeedsFunctionValues(condition) || BodyNeedsFunctionValues(yes) ||
        BodyNeedsFunctionValues(no) || BodyNeedsFunctionValues(next);
    match_arms: (Body::MatchVariants(subject, arms)) =>
        ExpressionNeedsFunctionValues(subject) || ArmsNeedFunctionValues(arms);
    loop_body: (Body::While(condition, body, next)) =>
        ExpressionNeedsFunctionValues(condition) || BodyNeedsFunctionValues(body) || BodyNeedsFunctionValues(next);
    try_body: (Body::TryWith(subject, handlers, next)) =>
        BodyNeedsFunctionValues(subject) || HandlersNeedFunctionValues(handlers) || BodyNeedsFunctionValues(next);
}

k::equations! {
    for ArmsNeedFunctionValues;
    no_arms: ([]) => false;
    case_arm: ([Arm::Case(_, _, body), rest @ ..]) => BodyNeedsFunctionValues(body) || ArmsNeedFunctionValues(rest);
    default_arm: ([Arm::Default(body), rest @ ..]) => BodyNeedsFunctionValues(body) || ArmsNeedFunctionValues(rest);
}

k::equations! {
    for HandlersNeedFunctionValues;
    no_handlers: ([]) => false;
    scoped_handler: ([Handler::Clause(_, _, _, body), rest @ ..]) =>
        BodyNeedsFunctionValues(body) || HandlersNeedFunctionValues(rest);
    capturing_handler: ([Handler::CapturingClause(_, _, _, _, body), rest @ ..]) =>
        BodyNeedsFunctionValues(body) || HandlersNeedFunctionValues(rest);
}

k::equations! {
    for ExpressionNeedsFunctionValues;
    function_reference: (Expr::FunctionReference(_, _, _)) => true;
    block_value: (Expr::Block(body, _)) => BodyNeedsFunctionValues(body);
    resource_upcast: (Expr::ResourceUpcast(value, _)) => ExpressionNeedsFunctionValues(value);
    record: (Expr::Record(fields, _)) => ExpressionsNeedFunctionValues(fields);
    record_field: (Expr::RecordField(receiver, _, _)) => ExpressionNeedsFunctionValues(receiver);
    tuple: (Expr::Tuple(members, _)) => ExpressionsNeedFunctionValues(members);
    tuple_element: (Expr::TupleElement(tuple, _, _)) => ExpressionNeedsFunctionValues(tuple);
    variant: (Expr::Variant(_, fields, _)) => ExpressionsNeedFunctionValues(fields);
    call: (Expr::Call(_, arguments, _, _)) => ExpressionsNeedFunctionValues(arguments);
    method_call: (Expr::MethodCall(receiver, _, arguments, _, _)) =>
        ExpressionNeedsFunctionValues(receiver) || ExpressionsNeedFunctionValues(arguments);
    abi_probe: (Expr::HasAbi(receiver, _, _)) => ExpressionNeedsFunctionValues(receiver);
    abi_narrowing: (Expr::NarrowedAbi(source, _)) => ExpressionNeedsFunctionValues(source);
    conditional: (Expr::If(condition, yes, no, _)) =>
        ExpressionNeedsFunctionValues(condition) || ExpressionNeedsFunctionValues(yes) || ExpressionNeedsFunctionValues(no);
    emit: (Expr::Emit(_, arguments)) => ExpressionsNeedFunctionValues(arguments);
    raise: (Expr::Raise(_, arguments, _)) => ExpressionsNeedFunctionValues(arguments);
    disclose: (Expr::Disclose(value)) => ExpressionNeedsFunctionValues(value);
    negate: (Expr::Negate(_, value)) => ExpressionNeedsFunctionValues(value);
    binary: (Expr::Binary(_, _, left, right)) => ExpressionNeedsFunctionValues(left) || ExpressionNeedsFunctionValues(right);
    #[k::equation(owise)]
    leaf: (_) => false;
}

k::equations! {
    for ExpressionsNeedFunctionValues;
    no_expressions: ([]) => false;
    next_expression: ([value, rest @ ..]) => ExpressionNeedsFunctionValues(value) || ExpressionsNeedFunctionValues(rest);
}
