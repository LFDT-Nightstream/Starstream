//! Collect written yield operands before resource body checking.

use k::builtin::{List, list};
#[cfg(typecheck_mode = "graph")]
use starstream_syntax::LocatedSourceExpression;
use starstream_syntax::abi::{
    AbiImplementation, AbiImplementations, Implementation, ImplementationList, YieldAbis,
    YieldExpression,
};
use starstream_syntax::aggregate::{
    FieldInitializer, InitializerList, Initializers, StructConstruction,
};
use starstream_syntax::effects::{Handler, HandlerList, HandlerScope, Handlers};
use starstream_syntax::utxo::{Member, UtxoMemberList, UtxoMembers};
use starstream_syntax::{
    ActualArguments, Arguments, ArmSyntax, ArmsSyntax, Block, Body, BracedBlockSyntax, CallSuffix,
    ConditionalSyntax, ElseBranches, Expr, GroupedExpr, Grouping, MatchArms, MatchSyntax,
    Otherwise, PostfixArguments, SourceExpr, TupleElements, TupleItems, TupleSyntax,
};

k::sorts! { SourceYield; }

#[k::constructors(sort = SourceYield, result = k::KResult, internal)]
pub enum WrittenYield {
    #[k::syntax("#sourceBareYield")]
    Bare(),
    #[k::syntax("#sourceAnnotatedYield({operands})")]
    Annotated { operands: YieldAbis },
}

/// All syntactically written yields in callable members, in source traversal order.
/// An empty result means no yield. A bare yield contributes a separate empty operand list.
#[k::function(partial, internal)]
pub fn CollectResourceYields(members: k::Term<UtxoMembers>) -> k::Term<List<SourceYield>> {
    PrependMemberYields(members, [])
}

// Source lists and callable members reuse surface syntax across different sorts.
// Each traversal keeps its source sort so the emitted K can resolve those productions.

#[k::function(partial)]
fn PrependMemberYields(
    syntax: k::Term<UtxoMembers>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependMemberYields;

    resource_members: (UtxoMemberList::More(member, rest), following) =>
        PrependMemberYields(member, PrependMemberYields(rest, following));
    constructor: (Member::Constructor(_, function), following) => PrependImplementationYields(function, following);
    abi_implementation: (Member::AbiImpl(_, methods), following) => PrependImplementationYields(methods, following);
    public_unit_method: (Member::UnitMethod(_, body), following) => PrependExpressionYields(body, following);
    public_unit_method_with_parameters: (Member::UnitMethodWithParameters(_, _, body), following) =>
        PrependExpressionYields(body, following);
    public_value_method: (Member::Method(_, _, body), following) => PrependExpressionYields(body, following);
    public_value_method_with_parameters: (Member::MethodWithParameters(_, _, _, body), following) =>
        PrependExpressionYields(body, following);

    #[k::equation(owise)]
    other_member: (_, following) => following;
}

#[k::equation]
fn private_member(
    value: AbiImplementation,
    following: List,
    k::term![PrependMemberYields(value, following)]: k::Term<List>,
) -> k::Term<List> {
    PrependImplementationYields(value, following)
}

#[k::function(partial)]
fn PrependImplementationYields(
    syntax: k::Term<AbiImplementations>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependImplementationYields;

    implementation_methods: (ImplementationList::More(method, rest), following) =>
        PrependImplementationYields(method, PrependImplementationYields(rest, following));
    unit_body: (Implementation::UnitBody(_, body), following) => PrependBodyYields(body, following);
    unit_body_with_parameters: (Implementation::UnitBodyWithParameters(_, _, body), following) =>
        PrependBodyYields(body, following);
    value_body: (Implementation::ValueBody(_, _, body), following) => PrependBodyYields(body, following);
    value_body_with_parameters: (Implementation::ValueBodyWithParameters(_, _, _, body), following) =>
        PrependBodyYields(body, following);

    #[k::equation(owise)]
    empty_implementation: (_, following) => following;
}

#[k::function(partial)]
fn PrependBodyYields(
    syntax: k::Term<Body>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependBodyYields;

    bare_yield: (Block::BareYield(), following) =>
        list::concat(list::item(WrittenYield::Bare()), following);
    annotated_yield: (Block::AbiYield(operands), following) =>
        list::concat(list::item(WrittenYield::Annotated(operands)), following);
    bare_yield_then: (Block::BareYieldThen(next), following) =>
        list::concat(list::item(WrittenYield::Bare()), PrependBodyYields(next, following));
    annotated_yield_then: (Block::AbiYieldThen(operands, next), following) =>
        list::concat(list::item(WrittenYield::Annotated(operands)), PrependBodyYields(next, following));

    // Visit the initializer, optional fallback, and following statements in that order.
    let_binding: (Block::Let(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_let_binding: (Block::LetLast(_, value), following) => PrependExpressionYields(value, following);
    mutable_binding: (Block::LetMutable(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_mutable_binding: (Block::LetMutableLast(_, value), following) => PrependExpressionYields(value, following);
    public_binding: (Block::LetPublic(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_binding: (Block::LetPublicLast(_, value), following) => PrependExpressionYields(value, following);
    public_mutable_binding: (Block::LetPublicMutable(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_mutable_binding: (Block::LetPublicMutableLast(_, value), following) =>
        PrependExpressionYields(value, following);
    typed_binding: (Block::LetTyped(_, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_typed_binding: (Block::LetTypedLast(_, _, value), following) => PrependExpressionYields(value, following);
    mutable_typed_binding: (Block::LetMutableTyped(_, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_mutable_typed_binding: (Block::LetMutableTypedLast(_, _, value), following) =>
        PrependExpressionYields(value, following);
    public_typed_binding: (Block::LetPublicTyped(_, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_typed_binding: (Block::LetPublicTypedLast(_, _, value), following) =>
        PrependExpressionYields(value, following);
    public_mutable_typed_binding: (Block::LetPublicMutableTyped(_, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_mutable_typed_binding: (Block::LetPublicMutableTypedLast(_, _, value), following) =>
        PrependExpressionYields(value, following);
    product_binding: (Block::LetDestructure(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_product_binding: (Block::LetDestructureLast(_, value), following) => PrependExpressionYields(value, following);
    mutable_product_binding: (Block::LetMutableProduct(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_mutable_product_binding: (Block::LetMutableProductLast(_, value), following) =>
        PrependExpressionYields(value, following);
    public_product_binding: (Block::LetPublicProduct(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_product_binding: (Block::LetPublicProductLast(_, value), following) =>
        PrependExpressionYields(value, following);
    public_mutable_product_binding: (Block::LetPublicMutableProduct(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_public_mutable_product_binding: (Block::LetPublicMutableProductLast(_, value), following) =>
        PrependExpressionYields(value, following);
    typed_product_binding: (Block::LetAnnotatedProduct(_, _, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_typed_product_binding: (Block::LetAnnotatedProductLast(_, _, _, value), following) =>
        PrependExpressionYields(value, following);
    literal_binding: (Block::LetLiteral(_, _, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_literal_binding: (Block::LetLiteralLast(_, _, value), following) =>
        PrependExpressionYields(value, following);
    literal_fallback: (Block::LetElse(_, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_literal_fallback: (Block::LetElseLast(_, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    typed_fallback: (Block::LetElseTyped(_, _, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_typed_fallback: (Block::LetElseTypedLast(_, _, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    product_fallback: (Block::LetElseDestructure(_, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_product_fallback: (Block::LetElseDestructureLast(_, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    annotated_product_fallback: (Block::LetElseAnnotatedProduct(_, _, _, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_annotated_product_fallback: (Block::LetElseAnnotatedProductLast(_, _, _, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    modified_product_fallback: (Block::LetElseModifiedProduct(_, _, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_modified_product_fallback: (Block::LetElseModifiedProductLast(_, _, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    name_fallback: (Block::LetElseName(_, _, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_name_fallback: (Block::LetElseNameLast(_, _, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));
    modified_literal_fallback: (Block::LetElseModifiedLiteral(_, _, value, fallback, next), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, PrependBodyYields(next, following)));
    last_modified_literal_fallback: (Block::LetElseModifiedLiteralLast(_, _, value, fallback), following) =>
        PrependExpressionYields(value, PrependExpressionYields(fallback, following));

    // The source traversal includes statements written after return or resume.
    assignment: (Block::Assignment(_, value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_assignment: (Block::AssignLast(_, value), following) => PrependExpressionYields(value, following);
    resume_then: (Block::ResumeThen(next), following) => PrependBodyYields(next, following);
    return_value: (Block::Return(value), following) => PrependExpressionYields(value, following);
    return_then: (Block::ReturnThen(value, rest), following) =>
        PrependExpressionYields(value, PrependBodyYields(rest, following));
    return_unit_then: (Block::ReturnUnitThen(rest), following) => PrependBodyYields(rest, following);
    discard: (Block::Discard(value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    last_discard: (Block::DiscardLast(value), following) => PrependExpressionYields(value, following);
    block_expression_then: (Block::BlockExpressionThen(value, next), following) =>
        PrependExpressionYields(value, PrependBodyYields(next, following));
    try_then: (Block::TryThen(subject, next), following) =>
        PrependBodyYields(subject, PrependBodyYields(next, following));
    while_loop: (Block::While(condition, body), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(body, following));
    while_then: (Block::WhileThen(condition, body, next), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(body, PrependBodyYields(next, following)));
    try_statement: (HandlerScope::Try(subject, handlers), following) =>
        PrependBodyYields(subject, PrependHandlerYields(handlers, following));
    try_without_handlers: (HandlerScope::TryWithoutHandlers(subject), following) =>
        PrependBodyYields(subject, following);
    empty_try_with_handlers: (HandlerScope::TryEmpty(handlers), following) => PrependHandlerYields(handlers, following);

    #[k::equation(owise)]
    empty_statement: (_, following) => following;
}

#[k::equation]
fn expression_body(
    value: SourceExpr,
    following: List,
    k::term![PrependBodyYields(value, following)]: k::Term<List>,
) -> k::Term<List> {
    PrependExpressionYields(value, following)
}

#[k::function(partial)]
fn PrependExpressionYields(
    syntax: k::Term<SourceExpr>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependExpressionYields;

    bare_yield_expression: (YieldExpression::YieldNoAbis(), following) =>
        list::concat(list::item(WrittenYield::Bare()), following);
    annotated_yield_expression: (YieldExpression::YieldWithAbis(operands), following) =>
        list::concat(list::item(WrittenYield::Annotated(operands)), following);
    braced_body: (BracedBlockSyntax::Block(body), following) => PrependBodyYields(body, following);

    // A condition or scrutinee precedes each body in source order.
    conditional: (ConditionalSyntax::Conditional(condition, yes, rest), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(yes, PrependElseYields(rest, following)));
    conditional_without_else: (ConditionalSyntax::ConditionalWithoutElse(condition, yes), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(yes, following));
    abi_conditional: (ConditionalSyntax::ConditionalIs(_, _, yes, rest), following) =>
        PrependExpressionYields(yes, PrependElseYields(rest, following));
    abi_conditional_without_else: (ConditionalSyntax::ConditionalIsWithoutElse(_, _, yes), following) =>
        PrependExpressionYields(yes, following);
    match_expression: (MatchSyntax::Match(value, arms), following) =>
        PrependExpressionYields(value, PrependArmYields(arms, following));
    match_without_arms: (MatchSyntax::EmptyMatch(value), following) => PrependExpressionYields(value, following);
    #[cfg(typecheck_mode = "graph")]
    located_expression: (LocatedSourceExpression::At(expression, _, _, _), following) =>
        PrependExpressionYields(expression, following);
    tuple: (TupleSyntax::Tuple(first, rest), following) =>
        PrependExpressionYields(first, PrependTupleElementYields(rest, following));
    record: (StructConstruction::StructLiteral(_, fields), following) => PrependInitializerYields(fields, following);
    runtime_call_arguments: (Expr::RuntimeCallWithArguments(_, args), following) =>
        PrependArgumentYields(args, following);
    raised_arguments: (Expr::Raise(_, args), following) => PrependArgumentYields(args, following);
    call_arguments: (Expr::Call(_, args), following) => PrependArgumentYields(args, following);
    constructor_call_arguments: (Expr::ConstructorCall(_, _, args), following) => PrependArgumentYields(args, following);
    qualified_call_arguments: (Expr::QualifiedCall(_, _, args), following) => PrependArgumentYields(args, following);
    method_receiver: (Expr::MethodCallNoArguments(receiver, _), following) =>
        PrependExpressionYields(receiver, following);
    method_receiver_and_arguments: (Expr::MethodCall(receiver, _, args), following) =>
        PrependExpressionYields(receiver, PrependArgumentYields(args, following));
    field_receiver: (Expr::FieldAccess(receiver, _), following) => PrependExpressionYields(receiver, following);
    postfix_call: (Expr::PostfixCall(callee, args), following) =>
        PrependExpressionYields(callee, PrependPostfixArgumentYields(args, following));
    emitted_arguments: (Expr::Emit(_, args), following) => PrependArgumentYields(args, following);
    qualified_emitted_arguments: (Expr::QualifiedEmit(_, args), following) => PrependArgumentYields(args, following);
    disclosed_operand: (Expr::Disclose(operand), following) => PrependExpressionYields(operand, following);
    negated_operand: (Expr::Negate(operand), following) => PrependExpressionYields(operand, following);
    inverted_operand: (Expr::Not(operand), following) => PrependExpressionYields(operand, following);
    equal_operands: (Expr::Equal(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    not_equal_operands: (Expr::NotEqual(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    less_operands: (Expr::LessThan(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    less_or_equal_operands: (Expr::LessEqual(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    greater_operands: (Expr::GreaterThan(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    greater_or_equal_operands: (Expr::GreaterEqual(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    and_operands: (Expr::And(lhs, rhs), following) => PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    or_operands: (Expr::Or(lhs, rhs), following) => PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    addition_operands: (Expr::Add(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    subtraction_operands: (Expr::Subtract(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    left_shift_operands: (Expr::ShiftLeft(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    right_shift_operands: (Expr::ShiftRight(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    bit_and_operands: (Expr::BitAnd(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    bit_xor_operands: (Expr::BitXor(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    bit_or_operands: (Expr::BitOr(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    multiplication_operands: (Expr::Multiply(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    division_operands: (Expr::Divide(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));
    remainder_operands: (Expr::Remainder(lhs, rhs), following) =>
        PrependExpressionYields(lhs, PrependExpressionYields(rhs, following));

    #[k::equation(owise)]
    leaf_expression: (_, following) => following;
}

#[k::equation]
fn grouped_expression(
    value: GroupedExpr,
    following: List,
    k::term![PrependExpressionYields(value, following)]: k::Term<List>,
) -> k::Term<List> {
    PrependGroupedYields(value, following)
}

#[k::function(partial)]
fn PrependGroupedYields(
    syntax: k::Term<GroupedExpr>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependGroupedYields;
    grouped: (Grouping::Parentheses(value), following) => PrependExpressionYields(value, following);
}

#[k::function(partial)]
fn PrependElseYields(
    syntax: k::Term<ElseBranches>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependElseYields;

    else_branch: (Otherwise::Else(body), following) => PrependExpressionYields(body, following);
    else_if_branch: (Otherwise::ElseIf(condition, yes, rest), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(yes, PrependElseYields(rest, following)));
    last_else_if_branch: (Otherwise::ElseIfWithoutElse(condition, yes), following) =>
        PrependExpressionYields(condition, PrependExpressionYields(yes, following));
    abi_else_if_branch: (Otherwise::ElseIfIs(_, _, yes, rest), following) =>
        PrependExpressionYields(yes, PrependElseYields(rest, following));
    last_abi_else_if_branch: (Otherwise::ElseIfIsWithoutElse(_, _, yes), following) =>
        PrependExpressionYields(yes, following);
}

#[k::function(partial)]
fn PrependArmYields(
    syntax: k::Term<MatchArms>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependArmYields;

    match_arms: (ArmsSyntax::More(arm, rest), following) =>
        PrependArmYields(arm, PrependArmYields(rest, following));
    trailing_match_arm: (ArmsSyntax::Trailing(arm), following) => PrependArmYields(arm, following);
    match_arm: (ArmSyntax::Arm(_, body), following) => PrependExpressionYields(body, following);
}

#[k::function(partial)]
fn PrependHandlerYields(
    syntax: k::Term<Handlers>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependHandlerYields;

    handlers: (HandlerList::More(handler, rest), following) =>
        PrependHandlerYields(handler, PrependHandlerYields(rest, following));
    handler_with_parameters: (Handler::With(_, _, body), following) => PrependBodyYields(body, following);
    handler_without_parameters: (Handler::WithNoParameters(_, body), following) =>
        PrependBodyYields(body, following);

    #[k::equation(owise)]
    empty_handler: (_, following) => following;
}

#[k::function(partial)]
fn PrependTupleElementYields(
    syntax: k::Term<TupleElements>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependTupleElementYields;

    tuple_elements: (TupleItems::More(element, rest), following) =>
        PrependExpressionYields(element, PrependTupleElementYields(rest, following));
    tuple_trailing_element: (TupleItems::Trailing(element), following) => PrependExpressionYields(element, following);
}

#[k::equation]
fn last_tuple_element(
    value: SourceExpr,
    following: List,
    k::term![PrependTupleElementYields(value, following)]: k::Term<List>,
) -> k::Term<List> {
    PrependExpressionYields(value, following)
}

#[k::function(partial)]
fn PrependInitializerYields(
    syntax: k::Term<Initializers>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependInitializerYields;

    record_initializers: (InitializerList::InitializersMore(field, rest), following) =>
        PrependInitializerYields(field, PrependInitializerYields(rest, following));
    record_trailing_initializer: (InitializerList::InitializerTrailing(field), following) =>
        PrependInitializerYields(field, following);
    record_field_initializer: (FieldInitializer::Initializer(_, value), following) =>
        PrependExpressionYields(value, following);
}

#[k::function(partial)]
fn PrependArgumentYields(
    syntax: k::Term<Arguments>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependArgumentYields;

    arguments: (ActualArguments::More(value, rest), following) =>
        PrependExpressionYields(value, PrependArgumentYields(rest, following));
    trailing_argument: (ActualArguments::Trailing(value), following) => PrependExpressionYields(value, following);
}

#[k::equation]
fn last_argument(
    value: SourceExpr,
    following: List,
    k::term![PrependArgumentYields(value, following)]: k::Term<List>,
) -> k::Term<List> {
    PrependExpressionYields(value, following)
}

#[k::function(partial)]
fn PrependPostfixArgumentYields(
    syntax: k::Term<PostfixArguments>,
    following: k::Term<List<SourceYield>>,
) -> k::Term<List<SourceYield>>;

k::equations! {
    for PrependPostfixArgumentYields;

    call_suffix: (CallSuffix::Positional(values), following) => PrependArgumentYields(values, following);
    empty_call_suffix: (CallSuffix::Empty(), following) => following;
}
