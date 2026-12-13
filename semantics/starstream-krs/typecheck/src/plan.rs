//! Resolve lexical bindings and collect constraints without referring to runtime instructions.

use crate::annotations::{
    Annotated, AnnotationResolution, ResolvedAnnotation, ScopedAnnotation, ScopedFormalAnnotation,
    ScopedKnownTypeReference,
};
use crate::control::{
    ArmPlan, BlockResult, BlockTail, CheckFallback, CollectArms, CollectVariantBinding, Diverges,
    FirstArmResult, PlanConditionalBody, PlanConditionalExpression, PlanDestructure,
    PlanDestructuringLetElse, PlanEmptyMatch, PlanLetElse, PlanLiteralLetElse, PlanPatternLiteral,
    PlanVariantLetElse, PlannedArm,
};
use crate::effects::{
    CollectHandlers, FinalTry, FindEffect, HandlerPlan, PlanRaise, PlanRaiseWithoutArguments,
    PlanTry,
};
use crate::host::IsRuntimeCallee;
use crate::host::WitTypeOrigin;
use crate::invoke::{
    ArgumentCount, CheckDeferredMethod, CheckMethod, EmitWithArguments, EmitWithoutArguments,
    FindBinding, FindCallName, MethodArgument, PlanConstructorCall,
    PlanConstructorWithoutArguments, PlanEventCall, PlanEventWithoutArguments,
    PlanInvocationArguments, PlanMethodCall, PlanMethodWithoutArguments, PlanNamedCall,
    PlanNoArguments,
};
use crate::names::IdentifierText;
use crate::product::{
    CollectProducts, ModifiedTupleBindingMode, PatternContext, PatternMutable, PatternPublic,
    PlanAnnotatedProductLetElse, PlanAnnotatedStructuredBinding, PlanProduct, PlannedMembers,
    ProductPatternContext, ProductPlan, TupleLetElseContext,
};
use crate::qualified::{
    PlanQualifiedCall, PlanQualifiedCallWithoutArguments, QualifiedKeywordBinding,
    ResolveQualifiedMember, ResolveQualifiedNamespace,
};
use crate::record::{CheckRecordField, PlanEmptyRecord, PlanRecord};
use crate::schemes::{
    ActiveLexicalSchemes, FreeTypeRepresentatives, InstantiateLexicalSlot, NoteSchemeDeclaration,
    NoteSchemeUse, PushLexicalScheme, RestoreLexicalSchemes, SaveLexicalSchemes, SchemeUse,
};
use crate::types::{
    AttributeProblem, CheckProblem, ClassifyMismatch, Equate, EquateIntegerOperands, Expected,
    JoinControlTypes, Problem, RequireComparable, RequireInteger, Resolved, Solution, Solved,
    Substitution, TypeRef, Types, Walk,
};
use crate::utxo::PlanYield;
use crate::validate::{Validate, Validity};
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string, token};
#[cfg(typecheck_mode = "graph")]
use starstream_syntax::LocatedSourceExpression;
use starstream_syntax::Type;
use starstream_syntax::abi::{YieldAbis, YieldExpression};
use starstream_syntax::aggregate::StructConstruction;
use starstream_syntax::effects::TryStatement;
use starstream_syntax::{
    Arguments, Block, Body, BracedBlock, BracedBlockSyntax, CallSuffix, ConditionalExpr, Expr,
    GroupedExpr, Grouping, IntegerType, LiteralBinding, LiteralBindingHead, MatchSyntax,
    PostfixArguments, PrimitiveType, QualifiedName, RadixInteger, ReadRadix, ScalarBinding,
    ScalarBindingHead, ScalarLiteral, Scope as SourceScope, ScopedName, SourceExpr,
    SourceIdentifier, TupleBindingMode, TupleExpr, TypeAnnotation, UnitExpr, UnitSyntax,
};
use starstream_typed_ast::abi::TypedAbiMethod;
use starstream_typed_ast::aggregate::VariantPayload;
use starstream_typed_ast::call::{CallTarget, Callee, DeclarationId, Origin, SourceOrigin};
use starstream_typed_ast::effect::EffectIdentity;
use starstream_typed_ast::integer_bounds::Minimum;
use starstream_typed_ast::value_type::{
    AggregateType, Kind as FunctionSignatureKind, Signature, ValueType,
};
use starstream_typed_ast::{Operation, TypedOperator};

k::sorts! {
    Binding;
    // A lexical key is a resolved name, independent of source token provenance.
    BindingName;
    impl BindingName for string::String;
    Scope;
    BodyDestination;
    LiteralFailure;
    ValueScope;
    BodyMode;
    Plan;
    ConditionalRest;
    ConstructorCallKind;
    Place;
}

#[k::constructors(sort = ConstructorCallKind, result = k::KResult, internal)]
pub enum ConstructorCallTarget {
    #[k::syntax("#constructorCallNamespace")]
    Namespace(),
    #[k::syntax("#constructorCallPreludeGeneric")]
    PreludeGeneric(),
    #[k::syntax("#constructorCallEnum")]
    Enum(),
    #[k::syntax("#constructorCallResource")]
    Resource(),
}

#[k::constructors(sort = ConditionalRest, result = k::KResult, internal)]
pub enum ConditionalContinuation {
    #[k::syntax("#bracedElse")]
    BracedElse(),
    #[k::syntax("#elseIf")]
    ElseIf(),
    #[k::syntax("#implicitElse")]
    ImplicitElse(),
}

#[k::constructors(sort = BindingName, result = k::KResult, internal)]
pub enum Qualified {
    #[k::syntax("#namespaceName({name})")]
    Namespace { name: string::String },
    #[k::syntax("#typeName({name})")]
    Type { name: string::String },
    #[k::syntax("#abiName({name})")]
    Abi { name: string::String },
    #[k::syntax("#abiIdentityName({declaration})")]
    AbiIdentity { declaration: DeclarationId },
    #[k::syntax("#constructorNamespace({owner})")]
    ConstructorNamespace { owner: DeclarationId },
    #[k::syntax("#methodName({owner}, {name})")]
    Method {
        owner: DeclarationId,
        name: string::String,
    },
    #[k::syntax("#eventName({name})")]
    Event { name: string::String },
    #[k::syntax("#enclosingHandler")]
    EnclosingHandler(),
}

#[k::constructors(sort = Place, result = k::KResult, internal)]
pub enum BindingPlace {
    #[k::syntax("#abiDeclarationPlace({methods})")]
    AbiDeclaration { methods: List<TypedAbiMethod> },
    #[k::syntax("#abiViewPlace({source}, {source_type}, {site})")]
    AbiView {
        source: Place,
        source_type: TypeRef,
        site: Int,
    },
    #[k::syntax("#callablePlace({callee})")]
    Callable { callee: CallTarget },
    #[k::syntax("#functionPlace({callee}, {parameters})")]
    Function {
        callee: CallTarget,
        parameters: List<ValueType>,
    },
    #[k::syntax("#eventPlace({event}, {parameters})")]
    Event {
        event: DeclarationId,
        parameters: List<ValueType>,
    },
    #[k::syntax("#effectPlace({effect}, {parameters})")]
    Effect {
        effect: EffectIdentity,
        parameters: List<ValueType>,
    },
    #[k::syntax("#variantPlace({index}, {payload})")]
    Variant { index: Int, payload: VariantPayload },
    #[k::syntax("#capturedPlace({origin})")]
    Capture { origin: Place },
    #[k::syntax("#captureAt({handler}, {origin})")]
    CaptureAt { handler: Int, origin: Place },
    #[k::syntax("#captureMutableAt({handler}, {origin})")]
    MutableAt { handler: Int, origin: Place },
    #[k::syntax("#typePlace")]
    Type(),
    #[k::syntax("#recordDeclarationPlace({name}, {origin})")]
    RecordDeclaration {
        name: string::String,
        origin: WitTypeOrigin,
    },
    #[k::syntax("#enumDeclarationPlace({owner})")]
    EnumDeclaration { owner: DeclarationId },
    #[k::syntax("#parameterPlace({slot})")]
    Argument { slot: Int },
    #[k::syntax("#publicParameterPlace({slot})")]
    PublicArgument { slot: Int },
    #[k::syntax("#localPlace({slot})")]
    Local { slot: Int },
    #[k::syntax("#publicLocalPlace({slot})")]
    PublicLocal { slot: Int },
    #[k::syntax("#storagePlace({name})")]
    Storage { name: string::String },
    #[k::syntax("#memberPlace({parent}, {parent_type}, {index})")]
    Element {
        parent: Place,
        parent_type: TypeRef,
        index: Int,
    },
    #[k::syntax("#recordMemberPlace({parent}, {parent_type}, {index})")]
    RecordElement {
        parent: Place,
        parent_type: TypeRef,
        index: Int,
    },
}

#[k::constructors(sort = Binding, result = k::KResult, internal)]
pub enum BoundName {
    #[k::syntax("#boundPreludeOption")]
    PreludeOption(),
    #[k::syntax("#boundPreludeResult")]
    PreludeResult(),
    #[k::syntax("#namespaceBinding({exports})")]
    Namespace { exports: Map<BindingName, Binding> },
    #[k::syntax("#bound({place}, {ty}, {mutable})")]
    Bound {
        place: Place,
        ty: TypeRef,
        mutable: Bool,
    },
    #[k::syntax("#missingBinding")]
    Missing(),
    #[k::syntax("#missingNamespaceBinding")]
    MissingNamespace(),
    #[k::syntax("#missingAbiMethod")]
    MissingAbiMethod(),
    #[k::syntax("#invalidMemberReceiver")]
    InvalidMemberReceiver(),
    #[k::syntax("#enclosingScope({scope}, {site})")]
    EnclosingScope {
        scope: Map<BindingName, Binding>,
        site: Int,
    },
}

#[k::constructors(sort = Scope, result = k::KResult, internal)]
pub enum Lexical {
    #[k::syntax("#scope({visible}, {declared})")]
    Scope {
        visible: Map<BindingName, Binding>,
        declared: Set<string::String>,
    },
}

#[k::constructors(sort = BodyDestination, result = k::KResult, internal)]
pub enum Destination {
    #[k::syntax("#tailReturns({ty}, {mode})")]
    Returns { ty: ValueType, mode: BodyMode },
    #[k::syntax("#tailAfterReturn({ty}, {mode})")]
    AfterReturn { ty: ValueType, mode: BodyMode },
    #[k::syntax("#tailDiscarded({ty}, {mode})")]
    Discards { ty: ValueType, mode: BodyMode },
    #[k::syntax("#tailHandlerResult({function}, {result}, {mode})")]
    Handles {
        function: ValueType,
        result: ValueType,
        mode: BodyMode,
    },
    #[k::syntax("#inferBranchTail({function}, {mode})")]
    InfersBranch { function: ValueType, mode: BodyMode },
}

#[k::constructors(sort = BodyMode, result = k::KResult, internal)]
pub enum Mode {
    #[k::syntax("#ordinaryBody")]
    Ordinary(),
    #[k::syntax("#utxoMethodBody")]
    Method(),
    #[k::syntax("#utxoConstructorBody({implemented})")]
    Constructor { implemented: Set<DeclarationId> },
}

#[k::constructors(sort = ValueScope, result = k::KResult, internal)]
pub enum ValueContext {
    #[k::syntax("#valueScope({visible}, {function}, {mode})")]
    Scope {
        visible: Map<BindingName, Binding>,
        function: ValueType,
        mode: BodyMode,
    },
}

#[k::function(total, internal)]
pub fn ValueScopeFor(
    visible: k::Term<Map<BindingName, Binding>>,
    destination: k::Term<BodyDestination>,
) -> k::Term<ValueScope> {
    ValueContext::Scope(visible, FunctionType(destination), ModeOf(destination))
}

#[k::function(total, internal)]
pub fn ValueBindings(scope: k::Term<ValueScope>) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for ValueBindings;
    visible_values: (ValueContext::Scope(visible, _, _)) => visible;
}

#[k::function(total, internal)]
pub fn WithValueBindings(
    scope: k::Term<ValueScope>,
    visible: k::Term<Map<BindingName, Binding>>,
) -> k::Term<ValueScope>;

k::equations! {
    for WithValueBindings;
    retain_callable: (ValueContext::Scope(_, function, mode), visible) => ValueContext::Scope(visible, function, mode);
}

#[k::function(total, internal)]
pub fn ValueBranchDestination(scope: k::Term<ValueScope>) -> k::Term<BodyDestination>;

k::equations! {
    for ValueBranchDestination;
    infer_tail_in_callable: (ValueContext::Scope(_, function, mode)) => Destination::InfersBranch(function, mode);
}

#[k::function(partial, internal)]
pub fn PlanScopedValue(
    body: k::Term<Body>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::BlockValue(
        // A block result and the first statement in its body need independent type variables.
        PlanBody(
            body,
            ValueBranchDestination(scope),
            Lexical::Scope(ValueBindings(scope), set::empty()),
            Child(id, 1),
        ),
        expected,
    )
}

#[k::function(total, internal)]
pub fn FunctionType(destination: k::Term<BodyDestination>) -> k::Term<ValueType>;

k::equations! {
    for FunctionType;
    function_tail_type: (Destination::Returns(ty, _)) => ty;
    return_type_after_exit: (Destination::AfterReturn(ty, _)) => ty;
    enclosing_return_type: (Destination::Discards(ty, _)) => ty;
    containing_function_return_type: (Destination::Handles(function, _, _)) => function;
    containing_branch_return_type: (Destination::InfersBranch(function, _)) => function;
}

#[k::function(total, internal)]
pub fn ModeOf(destination: k::Term<BodyDestination>) -> k::Term<BodyMode>;

k::equations! {
    for ModeOf;
    in_function_body: (Destination::Returns(_, mode)) => mode;
    in_return_suffix: (Destination::AfterReturn(_, mode)) => mode;
    in_nested_block: (Destination::Discards(_, mode)) => mode;
    in_handler: (Destination::Handles(_, _, mode)) => mode;
    in_inferred_branch: (Destination::InfersBranch(_, mode)) => mode;
}

#[k::function(total, internal)]
pub fn InferBranchDestination(destination: k::Term<BodyDestination>) -> k::Term<BodyDestination>;

k::equations! {
    for InferBranchDestination;
    already_discarding: (destination @ Destination::Discards(_, _)) => destination;
    #[k::equation(owise)]
    infer_value_tail: (destination) => Destination::InfersBranch(FunctionType(destination), ModeOf(destination));
}

#[k::function(total, internal)]
pub fn ApplyControlResult(
    destination: k::Term<BodyDestination>,
    block: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for ApplyControlResult;
    use Destination::*;
    function_result: (Returns(ty, _), block) => Pending::ControlResult(block, ty, "return-mismatch");
    written_control_after_return: (AfterReturn(ty, _), block) =>
        Pending::ControlResult(block, ty, "return-mismatch");
    handler_result: (Handles(_, ty, _), block) => Pending::ControlResult(block, ty, "type-mismatch");
    discarding_branch_result: (Discards(_, _), block) => block;
    inferred_branch_result: (InfersBranch(_, _), block) => block;
}

#[k::function(total, internal)]
pub fn DiscardDestination(destination: k::Term<BodyDestination>) -> k::Term<BodyDestination> {
    Destination::Discards(FunctionType(destination), ModeOf(destination))
}

#[k::function(total)]
fn AfterReturnDestination(destination: k::Term<BodyDestination>) -> k::Term<BodyDestination>;

k::equations! {
    for AfterReturnDestination;
    // The suffix still checks written tails and returns against the enclosing result type.
    optional_implicit_return: (Destination::Returns(ty, mode)) => Destination::AfterReturn(ty, mode);
    #[k::equation(owise)]
    keep_suffix_destination: (destination) => destination;
}

#[k::function(total)]
fn WrittenTailDestination(destination: k::Term<BodyDestination>) -> k::Term<BodyDestination>;

k::equations! {
    for WrittenTailDestination;
    check_written_tail: (Destination::AfterReturn(ty, mode)) => Destination::Returns(ty, mode);
    #[k::equation(owise)]
    keep_written_destination: (destination) => destination;
}

#[k::function(total, internal)]
pub fn HandlerDestination(
    destination: k::Term<BodyDestination>,
    result: k::Term<ValueType>,
) -> k::Term<BodyDestination> {
    Destination::Handles(FunctionType(destination), result, ModeOf(destination))
}

#[k::function(total, internal)]
pub fn PlanResume(destination: k::Term<BodyDestination>) -> k::Term<Plan> {
    if !kequal::eq(ModeOf(destination), Mode::Method()) {
        Pending::Error("resume-outside-method")
    } else if kequal::eq(FunctionType(destination), AggregateType::Unit()) {
        Pending::Resume()
    } else {
        Pending::Error("return-mismatch")
    }
}

#[k::function(total, internal)]
pub fn BareYieldIn(mode: k::Term<BodyMode>, next: k::Term<Plan>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn AbiYieldIn(
    mode: k::Term<BodyMode>,
    names: k::Term<YieldAbis>,
    bindings: k::Term<Map<BindingName, Binding>>,
    next: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for BareYieldIn;
    constructor_bare_yield: (Mode::Constructor(_), next) => Pending::Yield([], next);
    #[k::equation(owise)]
    bare_yield_outside_constructor: (_, _) => Pending::Error("yield-outside-constructor");
}

k::equations! {
    for AbiYieldIn;
    constructor_abi_yield: (Mode::Constructor(implemented), names, bindings, next) =>
        PlanYield(names, bindings, implemented, next);
    #[k::equation(owise)]
    abi_yield_outside_constructor: (_, _, _, _) => Pending::Error("yield-outside-constructor");
}

#[k::constructors(sort = Plan, result = k::KResult, internal)]
pub enum Pending {
    #[k::syntax("#plannedBlockValue({body}, {expected})")]
    BlockValue { body: Plan, expected: TypeRef },
    #[k::syntax("#plannedUnknownNamespace({name})")]
    UnknownNamespace { name: string::String },
    #[k::syntax("#plannedResourceCoercion({value}, {actual}, {target})")]
    ResourceCoercion {
        value: Plan,
        actual: TypeRef,
        target: ValueType,
    },
    #[k::syntax("#plannedRecord({fields}, {actual}, {expected})")]
    Record {
        fields: List<Plan>,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#plannedFieldRead({receiver}, {owner}, {name}, {expected})")]
    FieldRead {
        receiver: Plan,
        owner: TypeRef,
        name: string::String,
        expected: TypeRef,
    },
    #[k::syntax("#plannedVariant({index}, {fields}, {actual}, {expected}, {field_error})")]
    Variant {
        index: Int,
        fields: List<Plan>,
        actual: TypeRef,
        expected: TypeRef,
        field_error: string::String,
    },
    #[k::syntax("#plannedResume")]
    Resume(),
    #[k::syntax("#plannedCallValue({callee}, {actual}, {expected}, {site})")]
    CallValue {
        callee: CallTarget,
        actual: TypeRef,
        expected: TypeRef,
        site: Int,
    },
    #[k::syntax("#plannedComputedCall({callee}, {ty})")]
    ComputedCall { callee: Plan, ty: TypeRef },
    #[k::syntax("#plannedUncalledFunction({callee}, {parameters}, {result}, {expected})")]
    UncalledFunction {
        callee: CallTarget,
        parameters: List<ValueType>,
        result: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#plannedLocatedArgument({value}, {callee}, {position}, {origin})")]
    LocatedArgument {
        value: Plan,
        callee: CallTarget,
        position: Int,
        origin: SourceOrigin,
    },
    #[k::syntax("#plannedInvoke({callee}, {arguments}, {actual}, {expected})")]
    Invoke {
        callee: CallTarget,
        arguments: List<Plan>,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#plannedMethod({receiver}, {callee}, {arguments}, {actual}, {expected})")]
    Method {
        receiver: Plan,
        callee: CallTarget,
        arguments: List<Plan>,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax(
        "#deferredMethod({receiver}, {receiver_type}, {member}, {scope}, {arguments}, {expected})"
    )]
    DeferredMethod {
        receiver: Plan,
        receiver_type: TypeRef,
        member: string::String,
        scope: Map<BindingName, Binding>,
        arguments: List<MethodArgument>,
        expected: TypeRef,
    },
    #[k::syntax("#plannedAbiProbe({receiver}, {receiver_type}, {abi}, {methods})")]
    AbiProbe {
        receiver: Plan,
        receiver_type: TypeRef,
        abi: DeclarationId,
        methods: List<string::String>,
    },
    #[k::syntax("#plannedUnresolvedAbiProbe({receiver}, {receiver_type})")]
    UnresolvedAbiProbe {
        receiver: Plan,
        receiver_type: TypeRef,
    },
    #[k::syntax("#plannedNarrowedReceiver({place}, {source_type}, {actual}, {expected}, {site})")]
    NarrowedReceiver {
        place: Place,
        source_type: TypeRef,
        actual: TypeRef,
        expected: TypeRef,
        site: Int,
    },
    #[k::syntax("#plannedEmit({event}, {arguments}, {expected})")]
    Emit {
        event: DeclarationId,
        arguments: List<Plan>,
        expected: TypeRef,
    },
    #[k::syntax("#plannedRaise({effect}, {arguments}, {actual}, {expected})")]
    Raise {
        effect: EffectIdentity,
        arguments: List<Plan>,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#plannedErrorExpression")]
    Trap(),
    #[k::syntax("#planYield({abis}, {next})")]
    Yield {
        abis: List<DeclarationId>,
        next: Plan,
    },
    #[k::syntax("#planUnsupported")]
    Unsupported(),
    #[k::syntax("#planError({reason})")]
    Error { reason: CheckProblem },
    #[k::syntax("#planReturn({ty}, {value})")]
    Return { ty: ValueType, value: Plan },
    #[k::syntax("#planTail({ty}, {value})")]
    Tail { ty: ValueType, value: Plan },
    #[k::syntax("#planHandlerTail({ty}, {value})")]
    HandlerTail { ty: ValueType, value: Plan },
    #[k::syntax("#planUnusedTail({ty}, {value})")]
    UnusedTail { ty: TypeRef, value: Plan },
    #[k::syntax("#planInferredBranchTail({ty}, {value})")]
    InferredBranchTail { ty: TypeRef, value: Plan },
    #[k::syntax("#planControlResult({block}, {expected}, {reason})")]
    ControlResult {
        block: Plan,
        expected: ValueType,
        reason: string::String,
    },
    #[k::syntax("#planCheckRemainder({ret}, {rest})")]
    CheckRemainder { ret: Plan, rest: Plan },
    #[k::syntax("#planBranch({condition}, {yes}, {no}, {rest})")]
    Branch {
        condition: Plan,
        yes: Plan,
        no: Plan,
        rest: ConditionalRest,
    },
    #[k::syntax("#planBranchWithoutElse({condition}, {yes}, {fallback})")]
    NoElse {
        condition: Plan,
        yes: Plan,
        fallback: Plan,
    },
    #[k::syntax("#planBranchThen({branch}, {next})")]
    BranchThen { branch: Plan, next: Plan },
    #[k::syntax("#planWhile({condition}, {body}, {next})")]
    Loop {
        condition: Plan,
        body: Plan,
        next: Plan,
    },
    #[k::syntax("#planTryWith({subject}, {handlers}, {next})")]
    Try {
        subject: Plan,
        handlers: List<HandlerPlan>,
        next: Plan,
    },
    #[k::syntax("#planConditionalValue({condition}, {yes}, {no}, {ty})")]
    ConditionalValue {
        condition: Plan,
        yes: Plan,
        no: Plan,
        ty: TypeRef,
    },
    #[k::syntax(
        "#planLogical({conjunction}, {left_type}, {right_type}, {left}, {right}, {expected})"
    )]
    Logical {
        conjunction: Bool,
        left_type: TypeRef,
        right_type: TypeRef,
        left: Plan,
        right: Plan,
        expected: TypeRef,
    },
    #[k::syntax(
        "#planJoinValues({condition}, {yes}, {no}, {yes_type}, {no_type}, {expected}, {rest})"
    )]
    JoinValues {
        condition: Plan,
        yes: Plan,
        no: Plan,
        yes_type: TypeRef,
        no_type: TypeRef,
        expected: TypeRef,
        rest: ConditionalRest,
    },
    #[k::syntax("#planMatch({slot}, {ty}, {subject}, {arms})")]
    Match {
        slot: Int,
        ty: TypeRef,
        subject: Plan,
        arms: ArmPlan,
    },
    #[k::syntax("#planLetElse({value}, {pattern}, {next}, {fallback})")]
    LetElse {
        value: Plan,
        pattern: Plan,
        next: Plan,
        fallback: Plan,
    },
    #[k::syntax("#planVariantLetElse({ty}, {value}, {success}, {fallback}, {subject_error})")]
    VariantLetElse {
        ty: TypeRef,
        value: Plan,
        success: ArmPlan,
        fallback: Plan,
        subject_error: string::String,
    },
    #[k::syntax("#planCheckIrrefutableFallback({fallback}, {next})")]
    CheckIrrefutableFallback { fallback: Plan, next: Plan },
    #[k::syntax("#planProductLetElse({tests}, {success}, {fallback})")]
    ProductLetElse {
        tests: crate::product::ProductTests,
        success: Plan,
        fallback: Plan,
    },
    #[k::syntax("#planProductBinding({tests}, {success})")]
    ProductBinding {
        tests: crate::product::ProductTests,
        success: Plan,
    },
    #[k::syntax("#planVariantBinding({ty}, {value}, {success}, {subject_error})")]
    VariantBinding {
        ty: TypeRef,
        value: Plan,
        success: ArmPlan,
        subject_error: string::String,
    },
    #[k::syntax("#planDiscard({value}, {next})")]
    Discard { value: Plan, next: Plan },
    #[k::syntax("#planBinding({name}, {slot}, {ty}, {mutable}, {value}, {next})")]
    Binding {
        name: SourceIdentifier,
        slot: Int,
        ty: TypeRef,
        mutable: Bool,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planStorageWrite({field}, {actual}, {expected}, {value}, {next})")]
    StorageWrite {
        field: string::String,
        actual: TypeRef,
        expected: TypeRef,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planCapturedWrite({target}, {actual}, {expected}, {value}, {next})")]
    CapturedWrite {
        target: Place,
        actual: TypeRef,
        expected: TypeRef,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planWrite({slot}, {public}, {actual}, {expected}, {value}, {next})")]
    Write {
        slot: Int,
        public: Bool,
        actual: TypeRef,
        expected: TypeRef,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planInitialize({slot}, {value}, {next})")]
    Initialize { slot: Int, value: Plan, next: Plan },
    #[k::syntax("#planLexicalScope({slot}, {declaration}, {next})")]
    LexicalScope {
        slot: Int,
        declaration: TypeRef,
        next: Plan,
    },
    #[k::syntax("#planLexicalReference({place}, {slot}, {site}, {declaration}, {expected})")]
    LexicalReference {
        place: Place,
        slot: Int,
        site: Int,
        declaration: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#planCheckIrrefutableRecord({subject}, {written}, {fields}, {next})")]
    CheckIrrefutableRecord {
        subject: TypeRef,
        written: string::String,
        fields: List<crate::variants::PlannedVariantBinding>,
        next: Plan,
    },
    #[k::syntax("#planCheckIrrefutableVariant({tests}, {subject}, {arm}, {next})")]
    CheckIrrefutableVariant {
        tests: crate::product::ProductTests,
        subject: TypeRef,
        arm: ArmPlan,
        next: Plan,
    },
    #[k::syntax("#planReference({place}, {actual}, {expected})")]
    Reference {
        place: Place,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#planNumber({value}, {ty})")]
    Number { value: Int, ty: TypeRef },
    #[k::syntax("#planBool({value}, {ty})")]
    Boolean { value: Bool, ty: TypeRef },
    #[k::syntax("#planUnit({ty})")]
    Unit { ty: TypeRef },
    #[k::syntax("#planTuple({members}, {ty})")]
    Tuple { members: ProductPlan, ty: TypeRef },
    #[k::syntax("#checkBindingType({actual}, {expected}, {next})")]
    CheckBindingType {
        actual: TypeRef,
        expected: TypeRef,
        next: Plan,
    },
    #[k::syntax("#checkVariantPatternType({actual}, {expected}, {reason}, {next})")]
    CheckVariantPatternType {
        actual: TypeRef,
        expected: TypeRef,
        reason: string::String,
        next: Plan,
    },
    #[k::syntax("#checkBindingLiteral({literal}, {next})")]
    CheckBindingLiteral { literal: Plan, next: Plan },
    #[k::syntax("#planDisclosed({site}, {origin}, {value})")]
    Disclosed {
        site: Int,
        origin: SourceOrigin,
        value: Plan,
    },
    #[k::syntax("#planAnnotatedInitializer({value})")]
    AnnotatedInitializer { value: Plan },
    #[k::syntax("#planPublicBindingValue({value})")]
    PublicValue { value: Plan },
    #[k::syntax("#planGroup({value})")]
    Group { value: Plan },
    #[k::syntax("#planNegate({ty}, {expected}, {value}, {origin})")]
    Negation {
        ty: TypeRef,
        expected: TypeRef,
        value: Plan,
        origin: SourceOrigin,
    },
    #[k::syntax("#planBooleanNot({value}, {expected})")]
    BooleanNot { value: Plan, expected: TypeRef },
    #[k::syntax(
        "#planArithmetic({operator}, {left_type}, {right_type}, {expected}, {left}, {right})"
    )]
    Arithmetic {
        operator: TypedOperator,
        left_type: TypeRef,
        right_type: TypeRef,
        expected: TypeRef,
        left: Plan,
        right: Plan,
    },
    #[k::syntax("#planEquality({ty}, {operand_type}, {left}, {right})")]
    Equality {
        ty: TypeRef,
        operand_type: TypeRef,
        left: Plan,
        right: Plan,
    },
    #[k::syntax("#planOrdering({operator}, {ty}, {operand_type}, {left}, {right})")]
    Ordering {
        operator: TypedOperator,
        ty: TypeRef,
        operand_type: TypeRef,
        left: Plan,
        right: Plan,
    },
}

// Each syntax node gets a distinct supply, including nodes in sibling
// scopes. A local declaration can use its own supply for its slot and type.
#[k::function(total, internal)]
pub fn Child(parent: k::Term<Int>, offset: k::Term<Int>) -> k::Term<Int> {
    4 * parent + offset
}

#[k::function(partial, internal)]
pub fn PlanBody(
    body: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn Declare(
    binding: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn DeclareLast(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(
    total,
    underspecified = "omitted_unit_return and omitted_nonunit_return partition Destination::Returns",
    internal
)]
pub fn EmptyTail(destination: k::Term<BodyDestination>) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn LocalPlace(public: k::Term<Bool>, slot: k::Term<Int>) -> k::Term<Place> {
    if public {
        BindingPlace::PublicLocal(slot)
    } else {
        BindingPlace::Local(slot)
    }
}

#[k::function(total, internal)]
pub fn RequirePublic(public: k::Term<Bool>, value: k::Term<Plan>) -> k::Term<Plan> {
    if public {
        Pending::PublicValue(value)
    } else {
        value
    }
}

#[k::function(partial, internal)]
pub fn Assign(
    binding: k::Term<Binding>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanValue(
    expr: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial)]
fn PlanPostfixCall(
    callee: k::Term<SourceExpr>,
    arguments: k::Term<PostfixArguments>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanPostfixCall;
    method_with_arguments: (Expr::FieldAccess(receiver, member), CallSuffix::Positional(arguments), ty, scope, id) =>
        PlanValue(Expr::MethodCall(receiver, member, arguments), ty, scope, id);
    nullary_method: (Expr::FieldAccess(receiver, member), CallSuffix::Empty(), ty, scope, id) =>
        PlanValue(Expr::MethodCallNoArguments(receiver, member), ty, scope, id);
    // Check the callee before its arguments. Computed function values have no checked artifact yet.
    #[k::equation(owise)]
    computed: (callee, _, _, scope, id) =>
        Pending::ComputedCall(
            PlanValue(callee, Expected::Inferred(Child(id, 3)), scope, Child(id, 1)),
            Expected::Inferred(Child(id, 3)));
}

#[k::function(partial)]
fn PlanGroupedPostfixCall(
    callee: k::Term<GroupedExpr>,
    arguments: k::Term<PostfixArguments>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanGroupedPostfixCall;
    peel_parentheses: (Grouping::Parentheses(callee), arguments, ty, scope, id) =>
        PlanPostfixCall(callee, arguments, ty, scope, id);
}

#[k::equation]
fn postfix_grouped(
    callee: GroupedExpr,
    arguments: PostfixArguments,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(callee, arguments, ty, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanGroupedPostfixCall(callee, arguments, ty, scope, id)
}

#[k::equation]
fn postfix_named_with_arguments(
    name: SourceIdentifier,
    arguments: Arguments,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(
        name,
        CallSuffix::Positional(arguments),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(Expr::Call(name, arguments), ty, scope, id)
}

#[k::equation]
fn postfix_named_without_arguments(
    name: SourceIdentifier,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(name, CallSuffix::Empty(), ty, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(Expr::CallNoArguments(name), ty, scope, id)
}

#[k::equation]
fn postfix_qualified_with_arguments(
    owner: SourceIdentifier,
    member: SourceIdentifier,
    arguments: Arguments,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(
        SourceScope::Qualified(owner, member),
        CallSuffix::Positional(arguments),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(
        Expr::ConstructorCall(owner, member, arguments),
        ty,
        scope,
        id,
    )
}

#[k::equation]
fn postfix_qualified_without_arguments(
    owner: SourceIdentifier,
    member: SourceIdentifier,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(
        SourceScope::Qualified(owner, member),
        CallSuffix::Empty(),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(
        Expr::ConstructorCallNoArguments(owner, member),
        ty,
        scope,
        id,
    )
}

#[k::equation]
fn postfix_nested_qualified_with_arguments(
    owner: SourceIdentifier,
    member: QualifiedName,
    arguments: Arguments,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(
        SourceScope::Qualified(owner, member),
        CallSuffix::Positional(arguments),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(Expr::QualifiedCall(owner, member, arguments), ty, scope, id)
}

#[k::equation]
fn postfix_nested_qualified_without_arguments(
    owner: SourceIdentifier,
    member: QualifiedName,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanPostfixCall(
        SourceScope::Qualified(owner, member),
        CallSuffix::Empty(),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(Expr::QualifiedCallNoArguments(owner, member), ty, scope, id)
}

#[k::function(partial, internal)]
pub fn PlanIntegerPair(
    op: k::Term<TypedOperator>,
    left: k::Term<SourceExpr>,
    right: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    let operands = Child(id, 3);
    let left_type = Expected::Inferred(Child(operands, 1));
    let right_type = Expected::Inferred(Child(operands, 2));
    Pending::Arithmetic(
        op,
        left_type,
        right_type,
        ty,
        PlanValue(left, left_type, scope, Child(id, 1)),
        PlanValue(right, right_type, scope, Child(id, 2)),
    )
}

#[k::function(partial)]
fn PlanLogical(
    conjunction: k::Term<Bool>,
    left: k::Term<SourceExpr>,
    right: k::Term<SourceExpr>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    let operands = Child(id, 3);
    let left_type = Expected::Inferred(Child(operands, 1));
    let right_type = Expected::Inferred(Child(operands, 2));
    Pending::Logical(
        conjunction,
        left_type,
        right_type,
        PlanValue(left, left_type, scope, Child(id, 1)),
        PlanValue(right, right_type, scope, Child(id, 2)),
        expected,
    )
}

#[k::function(partial)]
fn PlanOrderedComparison(
    operator: k::Term<TypedOperator>,
    left: k::Term<SourceExpr>,
    right: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Ordering(
        operator,
        ty,
        Expected::Inferred(id),
        PlanValue(left, Expected::Inferred(id), scope, Child(id, 1)),
        PlanValue(right, Expected::Inferred(id), scope, Child(id, 2)),
    )
}

#[k::function(
    total,
    underspecified = "EnclosingScope is internal to FindBinding",
    internal
)]
pub fn Read(binding: k::Term<Binding>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanGroup(
    expression: k::Term<GroupedExpr>,
    ty: k::Term<TypeRef>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanDecimal(value: k::Term<Int>, ty: k::Term<TypeRef>, id: k::Term<Int>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanRadix(text: k::Term<string::String>, ty: k::Term<TypeRef>) -> k::Term<Plan> {
    Pending::Number(ReadRadix(text), ty)
}

k::equations! {
    for PlanBody;
    use Block::*;
    use Lexical::Scope;
    let_local: (Let(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), false, false, value, next, ty, scope, id);
    let_last: (LetLast(name, value), ty, scope, id) =>
        DeclareLast(name, Expected::Inferred(id), false, false, value, ty, scope, id);
    let_mutable_local: (LetMutable(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), true, false, value, next, ty, scope, id);
    let_mutable_last: (LetMutableLast(name, value), ty, scope, id) =>
        DeclareLast(name, Expected::Inferred(id), true, false, value, ty, scope, id);
    let_public_local: (LetPublic(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), false, true, value, next, ty, scope, id);
    let_public_last: (LetPublicLast(name, value), ty, scope, id) =>
        DeclareLast(name, Expected::Inferred(id), false, true, value, ty, scope, id);
    let_mutable_public_local: (LetPublicMutable(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), true, true, value, next, ty, scope, id);
    let_mutable_public_last: (LetPublicMutableLast(name, value), ty, scope, id) =>
        DeclareLast(name, Expected::Inferred(id), true, true, value, ty, scope, id);
    let_typed_local: (LetTyped(name, annotation, value, next), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotated(name, annotation, ScopedFormalAnnotation(annotation, visible), false, false, value, next, ty, scope, id);
    let_typed_last: (LetTypedLast(name, annotation, value), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotatedLast(name, ScopedFormalAnnotation(annotation, visible), false, false, value, ty, scope, id);
    let_mutable_typed_local: (LetMutableTyped(name, annotation, value, next), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotated(name, annotation, ScopedFormalAnnotation(annotation, visible), true, false, value, next, ty, scope, id);
    let_mutable_typed_last: (LetMutableTypedLast(name, annotation, value), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotatedLast(name, ScopedFormalAnnotation(annotation, visible), true, false, value, ty, scope, id);
    let_public_typed_local: (LetPublicTyped(name, annotation, value, next), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotated(name, annotation, ScopedFormalAnnotation(annotation, visible), false, true, value, next, ty, scope, id);
    let_public_typed_last: (LetPublicTypedLast(name, annotation, value), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotatedLast(name, ScopedFormalAnnotation(annotation, visible), false, true, value, ty, scope, id);
    let_public_mutable_typed_local: (LetPublicMutableTyped(name, annotation, value, next), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotated(name, annotation, ScopedFormalAnnotation(annotation, visible), true, true, value, next, ty, scope, id);
    let_public_mutable_typed_last: (LetPublicMutableTypedLast(name, annotation, value), ty, scope @ Scope(visible, _), id) =>
        DeclareAnnotatedLast(name, ScopedFormalAnnotation(annotation, visible), true, true, value, ty, scope, id);
    let_destructure: (LetDestructure(pattern, value, next), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(false, false), value, next, destination, scope, id);
    final_destructure: (LetDestructureLast(pattern, value), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(false, false), value, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    let_mutable_product: (LetMutableProduct(pattern, value, next), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(true, false), value, next, destination, scope, id);
    final_mutable_product: (LetMutableProductLast(pattern, value), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(true, false), value, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    let_public_product: (LetPublicProduct(pattern, value, next), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(false, true), value, next, destination, scope, id);
    final_public_product: (LetPublicProductLast(pattern, value), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(false, true), value, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    let_public_mutable_product: (LetPublicMutableProduct(pattern, value, next), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(true, true), value, next, destination, scope, id);
    final_public_mutable_product: (LetPublicMutableProductLast(pattern, value), destination, scope, id) =>
        PlanDestructure(pattern, PatternContext::Let(true, true), value, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    let_annotated_product: (LetAnnotatedProduct(mode, pattern, annotation, value, next), destination, scope @ Scope(visible, _), id) =>
        PlanAnnotatedStructuredBinding(mode, pattern, ScopedFormalAnnotation(annotation, visible), annotation, value, next, destination, scope, id);
    final_annotated_product: (LetAnnotatedProductLast(mode, pattern, annotation, value), destination, scope @ Scope(visible, _), id) =>
        PlanAnnotatedStructuredBinding(mode, pattern, ScopedFormalAnnotation(annotation, visible), annotation, value, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    inferred_let_else: (LetElse(pattern, value, fallback, next), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Inferred(id), value, fallback, next, ty, scope, id);
    final_inferred_let_else: (LetElseLast(pattern, value, fallback), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Inferred(id), value, fallback, BracedBlockSyntax::EmptyBlock(), ty, scope, id);
    annotated_let_else: (LetElseTyped(pattern, annotation, value, fallback, next), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Fixed(Annotated(annotation)), value, fallback, next, ty, scope, id);
    final_annotated_let_else: (LetElseTypedLast(pattern, annotation, value, fallback), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Fixed(Annotated(annotation)), value, fallback, BracedBlockSyntax::EmptyBlock(), ty, scope, id);
    variant_let_else: (LetElseDestructure(pattern, value, fallback, next), ty, scope, id) =>
        PlanVariantLetElse(pattern, value, fallback, next, ty, scope, id);
    final_variant_let_else: (LetElseDestructureLast(pattern, value, fallback), ty, scope, id) =>
        PlanVariantLetElse(pattern, value, fallback, BracedBlockSyntax::EmptyBlock(), ty, scope, id);
    annotated_product_let_else: (LetElseAnnotatedProduct(mode, pattern, annotation, value, fallback, next),
            destination, scope @ Scope(visible, _), id) =>
        PlanAnnotatedProductLetElse(mode, pattern, ScopedAnnotation(annotation, visible), value, fallback, next, destination, scope, id);
    final_annotated_product_let_else: (LetElseAnnotatedProductLast(mode, pattern, annotation, value, fallback),
            destination, scope @ Scope(visible, _), id) =>
        PlanAnnotatedProductLetElse(mode, pattern, ScopedAnnotation(annotation, visible), value, fallback,
            BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    modified_product_let_else: (LetElseModifiedProduct(modifier, pattern, value, fallback, next),
            destination, scope @ Scope(visible, _), id) =>
        PlanDestructuringLetElse(pattern, Expected::Inferred(id), TupleLetElseContext(ModifiedTupleBindingMode(modifier)),
            PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, destination), Child(id, 1)),
            fallback, next, destination, scope, id);
    final_modified_product_let_else: (LetElseModifiedProductLast(modifier, pattern, value, fallback),
            destination, scope @ Scope(visible, _), id) =>
        PlanDestructuringLetElse(pattern, Expected::Inferred(id), TupleLetElseContext(ModifiedTupleBindingMode(modifier)),
            PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, destination), Child(id, 1)),
            fallback, BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    name_let_else: (LetElseName(mode, binding, value, fallback, next), destination, scope, id) =>
        PlanNameLetElse(binding, TupleLetElseContext(mode), value, fallback, next, destination, scope, id);
    final_name_let_else: (LetElseNameLast(mode, binding, value, fallback), destination, scope, id) =>
        PlanNameLetElse(binding, TupleLetElseContext(mode), value, fallback, BracedBlockSyntax::EmptyBlock(),
            destination, scope, id);
    literal_binding: (LetLiteral(mode, binding, value, next), destination, scope, id) =>
        PlanLiteralBinding(binding, mode, value, LiteralBindingFailure::MustMatch(), next, destination, scope, id);
    final_literal_binding: (LetLiteralLast(mode, binding, value), destination, scope, id) =>
        PlanLiteralBinding(binding, mode, value, LiteralBindingFailure::MustMatch(), BracedBlockSyntax::EmptyBlock(),
            destination, scope, id);
    modified_literal_let_else: (LetElseModifiedLiteral(modifier, binding, value, fallback, next), destination, scope, id) =>
        PlanLiteralBinding(binding, ModifiedTupleBindingMode(modifier), value, LiteralBindingFailure::Fallback(fallback),
            next, destination, scope, id);
    final_modified_literal_let_else: (LetElseModifiedLiteralLast(modifier, binding, value, fallback), destination, scope, id) =>
        PlanLiteralBinding(binding, ModifiedTupleBindingMode(modifier), value, LiteralBindingFailure::Fallback(fallback),
            BracedBlockSyntax::EmptyBlock(), destination, scope, id);
    #[k::requires(crate::invoke::HasBinding(visible, IdentifierText(name)))]
    reassign_local: (Assignment(name, value, next), ty, Scope(visible, declared), id) =>
        Assign(FindBinding(visible, IdentifierText(name)), value, next, ty, Scope(visible, declared), id);
    #[k::requires(!crate::invoke::HasBinding(visible, IdentifierText(name)))]
    unknown_target: (Assignment(name, _, _), _, Scope(visible, _), _) =>
        Pending::Error("unbound-name");
    assignment_last: (AssignLast(name, value), ty, scope, id) =>
        PlanBody(Assignment(name, value, UnitSyntax::Unit()), ty, scope, id);
    bare_final_yield: (BareYield(), destination, _, _) =>
        BareYieldIn(ModeOf(destination), EmptyTail(destination));
    bare_yield_then: (BareYieldThen(next), destination, scope, id) =>
        BareYieldIn(ModeOf(destination), PlanBody(next, destination, scope, Child(id, 1)));
    abi_final_yield: (AbiYield(names), destination, Scope(visible, _), _) =>
        AbiYieldIn(ModeOf(destination), names, visible, EmptyTail(destination));
    abi_yield_then: (AbiYieldThen(names, next), destination, scope @ Scope(visible, _), id) =>
        AbiYieldIn(ModeOf(destination), names, visible, PlanBody(next, destination, scope, Child(id, 1)));
    resume: (Resume(), destination, _, _) => PlanResume(destination);
    resume_then: (ResumeThen(rest), destination, scope, id) =>
        Pending::CheckRemainder(PlanResume(destination), PlanBody(rest, destination, scope, Child(id, 1)));
    #[k::equation(owise)]
    discard_expression: (Discard(value, next), ty, Scope(visible, declared), id) =>
        Pending::Discard(PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, ty), Child(id, 1)),
            PlanBody(next, ty, Scope(visible, declared), Child(id, 2)));
    #[k::equation(owise)]
    discard_last_expression: (DiscardLast(value), destination, Scope(visible, _), id) =>
        Pending::Discard(PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, destination), Child(id, 1)), EmptyTail(destination));
    explicit_return: (Return(value), destination, Scope(visible, _), id) =>
        PlanReturn(value, destination, visible, id);
    explicit_unit_return: (ReturnUnit(), destination, _, _) =>
        PlanUnitReturn(FunctionType(destination));
    returning_statement: (ReturnThen(value, rest), destination, Scope(visible, declared), id) =>
        Pending::CheckRemainder(PlanReturn(value, destination, visible, Child(id, 1)),
            PlanBody(rest, AfterReturnDestination(destination), Scope(visible, declared), Child(id, 2)));
    returning_unit_statement: (ReturnUnitThen(rest), destination, scope, id) =>
        Pending::CheckRemainder(PlanUnitReturn(FunctionType(destination)),
            PlanBody(rest, AfterReturnDestination(destination), scope, Child(id, 1)));
    nested_block: (BracedBlockSyntax::Block(body), destination, Scope(visible, _), id) =>
        ApplyControlResult(destination,
            PlanBody(body, InferBranchDestination(destination), Scope(visible, set::empty()), Child(id, 1)));
    empty_scoped_block: (BracedBlockSyntax::EmptyBlock(), destination, _, _) =>
        ApplyControlResult(destination, EmptyTail(InferBranchDestination(destination)));
    followed_scoped_block: (BlockExpressionThen(block @ BracedBlockSyntax::Block(_), next), destination,
        Scope(visible, declared), id) =>
        Pending::Discard(PlanValue(block, Expected::Inferred(Child(id, 1)), ValueScopeFor(visible, destination), Child(id, 2)),
            PlanBody(next, destination, Scope(visible, declared), Child(id, 3)));
    followed_empty_block: (BlockExpressionThen(BracedBlockSyntax::EmptyBlock(), next), destination, scope, id) =>
        PlanBody(next, destination, scope, Child(id, 1));
    followed_match: (BlockExpressionThen(block @ MatchSyntax::Match(_, _), next), destination, scope, id) =>
        PlanBody(Discard(block, next), destination, scope, id);
    followed_empty_match: (BlockExpressionThen(MatchSyntax::EmptyMatch(subject), _), destination, Scope(visible, _), id) =>
        PlanEmptyMatch(subject, ValueScopeFor(visible, destination), id);
    while_then: (WhileThen(condition, body, next), destination, Scope(visible, declared), id) =>
        PlanLoop(condition, body, destination, visible, id,
            PlanBody(next, destination, Scope(visible, declared), Child(id, 3)));
    while_last: (While(condition, body), destination, Scope(visible, _), id) =>
        PlanLoop(condition, body, destination, visible, id, EmptyTail(destination));
    followed_try: (TryThen(subject, next), destination, Scope(visible, declared), id) =>
        PlanTry(subject, PlanBody(next, destination, Scope(visible, declared), Child(id, 3)), destination, visible, id);
    empty_match_body: (MatchSyntax::EmptyMatch(subject), destination, Scope(visible, _), id) => PlanEmptyMatch(subject, ValueScopeFor(visible, destination), id);
    match_body: (MatchSyntax::Match(subject, arms), ty, Scope(visible, _), id) =>
        ApplyControlResult(ty, crate::control::PlanMatchWithSubject(
            PlanValue(subject, Expected::Inferred(id), ValueScopeFor(visible, ty), Child(id, 1)),
            arms, InferBranchDestination(ty), visible, id));
}

#[k::function(partial, internal)]
pub fn PlanLoop(
    condition: k::Term<SourceExpr>,
    body: k::Term<BracedBlock>,
    destination: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
    next: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Loop(
        PlanValue(
            condition,
            Expected::Fixed(Type::Bool()),
            ValueScopeFor(visible, destination),
            Child(id, 1),
        ),
        PlanBody(
            crate::control::BracedContents(body),
            DiscardDestination(destination),
            Lexical::Scope(visible, set::empty()),
            Child(id, 2),
        ),
        next,
    )
}

#[k::equation]
fn final_conditional_statement(
    branch: ConditionalExpr,
    destination: BodyDestination,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        Block::DiscardLast(branch),
        destination,
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    FinishConditionalStatement(
        PlanConditionalBody(
            branch,
            DiscardDestination(destination),
            visible,
            Child(id, 1),
        ),
        destination,
    )
}

#[k::function(partial, internal)]
pub fn FinishConditionalStatement(
    branch: k::Term<Plan>,
    destination: k::Term<BodyDestination>,
) -> k::Term<Plan> {
    if Diverges(branch) {
        Pending::BranchThen(branch, EmptyTail(DiscardDestination(destination)))
    } else {
        Pending::BranchThen(branch, EmptyTail(destination))
    }
}

#[k::equation]
fn final_try(
    subject: TryStatement,
    destination: BodyDestination,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        subject,
        destination,
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    FinalTry(
        PlanTry(subject, EmptyTail(destination), destination, visible, id),
        destination,
    )
}

#[k::equation]
fn followed_conditional(
    branch: ConditionalExpr,
    next: Body,
    destination: BodyDestination,
    visible: Map,
    declared: Set,
    id: Int,
    k::term![PlanBody(
        Block::BlockExpressionThen(branch, next),
        destination,
        Lexical::Scope(visible, declared),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::BranchThen(
        PlanConditionalBody(
            branch,
            DiscardDestination(destination),
            visible,
            Child(id, 1),
        ),
        PlanBody(
            next,
            destination,
            Lexical::Scope(visible, declared),
            Child(id, 2),
        ),
    )
}

#[k::equation]
fn followed_terminated_conditional(
    branch: ConditionalExpr,
    next: Body,
    destination: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![PlanBody(
        Block::Discard(branch, next),
        destination,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanBody(
        Block::BlockExpressionThen(branch, next),
        destination,
        scope,
        id,
    )
}

#[k::equation]
fn plan_tail_conditional(
    syntax: ConditionalExpr,
    destination: BodyDestination,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        syntax,
        destination,
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanConditionalBody(syntax, WrittenTailDestination(destination), visible, id)
}

#[k::function(partial, internal)]
pub fn PlanReturn(
    value: k::Term<SourceExpr>,
    destination: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    let ty = FunctionType(destination);
    Pending::Return(
        ty,
        PlanCoercibleValue(
            value,
            Expected::Fixed(ty),
            ValueScopeFor(visible, destination),
            id,
        ),
    )
}

#[k::function(total, internal)]
pub fn PlanUnitReturn(ty: k::Term<ValueType>) -> k::Term<Plan> {
    Pending::Return(ty, Pending::Unit(Expected::Fixed(ty)))
}

#[k::equation(owise)]
fn plan_tail(
    value: SourceExpr,
    ty: ValueType,
    mode: BodyMode,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::Returns(ty, mode),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Tail(
        ty,
        PlanCoercibleValue(
            value,
            Expected::Fixed(ty),
            ValueContext::Scope(visible, ty, mode),
            id,
        ),
    )
}

#[k::equation(owise)]
fn plan_tail_after_return(
    value: SourceExpr,
    ty: ValueType,
    mode: BodyMode,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::AfterReturn(ty, mode),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Tail(
        ty,
        PlanCoercibleValue(
            value,
            Expected::Fixed(ty),
            ValueContext::Scope(visible, ty, mode),
            id,
        ),
    )
}

#[k::equation(owise)]
fn plan_handler_tail(
    value: SourceExpr,
    function: ValueType,
    result: ValueType,
    mode: BodyMode,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::Handles(function, result, mode),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::HandlerTail(
        result,
        PlanValue(
            value,
            Expected::Fixed(result),
            ValueContext::Scope(visible, function, mode),
            id,
        ),
    )
}

#[k::equation(owise)]
fn plan_discarded_tail(
    value: SourceExpr,
    function: ValueType,
    mode: BodyMode,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::Discards(function, mode),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::UnusedTail(
        Expected::Inferred(id),
        PlanValue(
            value,
            Expected::Inferred(id),
            ValueContext::Scope(visible, function, mode),
            Child(id, 1),
        ),
    )
}

#[k::equation(owise)]
fn plan_inferred_branch_tail(
    value: SourceExpr,
    function: ValueType,
    mode: BodyMode,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::InfersBranch(function, mode),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::InferredBranchTail(
        Expected::Inferred(id),
        PlanValue(
            value,
            Expected::Inferred(id),
            ValueContext::Scope(visible, function, mode),
            Child(id, 1),
        ),
    )
}

k::equations! {
    for Declare;
    use Lexical::Scope;
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    discard_ordinary_wildcard: (name, ty, _, public, value, next, result, scope @ Scope(visible, _), id) =>
        Pending::Discard(DiscardedBindingInitializer(value, ty, public, visible, result, id),
            PlanBody(next, result, scope, Child(id, 2)));
    #[k::requires(!string::eq(IdentifierText(name), "_") && set::contains(IdentifierText(name), declared))]
    duplicate_local: (name, _, _, _, _, _, _, Scope(_, declared), _) => Pending::Error("duplicate-local");
    #[k::equation(owise)]
    bind_local: (name, ty, mutable, public, value, next, result, scope @ Scope(visible, _), id) =>
        DeclareValue(name, ty, mutable, public, PlanCoercibleValue(value, ty, ValueScopeFor(visible, result), Child(id, 1)), next, result, scope, id);
}

#[k::constructors(sort = LiteralFailure, result = k::KResult)]
enum LiteralBindingFailure {
    #[k::syntax("#literalMustMatch")]
    MustMatch(),
    #[k::syntax("#literalBindingFallback({body})")]
    Fallback { body: BracedBlock },
}

#[k::function(partial)]
fn PlanLiteralBinding(
    binding: k::Term<LiteralBindingHead>,
    mode: k::Term<TupleBindingMode>,
    value: k::Term<SourceExpr>,
    failure: k::Term<LiteralFailure>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn inferred_literal_binding(
    pattern: ScalarLiteral,
    mode: TupleBindingMode,
    value: SourceExpr,
    failure: LiteralFailure,
    next: Body,
    destination: BodyDestination,
    visible: Map,
    declared: Set,
    id: Int,
    k::term![PlanLiteralBinding(
        pattern,
        mode,
        value,
        failure,
        next,
        destination,
        Lexical::Scope(visible, declared),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    let ty = Expected::Inferred(id);
    let initializer = PlanValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1));
    FinishLiteralBinding(
        pattern,
        ty,
        RequirePublic(PatternPublic(TupleLetElseContext(mode)), initializer),
        failure,
        next,
        destination,
        Lexical::Scope(visible, declared),
        id,
    )
}

#[k::function(partial)]
fn PlanAnnotatedLiteralBinding(
    pattern: k::Term<ScalarLiteral>,
    annotation: k::Term<AnnotationResolution>,
    public: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    failure: k::Term<LiteralFailure>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanLiteralBinding;
    annotated_literal_binding: (LiteralBinding::AnnotatedBindingLiteral(pattern, annotation), mode, value,
            failure, next, destination, scope @ Lexical::Scope(visible, _), id) =>
        PlanAnnotatedLiteralBinding(pattern, ScopedAnnotation(annotation, visible), PatternPublic(TupleLetElseContext(mode)),
            value, failure, next, destination, scope, id);
}

k::equations! {
    for PlanAnnotatedLiteralBinding;
    checked_literal_annotation: (pattern, ResolvedAnnotation::Known(ty), public, value, failure, next,
            destination, scope @ Lexical::Scope(visible, _), id) =>
        FinishLiteralBinding(pattern, Expected::Fixed(ty), RequirePublic(public, Pending::AnnotatedInitializer(
            PlanCoercibleValue(value, Expected::Fixed(ty), ValueScopeFor(visible, destination), Child(id, 1)))),
            failure, next, destination, scope, id);
    invalid_literal_annotation: (_, ResolvedAnnotation::Rejected(reason), _, value, _, _, destination,
            Lexical::Scope(visible, _), id) =>
        RejectBindingAnnotation(reason, value, destination, visible, id);
}

#[k::function(partial)]
fn FinishLiteralBinding(
    pattern: k::Term<ScalarLiteral>,
    ty: k::Term<TypeRef>,
    value: k::Term<Plan>,
    failure: k::Term<LiteralFailure>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn irrefutable_unit_binding(
    unit: UnitExpr,
    ty: TypeRef,
    value: Plan,
    next: Body,
    destination: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![FinishLiteralBinding(
        unit,
        ty,
        value,
        LiteralBindingFailure::MustMatch(),
        next,
        destination,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Discard(
        value,
        Pending::CheckBindingLiteral(
            PlanPatternLiteral(unit, ty),
            PlanBody(next, destination, scope, Child(id, 2)),
        ),
    )
}

k::equations! {
    for FinishLiteralBinding;
    literal_fallback: (pattern, ty, value, LiteralBindingFailure::Fallback(fallback), next, destination, scope, id) =>
        PlanLiteralLetElse(pattern, ty, value, fallback, next, destination, scope, id);
    #[k::equation(owise)]
    refutable_literal_binding: (pattern, ty, value, LiteralBindingFailure::MustMatch(), _, _, _, _) =>
        Pending::Discard(value, Pending::CheckBindingLiteral(PlanPatternLiteral(pattern, ty),
            Pending::Error("refutable-let-pattern")));
}

#[k::function(partial)]
fn PlanNameLetElse(
    binding: k::Term<ScalarBindingHead>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn plan_inferred_name_fallback(
    name: SourceIdentifier,
    context: ProductPatternContext,
    value: SourceExpr,
    fallback: BracedBlock,
    next: Body,
    destination: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![PlanNameLetElse(
        name,
        context,
        value,
        fallback,
        next,
        destination,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanNameLetElseBinding(
        name,
        Expected::Inferred(id),
        context,
        value,
        fallback,
        next,
        destination,
        scope,
        id,
    )
}

#[k::function(partial)]
fn PlanAnnotatedNameLetElse(
    name: k::Term<SourceIdentifier>,
    annotation: k::Term<AnnotationResolution>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanNameLetElse;
    #[k::requires(set::contains(IdentifierText(name), declared))]
    redeclared_annotated_name: (ScalarBinding::AnnotatedBindingName(name, _), _, _, _, _, _,
            Lexical::Scope(_, declared), _) => Pending::Error("duplicate-local");
    #[k::requires(!set::contains(IdentifierText(name), declared))]
    annotated_name: (ScalarBinding::AnnotatedBindingName(name, annotation), context, value, fallback, next,
            destination, scope @ Lexical::Scope(visible, declared), id) =>
        PlanAnnotatedNameLetElse(name, ScopedAnnotation(annotation, visible), context, value, fallback,
            next, destination, scope, id);
}

k::equations! {
    for PlanAnnotatedNameLetElse;
    resolved: (name, ResolvedAnnotation::Known(ty), context, value, fallback, next, destination, scope, id) =>
        PlanNameLetElseBinding(name, Expected::Fixed(ty), context, value, fallback, next, destination, scope, id);
    rejected: (_, ResolvedAnnotation::Rejected(reason), _, value, _, _, destination, Lexical::Scope(visible, _), id) =>
        RejectBindingAnnotation(reason, value, destination, visible, id);
}

#[k::function(partial)]
fn PlanNameLetElseBinding(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanNameLetElseBinding;
    use Lexical::Scope;
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    discard_wildcard: (name, ty, context, value, fallback, next, destination, scope @ Scope(visible, _), id) =>
        Pending::Discard(DiscardedBindingInitializer(value, ty, PatternPublic(context), visible, destination, id),
            Pending::CheckIrrefutableFallback(PlanNameFallback(fallback, destination, visible, id),
                PlanBody(next, destination, scope, Child(id, 2))));
    #[k::requires(!string::eq(IdentifierText(name), "_") && set::contains(IdentifierText(name), declared))]
    redeclared_name: (name, _, _, _, _, _, _, Scope(_, declared), _) => Pending::Error("duplicate-local");
    #[k::equation(owise)]
    bind_name: (name, ty, context, value, fallback, next, destination, scope @ Scope(visible, _), id) =>
        BindNameLetElse(name, ty, PatternMutable(context), PatternPublic(context),
            PlanCoercibleValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1)),
            PlanNameFallback(fallback, destination, visible, id), next, destination, scope, id);
}

#[k::function(partial)]
fn PlanNameFallback(
    fallback: k::Term<BracedBlock>,
    destination: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    PlanBody(
        crate::control::BracedContents(fallback),
        DiscardDestination(destination),
        Lexical::Scope(visible, set::empty()),
        Child(id, 3),
    )
}

#[k::function(partial)]
fn DiscardedBindingInitializer(
    value: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    public: k::Term<Bool>,
    visible: k::Term<Map<BindingName, Binding>>,
    destination: k::Term<BodyDestination>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    RequirePublic(
        public,
        Pending::AnnotatedInitializer(PlanCoercibleValue(
            value,
            ty,
            ValueScopeFor(visible, destination),
            Child(id, 1),
        )),
    )
}

#[k::function(partial)]
fn RejectBindingAnnotation(
    reason: k::Term<string::String>,
    value: k::Term<SourceExpr>,
    destination: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Discard(
        PlanValue(
            value,
            Expected::Inferred(id),
            ValueScopeFor(visible, destination),
            Child(id, 1),
        ),
        Pending::Error(reason),
    )
}

#[k::function(partial)]
fn BindNameLetElse(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<Plan>,
    fallback: k::Term<Plan>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Binding(
        name,
        id,
        ty,
        mutable,
        RequirePublic(public, value),
        Pending::CheckIrrefutableFallback(
            fallback,
            PlanBody(
                next,
                destination,
                ScopeAfterBinding(name, LocalTypeHint(ty, value), mutable, public, scope, id),
                Child(id, 2),
            ),
        ),
    )
}

#[k::function(partial, internal)]
pub fn DeclareAnnotated(
    name: k::Term<SourceIdentifier>,
    written: k::Term<TypeAnnotation>,
    annotation: k::Term<AnnotationResolution>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for DeclareAnnotated;
    typed_local: (name, written, ResolvedAnnotation::Known(ty), mutable, public, value, next, result, scope @ Lexical::Scope(visible, _), id) =>
        Declare(name, ScopedKnownTypeReference(written, ty, visible), mutable, public, value, next, result, scope, id);
    declared_enum_ascription: (name, _, ResolvedAnnotation::DeclaredEnum(reference, _), mutable, public, value, next, result, scope, id) =>
        Declare(name, reference, mutable, public, value, next, result, scope, id);
    named_record_ascription: (name, _, ResolvedAnnotation::NamedRecord(record, fields, _), mutable, public, value, next, result, scope, id) =>
        Declare(name, Expected::NamedRecord(record, fields), mutable, public, value, next, result, scope, id);
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    invalid_wildcard_type: (name, _, ResolvedAnnotation::Rejected(reason), _, _, value, _, destination, Lexical::Scope(visible, _), id) =>
        RejectBindingAnnotation(reason, value, destination, visible, id);
    #[k::requires(!string::eq(IdentifierText(name), "_"))]
    invalid_local_type: (name, _, ResolvedAnnotation::Rejected(reason), _, _, _, _, _, _, _) => Pending::Error(reason);
}

#[k::function(partial, internal)]
pub fn DeclareAnnotatedLast(
    name: k::Term<SourceIdentifier>,
    annotation: k::Term<AnnotationResolution>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for DeclareAnnotatedLast;
    typed_last_local: (name, ResolvedAnnotation::Known(ty), mutable, public, value, result, scope, id) =>
        DeclareLast(name, Expected::Fixed(ty), mutable, public, value, result, scope, id);
    final_declared_enum_ascription: (name, ResolvedAnnotation::DeclaredEnum(reference, _), mutable, public, value, result, scope, id) =>
        DeclareLast(name, reference, mutable, public, value, result, scope, id);
    final_named_record_ascription: (name, ResolvedAnnotation::NamedRecord(record, fields, _), mutable, public, value, result, scope, id) =>
        DeclareLast(name, Expected::NamedRecord(record, fields), mutable, public, value, result, scope, id);
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    invalid_last_wildcard_type: (name, ResolvedAnnotation::Rejected(reason), _, _, value, destination, Lexical::Scope(visible, _), id) =>
        RejectBindingAnnotation(reason, value, destination, visible, id);
    #[k::requires(!string::eq(IdentifierText(name), "_"))]
    invalid_last_local_type: (name, ResolvedAnnotation::Rejected(reason), _, _, _, _, _, _) => Pending::Error(reason);
}

#[k::function(partial, internal)]
pub fn PlanCoercibleValue(
    value: k::Term<SourceExpr>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanCoercibleValue;
    erased_utxo_context: (value, Expected::Fixed(target @ AggregateType::AnyUtxo()), scope, site) =>
        Pending::ResourceCoercion(PlanValue(value, Expected::Inferred(site), scope, Child(site, 1)), Expected::Inferred(site), target);
    erased_token_context: (value, Expected::Fixed(target @ AggregateType::AnyToken()), scope, site) =>
        Pending::ResourceCoercion(PlanValue(value, Expected::Inferred(site), scope, Child(site, 1)), Expected::Inferred(site), target);
    #[k::equation(owise)]
    ordinary_value_context: (value, expected, scope, site) => PlanValue(value, expected, scope, site);
}

#[k::function(partial, internal)]
pub fn DeclareValue(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    value: k::Term<Plan>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for DeclareValue;
    declare_checked_initializer: (name, ty, mutable, public, value, next, destination, scope, id) =>
        Pending::Binding(name, id, ty, mutable, RequirePublic(public, value),
            PlanBody(next, destination, ScopeAfterBinding(name, LocalTypeHint(ty, value), mutable, public, scope, id), Child(id, 2)));
}

#[k::function(partial)]
fn ScopeAfterBinding(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    public: k::Term<Bool>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Scope>;

k::equations! {
    for ScopeAfterBinding;
    extend_lexical_scope: (name, ty, mutable, public, Lexical::Scope(visible, declared), id) =>
        Lexical::Scope(
            map::update(visible, IdentifierText(name), BoundName::Bound(LocalPlace(public, id), ty, mutable)),
            set::union(declared, set::item(IdentifierText(name))));
}

#[k::function(total, internal)]
pub fn LocalTypeHint(expected: k::Term<TypeRef>, value: k::Term<Plan>) -> k::Term<TypeRef>;

k::equations! {
    for LocalTypeHint;
    locally_constructed_utxo: (Expected::Inferred(_), Pending::Invoke(_, _, Expected::Fixed(AggregateType::Resource(resource)), _)) =>
        Expected::Fixed(AggregateType::Resource(resource));
    known_tuple_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::Fixed(AggregateType::Tuple(_)), _)) => actual;
    known_tuple_call_result: (Expected::Inferred(_), Pending::Invoke(_, _, actual @ Expected::Fixed(AggregateType::Tuple(_)), _)) => actual;
    #[k::requires(set::size(FreeTypeRepresentatives(actual, Types::Substitution(map::empty(), set::empty()))) == 0)]
    source_prelude_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::PreludeEnum(_, _), _)) => actual;
    declared_enum_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::DeclaredEnum(_, _, _), _)) => actual;
    local_utxo_alias: (Expected::Inferred(_), Pending::Reference(_, Expected::Fixed(AggregateType::Resource(resource)), _)) =>
        Expected::Fixed(AggregateType::Resource(resource));
    erased_utxo_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::Fixed(AggregateType::AnyUtxo()), _)) => actual;
    erased_utxo_invocation: (Expected::Inferred(_), Pending::Invoke(_, _, actual @ Expected::Fixed(AggregateType::AnyUtxo()), _)) => actual;
    erased_utxo_method_value: (Expected::Inferred(_), Pending::Method(_, _, _, actual @ Expected::Fixed(AggregateType::AnyUtxo()), _)) => actual;
    locally_constructed_token: (Expected::Inferred(_), Pending::Invoke(_, _, actual @ Expected::Fixed(AggregateType::ConcreteToken(_)), _)) => actual;
    local_token_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::Fixed(AggregateType::ConcreteToken(_)), _)) => actual;
    local_token_interface_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::Fixed(AggregateType::AnyToken()), _)) => actual;
    local_narrowed_abi: (Expected::Inferred(_), Pending::NarrowedReceiver(_, _, actual, _, _)) => actual;
    local_abi_alias: (Expected::Inferred(_), Pending::Reference(_, actual @ Expected::Fixed(AggregateType::Abi(_)), _)) => actual;
    local_abi_call: (Expected::Inferred(_), Pending::Invoke(_, _, actual @ Expected::Fixed(AggregateType::Abi(_)), _)) => actual;
    local_abi_method_value: (Expected::Inferred(_), Pending::Method(_, _, _, actual @ Expected::Fixed(AggregateType::Abi(_)), _)) => actual;
    grouped_initializer: (expected, Pending::Group(value)) => LocalTypeHint(expected, value);
    #[k::equation(owise)]
    use_binding_constraint: (expected, _) => expected;
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for LocalTypeHint;
    erased_utxo_call_value: (Expected::Inferred(_), Pending::CallValue(_, actual @ Expected::Fixed(AggregateType::AnyUtxo()), _, _)) => actual;
    local_abi_call_value: (Expected::Inferred(_), Pending::CallValue(_, actual @ Expected::Fixed(AggregateType::Abi(_)), _, _)) => actual;
}

k::equations! {
    for DeclareLast;
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    discard_final_ordinary_wildcard: (name, ty, _, public, value, result, Lexical::Scope(visible, _), id) =>
        Pending::Discard(DiscardedBindingInitializer(value, ty, public, visible, result, id), EmptyTail(result));
    #[k::requires(!string::eq(IdentifierText(name), "_") && set::contains(IdentifierText(name), declared))]
    repeated_last_binding: (name, _, _, _, _, _, Lexical::Scope(_, declared), _) => Pending::Error("duplicate-local");
    #[k::equation(owise)]
    final_binding: (name, ty, mutable, public, value, result, Lexical::Scope(visible, _), id) =>
        Pending::Binding(name, id, ty, mutable, RequirePublic(public, PlanCoercibleValue(value, ty, ValueScopeFor(visible, result), Child(id, 1))), EmptyTail(result));
}

k::equations! {
    for EmptyTail;
    omitted_unit_return: (Destination::Returns(AggregateType::Unit(), _)) =>
        Pending::Tail(AggregateType::Unit(), Pending::Unit(Expected::Fixed(AggregateType::Unit())));
    omitted_tail_after_return: (Destination::AfterReturn(_, _)) =>
        Pending::Tail(AggregateType::Unit(), Pending::Unit(Expected::Fixed(AggregateType::Unit())));
    discarded_empty_block: (Destination::Discards(_, _)) =>
        Pending::UnusedTail(Expected::Fixed(AggregateType::Unit()), Pending::Unit(Expected::Fixed(AggregateType::Unit())));
    empty_handler_tail: (Destination::Handles(_, _, _)) =>
        Pending::HandlerTail(AggregateType::Unit(), Pending::Unit(Expected::Fixed(AggregateType::Unit())));
    empty_inferred_branch: (Destination::InfersBranch(_, _)) =>
        Pending::InferredBranchTail(Expected::Fixed(AggregateType::Unit()), Pending::Unit(Expected::Fixed(AggregateType::Unit())));
    #[k::requires(!kequal::eq(ty, AggregateType::Unit()))]
    omitted_nonunit_return: (Destination::Returns(ty, _)) => Pending::Error("missing-return");
}

k::equations! {
    for Assign;
    use BoundName::Bound;
    reject_immutable_target: (Bound(_, _, false), _, _, _, _, _) =>
        Pending::Error("immutable-assignment");
    change_storage: (Bound(BindingPlace::Storage(field), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::StorageWrite(field, Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
    change_local: (Bound(BindingPlace::Local(slot), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::Write(slot, false, Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
    change_public_local: (Bound(BindingPlace::PublicLocal(slot), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::Write(slot, true, Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
    captured_local_assignment: (Bound(target @ BindingPlace::MutableAt(_, _), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::CapturedWrite(target, Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
    captured_assignment: (Bound(target @ BindingPlace::Capture(_), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::CapturedWrite(target, Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
}

k::equations! {
    for PlanValue;
    use Expr::*;
    empty_block_value: (BracedBlockSyntax::EmptyBlock(), ty, _, _) => Pending::Unit(ty);
    scoped_block_value: (BracedBlockSyntax::Block(body), expected, scope, id) =>
        PlanScopedValue(body, expected, scope, Child(id, 1));
    bare_yield_value: (YieldExpression::YieldNoAbis(), expected, scope, id) =>
        PlanScopedValue(Block::BareYield(), expected, scope, Child(id, 1));
    abi_yield_value: (YieldExpression::YieldWithAbis(abis), expected, scope, id) =>
        PlanScopedValue(Block::AbiYield(abis), expected, scope, Child(id, 1));
    match_value: (MatchSyntax::Match(subject, arms), expected, scope, id) =>
        PlanScopedValue(MatchSyntax::Match(subject, arms), expected, scope, Child(id, 1));
    empty_match_value: (MatchSyntax::EmptyMatch(subject), _, visible, id) => PlanEmptyMatch(subject, visible, id);
    record_literal: (StructConstruction::StructLiteral(name, fields), ty, scope, id) =>
        PlanRecord(name, fields, ty, scope, id);
    empty_record_literal: (StructConstruction::EmptyStructLiteral(name), ty, scope, _) =>
        PlanEmptyRecord(name, ty, ValueBindings(scope));
    record_field_access: (FieldAccess(receiver, name), expected, scope, id) =>
        Pending::FieldRead(
            PlanValue(receiver, Expected::Inferred(Child(id, 3)), scope, Child(id, 1)),
            Expected::Inferred(Child(id, 3)), IdentifierText(name), expected);
    runtime_call: (RuntimeCall(name), ty, scope, _) =>
        PlanRuntimeCall(FindCallName(name, ValueBindings(scope)), ty);
    qualified_runtime_call: (QualifiedRuntimeCall(name), ty, scope, _) =>
        crate::qualified::PlanQualifiedRuntime(crate::qualified::ResolveQualifiedMember(name, ValueBindings(scope)), ty);
    runtime_call_with_arguments: (RuntimeCallWithArguments(name, arguments), ty, scope, id) =>
        PlanRuntimeWithArguments(name, arguments, ty, scope, id);
    script_call: (CallNoArguments(name), ty, scope, id) => PlanScriptCall(FindCallName(name, ValueBindings(scope)), ty, id);
    postfix_call: (PostfixCall(callee, arguments), ty, scope, id) => PlanPostfixCall(callee, arguments, ty, scope, id);
    call_with_arguments: (Call(name, args), ty, scope, id) =>
        PlanNamedCall(FindCallName(name, ValueBindings(scope)), args, ty, scope, id);
    nested_qualified_call: (QualifiedCall(prefix, rest, args), ty, scope, id) =>
        crate::qualified::PlanQualifiedCall(
            crate::qualified::ResolveQualifiedNamespace(IdentifierText(prefix), rest, ValueBindings(scope)), args, ty, scope, id);
    nested_qualified_call_without_arguments: (QualifiedCallNoArguments(prefix, rest), ty, scope, id) =>
        crate::qualified::PlanQualifiedCallWithoutArguments(
            crate::qualified::ResolveQualifiedNamespace(IdentifierText(prefix), rest, ValueBindings(scope)), ty, id);
    constructor_call: (ConstructorCall(prefix, name, args), ty, scope, id) =>
        PlanQualifiedConstructorCall(
            ClassifyConstructorCall(
                crate::invoke::HasBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(prefix))),
                FindBinding(ValueBindings(scope), Qualified::Type(IdentifierText(prefix))),
            ),
            prefix, name, args, ty, scope, id,
        );
    constructor_call_without_arguments: (ConstructorCallNoArguments(prefix, name), ty, scope, id) =>
        PlanQualifiedConstructorCallWithoutArguments(
            ClassifyConstructorCall(
                crate::invoke::HasBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(prefix))),
                FindBinding(ValueBindings(scope), Qualified::Type(IdentifierText(prefix))),
            ),
            prefix, name, ty, scope, id,
        );
    call_resource_method: (MethodCall(receiver, name, args), ty, scope, id) =>
        PlanMethodCall(PlanValue(receiver, Expected::Inferred(Child(id, 1)), scope, Child(id, 1)),
            Expected::Inferred(Child(id, 1)), name, args, ty, scope, Child(id, 2));
    call_zero_argument_method: (MethodCallNoArguments(receiver, name), ty, scope, id) =>
        PlanMethodWithoutArguments(PlanValue(receiver, Expected::Inferred(Child(id, 1)), scope, Child(id, 1)),
            Expected::Inferred(Child(id, 1)), name, ty, ValueBindings(scope));
    emit_with_arguments: (Emit(event, args), ty, scope, id) => PlanEventCall(event, args, ty, scope, id);
    emit_without_arguments: (EmitNoArguments(event), ty, scope, _) => PlanEventWithoutArguments(event, ty, ValueBindings(scope));
    qualified_emit: (QualifiedEmit(event, arguments), ty, scope, id) =>
        EmitWithArguments(QualifiedKeywordBinding(ResolveQualifiedMember(event, ValueBindings(scope))), arguments, ty, scope, id);
    qualified_emit_without_arguments: (QualifiedEmitNoArguments(event), ty, scope, _) =>
        EmitWithoutArguments(QualifiedKeywordBinding(ResolveQualifiedMember(event, ValueBindings(scope))), ty);
    raise_effect: (Raise(effect, arguments), ty, scope, id) =>
        PlanRaise(FindEffect(effect, ValueBindings(scope)), arguments, ty, scope, id);
    raise_parameterless_effect: (RaiseNoArguments(effect), ty, scope, _) =>
        PlanRaiseWithoutArguments(FindEffect(effect, ValueBindings(scope)), ty);
    deliberate_trap: (Error(), _, _, _) => Pending::Trap();
    explicit_disclosure: (Disclose(value), ty, scope, id) =>
        Pending::Disclosed(id, Origin::Unlocated(), PlanValue(value, ty, scope, Child(id, 1)));
    equality: (Equal(lhs, rhs), ty, scope, id) =>
        Pending::Equality(ty, Expected::Inferred(id),
            PlanValue(lhs, Expected::Inferred(id), scope, Child(id, 1)),
            PlanValue(rhs, Expected::Inferred(id), scope, Child(id, 2)));
    inequality: (NotEqual(lhs, rhs), ty, scope, id) =>
        Pending::ConditionalValue(
            PlanValue(Equal(lhs, rhs), Expected::Fixed(Type::Bool()), scope, Child(id, 1)),
            Pending::Boolean(false, ty), Pending::Boolean(true, ty), ty);
    conjunction: (And(lhs, rhs), ty, scope, id) =>
        PlanLogical(true, lhs, rhs, ty, scope, id);
    disjunction: (Or(lhs, rhs), ty, scope, id) =>
        PlanLogical(false, lhs, rhs, ty, scope, id);
    boolean_negation: (Not(operand), ty, scope, id) =>
        Pending::BooleanNot(PlanValue(operand, Expected::Fixed(Type::Bool()), scope, Child(id, 1)), ty);
    less_than: (LessThan(lhs, rhs), ty, scope, id) => PlanOrderedComparison(Operation::Less(), lhs, rhs, ty, scope, id);
    less_than_or_equal: (LessEqual(lhs, rhs), ty, scope, id) => PlanOrderedComparison(Operation::LessEqual(), lhs, rhs, ty, scope, id);
    greater_than: (GreaterThan(lhs, rhs), ty, scope, id) => PlanOrderedComparison(Operation::Greater(), lhs, rhs, ty, scope, id);
    greater_than_or_equal: (GreaterEqual(lhs, rhs), ty, scope, id) => PlanOrderedComparison(Operation::GreaterEqual(), lhs, rhs, ty, scope, id);
    sum: (Add(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Add(), lhs, rhs, ty, scope, id);
    difference: (Subtract(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Subtract(), lhs, rhs, ty, scope, id);
    product: (Multiply(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Multiply(), lhs, rhs, ty, scope, id);
    division: (Divide(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Divide(), lhs, rhs, ty, scope, id);
    remainder: (Remainder(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Remainder(), lhs, rhs, ty, scope, id);
    bit_and: (BitAnd(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::BitAnd(), lhs, rhs, ty, scope, id);
    bit_xor: (BitXor(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::BitXor(), lhs, rhs, ty, scope, id);
    bit_or: (BitOr(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::BitOr(), lhs, rhs, ty, scope, id);
    shift_left: (ShiftLeft(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::ShiftLeft(), lhs, rhs, ty, scope, id);
    shift_right: (ShiftRight(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::ShiftRight(), lhs, rhs, ty, scope, id);
    negation: (Negate(value), ty, scope, id) =>
        Pending::Negation(Expected::Inferred(Child(id, 3)), ty,
            PlanValue(value, Expected::Inferred(Child(id, 3)), scope, Child(id, 1)), ExpressionOrigin(value));
}

#[k::function(total, internal)]
pub fn ExpressionOrigin(value: k::Term<SourceExpr>) -> k::Term<SourceOrigin>;

k::equations! {
    for ExpressionOrigin;
    #[cfg(typecheck_mode = "graph")]
    source_location: (LocatedSourceExpression::At(_, module, start, end)) => Origin::Span(module, start, end);
    #[k::equation(owise)]
    implicit_location: (_) => Origin::Unlocated();
}

#[cfg(typecheck_mode = "graph")]
#[k::equation]
fn plan_located_expression(
    value: SourceExpr,
    module: string::String,
    start: Int,
    end: Int,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanValue(
        LocatedSourceExpression::At(value, module, start, end),
        ty,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    AttributeExpression(
        value,
        PlanValue(value, ty, scope, id),
        Origin::Span(module, start, end),
    )
}

#[cfg(typecheck_mode = "graph")]
#[k::function(total)]
fn AttributeExpression(
    value: k::Term<SourceExpr>,
    plan: k::Term<Plan>,
    origin: k::Term<SourceOrigin>,
) -> k::Term<Plan>;

#[cfg(typecheck_mode = "graph")]
#[k::equation]
fn located_unbound_identifier(
    _name: SourceIdentifier,
    origin: SourceOrigin,
    k::term![AttributeExpression(
        _name,
        Pending::Error("unbound-name"),
        origin
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error(AttributeProblem("unbound-name", origin))
}

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for AttributeExpression;
    disclosure_origin: (_, Pending::Disclosed(site, Origin::Unlocated(), value), origin) =>
        Pending::Disclosed(site, origin, value);
    #[k::equation(owise)]
    unchanged_expression_plan: (_, plan, _) => plan;
}

#[k::equation]
fn plan_group(
    group: GroupedExpr,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanValue(group, ty, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanGroup(group, ty, scope, id)
}

#[k::equation]
fn plan_conditional_expression(
    syntax: ConditionalExpr,
    ty: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanValue(syntax, ty, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanConditionalExpression(syntax, ty, scope, id)
}

#[k::equation]
#[k::requires(crate::invoke::HasBinding(
    ValueBindings(scope),
    Qualified::Namespace(IdentifierText(owner))
))]
fn plan_namespace_value(
    owner: SourceIdentifier,
    member: SourceIdentifier,
    ty: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanValue(
        SourceScope::Qualified(owner, member),
        ty,
        scope,
        site
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::qualified::PlanQualifiedValue(
        ResolveQualifiedNamespace(IdentifierText(owner), member, ValueBindings(scope)),
        ty,
        site,
    )
}

#[k::equation]
#[k::requires(!crate::invoke::HasBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(owner))))]
fn plan_unit_variant(
    owner: SourceIdentifier,
    member: SourceIdentifier,
    ty: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanValue(
        SourceScope::Qualified(owner, member),
        ty,
        scope,
        site
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::variants::PlanUnitVariant(
        crate::variants::SelectVariant(SourceScope::Qualified(owner, member), ValueBindings(scope)),
        ty,
        site,
    )
}

#[k::equation]
fn plan_nested_qualified_value(
    prefix: SourceIdentifier,
    rest: starstream_syntax::QualifiedName,
    ty: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanValue(
        SourceScope::Qualified(prefix, rest),
        ty,
        scope,
        site
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::qualified::PlanQualifiedValue(
        ResolveQualifiedNamespace(IdentifierText(prefix), rest, ValueBindings(scope)),
        ty,
        site,
    )
}

#[k::function(total, internal)]
pub fn ClassifyConstructorCall(
    has_namespace: k::Term<Bool>,
    type_binding: k::Term<Binding>,
) -> k::Term<ConstructorCallKind>;

k::equations! {
    for ClassifyConstructorCall;
    classify_namespace_call: (true, _) => ConstructorCallTarget::Namespace();
    classify_prelude_option_call: (false, BoundName::PreludeOption()) => ConstructorCallTarget::PreludeGeneric();
    classify_prelude_result_call: (false, BoundName::PreludeResult()) => ConstructorCallTarget::PreludeGeneric();
    classify_declared_enum_call: (false, BoundName::Bound(BindingPlace::EnumDeclaration(_), _, _)) => ConstructorCallTarget::Enum();
    #[k::equation(owise)]
    classify_resource_call: (_, _) => ConstructorCallTarget::Resource();
}

#[k::function(partial, internal)]
pub fn PlanQualifiedConstructorCall(
    kind: k::Term<ConstructorCallKind>,
    prefix: k::Term<SourceIdentifier>,
    name: k::Term<SourceIdentifier>,
    args: k::Term<Arguments>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanQualifiedConstructorCall;
    call_namespace_member: (ConstructorCallTarget::Namespace(), prefix, name, args, ty, scope, id) =>
        PlanNamedCall(crate::invoke::NamespaceMember(
            FindBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(prefix))), IdentifierText(name)), args, ty, scope, id);
    generic_enum_constructor_value: (ConstructorCallTarget::PreludeGeneric(), prefix, name, args, ty, scope, id) =>
        crate::variants::PlanPreludeVariantCall(crate::variants::SelectVariant(SourceScope::Qualified(prefix, name), ValueBindings(scope)),
            args, ty, scope, id);
    construct_enum_payload: (ConstructorCallTarget::Enum(), utxo, name, args, ty, scope, id) =>
        PlanQualifiedCall(ResolveQualifiedNamespace(IdentifierText(utxo), name, ValueBindings(scope)), args, ty, scope, id);
    construct_resource: (ConstructorCallTarget::Resource(), utxo, name, args, ty, scope, id) =>
        PlanConstructorCall(utxo, name, args, ty, scope, id);
}

#[k::function(partial, internal)]
pub fn PlanQualifiedConstructorCallWithoutArguments(
    kind: k::Term<ConstructorCallKind>,
    prefix: k::Term<SourceIdentifier>,
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanQualifiedConstructorCallWithoutArguments;
    call_namespace_member_without_arguments: (ConstructorCallTarget::Namespace(), prefix, name, ty, scope, id) =>
        PlanScriptCall(crate::invoke::NamespaceMember(
            FindBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(prefix))), IdentifierText(name)), ty, id);
    generic_enum_nullary_constructor_value: (ConstructorCallTarget::PreludeGeneric(), prefix, name, _, scope, _) =>
        crate::variants::RejectEmptyPreludeCall(crate::variants::SelectVariant(SourceScope::Qualified(prefix, name), ValueBindings(scope)));
    construct_empty_enum_payload: (ConstructorCallTarget::Enum(), utxo, name, ty, scope, id) =>
        PlanQualifiedCallWithoutArguments(ResolveQualifiedNamespace(IdentifierText(utxo), name, ValueBindings(scope)), ty, id);
    construct_resource_without_arguments: (ConstructorCallTarget::Resource(), utxo, name, ty, scope, _) =>
        PlanConstructorWithoutArguments(utxo, name, ty, ValueBindings(scope));
}

k::equations! {
    for PlanGroup;
    grouped_expression: (Grouping::Parentheses(value), ty, scope, id) =>
        Pending::Group(PlanValue(value, ty, scope, Child(id, 1)));
}

#[k::equation]
fn plan_number(
    value: Int,
    ty: TypeRef,
    id: Int,
    k::term![PlanValue(value, ty, _, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanDecimal(value, ty, id)
}

#[k::equation]
fn plan_radix_number(
    value: RadixInteger,
    ty: TypeRef,
    k::term![PlanValue(value, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRadix(token::to_string(value), ty)
}

k::equations! {
    for PlanDecimal;
    #[k::requires(value < 0)]
    signed_decimal: (value, ty, id) => Pending::Negation(Expected::Inferred(Child(id, 3)), ty,
        Pending::Number(0 - value, Expected::Inferred(Child(id, 3))), Origin::Unlocated());
    #[k::requires(value >= 0)]
    nonnegative_decimal: (value, ty, _) => Pending::Number(value, ty);
}

#[k::equation]
fn plan_boolean(
    value: Bool,
    ty: TypeRef,
    k::term![PlanValue(value, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Boolean(value, ty)
}

#[k::equation]
fn plan_unit(
    unit: UnitExpr,
    ty: TypeRef,
    k::term![PlanValue(unit, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Unit(ty)
}

#[k::equation]
fn plan_tuple(
    tuple: TupleExpr,
    ty: TypeRef,
    visible: ValueScope,
    id: Int,
    k::term![PlanValue(tuple, ty, visible, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanProduct(tuple, ty, visible, id)
}

#[k::equation]
#[k::requires(crate::invoke::HasBinding(ValueBindings(scope), IdentifierText(name)))]
fn plan_read(
    name: SourceIdentifier,
    ty: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanValue(name, ty, scope, site)]: k::Term<Plan>,
) -> k::Term<Plan> {
    ReadSourceLocal(
        FindBinding(ValueBindings(scope), IdentifierText(name)),
        ty,
        site,
    )
}

#[k::equation]
#[k::requires(!crate::invoke::HasBinding(ValueBindings(scope), IdentifierText(name)))]
fn unknown_name(
    name: SourceIdentifier,
    scope: ValueScope,
    k::term![PlanValue(name, _, scope, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error("unbound-name")
}

#[k::function(partial)]
fn ReadSourceLocal(
    binding: k::Term<Binding>,
    expected: k::Term<TypeRef>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for ReadSourceLocal;
    inferred_source_local: (BoundName::Bound(place @ BindingPlace::Local(slot), ty @ Expected::Inferred(_), _), expected, site) =>
        Pending::LexicalReference(place, slot, site, ty, expected);
    inferred_public_source_local: (BoundName::Bound(place @ BindingPlace::PublicLocal(slot), ty @ Expected::Inferred(_), _), expected, site) =>
        Pending::LexicalReference(place, slot, site, ty, expected);
    #[k::equation(owise)]
    ordinary_source_read: (binding, expected, _) => Read(binding, expected);
}

k::equations! {
    for Read;
    missing_name: (BoundName::Missing(), _) => Pending::Error("unbound-name");
    missing_qualified_name: (BoundName::MissingNamespace(), _) => Pending::Error("unknown-namespace");
    function_without_call: (BoundName::Bound(BindingPlace::Function(callee, parameters), result, _), expected) =>
        ReadUncalledFunction(callee, parameters, result, expected);
    effect_without_call: (BoundName::Bound(BindingPlace::Effect(_, _), _, _), _) => Pending::Unsupported();
    narrowed_name: (BoundName::Bound(BindingPlace::AbiView(place, source_type, site), actual, _), expected) =>
        Pending::NarrowedReceiver(place, source_type, actual, expected, site);
    #[k::equation(owise)]
    resolve_name: (BoundName::Bound(place, actual, _), expected) => Pending::Reference(place, actual, expected);
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for Read;
    callable_without_call: (BoundName::Bound(BindingPlace::Callable(callee), result, _), expected) =>
        ReadUncalledFunction(callee, [], result, expected);
}

#[k::function(partial, internal)]
pub fn Collect(plan: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(total)]
fn ReadUncalledFunction(
    callee: k::Term<CallTarget>,
    parameters: k::Term<List<ValueType>>,
    result: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

#[k::equation]
#[k::requires(HasFunctionSignature(callee))]
fn planned_source_function_value(
    callee: CallTarget,
    parameters: List,
    result: TypeRef,
    expected: TypeRef,
    k::term![ReadUncalledFunction(callee, parameters, result, expected)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::UncalledFunction(callee, parameters, result, expected)
}

k::equations! {
    for ReadUncalledFunction;
    #[k::requires(!HasFunctionSignature(callee))]
    unsupported_function_value: (callee, _, _, _) => Pending::Unsupported();
}

#[k::function(total)]
fn HasFunctionSignature(callee: k::Term<CallTarget>) -> k::Term<Bool>;

k::equations! {
    for HasFunctionSignature;
    standalone_function: (Callee::Script(_)) => true;
    graph_function: (Callee::Local(_)) => true;
    imported_host_function: (Callee::Host(_)) => true;
    #[k::equation(owise)]
    other_call_target: (_) => false;
}

#[k::function(total)]
fn ConstrainFunctionValue(
    expected: k::Term<TypeRef>,
    reason: k::Term<CheckProblem>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CheckedFunctionSignature(
    callee: k::Term<CallTarget>,
    parameters: k::Term<List<ValueType>>,
    result: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<ValueType> {
    Signature::CallableSignature(
        kequal::ite(
            IsRuntimeCallee(callee),
            FunctionSignatureKind::RuntimeFunction(),
            FunctionSignatureKind::NormalFunction(),
        ),
        parameters,
        Resolved(result, types),
    )
}

#[k::function(partial)]
fn CollectFunctionReference(
    callee: k::Term<CallTarget>,
    parameters: k::Term<List<ValueType>>,
    result: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectFunctionReference;
    infer_function_signature: (callee, parameters, result, expected @ Expected::Inferred(_), solution @ Solved::Yes(types, _)) =>
        Equate(expected, Expected::Fixed(CheckedFunctionSignature(callee, parameters, result, types)), solution);
    #[k::equation(owise)]
    constrain_function_reference: (_, _, _, expected, solution) =>
        ConstrainFunctionValue(expected, "type-mismatch", solution);
}

// A function signature is distinct from the scalar result of invoking it.
#[k::equation]
fn scalar_function_mismatch(
    ty: PrimitiveType,
    reason: CheckProblem,
    solution: Solution,
    k::term![ConstrainFunctionValue(
        Expected::Fixed(ty),
        reason,
        solution
    )]: k::Term<Solution>,
) -> k::Term<Solution> {
    WithError(solution, reason)
}

k::equations! {
    for ConstrainFunctionValue;
    #[k::equation(owise)]
    unresolved_function_value: (_, _, solution) => solution;
}

#[k::function(partial)]
fn CollectAssignedValue(
    expected: k::Term<TypeRef>,
    value: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectAssignedValue;
    grouped_assignment: (expected, Pending::Group(value), solution) => CollectAssignedValue(expected, value, solution);
    // Write expressions use an inferred RHS type. The destination carries the scalar constraint.
    function_assignment: (expected, Pending::UncalledFunction(_, _, _, _), solution) =>
        ConstrainFunctionValue(expected, "assignment-mismatch", solution);
    #[k::equation(owise)]
    ordinary_assignment: (_, value, solution) => Collect(value, solution);
}

#[k::function(total, internal)]
pub fn WithError(
    solution: k::Term<Solution>,
    reason: k::Term<crate::types::CheckProblem>,
) -> k::Term<Solution>;

#[k::function(partial)]
fn CheckComputedCallee(
    callee: k::Term<Plan>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckComputedCallee;
    preserve_callee_error: (_, _, failure @ Solved::Error(_, _)) => failure;
    // A bare trap has an unconstrained inference type at the point of invocation.
    trap_callee: (Pending::Trap(), _, solution @ Solved::Yes(_, _)) => WithError(solution, "not-callable");
    #[k::requires(!kequal::eq(callee, Pending::Trap()))]
    classify_callee: (callee, ty, solution @ Solved::Yes(types, _)) =>
        RejectKnownNonCallable(Resolved(ty, types), callee, solution);
}

#[k::function(partial)]
fn RejectKnownNonCallable(
    ty: k::Term<ValueType>,
    callee: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for RejectKnownNonCallable;
    unresolved_callee: (AggregateType::Variable(_), callee, solution @ Solved::Yes(types, _)) =>
        RejectUnresolvedCallHead(UnresolvedLexicalCallHead(callee, types), callee, solution);
    // Computed callable values have no lowering in this checker.
    #[k::equation(owise)]
    non_callable_type: (_, _, solution) => WithError(solution, "not-callable");
}

#[k::function(partial)]
fn RejectUnresolvedCallHead(
    lexical: k::Term<Bool>,
    callee: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for RejectUnresolvedCallHead;
    reject_lexical_call_head: (true, _, solution) => RejectCheckedNonCallable(true, solution);
    classify_nonlexical_call_head: (false, callee, solution @ Solved::Yes(types, _)) =>
        RejectCheckedNonCallable(CalleeResultIsKnown(callee, types), solution);
}

// A resolved source-local read can retain an unconstrained type after
// successful inference. The call checks that type before arguments or
// checked-artifact materialization. Keep receiver classification separate.
#[k::function(partial)]
fn UnresolvedLexicalCallHead(callee: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<Bool>;

k::equations! {
    for UnresolvedLexicalCallHead;
    use Pending::*;
    lexical_call_head_block: (BlockValue(body, _), types) => UnresolvedLexicalCallHead(BlockTail(body), types);
    lexical_call_head_group: (Group(value), types) => UnresolvedLexicalCallHead(value, types);
    lexical_call_head_tail: (InferredBranchTail(_, value), types) => UnresolvedLexicalCallHead(value, types);
    // A generalized binding can have a grounded declaration and an
    // unconstrained instance at this read.
    lexical_call_head_read: (LexicalReference(_, _, site, _, _), types) =>
        IsUnresolvedCallReadType(Resolved(Expected::Inferred(site), types));
    #[k::equation(owise)]
    other_lexical_call_head: (_, _) => false;
}

#[k::function(total)]
fn IsUnresolvedCallReadType(read: k::Term<ValueType>) -> k::Term<Bool>;

k::equations! {
    for IsUnresolvedCallReadType;
    unresolved_lexical_call_type: (AggregateType::Variable(_),) => true;
    #[k::equation(owise)]
    other_lexical_call_type: (_,) => false;
}

#[k::function(total)]
fn RejectCheckedNonCallable(known: k::Term<Bool>, solution: k::Term<Solution>)
-> k::Term<Solution>;

k::equations! {
    for RejectCheckedNonCallable;
    supported_value: (true, solution) => WithError(solution, "not-callable");
    deferred_callee: (false, solution) => solution;
}

#[k::function(partial, internal)]
pub fn CalleeResultIsKnown(
    callee: k::Term<Plan>,
    types: k::Term<crate::types::Substitution>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn BothCalleeResultsKnown(
    first: k::Term<Bool>,
    second: k::Term<Plan>,
    types: k::Term<crate::types::Substitution>,
) -> k::Term<Bool>;

k::equations! {
    for BothCalleeResultsKnown;
    check_second_callee_result: (true, second, types) => CalleeResultIsKnown(second, types);
    first_callee_result_unknown: (false, _, _) => false;
}

k::equations! {
    for CalleeResultIsKnown;
    use Pending::*;
    // Earlier expressions have already contributed their type constraints. Result
    // classification follows the tail without checking their eventual representation.
    callee_block: (BlockValue(body, _), types) => CalleeResultIsKnown(BlockTail(body), types);
    callee_group: (Group(value), types) => CalleeResultIsKnown(value, types);
    callee_inferred_tail: (InferredBranchTail(_, value), types) => CalleeResultIsKnown(value, types);
    callee_branch: (Branch(_, yes, no, _), types) =>
        BothCalleeResultsKnown(CalleeResultIsKnown(BlockTail(yes), types), BlockTail(no), types);
    callee_conditional: (ConditionalValue(_, yes, no, _), types) =>
        BothCalleeResultsKnown(CalleeResultIsKnown(yes, types), no, types);
    callee_joined_values: (JoinValues(_, yes, no, _, _, _, _), types) =>
        BothCalleeResultsKnown(CalleeResultIsKnown(yes, types), no, types);
    #[k::equation(owise)]
    ordinary_callee_value: (callee, types) => kequal::eq(Validate(callee, types), Validity::Ready());
}

#[k::function(total, internal)]
pub fn CheckCondition(before: k::Term<Solution>, after: k::Term<Solution>) -> k::Term<Solution> {
    ClassifyMismatch(before, after, "condition-not-bool")
}

#[k::function(partial)]
fn CheckUnitBlock(
    block: k::Term<Plan>,
    reason: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    ClassifyMismatch(
        solution,
        Equate(
            BlockResult(block),
            Expected::Fixed(AggregateType::Unit()),
            solution,
        ),
        reason,
    )
}

#[k::function(partial)]
fn CollectConditionalArm(
    condition: k::Term<Plan>,
    body: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    Collect(body, CheckCondition(solution, Collect(condition, solution)))
}

#[k::function(partial)]
fn CollectConditionalElse(
    rest: k::Term<ConditionalRest>,
    body: k::Term<Plan>,
    ty: k::Term<TypeRef>,
    common: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial)]
fn ContinueConditional(
    branch: k::Term<Plan>,
    common: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectConditionalElse;
    earlier_conditional_error: (_, _, _, _, error @ Solved::Error(_, _)) => error;
    collect_braced_else: (ConditionalContinuation::BracedElse(), body, ty, common, solution @ Solved::Yes(_, _)) =>
        JoinControlTypes(common, ty, Problem::IfBranchMismatch(), Collect(body, solution));
    collect_else_if: (ConditionalContinuation::ElseIf(), branch, _, common, solution @ Solved::Yes(_, _)) =>
        ContinueConditional(branch, common, solution);
    collect_implicit_else: (ConditionalContinuation::ImplicitElse(), body, ty, common, solution @ Solved::Yes(_, _)) =>
        Collect(body, JoinControlTypes(common, ty, "value-in-if-without-else", solution));
}

k::equations! {
    for ContinueConditional;
    // Join this arm before collecting the next source condition.
    continue_block_conditional: (Pending::Branch(condition, yes, no, rest), common, solution) =>
        CollectConditionalElse(rest, no, BlockResult(no), common,
            JoinControlTypes(common, BlockResult(yes), Problem::IfBranchMismatch(),
                CollectConditionalArm(condition, yes, solution)));
    finish_block_conditional: (Pending::NoElse(condition, yes, fallback), common, solution) =>
        CollectConditionalElse(ConditionalContinuation::ImplicitElse(), fallback, Expected::Fixed(AggregateType::Unit()), common,
            JoinControlTypes(common, BlockResult(yes), Problem::IfBranchMismatch(),
                CollectConditionalArm(condition, yes, solution)));
    // The enclosing JoinValues uses expected as its else-arm slot.
    continue_value_conditional: (Pending::JoinValues(condition, yes, no, yes_type, no_type, expected, rest), common, solution) =>
        Equate(common, expected, CollectConditionalElse(rest, no, no_type, common,
            JoinControlTypes(common, yes_type, Problem::IfBranchMismatch(),
                CollectConditionalArm(condition, yes, solution))));
}

#[k::function(partial)]
fn CollectLiteralConstraint(
    literal: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    ClassifyMismatch(
        solution,
        Collect(literal, solution),
        "pattern-literal-type-mismatch",
    )
}

#[k::function(partial, internal)]
pub fn ConstrainControlResult(
    block: k::Term<Plan>,
    expected: k::Term<ValueType>,
    reason: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for ConstrainControlResult;
    preserve_control_error: (_, _, _, error @ Solved::Error(_, _)) => error;
    #[k::requires(Diverges(block))]
    diverging_control: (block, _, _, solution @ Solved::Yes(_, _)) => solution;
    #[k::requires(!Diverges(block))]
    constrain_control_value: (block, expected, reason, solution @ Solved::Yes(_, _)) =>
        ClassifyMismatch(solution, Equate(BlockResult(block), Expected::Fixed(expected), solution), reason);
}

#[k::function(partial)]
fn ConstrainScopedValueResult(
    body: k::Term<Plan>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for ConstrainScopedValueResult;
    scoped_result_preserves_body_error: (_, _, error @ Solved::Error(_, _)) => error;
    constrain_solved_scoped_result: (body, expected, solution @ Solved::Yes(types, _)) =>
        Equate(crate::control::ScopedValueResult(body, types), expected, solution);
}

k::equations! {
    for Collect;
    use Pending::*;
    scoped_value: (BlockValue(body, expected), solution) =>
        ConstrainScopedValueResult(body, expected, Collect(body, solution));
    plan_error: (Error(reason), solution) => WithError(solution, reason);
    unknown_namespace: (UnknownNamespace(name), solution) =>
        WithError(solution, crate::types::Problem::UnknownNamespace(name));
    collect_deliberate_trap: (Trap(), solution) => solution;
    coroutine_resume: (Resume(), solution) => solution;
    unsupported_plan: (Unsupported(), solution) => solution;
    unmaterialized_function: (UncalledFunction(callee, parameters, result, expected), solution) =>
        CollectFunctionReference(callee, parameters, result, expected, solution);
    yield_continuation: (Yield(_, next), solution) => Collect(next, solution);
    return_type: (Return(_, value), solution) => ClassifyMismatch(solution, Collect(value, solution), "return-mismatch");
    tail_type: (Tail(_, value), solution) => ClassifyMismatch(solution, Collect(value, solution), "return-mismatch");
    handler_tail_type: (HandlerTail(_, value), solution) => Collect(value, solution);
    discarded_tail_type: (UnusedTail(_, value), solution) => Collect(value, solution);
    inferred_branch_tail_type: (InferredBranchTail(_, value), solution) => Collect(value, solution);
    check_control_result: (ControlResult(body, expected, reason), solution) =>
        ConstrainControlResult(body, expected, reason, Collect(body, solution));
    check_unreachable_source: (CheckRemainder(ret, rest), solution) => Collect(rest, Collect(ret, solution));
    branch_types: (Branch(condition, yes, no, rest), solution) =>
        CollectConditionalElse(rest, no, BlockResult(no), BlockResult(yes),
            CollectConditionalArm(condition, yes, solution));
    optional_branch_types: (NoElse(condition, yes, fallback), solution) =>
        Collect(fallback, CheckUnitBlock(yes, "value-in-if-without-else",
            Collect(yes, CheckCondition(solution, Collect(condition, solution)))));
    followed_branch_types: (BranchThen(branch, next), solution) => Collect(next, Collect(branch, solution));
    loop_types: (Loop(condition, body, next), solution) =>
        Collect(next, Collect(body, CheckCondition(solution, Collect(condition, solution))));
    try_types: (Try(subject, handlers, next), solution) =>
        Collect(next, CollectHandlers(handlers, 0,
            CheckUnitBlock(subject, "try-subject-must-be-unit", Collect(subject, solution))));
    conditional_value_types: (ConditionalValue(condition, yes, no, _), solution) =>
        Collect(no, Collect(yes, CheckCondition(solution, Collect(condition, solution))));
    logical_operand_types: (Logical(_, left_type, right_type, left, right, expected), solution) =>
        CheckLogicalOperands(left_type, right_type, expected, Collect(right, Collect(left, solution)));
    conditional_join_types: (JoinValues(condition, yes, no, yes_type, no_type, expected, rest), solution) =>
        Equate(yes_type, expected, CollectConditionalElse(rest, no, no_type, yes_type,
            CollectConditionalArm(condition, yes, solution)));
    empty_match_types: (Match(_, _, subject, PlannedArm::End()), solution) =>
        WithError(Collect(subject, solution), "non-exhaustive-match");
    #[k::requires(!kequal::eq(arms, PlannedArm::End()))]
    match_types: (Match(_, ty, subject, arms), solution) =>
        crate::control::CheckMatchCoverage(ty, arms, CollectArms(arms, FirstArmResult(arms), Collect(subject, solution)));
    let_else_types: (LetElse(value, pattern, next, fallback), solution) =>
        Collect(next, CollectLiteralConstraint(pattern, CheckFallback(fallback, Collect(value, solution))));
    variant_let_else_types: (VariantLetElse(_, value, success, fallback, subject_error), solution) =>
        CollectVariantBinding(success, false, subject_error, CheckFallback(fallback, Collect(value, solution)));
    irrefutable_fallback_types: (CheckIrrefutableFallback(fallback, next), solution) =>
        Collect(next, CheckFallback(fallback, solution));
    product_binding_types: (ProductBinding(_, success), solution) => Collect(success, solution);
    product_let_else_types: (ProductLetElse(_, success, fallback), solution) =>
        Collect(success, CheckFallback(fallback, solution));
    variant_binding_types: (VariantBinding(_, value, success, subject_error), solution) =>
        CollectVariantBinding(success, true, subject_error, Collect(value, solution));
    discard_type: (Discard(value, next), solution) => Collect(next, Collect(value, solution));
    scalar_binding_type: (Binding(name, slot, ty, _, value, next), solution) =>
        CollectLexicalScope(slot, ty, next, NoteSchemeDeclaration(slot, IdentifierText(name), ty,
            ClassifyMismatch(solution, Collect(value, solution), BindingInitializerMismatch(value))));
    lexical_projection_scope: (LexicalScope(slot, ty, next), solution) => CollectLexicalScope(slot, ty, next, solution);
    check_record_irrefutability: (CheckIrrefutableRecord(subject, written, fields, next), solution) =>
        Collect(next, crate::record_coverage::CheckRecordBindingCoverage(subject, written, fields, solution));
    check_irrefutable_before_continuation: (CheckIrrefutableVariant(tests, subject, arm, next), solution) =>
        Collect(next, crate::control::RequireIrrefutableVariant(tests, subject, arm, solution));
    storage_write_type: (StorageWrite(_, actual, expected, value, next), solution) =>
        Collect(next, ClassifyMismatch(solution, Equate(actual, expected,
            CheckPublicity(value, "explicit-disclosure-required", CollectAssignedValue(expected, value, solution))), "assignment-mismatch"));
    capture_write_type: (CapturedWrite(target, actual, expected, value, next), solution) =>
        Collect(next, ClassifyMismatch(solution, CheckWriteType(actual, expected,
            CheckWritePublicity(PublicBindingPlace(target), value, "explicit-disclosure-required",
                CollectAssignedValue(expected, value, crate::capture::NoteCapture(target, expected, solution)))), "assignment-mismatch"));
    local_write_type: (Write(slot, public, actual, expected, value, next), solution) =>
        Collect(next, CollectLexicalWrite(slot, actual, expected,
            CheckWritePublicity(public, value, "public-binding-requires-disclosure", CollectAssignedValue(expected, value, solution))));
    pattern_local_type: (Initialize(_, value, next), solution) => Collect(next, Collect(value, solution));
    #[cfg(not(typecheck_mode = "graph"))]
    call_value_type: (CallValue(_, actual, expected, _), solution) => Equate(actual, expected, solution);
    #[cfg(typecheck_mode = "graph")]
    located_argument_type: (LocatedArgument(value, callee, position, origin), solution) =>
        crate::invoke::AttributeArgumentMismatch(solution, Collect(value, solution), callee, position, origin);
    invocation_type: (Invoke(_, arguments, actual, expected), solution) =>
        Equate(actual, expected, CollectFieldTypes(arguments, "call-argument-type", solution));
    method_type: (plan @ Method(receiver, _, _, _, _), solution) =>
        CheckMethod(plan, Collect(receiver, solution));
    deferred_method_type: (plan @ DeferredMethod(receiver, _, _, _, _, _), solution) =>
        CheckDeferredMethod(plan, Collect(receiver, solution));
    abi_probe_receiver: (AbiProbe(receiver, ty, _, _), solution) =>
        crate::abi::CheckAbiReceiver(ty, Collect(receiver, solution));
    missing_abi_probe: (UnresolvedAbiProbe(receiver, ty), solution) =>
        WithError(crate::abi::CheckAbiReceiver(ty, Collect(receiver, solution)), "unknown-abi");
    emit_type: (Emit(_, arguments, expected), solution) =>
        Equate(Expected::Fixed(AggregateType::Unit()), expected, CollectFieldTypes(arguments, "call-argument-type", solution));
    raised_effect_type: (Raise(_, args, actual, expected), solution) =>
        Equate(actual, expected, CollectFieldTypes(args, "call-argument-type", solution));
    lexical_reference_type: (LexicalReference(_, slot, site, declaration, expected), solution) =>
        CollectLexicalRead(slot, site, declaration, expected, solution);
    reference_type: (Reference(place, actual, expected), solution) =>
        crate::capture::NoteCapture(place, actual, Equate(actual, expected, solution));
    narrowed_receiver_type: (NarrowedReceiver(_, _, actual, expected, _), solution) => Equate(actual, expected, solution);
    resource_coercion: (ResourceCoercion(value, actual, target), solution) =>
        crate::types::CheckResourceCoercion(actual, target, Collect(value, solution));
    literal_type: (Number(_, ty), solution) => RequireInteger(ty, solution);
    boolean_type: (Boolean(_, ty), solution) => Equate(ty, Expected::Fixed(Type::Bool()), solution);
    unit_type: (Unit(ty), solution) => Equate(ty, Expected::Fixed(AggregateType::Unit()), solution);
    tuple_type: (Tuple(members, ty), solution) => CollectProducts(members, ty, solution);
    record_type: (Record(fields, actual, expected), solution) =>
        Equate(actual, expected, CollectFieldTypes(fields, "record-field-type", solution));
    record_field_type: (FieldRead(receiver, owner, name, expected), solution) =>
        CheckRecordField(owner, name, expected, Collect(receiver, solution));
    variant_type: (Variant(_, fields, actual, expected, field_error), solution) =>
        Equate(actual, expected, CollectFieldTypes(fields, field_error, solution));
    record_pattern_shape_check: (CheckBindingType(actual, expected @ Expected::Fixed(AggregateType::Record(_)), next), solution) =>
        Collect(next, Equate(actual, expected, solution));
    tuple_pattern_shape_check: (CheckBindingType(actual, expected @ Expected::Product(_), next), solution) =>
        Collect(next, ClassifyMismatch(solution, Equate(actual, expected, solution), "tuple-pattern-shape"));
    #[k::equation(owise)]
    unit_pattern_member_type_check: (CheckBindingType(actual, expected, next), solution) =>
        Collect(next, ClassifyMismatch(solution, Equate(actual, expected, solution), "pattern-literal-type-mismatch"));
    variant_pattern_type_check: (CheckVariantPatternType(actual, expected, reason, next), solution) =>
        Collect(next, ClassifyMismatch(solution, Equate(actual, expected, solution), reason));
    binding_literal_types: (CheckBindingLiteral(literal, next), solution) =>
        Collect(next, CollectLiteralConstraint(literal, solution));
    disclosed_type: (Disclosed(site, origin, value), solution) => WarnDisclosure(site, origin, value, Collect(value, solution));
    annotated_initializer_type: (AnnotatedInitializer(value), solution) =>
        ClassifyMismatch(solution, Collect(value, solution), "assignment-mismatch");
    required_public_value: (PublicValue(value), solution) =>
        CheckPublicity(value, "public-binding-requires-disclosure", Collect(value, solution));
    group_type: (Group(value), solution) => Collect(value, solution);
    computed_call_callee: (ComputedCall(callee, ty), solution) => CheckComputedCallee(callee, ty, Collect(callee, solution));
    negation_type: (Negation(ty, expected, value, origin), solution) =>
        ConstrainNegation(ty, expected, origin,
            ClassifyMismatch(solution, RequireInteger(ty, Collect(value, solution)), "unary-mismatch"));
    boolean_not_type: (BooleanNot(value, expected), solution) =>
        Equate(Expected::Fixed(Type::Bool()), expected,
            ClassifyMismatch(solution, Collect(value, solution), "unary-mismatch"));
    arithmetic_types: (Arithmetic(_, left_type, right_type, expected, left, right), solution) =>
        Equate(left_type, expected, EquateIntegerOperands(left_type, right_type, Collect(right, Collect(left, solution))));
    equality_types: (Equality(ty, operand_type, left, right), solution) =>
        Equate(ty, Expected::Fixed(Type::Bool()),
            ClassifyMismatch(solution, RequireComparable(operand_type, Collect(right, Collect(left, solution))), "binary-operand-mismatch"));
    ordered_comparison_types: (Ordering(_, ty, operand_type, left, right), solution) =>
        Equate(ty, Expected::Fixed(Type::Bool()),
            ClassifyMismatch(solution, RequireComparable(operand_type, Collect(right, Collect(left, solution))), "binary-operand-mismatch"));
}

#[k::function(partial, internal)]
pub fn CheckLogicalOperands(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckLogicalOperands;
    logical_operand_error: (_, _, _, error @ Solved::Error(_, _)) => error;
    #[k::requires(kequal::eq(Walk(left, bindings), Expected::Fixed(Type::Bool()))
        && kequal::eq(Walk(right, bindings), Expected::Fixed(Type::Bool())))]
    both_operands_boolean: (left, right, expected, solution @ Solved::Yes(Types::Substitution(bindings, _), _)) =>
        Equate(Expected::Fixed(Type::Bool()), expected, solution);
    #[k::equation(owise)]
    nonboolean_operand: (_, _, _, Solved::Yes(_, progress)) => Solved::Error("binary-operand-mismatch", progress);
}

#[k::function(partial, internal)]
pub fn ConstrainNegation(
    ty: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    origin: k::Term<SourceOrigin>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn UnsignedWidth(width: k::Term<ValueType>) -> k::Term<Bool>;

#[k::equation]
fn unsigned_integer_width(
    width: IntegerType,
    k::term![UnsignedWidth(width)]: k::Term<Bool>,
) -> k::Term<Bool> {
    Minimum(width) == 0
}

k::equations! {
    for ConstrainNegation;
    #[k::requires(UnsignedWidth(Resolved(ty, types)))]
    already_unsigned_operand: (ty, _, origin, Solved::Yes(types, progress)) =>
        Solved::Error(AttributeProblem("unsigned-negation", origin), progress);
    #[k::requires(!UnsignedWidth(Resolved(ty, types)))]
    result_width_constraint: (ty, expected, _, Solved::Yes(types, used)) => Equate(ty, expected, Solved::Yes(types, used));
    negation_operand_error: (_, _, _, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
}

#[k::function(partial, internal)]
pub fn CollectFieldTypes(
    fields: k::Term<List<Plan>>,
    field_error: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectFieldTypes;
    next_field_type: ([field, rest @ ..], field_error, solution) =>
        CollectFieldTypes(rest, field_error, ClassifyMismatch(solution, Collect(field, solution), field_error));
    all_field_types: ([], _, solution) => solution;
}

k::equations! {
    for WithError;
    earlier_error: (Solved::Error(reason, progress), _) => Solved::Error(reason, progress);
    first_error: (Solved::Yes(_, progress), reason) => Solved::Error(reason, progress);
}

#[k::function(total, internal)]
pub fn PublicExpression(value: k::Term<Plan>) -> k::Term<Bool>;

k::equations! {
    for PublicExpression;
    use Pending::*;
    explicit: (Disclosed(_, _, _)) => true;
    annotated_initializer_publicity: (AnnotatedInitializer(value)) => PublicExpression(value);
    binding_publicity: (Reference(place, _, _)) => PublicBindingPlace(place);
    lexical_binding_publicity: (LexicalReference(place, _, _, _, _)) => PublicBindingPlace(place);
    grouped: (Group(value)) => PublicExpression(value);
    #[cfg(typecheck_mode = "graph")]
    located_argument: (LocatedArgument(value, _, _, _)) => PublicExpression(value);
    resource_upcast: (ResourceCoercion(value, _, _)) => PublicExpression(value);
    record_fields: (Record(fields, _, _)) => PublicExpressionList(fields);
    record_field_publicity: (FieldRead(receiver, _, _, _)) => PublicExpression(receiver);
    tuple_members: (Tuple(members, _)) => PublicTupleMembers(members);
    negated: (Negation(_, _, value, _)) => PublicExpression(value);
    boolean_not_publicity: (BooleanNot(value, _)) => PublicExpression(value);
    arithmetic_publicity: (Arithmetic(_, _, _, _, lhs, rhs)) => PublicExpression(lhs) && PublicExpression(rhs);
    equality_publicity: (Equality(_, _, lhs, rhs)) => PublicExpression(lhs) && PublicExpression(rhs);
    ordering_publicity: (Ordering(_, _, _, lhs, rhs)) => PublicExpression(lhs) && PublicExpression(rhs);
    logical_publicity: (Logical(_, _, _, lhs, rhs, _)) => PublicExpression(lhs) && PublicExpression(rhs);
    conditional_publicity: (ConditionalValue(condition, yes, no, _)) =>
        PublicExpression(condition) && PublicExpression(yes) && PublicExpression(no);
    integer_publicity: (Number(_, _)) => true;
    boolean_publicity: (Boolean(_, _)) => true;
    unit_publicity: (Unit(_)) => true;
    #[k::equation(owise)]
    private_expression: (_) => false;
}

#[k::function(total, internal)]
pub fn PublicTupleMembers(members: k::Term<ProductPlan>) -> k::Term<Bool>;

k::equations! {
    for PublicTupleMembers;
    next_member: (PlannedMembers::Member(_, value, rest)) => PublicExpression(value) && PublicTupleMembers(rest);
    end_product: (PlannedMembers::End()) => true;
}

#[k::function(total, internal)]
pub fn PublicExpressionList(fields: k::Term<List<Plan>>) -> k::Term<Bool>;

k::equations! {
    for PublicExpressionList;
    next_field_publicity: ([field, rest @ ..]) => PublicExpression(field) && PublicExpressionList(rest);
    all_field_publicity: ([]) => true;
}

#[k::function(total, internal)]
pub fn PlanRuntimeCall(binding: k::Term<Binding>, expected: k::Term<TypeRef>) -> k::Term<Plan>;

k::equations! {
    for PlanRuntimeCall;
    imported_runtime_function: (BoundName::Bound(BindingPlace::Function(Callee::Host(function), parameters), actual, _), expected) =>
        PlanNoArguments(Callee::Host(function), parameters, actual, expected);
    #[k::requires(!IsRuntimeCallee(callee))]
    ordinary_runtime_target: (BoundName::Bound(BindingPlace::Function(callee, _), _, _), _) =>
        Pending::Error("runtime-not-required");
    effect_runtime_target: (BoundName::Bound(BindingPlace::Effect(_, _), _, _), _) =>
        Pending::Error("wrong-call-keyword");
    event_runtime_target: (BoundName::Bound(BindingPlace::Event(_, _), _, _), _) =>
        Pending::Error("wrong-call-keyword");
    unknown_runtime_target: (BoundName::Missing(), _) => Pending::Error("unbound-name");
    #[k::equation(owise)]
    invalid_runtime_target: (_, _) => Pending::Error("not-callable");
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for PlanRuntimeCall;
    parameterless_runtime_target: (BoundName::Bound(BindingPlace::Callable(_), _, _), _) =>
        Pending::Error("runtime-not-required");
}

#[k::function(partial, internal)]
pub fn PlanRuntimeWithArguments(
    name: k::Term<ScopedName>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn plain_runtime_with_arguments(
    name: SourceIdentifier,
    args: Arguments,
    expected: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanRuntimeWithArguments(name, args, expected, scope, site)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRuntimeInvocation(
        FindCallName(name, ValueBindings(scope)),
        args,
        expected,
        scope,
        site,
    )
}

k::equations! {
    for PlanRuntimeWithArguments;
    qualified_runtime_with_arguments: (SourceScope::Qualified(prefix, rest), args, expected, scope, site) =>
        crate::qualified::PlanQualifiedRuntimeWithArguments(
            crate::qualified::ResolveQualifiedNamespace(IdentifierText(prefix), rest, ValueBindings(scope)), args, expected, scope, site);
}

#[k::function(partial, internal)]
pub fn PlanRuntimeInvocation(
    binding: k::Term<Binding>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRuntimeInvocation;
    #[k::requires(ArgumentCount(args) == list::size(parameters))]
    runtime_invocation: (BoundName::Bound(BindingPlace::Function(Callee::Host(function), parameters), actual, _),
            args, expected, scope, site) =>
        Pending::Invoke(Callee::Host(function), PlanInvocationArguments(args, parameters, scope, site, Callee::Host(function)), actual, expected);
    #[k::requires(ArgumentCount(args) != list::size(parameters))]
    invalid_runtime_arity: (BoundName::Bound(BindingPlace::Function(Callee::Host(_), parameters), _, _), args, _, _, _) =>
        Pending::Error("call-argument-count");
    #[k::equation(owise)]
    other_runtime_invocation: (binding, _, expected, _, _) => PlanRuntimeCall(binding, expected);
}

#[k::function(total, internal)]
pub fn PlanScriptCall(
    binding: k::Term<Binding>,
    expected: k::Term<TypeRef>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanScriptCall;
    keyword_required: (BoundName::Bound(BindingPlace::Function(Callee::Host(_), _), _, _), _, _) =>
        Pending::Error("runtime-required");
    raise_required: (BoundName::Bound(BindingPlace::Effect(_, _), _, _), _, _) => Pending::Error("raise-required");
    emit_required: (BoundName::Bound(BindingPlace::Event(_, _), _, _), _, _) => Pending::Error("emit-required");
    missing_function: (BoundName::Missing(), _, _) => Pending::Error("unbound-name");
    #[k::requires(!IsRuntimeCallee(callee))]
    resolved_function: (BoundName::Bound(BindingPlace::Function(callee, parameters), actual, _), expected, _) =>
        PlanNoArguments(callee, parameters, actual, expected);
    #[k::equation(owise)]
    invalid_script_target: (_, _, _) => Pending::Error("not-callable");
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for PlanScriptCall;
    direct_script: (BoundName::Bound(BindingPlace::Callable(Callee::Script(name)), actual, _), expected, site) =>
        Pending::CallValue(Callee::Script(name), actual, expected, site);
}

#[k::function(total, internal)]
pub fn CheckPublicity(
    value: k::Term<Plan>,
    reason: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    if PublicExpression(value) {
        solution
    } else {
        WithError(solution, reason)
    }
}

#[k::function(total, internal)]
pub fn WarnDisclosure(
    site: k::Term<Int>,
    origin: k::Term<SourceOrigin>,
    value: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for WarnDisclosure;
    #[k::requires(PublicExpression(value))]
    redundant_disclosure: (site, origin, value, Solved::Yes(types, crate::types::Progress::Body(used, warnings, captures, schemes))) =>
        Solved::Yes(types, crate::types::Progress::Body(used,
            list::concat(warnings, list::item(crate::types::AttributeWarning(crate::types::Warning::UnnecessaryDisclosure(site), origin))), captures, schemes));
    #[k::equation(owise)]
    warning_not_applicable: (_, _, _, solution) => solution;
}

#[k::function(total)]
fn PublicBindingPlace(place: k::Term<Place>) -> k::Term<Bool>;

k::equations! {
    for PublicBindingPlace;
    public_argument: (BindingPlace::PublicArgument(_)) => true;
    public_local: (BindingPlace::PublicLocal(_)) => true;
    public_storage: (BindingPlace::Storage(_)) => true;
    captured_binding: (BindingPlace::Capture(origin)) => PublicBindingPlace(origin);
    immutable_capture: (BindingPlace::CaptureAt(_, origin)) => PublicBindingPlace(origin);
    mutable_capture: (BindingPlace::MutableAt(_, origin)) => PublicBindingPlace(origin);
    #[k::equation(owise)]
    private_binding: (_) => false;
}

#[k::function(total)]
fn CheckWritePublicity(
    public: k::Term<Bool>,
    value: k::Term<Plan>,
    reason: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    if public {
        CheckPublicity(value, reason, solution)
    } else {
        solution
    }
}

#[k::function(partial)]
fn CollectLexicalScope(
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    next: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    RestoreLexicalSchemes(
        SaveLexicalSchemes(solution),
        Collect(next, PushLexicalScheme(slot, ty, solution)),
    )
}

#[k::function(partial)]
fn CollectLexicalRead(
    slot: k::Term<Int>,
    site: k::Term<Int>,
    declaration: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectLexicalRead;
    #[k::requires(map::in_keys(slot, ActiveLexicalSchemes(solution)))]
    active_lexical_reference: (slot, site, _, expected, solution @ Solved::Yes(_, _)) =>
        NoteSchemeUse(slot, site, SchemeUse::Read(), Expected::Inferred(site),
            Equate(Expected::Inferred(site), expected, Equate(Expected::Inferred(site),
                InstantiateLexicalSlot(slot, site, solution), solution)));
    #[k::equation(owise)]
    ordinary_lexical_constraint: (_, site, declaration, expected, solution) =>
        Equate(Expected::Inferred(site), expected, Equate(Expected::Inferred(site), declaration, solution));
}

#[k::function(total)]
fn BindingInitializerMismatch(value: k::Term<Plan>) -> k::Term<string::String>;

#[k::function(total)]
fn BindingTupleMismatch(
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
) -> k::Term<string::String>;

k::equations! {
    for BindingInitializerMismatch;
    grouped_binding_initializer: (Pending::Group(value)) => BindingInitializerMismatch(value);
    public_binding_initializer: (Pending::PublicValue(value)) => BindingInitializerMismatch(value);
    reference_binding_initializer: (Pending::Reference(_, actual, expected)) => BindingTupleMismatch(actual, expected);
    call_binding_initializer: (Pending::Invoke(_, _, actual, expected)) => BindingTupleMismatch(actual, expected);
    #[k::equation(owise)]
    ordinary_binding_initializer: (_) => "assignment-mismatch";
}

k::equations! {
    for BindingTupleMismatch;
    // An equal-arity tuple reaches member unification, where a mismatch is
    // a type error. Outer constructor and arity mismatches keep the assignment context.
    #[k::requires(list::size(crate::qualified::VariantParameterTypes(actual)) ==
        list::size(crate::qualified::VariantParameterTypes(expected)))]
    tuple_member_mismatch: (Expected::Fixed(AggregateType::Tuple(actual)), Expected::Fixed(AggregateType::Tuple(expected))) =>
        "type-mismatch";
    #[k::equation(owise)]
    assignment_shape_mismatch: (_, _) => "assignment-mismatch";
}

#[k::function(partial)]
fn CollectLexicalWrite(
    slot: k::Term<Int>,
    actual: k::Term<TypeRef>,
    declaration: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectLexicalWrite;
    #[k::requires(map::in_keys(slot, ActiveLexicalSchemes(solution)))]
    active_lexical_write: (slot, actual @ Expected::Inferred(site), Expected::Inferred(_), solution @ Solved::Yes(_, _)) =>
        NoteSchemeUse(slot, site, SchemeUse::Write(), LexicalWriteInstance(site),
            CollectLexicalDestination(actual, LexicalWriteInstance(site), InstantiateLexicalSlot(slot, site, solution), solution));
    #[k::requires(!map::in_keys(slot, ActiveLexicalSchemes(solution)))]
    unregistered_inferred_write: (slot, actual @ Expected::Inferred(site), declaration @ Expected::Inferred(_), solution @ Solved::Yes(_, _)) =>
        CollectLexicalDestination(actual, LexicalWriteInstance(site), declaration, solution);
    #[k::equation(owise)]
    ordinary_lexical_write: (_, actual, declaration, solution) =>
        CollectLocalWrite(actual, declaration, solution);
}

// Writes already reserve Child(id, 3) for the RHS type. Its first child
// belongs to the destination instance and is outside the RHS expression tree.
#[k::function(total, internal)]
pub fn LexicalWriteInstance(site: k::Term<Int>) -> k::Term<TypeRef> {
    Expected::Inferred(Child(site, 1))
}

#[k::function(partial)]
fn CollectLexicalDestination(
    actual: k::Term<TypeRef>,
    use_type: k::Term<TypeRef>,
    instance: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    Equate(
        use_type,
        instance,
        CollectLocalWrite(actual, instance, solution),
    )
}

#[k::function(partial)]
fn CollectLocalWrite(
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    rhs: k::Term<Solution>,
) -> k::Term<Solution> {
    ClassifyMismatch(
        rhs,
        CheckWriteType(actual, expected, rhs),
        "assignment-mismatch",
    )
}

#[k::function(partial)]
fn CheckWriteType(
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckWriteType;
    erased_utxo_destination: (actual, Expected::Fixed(expected @ AggregateType::AnyUtxo()), solution) =>
        crate::types::CheckResourceCoercion(actual, expected, solution);
    erased_token_destination: (actual, Expected::Fixed(expected @ AggregateType::AnyToken()), solution) =>
        crate::types::CheckResourceCoercion(actual, expected, solution);
    #[k::equation(owise)]
    matching_destination: (actual, expected, solution) => Equate(actual, expected, solution);
}
