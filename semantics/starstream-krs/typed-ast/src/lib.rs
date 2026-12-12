//! Typed Starstream terms shared across the static and backend boundaries.

pub mod abi;
pub mod aggregate;
pub mod call;
#[cfg(any(
    typed_ast_mode = "component_exports",
    typed_ast_mode = "component_interface"
))]
mod component_exports;
#[cfg(typed_ast_mode = "component_interface")]
mod component_interface;
pub mod effect;
#[cfg(typed_ast_mode = "event_interface")]
mod event_interface;
pub mod host;
pub mod integer_bounds;
pub mod module_graph;
pub mod structural_type;
pub mod test;
pub mod token;
pub mod utxo;
pub mod value_type;

use crate::abi::TypedAbiMethod;
use crate::call::{CallTarget, DeclarationId, SourceOrigin};
use crate::effect::{EffectIdentity, TypedHandler};
use crate::host::TypedHostImport;
use crate::test::TestDescription;
use crate::token::{TypedTokenField, TypedTokenMember};
use crate::utxo::{TypedStorageField, TypedUtxoPart};
use crate::value_type::ValueType;
use k::builtin::{Bool, Int, List, string};
use starstream_syntax::PrimitiveType;

k::sorts! {
    TypedProgram;
    TypedDefinition;
    TypedParameter;
    TypedBody;
    TypedExpression;
    TypedOperator;
    CheckedResult;
    impl CheckedResult for PrimitiveType;
}

#[k::constructors(sort = TypedProgram, result = k::KResult, internal)]
pub enum Program {
    #[k::syntax("#typedProgram({definitions})")]
    Definitions { definitions: List<TypedDefinition> },
}

#[k::constructors(sort = CheckedResult, result = k::KResult, internal)]
pub enum ResultType {
    #[k::syntax("#checkedUnitType")]
    Unit(),
    #[k::syntax("#checkedTupleResult({members})")]
    Tuple { members: value_type::ValueTypes },
    #[k::syntax("#checkedEnumResult({representation}, {variants})")]
    Enum {
        representation: value_type::EnumRepresentation,
        variants: List<aggregate::EnumVariant>,
    },

    #[k::syntax("#checkedRecordResult({fields})")]
    Record {
        fields: List<aggregate::RecordField>,
    },
    #[k::syntax("#checkedResourceResult({declaration})")]
    Resource { declaration: DeclarationId },
    #[k::syntax("#checkedAnyUtxoResult")]
    AnyUtxo(),
    #[k::syntax("#checkedConcreteTokenResult({declaration})")]
    ConcreteToken { declaration: DeclarationId },
    #[k::syntax("#checkedAbiResult({declaration})")]
    Abi { declaration: DeclarationId },
}

#[k::constructors(sort = TypedDefinition, result = k::KResult, internal)]
pub enum Definition {
    #[k::syntax("#typedHostImports({imports})")]
    HostImports { imports: List<TypedHostImport> },
    #[k::syntax("#typedContract")]
    Contract(),
    #[k::syntax("#typedPathDependency({path}, {target})")]
    PathDependency {
        path: string::String,
        target: string::String,
    },
    #[k::syntax("#typedAbi({name}, {methods})")]
    Abi {
        name: string::String,
        methods: List<TypedAbiMethod>,
    },
    #[k::syntax("#typedAggregate({name}, {shape})")]
    Aggregate {
        name: string::String,
        shape: ValueType,
    },
    #[k::syntax("#typedUtxo({name}, {fields}, {parts})")]
    Utxo {
        name: string::String,
        fields: List<TypedStorageField>,
        parts: List<TypedUtxoPart>,
    },
    #[k::syntax("#typedToken({name}, {fields}, {members})")]
    Token {
        name: string::String,
        fields: List<TypedTokenField>,
        members: List<TypedTokenMember>,
    },
    #[k::syntax("#typedScript({name}, {parameters}, {result}, {body})")]
    Script {
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
        body: TypedBody,
    },
    #[k::syntax("#typedHelper({name}, {parameters}, {result}, {body})")]
    Helper {
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
        body: TypedBody,
    },
    #[k::syntax("#typedTest({description}, {body})")]
    Test {
        description: TestDescription,
        body: TypedBody,
    },
    #[k::syntax("#typedEvent({declaration}, {parameters})")]
    Event {
        declaration: DeclarationId,
        parameters: List<TypedParameter>,
    },
    #[k::syntax("#typedEffect({effect}, {parameters}, {result})")]
    Effect {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
    },
}

#[k::constructors(sort = TypedParameter, result = k::KResult, internal)]
pub enum Parameter {
    #[k::syntax("#typedParameter({name}, {slot}, {ty})")]
    Parameter {
        name: string::String,
        slot: Int,
        ty: PrimitiveType,
    },
    #[k::syntax("#typedValueParameter({name}, {slot}, {ty})")]
    Value {
        name: string::String,
        slot: Int,
        ty: ValueType,
    },
    #[k::syntax("#typedWitRecordParameter({name}, {slot}, {ty}, {interface}, {member})")]
    WitRecord {
        name: string::String,
        slot: Int,
        ty: ValueType,
        interface: string::String,
        member: string::String,
    },
    #[k::syntax("#typedResourceParameter({name}, {slot}, {declaration})")]
    Resource {
        name: string::String,
        slot: Int,
        declaration: DeclarationId,
    },
}

#[k::constructors(sort = TypedBody, result = k::KResult, internal)]
pub enum Body {
    #[k::syntax("#typedLetValue({name}, {slot}, {ty}, {mutable}, {value}, {next})")]
    LetValue {
        name: string::String,
        slot: Int,
        ty: ValueType,
        mutable: Bool,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#typedCall({callee}, {arguments}, {result}, {slot}, {next})")]
    Call {
        callee: CallTarget,
        arguments: List<TypedExpression>,
        result: CheckedResult,
        slot: Int,
        next: TypedBody,
    },
    #[k::syntax("#typedStorageWrite({field}, {value}, {next})")]
    StorageWrite {
        field: string::String,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#typedYield({abis}, {next})")]
    Yield {
        abis: List<DeclarationId>,
        next: TypedBody,
    },
    #[k::syntax("#typedResume")]
    Resume(),
    #[k::syntax("#checkedLet({name}, {slot}, {ty}, {mutable}, {value}, {next})")]
    Let {
        name: string::String,
        slot: Int,
        ty: PrimitiveType,
        mutable: Bool,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#typedResourceLet({name}, {slot}, {declaration}, {value}, {next})")]
    LetResource {
        name: string::String,
        slot: Int,
        declaration: DeclarationId,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#checkedAssignCapture({slot}, {value}, {next})")]
    AssignCapture {
        slot: Int,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#checkedAssign({slot}, {value}, {next})")]
    Assign {
        slot: Int,
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#checkedDiscard({value}, {next})")]
    Discard {
        value: TypedExpression,
        next: TypedBody,
    },
    #[k::syntax("#typedTail({value})")]
    Tail { value: TypedExpression },
    #[k::syntax("#typedReturn({value})")]
    Return { value: TypedExpression },
    #[k::syntax("#typedUnreachableSuffix({terminal}, {suffix})")]
    UnreachableSuffix {
        terminal: TypedBody,
        suffix: TypedBody,
    },
    #[k::syntax("#typedIf({condition}, {yes}, {no})")]
    If {
        condition: TypedExpression,
        yes: TypedBody,
        no: TypedBody,
    },
    #[k::syntax("#typedIfThen({condition}, {yes}, {no}, {next})")]
    IfThen {
        condition: TypedExpression,
        yes: TypedBody,
        no: TypedBody,
        next: TypedBody,
    },
    #[k::syntax("#typedMatchVariants({subject}, {arms})")]
    MatchVariants {
        subject: TypedExpression,
        arms: List<aggregate::TypedVariantArm>,
    },
    #[k::syntax("#typedWhile({condition}, {body}, {next})")]
    While {
        condition: TypedExpression,
        body: TypedBody,
        next: TypedBody,
    },
    #[k::syntax("#typedTryWith({subject}, {handlers}, {next})")]
    TryWith {
        subject: TypedBody,
        handlers: List<TypedHandler>,
        next: TypedBody,
    },
}

#[k::constructors(sort = TypedExpression, result = k::KResult, internal)]
pub enum Expr {
    // Capture ordinals follow the effect parameters in this handler's activation.
    #[k::syntax("#typedCaptureRead({slot}, {ty})")]
    CaptureRead { slot: Int, ty: ValueType },
    // Tail delivers a local result. Return still targets the enclosing callable.
    #[k::syntax("#typedBlockValue({body}, {ty})")]
    Block { body: TypedBody, ty: ValueType },
    #[k::syntax("#typedResourceUpcast({value}, {ty})")]
    ResourceUpcast {
        value: TypedExpression,
        ty: ValueType,
    },
    #[k::syntax("#typedRecord({fields}, {ty})")]
    Record {
        fields: List<TypedExpression>,
        ty: ValueType,
    },
    #[k::syntax("#typedRecordField({receiver}, {index}, {ty})")]
    RecordField {
        receiver: TypedExpression,
        index: Int,
        ty: ValueType,
    },
    #[k::syntax("#typedTuple({members}, {ty})")]
    Tuple {
        members: List<TypedExpression>,
        ty: ValueType,
    },
    #[k::syntax("#typedTupleElement({tuple}, {index}, {ty})")]
    TupleElement {
        tuple: TypedExpression,
        index: Int,
        ty: ValueType,
    },
    #[k::syntax("#typedVariant({index}, {fields}, {ty})")]
    Variant {
        index: Int,
        fields: List<TypedExpression>,
        ty: ValueType,
    },
    #[k::syntax("#typedValueArgument({slot}, {ty})")]
    ValueArgument { slot: Int, ty: ValueType },
    #[k::syntax("#typedValueLocal({slot}, {ty})")]
    ValueLocal { slot: Int, ty: ValueType },
    #[k::symbol("checkedExprCall")]
    #[k::syntax("#typedCallExpr({callee}, {arguments}, {result}, {origin})")]
    Call {
        callee: CallTarget,
        arguments: List<TypedExpression>,
        result: ValueType,
        origin: SourceOrigin,
    },
    #[k::symbol("checkedExprMethodCall")]
    #[k::syntax("#typedMethodCallExpr({receiver}, {callee}, {arguments}, {result}, {origin})")]
    MethodCall {
        receiver: TypedExpression,
        callee: CallTarget,
        arguments: List<TypedExpression>,
        result: ValueType,
        origin: SourceOrigin,
    },
    #[k::syntax("#typedAbiProbe({receiver}, {abi}, {methods})")]
    HasAbi {
        receiver: TypedExpression,
        abi: DeclarationId,
        methods: List<string::String>,
    },
    #[k::syntax("#typedNarrowedAbi({source}, {declaration})")]
    NarrowedAbi {
        source: TypedExpression,
        declaration: DeclarationId,
    },
    #[k::syntax("#typedResourceArgument({slot}, {declaration})")]
    ResourceArgument {
        slot: Int,
        declaration: DeclarationId,
    },
    #[k::syntax("#typedResourceLocal({slot}, {declaration})")]
    ResourceLocal {
        slot: Int,
        declaration: DeclarationId,
    },
    #[k::syntax("#typedIfExpr({condition}, {yes}, {no}, {result})")]
    If {
        condition: TypedExpression,
        yes: TypedExpression,
        no: TypedExpression,
        result: ValueType,
    },
    #[k::symbol("checkedExprError")]
    #[k::syntax("#typedErrorExpr")]
    Error(),
    #[k::symbol("checkedExprEmit")]
    #[k::syntax("#typedEmitExpr({event}, {arguments})")]
    Emit {
        event: DeclarationId,
        arguments: List<TypedExpression>,
    },
    #[k::symbol("checkedExprRaise")]
    #[k::syntax("#typedRaiseExpr({effect}, {arguments}, {result})")]
    Raise {
        effect: EffectIdentity,
        arguments: List<TypedExpression>,
        result: ValueType,
    },
    #[k::symbol("checkedExprDisclose")]
    #[k::syntax("#typedDisclose({value})")]
    Disclose { value: TypedExpression },
    #[k::syntax("#typedStorageRead({field}, {ty})")]
    StorageRead {
        field: string::String,
        ty: ValueType,
    },
    #[k::syntax("#checkedUnit")]
    #[k::symbol("checkedExprUnit")]
    Unit(),
    #[k::syntax("#checkedLocal({slot}, {ty})")]
    Local { slot: Int, ty: PrimitiveType },

    #[k::syntax("#typedInteger({value}, {ty})")]
    Integer { value: Int, ty: PrimitiveType },
    #[k::syntax("#typedBoolean({value})")]
    Boolean { value: Bool },
    #[k::syntax("#typedArgument({slot}, {ty})")]
    Argument { slot: Int, ty: PrimitiveType },
    #[k::symbol("checkedExprNegate")]
    #[k::syntax("#typedNegate({ty}, {operand})")]
    Negate {
        ty: PrimitiveType,
        operand: TypedExpression,
    },
    #[k::syntax("#typedBinary({op}, {ty}, {left}, {right})")]
    Binary {
        op: TypedOperator,
        ty: PrimitiveType,
        left: TypedExpression,
        right: TypedExpression,
    },
    /// A resolved function name with its checked signature.
    #[k::syntax("#typedFunctionReference({target}, {signature}, {origin})")]
    FunctionReference {
        target: CallTarget,
        signature: ValueType,
        origin: SourceOrigin,
    },
}

#[k::constructors(sort = TypedOperator, result = k::KResult, internal)]
pub enum Operation {
    #[k::syntax("#typedAdd")]
    Add(),
    #[k::syntax("#typedSubtract")]
    Subtract(),
    #[k::syntax("#typedMultiply")]
    Multiply(),
    #[k::syntax("#typedDivide")]
    Divide(),
    #[k::syntax("#typedRemainder")]
    Remainder(),
    #[k::syntax("#typedBitAnd")]
    BitAnd(),
    #[k::syntax("#typedBitXor")]
    BitXor(),
    #[k::syntax("#typedBitOr")]
    BitOr(),
    #[k::syntax("#typedShiftLeft")]
    ShiftLeft(),
    #[k::syntax("#typedShiftRight")]
    ShiftRight(),
    #[k::syntax("#typedEqual")]
    Equal(),
    #[k::syntax("#typedLess")]
    Less(),
    #[k::syntax("#typedLessEqual")]
    LessEqual(),
    #[k::syntax("#typedGreater")]
    Greater(),
    #[k::syntax("#typedGreaterEqual")]
    GreaterEqual(),
}
