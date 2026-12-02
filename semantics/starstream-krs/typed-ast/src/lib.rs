//! Typed Starstream terms shared across the static and backend boundaries.

pub mod abi;
pub mod call;
pub mod host;
pub mod integer_bounds;
pub mod module_graph;
pub mod utxo;
pub mod value_type;

use crate::abi::TypedAbiMethod;
use crate::call::CallTarget;
use crate::host::TypedHostImport;
use crate::utxo::{TypedStorageField, TypedUtxoPart};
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
}

#[k::constructors(sort = TypedDefinition, result = k::KResult, internal)]
pub enum Definition {
    #[k::syntax("#typedHostImports({imports})")]
    HostImports { imports: List<TypedHostImport> },
    #[k::syntax("#typedContract")]
    Contract(),
    #[k::syntax("#typedPathDependency({path}, {target})")]
    PathDependency { path: string::String, target: string::String },
    #[k::syntax("#typedAbi({name}, {methods})")]
    Abi { name: string::String, methods: List<TypedAbiMethod> },
    #[k::syntax("#typedUtxo({name}, {fields}, {parts})")]
    Utxo {
        name: string::String,
        fields: List<TypedStorageField>,
        parts: List<TypedUtxoPart>,
    },
    #[k::syntax("#typedScript({name}, {parameters}, {result}, {body})")]
    Script {
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
        body: TypedBody,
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
}

#[k::constructors(sort = TypedBody, result = k::KResult, internal)]
pub enum Body {
    #[k::syntax("#typedCall({callee}, {arguments}, {result}, {slot}, {next})")]
    Call {
        callee: CallTarget,
        arguments: List<TypedExpression>,
        result: CheckedResult,
        slot: Int,
        next: TypedBody,
    },
    #[k::syntax("#typedStorageWrite({field}, {value}, {next})")]
    StorageWrite { field: string::String, value: TypedExpression, next: TypedBody },
    #[k::syntax("#typedYield({abis}, {next})")]
    Yield { abis: List<string::String>, next: TypedBody },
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
    #[k::syntax("#typedIf({condition}, {yes}, {no})")]
    If {
        condition: TypedExpression,
        yes: TypedBody,
        no: TypedBody,
    },
}

#[k::constructors(sort = TypedExpression, result = k::KResult, internal)]
pub enum Expr {
    #[k::syntax("#typedDisclose({value})")]
    Disclose { value: TypedExpression },
    #[k::syntax("#typedStorageRead({field}, {ty})")]
    StorageRead { field: string::String, ty: PrimitiveType },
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
    #[k::syntax("#typedEqual")]
    Equal(),
}
