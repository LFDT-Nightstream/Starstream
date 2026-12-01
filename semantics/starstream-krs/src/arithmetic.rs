//! Integer arithmetic used by the execution rules.

use crate::*;
use k::builtin::int;

k::sorts! {
    IntegerOperator;
}

#[k::constructors(sort = IntegerOperator, result = KResult, internal)]
pub enum IntegerOperation {
    #[k::syntax("#intAdd")]
    Plus(),
    #[k::syntax("#intSubtract")]
    Minus(),
    #[k::syntax("#intMultiply")]
    Times(),
    #[k::syntax("#intDivide")]
    Quotient(),
    #[k::syntax("#intRemainder")]
    Modulo(),
}

#[k::constructors(sort = Expr, result = KResult, internal)]
pub enum TypedArithmetic {
    #[k::syntax("#integerOperation({width}, {checked}, {operator}, {lhs}, {rhs})")]
    #[k::seqstrict(lhs, rhs)]
    Operation {
        width: ReturnType,
        checked: Bool,
        operator: IntegerOperator,
        lhs: Expr,
        rhs: Expr,
    },
}

#[k::constructors(sort = Execution, result = KResult, internal)]
pub enum ArithmeticEntry {
    #[k::syntax("#selectScalarEntry({entry})")]
    SelectScalarEntry { entry: Program },
}

#[k::function(partial, internal)]
pub fn ScalarEntryName(name: k::Term<ScriptName>) -> k::Term<string::String> {
    WitName(ScriptEntryName(name), 0, false, "")
}

#[k::function(total, internal)]
pub fn ParameterIntegerType(parameter: k::Term<Parameter>) -> k::Term<ReturnType>;

k::equations! {
    for ParameterIntegerType;
    use ParameterSyntax::*;
    i8_parameter_type: (Signed8(_)) => ScriptReturn::Signed8();
    i16_parameter_type: (Signed16(_)) => ScriptReturn::Signed16();
    i32_parameter_type: (Signed32(_)) => ScriptReturn::Signed32();
    i64_parameter_type: (Signed64(_)) => ScriptReturn::Signed64();
    u8_parameter_type: (Unsigned8(_)) => ScriptReturn::Unsigned8();
    u16_parameter_type: (Unsigned16(_)) => ScriptReturn::Unsigned16();
    u32_parameter_type: (Unsigned32(_)) => ScriptReturn::Unsigned32();
    u64_parameter_type: (Unsigned64(_)) => ScriptReturn::Unsigned64();
    #[k::equation(owise)]
    non_integer_parameter_type: (_) => ScriptReturn::Boolean();
}

#[k::function(total, internal)]
pub fn ArithmeticParametersMatch(
    parameters: k::Term<Parameters>,
    width: k::Term<ReturnType>,
) -> k::Term<Bool>;

k::equations! {
    for ArithmeticParametersMatch;
    use ParameterList::*;
    last_arithmetic_parameter: (Last(parameter), width) =>
        string::eq(AnnotationName(ParameterIntegerType(parameter)), AnnotationName(width));
    next_arithmetic_parameter: (More(parameter, rest), width) =>
        string::eq(AnnotationName(ParameterIntegerType(parameter)), AnnotationName(width))
            && ArithmeticParametersMatch(rest, width);
}

#[k::function(total, internal)]
pub fn IntegerModulus(width: k::Term<ReturnType>) -> k::Term<Int>;

k::equations! {
    for IntegerModulus;
    use ScriptReturn::*;
    signed8_modulus: (Signed8()) => 256;
    signed16_modulus: (Signed16()) => 65536;
    signed32_modulus: (Signed32()) => 4294967296;
    signed64_modulus: (Signed64()) => 18446744073709551616;
    unsigned8_modulus: (Unsigned8()) => 256;
    unsigned16_modulus: (Unsigned16()) => 65536;
    unsigned32_modulus: (Unsigned32()) => 4294967296;
    unsigned64_modulus: (Unsigned64()) => 18446744073709551616;
    boolean_modulus: (Boolean()) => 1;
}

#[k::function(total, internal)]
pub fn IntegerMinimum(width: k::Term<ReturnType>) -> k::Term<Int> {
    if IsUnsignedAnnotation(width) {
        0
    } else {
        0 - IntegerModulus(width) / 2
    }
}

#[k::function(partial, internal)]
pub fn NormalizeInteger(
    width: k::Term<ReturnType>,
    checked: k::Term<Bool>,
    result: k::Term<Int>,
) -> k::Term<Expr> {
    if checked && !FitsAnnotation(width, result) {
        Expression::Error()
    } else {
        IntegerMinimum(width)
            + int::rem_euclid(result - IntegerMinimum(width), IntegerModulus(width))
    }
}

#[k::function(partial, internal)]
pub fn TypedQuotient(
    width: k::Term<ReturnType>,
    checked: k::Term<Bool>,
    lhs: k::Term<Int>,
    rhs: k::Term<Int>,
) -> k::Term<Expr> {
    if rhs == 0 {
        Expression::Error()
    } else {
        // Core signed division traps on MIN / -1 for i32 and i64 in both modes.
        NormalizeInteger(
            width,
            checked
                || string::eq(AnnotationName(width), "i32")
                || string::eq(AnnotationName(width), "i64"),
            FloorQuotient(lhs, rhs),
        )
    }
}

#[k::function(partial, internal)]
pub fn TypedRemainder(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Expr> {
    if rhs == 0 {
        Expression::Error()
    } else {
        lhs - FloorQuotient(lhs, rhs) * rhs
    }
}

// The selected entry's scalar signature fixes the type before its body runs.
#[k::function(partial, internal)]
pub fn LowerArithmetic(
    expression: k::Term<Expr>,
    width: k::Term<ReturnType>,
    checked: k::Term<Bool>,
) -> k::Term<Expr>;

k::equations! {
    for LowerArithmetic;
    use Expression::*;
    use IntegerOperation::*;
    use TypedArithmetic::Operation;
    lower_add: (Add(lhs, rhs), width, checked) => Operation(width, checked, Plus(),
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    lower_subtract: (Subtract(lhs, rhs), width, checked) => Operation(width, checked, Minus(),
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    lower_multiply: (Multiply(lhs, rhs), width, checked) => Operation(width, checked, Times(),
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    lower_divide: (Divide(lhs, rhs), width, checked) => Operation(width, checked, Quotient(),
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    lower_remainder: (Remainder(lhs, rhs), width, checked) => Operation(width, checked, Modulo(),
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    lower_negation: (Negate(value), width, checked) => Operation(width, checked, Minus(),
        0, LowerArithmetic(value, width, checked));
    lower_comparison: (Eq(lhs, rhs), width, checked) => Eq(
        LowerArithmetic(lhs, width, checked), LowerArithmetic(rhs, width, checked));
    #[k::equation(owise)]
    keep_other_expression: (expression, _, _) => expression;
}

#[k::function(partial, internal)]
pub fn LowerArithmeticBody(
    body: k::Term<Block>,
    width: k::Term<ReturnType>,
    checked: k::Term<Bool>,
) -> k::Term<Block>;

k::equations! {
    for LowerArithmeticBody;
    use Sequence::Then;
    use StatementSyntax::Discard;
    lower_arithmetic_sequence: (Then(Discard(value), rest), width, checked) =>
        Then(Discard(LowerArithmetic(value, width, checked)), LowerArithmeticBody(rest, width, checked));
    #[k::equation(owise)]
    keep_other_block: (body, _, _) => body;
}

#[k::equation]
fn lower_arithmetic_tail(
    body: Expr,
    width: ReturnType,
    checked: Bool,
    k::term![LowerArithmeticBody(body, width, checked)]: k::Term<Block>,
) -> k::Term<Block> {
    LowerArithmetic(body, width, checked)
}

k::rules! {
    for Machine;
    use ArithmeticEntry::SelectScalarEntry;
    use Control::{BindParameter, BindParameters};
    use Declaration::{ParameterizedScriptPrefix, Script, ScriptWithParameters};
    use RuntimeScriptDeclaration::MoreRuntimeScripts;

    enter_arithmetic_scripts: {
        k: [ParameterizedScriptPrefix(name, parameters, returns, body, rest), ..],
        script_exports: _,
    } => {
        k: [SelectScalarEntry(ParameterizedScriptPrefix(name, parameters, returns, body, rest)), ..],
        script_exports: 1 + EntryScriptCount(rest),
    };
    #[k::requires(string::eq(ScalarEntryName(name), IdentifierText(entry)))]
    select_arithmetic_script: {
        k: [SelectScalarEntry(ParameterizedScriptPrefix(name, parameters, returns, body, _)), ..],
        script_entry: entry,
    } => { k: [ScriptWithParameters(name, parameters, returns, body), ..] };
    #[k::requires(string::ne(ScalarEntryName(name), IdentifierText(entry)))]
    skip_arithmetic_script: {
        k: [SelectScalarEntry(ParameterizedScriptPrefix(name, _, _, _, rest)), ..],
        script_entry: entry,
    } => { k: [SelectScalarEntry(rest), ..] };
    #[k::requires(string::eq(ScalarEntryName(name), IdentifierText(entry)))]
    select_last_arithmetic_script: {
        k: [SelectScalarEntry(ScriptWithParameters(name, parameters, returns, body)), ..],
        script_entry: entry,
    } => { k: [ScriptWithParameters(name, parameters, returns, body), ..] };
    enter_scalar_scripts: {
        k: [MoreRuntimeScripts(name, returns, body, rest), ..], script_exports: _,
    } => {
        k: [SelectScalarEntry(MoreRuntimeScripts(name, returns, body, rest)), ..],
        script_exports: 1 + EntryScriptCount(rest),
    };
    #[k::requires(string::eq(ScalarEntryName(name), IdentifierText(entry)))]
    select_scalar_script: {
        k: [SelectScalarEntry(MoreRuntimeScripts(name, returns, body, _)), ..], script_entry: entry,
    } => { k: [Script(name, returns, body), ..] };
    #[k::requires(string::ne(ScalarEntryName(name), IdentifierText(entry)))]
    skip_scalar_script: {
        k: [SelectScalarEntry(MoreRuntimeScripts(name, _, _, rest)), ..], script_entry: entry,
    } => { k: [SelectScalarEntry(rest), ..] };
    #[k::requires(string::eq(ScalarEntryName(name), IdentifierText(entry)))]
    select_last_scalar_script: {
        k: [SelectScalarEntry(Script(name, returns, body)), ..], script_entry: entry,
    } => { k: [Script(name, returns, body), ..] };

    #[k::rule(priority = 45)]
    #[k::requires(IsIntegerAnnotation(width) && ArithmeticParametersMatch(parameters, width)
        && (!checked || string::ne(AnnotationName(width), "i64")))]
    invoke_typed_arithmetic: {
        k: [ScriptWithParameters(_, parameters, width, body), ..],
        check_overflows: checked, script_exports, return_type: _,
    } => {
        k: [BindParameters(parameters, LowerArithmeticBody(body, width, checked)), ..],
        script_exports: int::max(script_exports, 1), return_type: width,
    };
    #[k::rule(priority = 45)]
    #[k::requires(IsIntegerAnnotation(width) && (!checked || string::ne(AnnotationName(width), "i64")))]
    invoke_typed_arithmetic_without_parameters: {
        k: [Script(_, width, body), ..], arguments: [],
        check_overflows: checked, script_exports, return_type: _,
    } => {
        k: [LowerArithmeticBody(body, width, checked), ..], script_exports: int::max(script_exports, 1), return_type: width,
    };

    #[k::requires(FitsAnnotation(ScriptReturn::Signed8(), value))]
    bind_i8_arithmetic_argument: {
        k: [BindParameter(ParameterSyntax::Signed8(name)), ..], arguments: [value, remaining @ ..],
    } => { k: [StatementSyntax::Bind(name, value), ..], arguments: remaining } where value: Int;
    #[k::requires(FitsAnnotation(ScriptReturn::Signed16(), value))]
    bind_i16_arithmetic_argument: {
        k: [BindParameter(ParameterSyntax::Signed16(name)), ..], arguments: [value, remaining @ ..],
    } => { k: [StatementSyntax::Bind(name, value), ..], arguments: remaining } where value: Int;
    #[k::requires(FitsAnnotation(ScriptReturn::Unsigned16(), value))]
    bind_u16_arithmetic_argument: {
        k: [BindParameter(ParameterSyntax::Unsigned16(name)), ..], arguments: [value, remaining @ ..],
    } => { k: [StatementSyntax::Bind(name, value), ..], arguments: remaining } where value: Int;
}

k::rules! {
    for Expr;
    use IntegerOperation::*;
    use TypedArithmetic::Operation;
    typed_add: Operation(width, checked, Plus(), lhs, rhs) => NormalizeInteger(width, checked, lhs + rhs)
        where lhs: Int, rhs: Int;
    typed_subtract: Operation(width, checked, Minus(), lhs, rhs) => NormalizeInteger(width, checked, lhs - rhs)
        where lhs: Int, rhs: Int;
    typed_multiply: Operation(width, checked, Times(), lhs, rhs) => NormalizeInteger(width, checked, lhs * rhs)
        where lhs: Int, rhs: Int;
    typed_divide: Operation(width, checked, Quotient(), lhs, rhs) => TypedQuotient(width, checked, lhs, rhs)
        where lhs: Int, rhs: Int;
    typed_remainder: Operation(_, _, Modulo(), lhs, rhs) => TypedRemainder(lhs, rhs)
        where lhs: Int, rhs: Int;
}

#[k::function(total, internal)]
pub fn CheckedSigned64(value: k::Term<Int>) -> k::Term<Expr> {
    if FitsSigned64(value) {
        value
    } else {
        Expression::Error()
    }
}

#[k::function(partial, internal)]
pub fn FloorQuotient(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Int> {
    // A negative divisor makes the Euclidean quotient round up on inexact division.
    if rhs < 0 && int::rem_euclid(lhs, rhs) != 0 {
        int::div_euclid(lhs, rhs) - 1
    } else {
        int::div_euclid(lhs, rhs)
    }
}

k::rules! {
    for Expr;
    use Expression::{Divide, Error, Negate, Remainder, Subtract};

    subtract_signed64: Subtract(lhs, rhs) => CheckedSigned64(lhs - rhs)
        where lhs: Int, rhs: Int;
    negate_signed64: Negate(value) => CheckedSigned64(0 - value)
        where value: Int;

    #[k::requires(rhs != 0)]
    divide_signed64: Divide(lhs, rhs) => CheckedSigned64(FloorQuotient(lhs, rhs))
        where lhs: Int, rhs: Int;
    divide_signed64_by_zero: Divide(lhs, 0) => Error() where lhs: Int;

    #[k::requires(rhs != 0)]
    remainder_signed64: Remainder(lhs, rhs) => lhs - FloorQuotient(lhs, rhs) * rhs
        where lhs: Int, rhs: Int;
    remainder_signed64_by_zero: Remainder(lhs, 0) => Error() where lhs: Int;
}
