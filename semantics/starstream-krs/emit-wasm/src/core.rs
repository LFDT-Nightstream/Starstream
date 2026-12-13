//! Selected checked graph to typed Core Wasm.

use k::Term;
use k::builtin::{Bool, Int, KSequence, List, kequal, list, map, set, string, token};
use starstream_syntax::{Integer, PrimitiveType};
use starstream_typed_ast::module_graph::{
    Graph, Module as CheckedModule, TypedModule, TypedModuleGraph,
};
use starstream_typed_ast::{
    Body, CheckedResult, Definition, Expr, Operation, Parameter, Program, ResultType, TypedBody,
    TypedDefinition, TypedExpression, TypedParameter,
};
use wasm_krs::core::folded::{
    FoldedElseSyntax, FoldedIfTailSyntax, FoldedSyntax, FoldedThenSyntax,
};
use wasm_krs::core::mvp::{
    BlockEndSyntax, FuncBodySyntax, FuncContentSyntax, FuncInnerSyntax, IfTailSyntax,
    MvpBlockInstr, MvpInstr, MvpModule, MvpModuleField, NumTypeSyntax,
};
use wasm_krs::core::{
    FoldedElse, FoldedThen, FuncBody, FuncSpec, InlineExportSyntax, Instr, Instrs, InstrsSeq,
    LocalDeclSyntax, Module, ModuleFieldsSeq, ParamDeclSyntax, ParamsResultsSyntax,
    ResultDeclSyntax, TypeUse, ValType, ValTypes, ValTypesSeq,
};
use wasm_krs::lexical::{NatLit, SignedIntLit, WasmString};

k::sorts! {
    CoreTask: k::KItem;
    CoreArtifact;
    CoreInstructions;
    CoreLocalLayout;
}

#[k::constructors(sort = CoreTask, result = k::KResult, internal)]
pub enum Task {
    #[k::syntax("#lowerCore({graph}, {entry}, {checked})")]
    Lower {
        graph: TypedModuleGraph,
        entry: string::String,
        checked: Bool,
    },
}

#[k::constructors(sort = CoreArtifact, result = k::KResult, internal)]
pub enum Artifact {
    #[k::syntax("#corePending")]
    Pending(),
    #[k::syntax("#coreEmitted({module})")]
    Emitted { module: Module },
    #[k::syntax("#coreRefused({reason})")]
    Refused { reason: string::String },
}

#[k::constructors(sort = CoreInstructions, result = k::KResult, internal)]
pub enum Instructions {
    #[k::syntax("#coreInstructions({items})")]
    Sequence { items: List<Instr> },
    #[k::syntax("#coreUnsupported({reason})")]
    Unsupported { reason: string::String },
}

#[k::constructors(sort = CoreLocalLayout, result = k::KResult, internal)]
pub enum LocalLayout {
    #[k::syntax("#coreLocalSlots({types})")]
    Slots { types: List<PrimitiveType> },
    #[k::syntax("#invalidCoreLocalLayout")]
    Invalid(),
}

#[k::configuration]
pub struct CoreEmission {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub artifact: CoreArtifact,
}

impl CoreEmission {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] graph: TypedModuleGraph,
        #[k::config_var(name = "ENTRY", default = "")] entry: string::String,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] checked: Bool,
    ) -> Self {
        Self {
            k: k::k![Task::Lower(graph, entry, checked)],
            artifact: Artifact::Pending(),
        }
    }
}

k::rules! {
    for CoreEmission;
    lower_selected_core: { k: [Task::Lower(graph, entry, checked)], artifact: Artifact::Pending() } =>
        { k: [], artifact: LowerGraph(graph, entry, checked) };
}

#[k::end(finished)]
pub fn core_emitted(
    k::cells! { artifact: k::configuration::Cell(Artifact::Emitted(_)), .. }: CoreEmission,
) {
}

#[k::end(refused)]
pub fn core_refused(
    reason: Term<string::String>,
    k::cells! { artifact: k::configuration::Cell(Artifact::Refused(reason)), .. }: CoreEmission,
) -> Term<string::String> {
    reason
}

#[k::function(partial)]
fn LowerGraph(
    graph: Term<TypedModuleGraph>,
    entry: Term<string::String>,
    checked: Term<Bool>,
) -> Term<CoreArtifact>;

k::equations! {
    for LowerGraph;
    #[k::requires(set::contains(entry, set::from_list(entries)))]
    selected_contract: (Graph::Modules(modules, entries), entry, checked) =>
        LowerEntry(modules, entry, checked);
    #[k::equation(owise)]
    unknown_contract: (_, _, _) => Artifact::Refused("unknown-contract-entry");
}

#[k::function(partial)]
fn LowerEntry(
    modules: Term<List<TypedModule>>,
    entry: Term<string::String>,
    checked: Term<Bool>,
) -> Term<CoreArtifact>;

k::equations! {
    for LowerEntry;
    #[k::requires(id == entry && map::size(imports) == 0)]
    source_contract: ([CheckedModule::Module(id, Program::Definitions(definitions), imports), ..], entry, checked) =>
        LowerDefinitions(definitions, checked);
    #[k::requires(id == entry && map::size(imports) == 0 && list::size(bindings) == 0)]
    linked_source_contract: ([CheckedModule::Linked(id, Program::Definitions(definitions), imports, bindings), ..], entry, checked) =>
        LowerDefinitions(definitions, checked);
    #[k::requires(id == entry && (map::size(imports) > 0 || list::size(bindings) > 0))]
    linked_unsupported: ([CheckedModule::Linked(id, _, imports, bindings), ..], entry, _) =>
        Artifact::Refused("unsupported-linked-core-contract");
    #[k::requires(id == entry && map::size(imports) > 0)]
    dependencies_unsupported: ([CheckedModule::Module(id, _, imports), ..], entry, _) =>
        Artifact::Refused("unsupported-linked-core-contract");
    #[k::requires(id == entry)]
    binary_unsupported: ([CheckedModule::Wasm(id, _), ..], entry, _) =>
        Artifact::Refused("binary-is-not-source-contract");
    no_selected_module: ([], _, _) => Artifact::Refused("missing-contract-module");
    #[k::equation(owise)]
    continue_to_entry: ([_, rest @ ..], entry, checked) => LowerEntry(rest, entry, checked);
}

#[k::function(partial)]
fn LowerDefinitions(
    definitions: Term<List<TypedDefinition>>,
    checked: Term<Bool>,
) -> Term<CoreArtifact>;

k::equations! {
    for LowerDefinitions;
    contract_header: ([Definition::Contract(), rest @ ..], checked) => LowerDefinitions(rest, checked);
    #[k::requires(SupportedResult(result) && ScalarParameters(parameters, 0) && IsSimpleExport(name, 0))]
    scalar_export: ([Definition::Script(name, parameters, result, body)], checked) =>
        LowerScript(name, result, body, list::size(parameters), checked, CollectLocals(body, LocalLayout::Slots([])));
    #[k::equation(owise)]
    unsupported_definitions: (_, _) => Artifact::Refused("unsupported-core-definitions");
}

#[k::function(total)]
fn SupportedResult(result: Term<CheckedResult>) -> Term<Bool>;

k::equations! {
    for SupportedResult;
    i64_result: (Integer::I64()) => true;
    unit_result: (ResultType::Unit()) => true;
    #[k::equation(owise)]
    other_result: (_) => false;
}

#[k::function(partial)]
fn ScalarParameters(parameters: Term<List<TypedParameter>>, slot: Term<Int>) -> Term<Bool>;

k::equations! {
    for ScalarParameters;
    all_parameters: ([], _) => true;
    #[k::requires(index == slot)]
    i64_parameter: ([Parameter::Parameter(_, index, Integer::I64()), rest @ ..], slot) =>
        ScalarParameters(rest, slot + 1);
    #[k::equation(owise)]
    unsupported_parameter: (_, _) => false;
}

// Names that need component export normalization are a separate boundary.
#[k::function(partial)]
fn IsSimpleExport(name: Term<string::String>, index: Term<Int>) -> Term<Bool>;

#[k::function(total)]
fn IsLowerLetter(code: Term<Int>) -> Term<Bool> {
    code >= 97 && code <= 122
}

#[k::function(total)]
fn IsDigit(code: Term<Int>) -> Term<Bool> {
    code >= 48 && code <= 57
}

k::equations! {
    for IsSimpleExport;
    #[k::requires(index > 0 && index == string::length(name))]
    name_complete: (name, index) => true;
    #[k::requires(index < string::length(name))]
    name_character: (name, index) =>
        ValidateNameCharacter(name, index, string::ord(string::substr(name, index, index + 1)));
    #[k::equation(owise)]
    invalid_name: (_, _) => false;
}

#[k::function(partial)]
fn ValidateNameCharacter(
    name: Term<string::String>,
    index: Term<Int>,
    code: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for ValidateNameCharacter;
    #[k::requires(IsLowerLetter(code) || (index > 0 && IsDigit(code)))]
    name_character_supported: (name, index, code) => IsSimpleExport(name, index + 1);
    #[k::equation(owise)]
    name_character_unsupported: (_, _, _) => false;
}

// Checked local slots are dense in callable traversal order. Wasm numbers
// parameters first, then these function-wide locals.
#[k::function(partial)]
fn CollectLocals(body: Term<TypedBody>, layout: Term<CoreLocalLayout>) -> Term<CoreLocalLayout>;

k::equations! {
    for CollectLocals;
    collect_binding: (Body::Let(_, slot, ty, _, _, next), layout) => CollectLocals(next, AddLocal(layout, slot, ty));
    collect_discard: (Body::Discard(_, next), layout) => CollectLocals(next, layout);
    collect_conditional: (Body::If(_, yes, no), layout) => CollectLocals(no, CollectLocals(yes, layout));
    #[k::equation(owise)]
    no_locals: (_, layout) => layout;
}

#[k::function(total)]
fn NarrowLocalLimit(ty: Term<PrimitiveType>) -> Term<Int>;

k::equations! {
    for NarrowLocalLimit;
    u8_limit: (Integer::U8()) => 256;
    u16_limit: (Integer::U16()) => 65536;
    #[k::equation(owise)]
    not_narrow: (_) => 0;
}

#[k::function(total)]
fn SupportedLocal(ty: Term<PrimitiveType>) -> Term<Bool>;

k::equations! {
    for SupportedLocal;
    i64_local: (Integer::I64()) => true;
    #[k::equation(owise)]
    other_local: (ty) => NarrowLocalLimit(ty) > 0;
}

#[k::function(partial)]
fn AddLocal(
    layout: Term<CoreLocalLayout>,
    slot: Term<Int>,
    ty: Term<PrimitiveType>,
) -> Term<CoreLocalLayout>;

k::equations! {
    for AddLocal;
    #[k::requires(slot == list::size(types) && SupportedLocal(ty))]
    next_slot: (LocalLayout::Slots(types), slot, ty) => LocalLayout::Slots(list::concat(types, [ty]));
    #[k::equation(owise)]
    invalid_layout: (_, _, _) => LocalLayout::Invalid();
}

#[k::function(partial)]
fn LowerScript(
    name: Term<string::String>,
    result: Term<CheckedResult>,
    body: Term<TypedBody>,
    count: Term<Int>,
    checked: Term<Bool>,
    layout: Term<CoreLocalLayout>,
) -> Term<CoreArtifact>;

k::equations! {
    for LowerScript;
    lower_with_locals: (name, result, body, count, checked, LocalLayout::Slots(locals)) =>
        Assemble(name, result, count, checked, BodyUsesShift(body), locals, LowerBody(body, result, count, checked, locals));
    invalid_local_layout: (_, _, _, _, _, LocalLayout::Invalid()) =>
        Artifact::Refused("unsupported-core-local-layout");
}

#[k::function(total)]
fn BodyUsesShift(body: Term<TypedBody>) -> Term<Bool>;

k::equations! {
    for BodyUsesShift;
    shift_in_tail: (Body::Tail(value)) => ExprUsesShift(value);
    shift_in_return: (Body::Return(value)) => ExprUsesShift(value);
    shift_in_let: (Body::Let(_, _, _, _, value, next)) => ExprUsesShift(value) || BodyUsesShift(next);
    shift_in_discard: (Body::Discard(value, next)) => ExprUsesShift(value) || BodyUsesShift(next);
    shift_in_if: (Body::If(_, yes, no)) => BodyUsesShift(yes) || BodyUsesShift(no);
    #[k::equation(owise)]
    shift_in_other_body: (_) => false;
}

#[k::function(total)]
fn IsShiftOp(op: Term<starstream_typed_ast::TypedOperator>) -> Term<Bool>;

k::equations! {
    for IsShiftOp;
    is_shift_left: (Operation::ShiftLeft()) => true;
    is_shift_right: (Operation::ShiftRight()) => true;
    #[k::equation(owise)]
    is_not_shift: (_) => false;
}

#[k::function(total)]
fn ExprUsesShift(expr: Term<TypedExpression>) -> Term<Bool>;

k::equations! {
    for ExprUsesShift;
    binary_uses_shift: (Expr::Binary(op, _, left, right)) =>
        IsShiftOp(op) || ExprUsesShift(left) || ExprUsesShift(right);
    #[k::equation(owise)]
    other_expr_no_shift: (_) => false;
}

#[k::function(partial)]
fn LowerBody(
    body: Term<TypedBody>,
    result: Term<CheckedResult>,
    count: Term<Int>,
    checked: Term<Bool>,
    locals: Term<List<PrimitiveType>>,
) -> Term<CoreInstructions>;

k::equations! {
    for LowerBody;
    i64_tail: (Body::Tail(value), Integer::I64(), count, checked, locals) =>
        LowerValue(value, count, checked, locals, Instructions::Sequence([]));
    i64_return: (Body::Return(value), Integer::I64(), count, checked, locals) =>
        LowerValue(value, count, checked, locals, Instructions::Sequence([MvpInstr::Return()]));
    unit_tail: (Body::Tail(Expr::Unit()), ResultType::Unit(), _, _, _) =>
        Instructions::Sequence([]);
    unit_return: (Body::Return(Expr::Unit()), ResultType::Unit(), _, _, _) =>
        Instructions::Sequence([MvpInstr::Return()]);
    binding: (Body::Let(_, slot, _, _, value, next), result, count, checked, locals) =>
        LowerValue(value, count, checked, locals,
            Prepend(MvpInstr::LocalSet(token::from_string::<NatLit>(string::from_int(count + slot))),
                LowerBody(next, result, count, checked, locals)));
    discard_scalar: (Body::Discard(value, next), result, count, checked, locals) =>
        LowerValue(value, count, checked, locals, Prepend(MvpInstr::Drop(), LowerBody(next, result, count, checked, locals)));
    conditional: (Body::If(condition, yes, no), result, count, checked, locals) =>
        LowerCondition(condition, Conditional(result, LowerBody(yes, result, count, checked, locals),
            LowerBody(no, result, count, checked, locals)));
    #[k::equation(owise)]
    unsupported_body: (_, _, _, _, _) => Instructions::Unsupported("unsupported-core-body");
}

#[k::function(partial)]
fn LowerCondition(
    condition: Term<TypedExpression>,
    branch: Term<CoreInstructions>,
) -> Term<CoreInstructions>;

k::equations! {
    for LowerCondition;
    false_condition: (Expr::Boolean(false), branch) => Prepend(MvpInstr::I32Const(token::from_string::<NatLit>("0")), branch);
    true_condition: (Expr::Boolean(true), branch) => Prepend(MvpInstr::I32Const(token::from_string::<NatLit>("1")), branch);
    #[k::equation(owise)]
    unsupported_condition: (_, _) => Instructions::Unsupported("unsupported-core-condition");
}

#[k::function(partial)]
fn Conditional(
    result: Term<CheckedResult>,
    yes: Term<CoreInstructions>,
    no: Term<CoreInstructions>,
) -> Term<CoreInstructions>;

k::equations! {
    for Conditional;
    value_branch: (Integer::I64(), Instructions::Sequence(yes), Instructions::Sequence(no)) =>
        Instructions::Sequence([FoldedSyntax::IfPrefix(ResultDeclSyntax::Result(NumTypeSyntax::I64()),
            FoldedIfTailSyntax::ThenElse(ThenBranch(yes), ElseBranch(no)))]);
    unit_branch: (ResultType::Unit(), Instructions::Sequence(yes), Instructions::Sequence(no)) =>
        Instructions::Sequence([FoldedSyntax::If(FoldedIfTailSyntax::ThenElse(ThenBranch(yes), ElseBranch(no)))]);
    unsupported_then: (_, refusal @ Instructions::Unsupported(_), _) => refusal;
    unsupported_else: (_, Instructions::Sequence(_), refusal @ Instructions::Unsupported(_)) => refusal;
}

#[k::function(partial)]
fn ThenBranch(items: Term<List<Instr>>) -> Term<FoldedThen>;

k::equations! {
    for ThenBranch;
    empty_then: ([]) => FoldedThenSyntax::Empty();
    #[k::requires(list::size(items) > 0)]
    nonempty_then: (items) => FoldedThenSyntax::Body(InstrSequence(items));
}

#[k::function(partial)]
fn ElseBranch(items: Term<List<Instr>>) -> Term<FoldedElse>;

k::equations! {
    for ElseBranch;
    empty_else: ([]) => FoldedElseSyntax::Empty();
    #[k::requires(list::size(items) > 0)]
    nonempty_else: (items) => FoldedElseSyntax::Body(InstrSequence(items));
}

#[k::function(partial)]
fn LowerValue(
    value: Term<TypedExpression>,
    count: Term<Int>,
    checked: Term<Bool>,
    locals: Term<List<PrimitiveType>>,
    rest: Term<CoreInstructions>,
) -> Term<CoreInstructions>;

k::equations! {
    for LowerValue;
    #[k::requires(slot >= 0 && slot < count)]
    argument: (Expr::Argument(slot, Integer::I64()), count, _, _, rest) =>
        Prepend(MvpInstr::LocalGet(token::from_string::<NatLit>(string::from_int(slot))), rest);
    #[k::requires(slot >= 0 && slot < list::size(locals))]
    local: (Expr::Local(slot, ty), count, _, locals, rest) =>
        LowerLocalRead(list::get(locals, slot), ty, count + slot, rest);
    #[k::requires(value >= 0)]
    positive_i64: (Expr::Integer(value, Integer::I64()), _, _, _, rest) =>
        Prepend(MvpInstr::I64Const(token::from_string::<NatLit>(string::from_int(value))), rest);
    #[k::requires(value < 0)]
    negative_i64: (Expr::Integer(value, Integer::I64()), _, _, _, rest) =>
        Prepend(MvpInstr::I64Const(token::from_string::<SignedIntLit>(string::from_int(value))), rest);
    #[k::requires(value >= 0 && value < NarrowLocalLimit(ty))]
    narrow_integer: (Expr::Integer(value, ty), _, _, _, rest) =>
        Prepend(MvpInstr::I32Const(token::from_string::<NatLit>(string::from_int(value))), rest);
    i64_add: (Expr::Binary(Operation::Add(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(AddInstruction(checked), rest)));
    i64_bit_and: (Expr::Binary(Operation::BitAnd(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(MvpInstr::I64And(), rest)));
    i64_bit_xor: (Expr::Binary(Operation::BitXor(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(MvpInstr::I64Xor(), rest)));
    i64_bit_or: (Expr::Binary(Operation::BitOr(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(MvpInstr::I64Or(), rest)));
    i64_shift_left: (Expr::Binary(Operation::ShiftLeft(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(ShiftLeftInstruction(checked), rest)));
    i64_shift_right: (Expr::Binary(Operation::ShiftRight(), Integer::I64(), left, right), count, checked, locals, rest) =>
        LowerValue(left, count, checked, locals,
            LowerValue(right, count, checked, locals, Prepend(ShiftRightInstruction(checked), rest)));
    #[k::equation(owise)]
    unsupported_expression: (_, _, _, _, _) => Instructions::Unsupported("unsupported-core-expression");
}

#[k::function(partial)]
fn LowerLocalRead(
    declared: Term<PrimitiveType>,
    expected: Term<PrimitiveType>,
    index: Term<Int>,
    rest: Term<CoreInstructions>,
) -> Term<CoreInstructions>;

k::equations! {
    for LowerLocalRead;
    #[k::requires(kequal::eq(declared, expected))]
    declared_local: (declared, expected, index, rest) =>
        Prepend(MvpInstr::LocalGet(token::from_string::<NatLit>(string::from_int(index))), rest);
    #[k::equation(owise)]
    mismatched_local: (_, _, _, _) => Instructions::Unsupported("unsupported-core-local-type");
}

#[k::function(partial)]
fn Prepend(instruction: Term<Instr>, rest: Term<CoreInstructions>) -> Term<CoreInstructions>;

k::equations! {
    for Prepend;
    prepend_instruction: (instruction, Instructions::Sequence(items)) =>
        Instructions::Sequence(list::concat([instruction], items));
    propagate_refusal: (_, refusal @ Instructions::Unsupported(_)) => refusal;
}

#[k::function(partial)]
fn AddInstruction(checked: Term<Bool>) -> Term<Instr>;

k::equations! {
    for AddInstruction;
    wrapping_add: (false) => MvpInstr::I64Add();
    invoke_checked_add: (true) => MvpInstr::Call(token::from_string::<NatLit>("0"));
}

#[k::function(partial)]
fn ShiftLeftInstruction(checked: Term<Bool>) -> Term<Instr>;

k::equations! {
    for ShiftLeftInstruction;
    wrapping_shl: (false) => MvpInstr::I64Shl();
    invoke_checked_shl: (true) => MvpInstr::Call(token::from_string::<NatLit>("2"));
}

#[k::function(partial)]
fn ShiftRightInstruction(checked: Term<Bool>) -> Term<Instr>;

k::equations! {
    for ShiftRightInstruction;
    wrapping_shr: (false) => MvpInstr::I64ShrS();
    invoke_checked_shr: (true) => MvpInstr::Call(token::from_string::<NatLit>("3"));
}

#[k::function(partial)]
fn InstrSequence(items: Term<List<Instr>>) -> Term<Instrs>;

k::equations! {
    for InstrSequence;
    last_instruction: ([instruction]) => instruction;
    #[k::requires(list::size(rest) > 0)]
    next_instruction: ([instruction, rest @ ..]) => InstrsSeq::Cons(instruction, InstrSequence(rest));
}

#[k::function(partial)]
fn ParameterTypes(count: Term<Int>) -> Term<ValTypes>;

k::equations! {
    for ParameterTypes;
    last_i64: (1) => NumTypeSyntax::I64();
    #[k::requires(count > 1)]
    another_i64: (count) => ValTypesSeq::Cons(NumTypeSyntax::I64(), ParameterTypes(count - 1));
}

#[k::function(partial)]
fn Signature(count: Term<Int>) -> Term<TypeUse>;

k::equations! {
    for Signature;
    no_parameters: (0) => ResultDeclSyntax::Result(NumTypeSyntax::I64());
    #[k::requires(count > 0)]
    has_parameters: (count) => ParamsResultsSyntax::Both(
        ParamDeclSyntax::Anon(ParameterTypes(count)), ResultDeclSyntax::Result(NumTypeSyntax::I64()));
}

#[k::function(partial)]
fn Assemble(
    name: Term<string::String>,
    result: Term<CheckedResult>,
    count: Term<Int>,
    checked: Term<Bool>,
    has_shifts: Term<Bool>,
    locals: Term<List<PrimitiveType>>,
    body: Term<CoreInstructions>,
) -> Term<CoreArtifact>;

k::equations! {
    for Assemble;
    assemble_script: (name, result, count, checked, has_shifts, locals, Instructions::Sequence(items)) =>
        Artifact::Emitted(CoreModule(checked, has_shifts, MvpModuleField::Func(FuncInnerSyntax::ExportsSpec(
            InlineExportSyntax::Export(token::from_string::<WasmString>(string::concat(string::chr(34), string::concat(name, string::chr(34))))),
            FunctionSpec(result, count, FunctionBody(locals, items))))));
    refuse_script: (_, _, _, _, _, _, Instructions::Unsupported(reason)) => Artifact::Refused(reason);
}

#[k::function(partial)]
fn FunctionSpec(
    result: Term<CheckedResult>,
    count: Term<Int>,
    body: Term<FuncBody>,
) -> Term<FuncSpec>;

k::equations! {
    for FunctionSpec;
    i64_signature: (Integer::I64(), count, body) =>
        FuncContentSyntax::TypedBody(Signature(count), body);
    #[k::requires(count > 0)]
    unit_signature: (ResultType::Unit(), count, body) =>
        FuncContentSyntax::TypedBody(ParamDeclSyntax::Anon(ParameterTypes(count)), body);
    no_signature: (ResultType::Unit(), 0, body) => body;
}

#[k::function(partial)]
fn FunctionBody(locals: Term<List<PrimitiveType>>, items: Term<List<Instr>>) -> Term<FuncBody>;

k::equations! {
    for FunctionBody;
    no_local_declarations: ([], items) => VoidInstructions(items);
    #[k::requires(list::size(locals) > 0)]
    declare_locals: (locals, items) =>
        FuncBodySyntax::LocalsBody(LocalDeclSyntax::Anon(LocalTypes(locals)), VoidInstructions(items));
}

#[k::function(partial)]
fn LocalTypes(locals: Term<List<PrimitiveType>>) -> Term<ValTypes>;

k::equations! {
    for LocalTypes;
    last_local: ([ty]) => LocalCarrier(ty);
    #[k::requires(list::size(rest) > 0)]
    next_local: ([ty, rest @ ..]) => ValTypesSeq::Cons(LocalCarrier(ty), LocalTypes(rest));
}

#[k::function(partial)]
fn LocalCarrier(ty: Term<PrimitiveType>) -> Term<ValType>;

k::equations! {
    for LocalCarrier;
    local_i64: (Integer::I64()) => NumTypeSyntax::I64();
    #[k::requires(NarrowLocalLimit(ty) > 0)]
    narrow_i32: (ty) => NumTypeSyntax::I32();
}

#[k::function(partial)]
fn VoidInstructions(items: Term<List<Instr>>) -> Term<Instrs>;

k::equations! {
    for VoidInstructions;
    empty_void_body: ([]) => MvpInstr::Nop();
    #[k::requires(list::size(items) > 0)]
    nonempty_void_body: (items) => InstrSequence(items);
}

#[k::function(partial)]
fn CoreModule(
    checked: Term<Bool>,
    has_shifts: Term<Bool>,
    script: Term<wasm_krs::core::ModuleField>,
) -> Term<Module>;

k::equations! {
    for CoreModule;
    wrap_module: (false, _, script) => MvpModule::Text(script);
    checked_module: (true, false, script) => MvpModule::Text(ModuleFieldsSeq::Cons(CheckedAdd(), script));
    checked_shift_module: (true, true, script) => MvpModule::Text(
        ModuleFieldsSeq::Cons(
            CheckedAdd(),
            ModuleFieldsSeq::Cons(
                script,
                ModuleFieldsSeq::Cons(CheckedShl(), CheckedShrS()),
            ),
        ),
    );
}

#[k::function(partial)]
fn CheckedShl() -> Term<wasm_krs::core::ModuleField> {
    // Reject negative shift counts and counts >= 64 via unsigned comparison.
    MvpModuleField::Func(FuncContentSyntax::TypedBody(
        Signature(2),
        InstrSequence([
            MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
            MvpInstr::I64Const(token::from_string::<NatLit>("64")),
            MvpInstr::I64GeU(),
            MvpBlockInstr::If(IfTailSyntax::Body(
                MvpInstr::Unreachable(),
                BlockEndSyntax::End(),
            )),
            MvpInstr::LocalGet(token::from_string::<NatLit>("0")),
            MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
            MvpInstr::I64Shl(),
        ]),
    ))
}

#[k::function(partial)]
fn CheckedShrS() -> Term<wasm_krs::core::ModuleField> {
    // Reject negative shift counts and counts >= 64 via unsigned comparison.
    MvpModuleField::Func(FuncContentSyntax::TypedBody(
        Signature(2),
        InstrSequence([
            MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
            MvpInstr::I64Const(token::from_string::<NatLit>("64")),
            MvpInstr::I64GeU(),
            MvpBlockInstr::If(IfTailSyntax::Body(
                MvpInstr::Unreachable(),
                BlockEndSyntax::End(),
            )),
            MvpInstr::LocalGet(token::from_string::<NatLit>("0")),
            MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
            MvpInstr::I64ShrS(),
        ]),
    ))
}

#[k::function(partial)]
fn CheckedAdd() -> Term<wasm_krs::core::ModuleField> {
    // The sum stays on the operand stack. Overflow means the result sign
    // differs from both operand signs.
    MvpModuleField::Func(FuncContentSyntax::TypedBody(
        Signature(2),
        FuncBodySyntax::LocalsBody(
            LocalDeclSyntax::Anon(NumTypeSyntax::I64()),
            InstrSequence([
                MvpInstr::LocalGet(token::from_string::<NatLit>("0")),
                MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
                MvpInstr::I64Add(),
                MvpInstr::LocalTee(token::from_string::<NatLit>("2")),
                MvpInstr::LocalGet(token::from_string::<NatLit>("0")),
                MvpInstr::LocalGet(token::from_string::<NatLit>("2")),
                MvpInstr::I64Xor(),
                MvpInstr::LocalGet(token::from_string::<NatLit>("1")),
                MvpInstr::LocalGet(token::from_string::<NatLit>("2")),
                MvpInstr::I64Xor(),
                MvpInstr::I64And(),
                MvpInstr::I64Const(token::from_string::<NatLit>("0")),
                MvpInstr::I64LtS(),
                MvpBlockInstr::If(IfTailSyntax::Body(
                    MvpInstr::Unreachable(),
                    BlockEndSyntax::End(),
                )),
            ]),
        ),
    ))
}
