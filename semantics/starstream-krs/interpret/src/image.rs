//! Resolved declarations, instructions, and typed operands.

use crate::integer::IntegerOperator;
use crate::value::ZeroValue;
use k::builtin::{Bool, Int, List, Map, Set, kequal, map, set, string};
use starstream_typed_ast::aggregate::TypedVariantBinding;
use starstream_typed_ast::call::{CallTarget, DeclId, DeclKind, DeclarationId, DeclarationKind};
use starstream_typed_ast::effect::{CaptureSource, EffectIdentity};
use starstream_typed_ast::host::HostFunction;
use starstream_typed_ast::token::TokenOperation;
use starstream_typed_ast::{TypedOperator, TypedParameter};
pub use starstream_syntax::{Integer, IntegerType, PrimitiveType, Type};
pub use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};

k::sorts! {
    Program;
    StorageFields;
    Entrypoints;
    LinkedDeclaration;
    Capabilities;
    Code;
    Operand;
    Operands;
    OperandApplication;
    HandlerCode;
    VariantBranch;
    Evaluation;
    RuntimeValue: k::KResult;
    impl RuntimeValue for Bool, Int;
}

#[k::constructors(sort = Program, result = k::KResult)]
pub enum Image {
    #[k::syntax("#linkedImage({callables}, {exports}, {selected})")]
    Linked {
        callables: Map<DeclarationId, LinkedDeclaration>,
        exports: Map<string::String, DeclarationId>,
        selected: Program,
    },
    #[k::syntax("functions({scripts}, {helpers}, {rest})")]
    Functions {
        scripts: Entrypoints,
        helpers: Entrypoints,
        rest: Program,
    },
    #[k::syntax("resourceType({name}, {fields}, {constructors}, {methods}, {rest})")]
    Resource {
        name: string::String,
        fields: StorageFields,
        constructors: Entrypoints,
        methods: Entrypoints,
        rest: Program,
    },
    #[k::syntax("endImage")]
    End(),
}

#[k::constructors(sort = LinkedDeclaration, result = k::KResult, internal)]
pub enum LinkedEntry {
    #[k::syntax("#linkedCode({parameters}, {body})")]
    Code { parameters: List<TypedParameter>, body: Code },
    #[k::syntax("#linkedResource({fields}, {constructors})")]
    Resource { fields: StorageFields, constructors: Entrypoints },
    #[k::syntax("#linkedMember({resource}, {name}, {parameters}, {result}, {body})")]
    Member {
        resource: DeclarationId,
        name: string::String,
        parameters: List<TypedParameter>,
        result: ValueType,
        body: Code,
    },
    #[k::syntax("#linkedToken({fields}, {callbacks})")]
    Token { fields: StorageFields, callbacks: Map<TokenOperation, LinkedDeclaration> },
    #[k::syntax("#linkedTokenMember({token}, {parameters}, {body})")]
    TokenMember { token: DeclarationId, parameters: List<TypedParameter>, body: Code },
}

#[k::constructors(sort = StorageFields, result = k::KResult)]
pub enum Storage {
    #[k::syntax("fieldI64({name}, {rest})")]
    Field {
        name: string::String,
        rest: StorageFields,
    },
    #[k::syntax("typedField({name}, {ty}, {rest})")]
    TypedField { name: string::String, ty: ValueType, rest: StorageFields },
    #[k::syntax("noFields")]
    End(),
}

#[k::constructors(sort = Entrypoints, result = k::KResult)]
pub enum Entries {
    #[k::syntax("entry({name}, {body}, {rest})")]
    Entry {
        name: string::String,
        body: Code,
        rest: Entrypoints,
    },
    #[k::syntax("#memberEntry({name}, {parameters}, {result}, {body}, {rest})")]
    Member {
        name: string::String,
        parameters: List<TypedParameter>,
        result: ValueType,
        body: Code,
        rest: Entrypoints,
    },
    #[k::syntax("endEntries")]
    End(),
}

#[k::constructors(sort = Capabilities, result = k::KResult)]
pub enum Capability {
    #[k::syntax("method({name}, {rest})")]
    Method {
        name: string::String,
        rest: Capabilities,
    },
    #[k::syntax("noMethods")]
    End(),
}

#[k::constructors(sort = Code, result = k::KResult)]
pub enum Instruction {
    #[k::syntax("storeI64({field}, {value}, {next})")]
    Store {
        field: string::String,
        value: Operand,
        next: Code,
    },
    #[k::syntax("suspend({point}, {methods}, {next})")]
    Suspend {
        point: Int,
        methods: Capabilities,
        next: Code,
    },
    #[k::syntax("resume")]
    Resume(),
    #[k::syntax("returnValue({ty}, {value})")]
    Return { ty: ValueType, value: Operand },
    #[k::syntax("discard({value}, {next})")]
    Discard { value: Operand, next: Code },
    #[k::syntax("setLocal({slot}, {value}, {next})")]
    SetLocal {
        slot: Int,
        value: Operand,
        next: Code,
    },
    #[k::syntax("#setCapturedPlace({slot}, {value}, {next})")]
    SetCapture { slot: Int, value: Operand, next: Code },
    #[k::syntax("branch({condition}, {yes}, {no})")]
    Branch {
        condition: Operand,
        yes: Code,
        no: Code,
    },
    #[k::syntax("#matchVariant({subject}, {arms})")]
    MatchVariant { subject: Operand, arms: List<VariantBranch> },
    #[k::syntax("#whileInstruction({condition}, {body}, {next})")]
    While { condition: Operand, body: Code, next: Code },
    #[k::syntax("#whileWithPreparedTest({test}, {slot}, {body}, {next})")]
    WhilePrepared { test: Code, slot: Int, body: Code, next: Code },
    #[k::syntax("#checkPreparedWhile")]
    CheckPreparedWhile(),
    #[k::syntax("#repeatWhile")]
    RepeatWhile(),
    #[k::syntax("#tryInstruction({subject}, {handlers}, {next})")]
    Try { subject: Code, handlers: List<HandlerCode>, next: Code },
    #[k::syntax("#finishTryInstruction")]
    FinishTry(),
    #[k::syntax("callFunction({name}, {arguments}, {slot}, {next})")]
    Call {
        name: string::String,
        arguments: Operands,
        slot: Int,
        next: Code,
    },
    #[k::syntax("callHost({function}, {arguments}, {result}, {slot}, {next})")]
    HostCall {
        function: HostFunction,
        arguments: Operands,
        result: ValueType,
        slot: Int,
        next: Code,
    },
    #[k::syntax("returnUnit")]
    ReturnUnit(),
    #[k::syntax("retire")]
    Retire(),
}

#[k::constructors(sort = HandlerCode, result = k::KResult, internal)]
pub enum CompiledHandler {
    #[k::syntax("#compiledCapturingHandler({effect}, {parameters}, {result}, {captures}, {body})")]
    CapturingClause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
        captures: List<CaptureSource>,
        body: Code,
    },
    #[k::syntax("#handlerCode({effect}, {parameters}, {result}, {body})")]
    Clause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
        body: Code,
    },
}

#[k::constructors(sort = VariantBranch, result = k::KResult, internal)]
pub enum CompiledVariant {
    #[k::syntax("#variantBranch({index}, {bindings}, {body})")]
    Case { index: Int, bindings: List<TypedVariantBinding>, body: Code },
    #[k::syntax("#variantDefaultBranch({body})")]
    Default { body: Code },
}

#[k::constructors(sort = RuntimeValue, result = k::KResult)]
pub enum ValueData {
    #[k::syntax("unitValue")]
    Unit(),
    #[k::syntax("tupleValue({members})")]
    Tuple { members: List<RuntimeValue> },
    #[k::syntax("recordValue({fields})")]
    Record { fields: List<RuntimeValue> },
    #[k::syntax("variantValue({index}, {fields})")]
    Variant { index: Int, fields: List<RuntimeValue> },
    #[k::syntax("resourceHandle({id}, {resource})")]
    Handle { id: Int, resource: DeclarationId },
    #[k::syntax("tokenHandle({id})")]
    TokenHandle { id: Int },
    /// Left in a local or argument whose handle was moved out.
    #[k::syntax("#movedHandle")]
    Moved(),
    /// The holder argument of a token hook, which may only be borrowed.
    #[k::syntax("#borrowedHandle({value})")]
    Borrowed { value: RuntimeValue },
    // Internal indirection used only in activation locals and hidden handler arguments.
    #[k::syntax("#livePlaceReference({id})")]
    PlaceReference { id: Int },
}

#[k::constructors(sort = Operand, result = k::KResult)]
pub enum Expression {
    #[k::syntax("constant({value})")]
    Constant { value: RuntimeValue },
    #[k::syntax("loadI64({field})")]
    Load { field: string::String },
    #[k::syntax("argument({index})")]
    Argument { index: Int },
    #[k::syntax("local({slot})")]
    Local { slot: Int },
    #[k::syntax("#moveArgument({index})")]
    MoveArgument { index: Int },
    #[k::syntax("#moveLocal({slot})")]
    MoveLocal { slot: Int },
    #[k::syntax("#moveArgumentPath({index}, {path})")]
    MoveArgumentPath { index: Int, path: List<Int> },
    #[k::syntax("#moveLocalPath({slot}, {path})")]
    MoveLocalPath { slot: Int, path: List<Int> },
    #[k::syntax("tupleOperand({members})")]
    Tuple { members: Operands },
    #[k::syntax("tupleElement({tuple}, {index})")]
    Element { tuple: Operand, index: Int },
    #[k::syntax("equalValues({lhs}, {rhs})")]
    Equal { lhs: Operand, rhs: Operand },
    #[k::syntax("#booleanOrder({operator}, {lhs}, {rhs})")]
    BooleanOrder { operator: TypedOperator, lhs: Operand, rhs: Operand },
    #[k::syntax("integerOp({operator}, {width}, {lhs}, {rhs})")]
    IntegerOp {
        operator: IntegerOperator,
        width: IntegerType,
        lhs: Operand,
        rhs: Operand,
    },
    #[k::syntax("#chooseOperand({condition}, {yes}, {no})")]
    Choose { condition: Operand, yes: Operand, no: Operand },
    #[k::syntax("#applyOperand({operation}, {arguments})")]
    Apply { operation: OperandApplication, arguments: Operands },
    #[k::syntax("#errorOperand")]
    Error(),
}

#[k::constructors(sort = OperandApplication, result = k::KResult, internal)]
pub enum Application {
    #[k::syntax("#applyCall({target}, {result})")]
    Call { target: CallTarget, result: ValueType },
    #[k::syntax("#applyAbiProbe({methods})")]
    HasAbi { methods: List<string::String> },
    #[k::syntax("#applyEmit({event})")]
    Emit { event: DeclarationId },
    #[k::syntax("#applyRaise({effect}, {result})")]
    Raise { effect: EffectIdentity, result: ValueType },
    #[k::syntax("#applyTuple")]
    Tuple(),
    #[k::syntax("#applyRecord")]
    Record(),
    #[k::syntax("#applyRecordField({index})")]
    RecordField { index: Int },
    #[k::syntax("#applyVariant({index})")]
    Variant { index: Int },
}

#[k::constructors(sort = Operands, result = k::KResult)]
pub enum Arguments {
    #[k::syntax("arg({operand}, {rest})")]
    Next { operand: Operand, rest: Operands },
    #[k::syntax("noArgs")]
    End(),
}

#[k::constructors(sort = Evaluation, result = k::KResult, internal)]
pub enum EvaluatedValue {
    #[k::syntax("#value({value})")]
    Value { value: RuntimeValue },
    #[k::syntax("#integerTrap")]
    Trap(),
}

#[k::function(partial, internal)]
pub fn Function(image: k::Term<Program>, name: k::Term<string::String>) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn LinkedCallable(image: k::Term<Program>, id: k::Term<DeclarationId>) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn LookupDeclaration(image: k::Term<Program>, id: k::Term<DeclarationId>) -> k::Term<LinkedDeclaration>;

#[k::function(total, internal)]
pub fn HasDeclaration(image: k::Term<Program>, id: k::Term<DeclarationId>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn HasExport(image: k::Term<Program>, name: k::Term<string::String>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ExportDeclaration(image: k::Term<Program>, name: k::Term<string::String>) -> k::Term<DeclarationId>;

#[k::function(partial, internal)]
pub fn EntryCode(entry: k::Term<LinkedDeclaration>) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn Script(image: k::Term<Program>, name: k::Term<string::String>) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn Constructor(
    image: k::Term<Program>,
    resource: k::Term<string::String>,
    name: k::Term<string::String>,
) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn InitialStorage(
    image: k::Term<Program>,
    resource: k::Term<string::String>,
) -> k::Term<Map<string::String, Int>>;

#[k::function(partial, internal)]
pub fn ZeroStorage(fields: k::Term<StorageFields>) -> k::Term<Map<string::String, RuntimeValue>>;

#[k::function(partial, internal)]
pub fn ZeroLegacyStorage(fields: k::Term<StorageFields>) -> k::Term<Map<string::String, Int>>;

#[k::function(partial, internal)]
pub fn Method(
    image: k::Term<Program>,
    resource: k::Term<string::String>,
    name: k::Term<string::String>,
) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn Entry(entries: k::Term<Entrypoints>, name: k::Term<string::String>) -> k::Term<Code>;

#[k::function(total, internal)]
pub fn HasMethod(
    capabilities: k::Term<Capabilities>,
    name: k::Term<string::String>,
) -> k::Term<Bool>;

k::equations! {
    for Function;
    selected_function: (Image::Linked(_, _, selected), name) => Function(selected, name);
    #[k::requires(HasEntry(helpers, name))]
    global_helpers: (Image::Functions(_, helpers, _), name) => Entry(helpers, name);
    #[k::requires(!HasEntry(helpers, name))]
    callable_script: (Image::Functions(scripts, helpers, _), name) => Entry(scripts, name);
    skip_resource: (Image::Resource(_, _, _, _, rest), name) => Function(rest, name);
}

k::equations! {
    for LinkedCallable;
    read_callable: (image, id) => EntryCode(LookupDeclaration(image, id));
}

k::equations! {
    for LookupDeclaration;
    lookup_declaration: (Image::Linked(callables, _, _), id) => map::get(callables, id);
}

k::equations! {
    for HasDeclaration;
    linked_membership: (Image::Linked(callables, _, _), id) => map::in_keys(id, callables);
    #[k::equation(owise)]
    no_linkage: (_, _) => false;
}

#[k::function(total, internal)]
pub fn HasHostMember(
    image: k::Term<Program>, owned: k::Term<Set<string::String>>,
    target: k::Term<DeclarationId>, kind: k::Term<DeclarationKind>,
) -> k::Term<Bool>;

#[k::function(total)]
fn IsHostMember(entry: k::Term<LinkedDeclaration>, kind: k::Term<DeclarationKind>) -> k::Term<Bool>;

k::equations! {
    for HasHostMember;
    #[k::requires(set::contains(module, owned) && kequal::eq(kind, required) && map::in_keys(target, callables))]
    #[k::requires(k::is!(LinkedDeclaration, map::get(callables, target)))]
    owned_member: (Image::Linked(callables, _, _), owned, target @ DeclId::Declared(module, kind, _), required) =>
        IsHostMember(map::get(callables, target), required);
    #[k::equation(owise)]
    no_host_member: (_, _, _, _) => false;
}

k::equations! {
    for IsHostMember;
    host_resource_constructor: (LinkedEntry::Member(_, _, _, _, _), DeclKind::Constructor()) => true;
    host_resource_method: (LinkedEntry::Member(_, _, _, _, _), DeclKind::Method()) => true;
    host_token_mint: (LinkedEntry::TokenMember(_, _, _), DeclKind::TokenMint()) => true;
    #[k::equation(owise)]
    other_declaration: (_, _) => false;
}

k::equations! {
    for HasExport;
    linked_export_membership: (Image::Linked(_, exports, _), name) => map::in_keys(name, exports);
    #[k::equation(owise)]
    no_linked_exports: (_, _) => false;
}

k::equations! {
    for ExportDeclaration;
    resolve_export_name: (Image::Linked(_, exports, _), name) => map::get(exports, name);
}

k::equations! {
    for EntryCode;
    callable_code: (LinkedEntry::Code(_, code)) => code;
}

k::equations! {
    for Script;
    selected_script: (Image::Linked(_, _, selected), name) => Script(selected, name);
    exported_scripts: (Image::Functions(entries, _, _), name) => Entry(entries, name);
    skip_resource_for_script: (Image::Resource(_, _, _, _, rest), name) => Script(rest, name);
}

k::equations! {
    for Constructor;
    use Image::Resource;
    selected_constructor: (Image::Linked(_, _, image), resource, name) => Constructor(image, resource, name);
    skip_functions_for_constructor: (Image::Functions(_, _, rest), selected, name) => Constructor(rest, selected, name);
    #[k::requires(string::eq(resource, selected))]
    resource_constructor: (Resource(resource, _, entries, _, _), selected, name) =>
        Entry(entries, name);
    #[k::requires(string::ne(resource, selected))]
    other_resource_constructor: (Resource(resource, _, _, _, rest), selected, name) =>
        Constructor(rest, selected, name);
}

k::equations! {
    for InitialStorage;
    use Image::Resource;
    selected_storage: (Image::Linked(_, _, image), resource) => InitialStorage(image, resource);
    skip_functions_for_initialstorage: (Image::Functions(_, _, rest), selected) => InitialStorage(rest, selected);
    #[k::requires(string::eq(resource, selected))]
    storage_for_type: (Resource(resource, fields, _, _, _), selected) => ZeroLegacyStorage(fields);
    #[k::requires(string::ne(resource, selected))]
    other_type_storage: (Resource(resource, _, _, _, rest), selected) =>
        InitialStorage(rest, selected);
}

k::equations! {
    for ZeroStorage;
    use Storage::*;
    zero_field: (Field(name, rest)) => map::update(ZeroStorage(rest), name, 0);
    zero_typed_field: (TypedField(name, ty, rest)) => map::update(ZeroStorage(rest), name, ZeroValue(ty));
    no_fields: (End()) => map::empty();
}

k::equations! {
    for ZeroLegacyStorage;
    zero_legacy_field: (Storage::Field(name, rest)) => map::update(ZeroLegacyStorage(rest), name, 0);
    no_legacy_fields: (Storage::End()) => map::empty();
}

k::equations! {
    for Method;
    use Image::Resource;
    selected_method: (Image::Linked(_, _, image), resource, name) => Method(image, resource, name);
    skip_functions_for_method: (Image::Functions(_, _, rest), selected, name) => Method(rest, selected, name);
    #[k::requires(string::eq(resource, selected))]
    resource_method: (Resource(resource, _, _, entries, _), selected, name) =>
        Entry(entries, name);
    #[k::requires(string::ne(resource, selected))]
    other_resource_method: (Resource(resource, _, _, _, rest), selected, name) =>
        Method(rest, selected, name);
}

k::equations! {
    for Entry;
    #[k::requires(string::eq(candidate, name))]
    named_entry: (Entries::Entry(candidate, body, _), name) => body;
    #[k::requires(string::ne(candidate, name))]
    other_entry: (Entries::Entry(candidate, _, rest), name) => Entry(rest, name);
    #[k::requires(string::eq(candidate, name))]
    named_member: (Entries::Member(candidate, _, _, body, _), name) => body;
    #[k::requires(string::ne(candidate, name))]
    other_member: (Entries::Member(candidate, _, _, _, rest), name) => Entry(rest, name);
}

k::equations! {
    for HasMethod;
    use Capability::*;
    no_methods: (End(), _) => false;
    method_membership: (Method(candidate, rest), name) =>
        string::eq(candidate, name) || HasMethod(rest, name);
}

#[k::function(total, internal)]
pub fn HasEntry(entries: k::Term<Entrypoints>, name: k::Term<string::String>) -> k::Term<Bool>;

k::equations! {
    for HasEntry;
    no_entries: (Entries::End(), _) => false;
    has_named_entry: (Entries::Entry(candidate, _, rest), name) =>
        string::eq(candidate, name) || HasEntry(rest, name);
    has_named_member: (Entries::Member(candidate, _, _, _, rest), name) =>
        string::eq(candidate, name) || HasEntry(rest, name);
}
