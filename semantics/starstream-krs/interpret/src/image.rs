//! Resolved declarations, instructions, and typed operands.

use crate::integer::IntegerOperator;
use k::builtin::{Bool, Int, List, Map, map, string};
use starstream_typed_ast::host::HostFunction;
pub use starstream_syntax::{Integer, IntegerType, PrimitiveType, Type};
pub use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};

k::sorts! {
    Program;
    StorageFields;
    Entrypoints;
    Capabilities;
    Code;
    Operand;
    Operands;
    Evaluation;
    RuntimeValue: k::KResult;
    impl RuntimeValue for Bool, Int;
}

#[k::constructors(sort = Program, result = k::KResult)]
pub enum Image {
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

#[k::constructors(sort = StorageFields, result = k::KResult)]
pub enum Storage {
    #[k::syntax("fieldI64({name}, {rest})")]
    Field {
        name: string::String,
        rest: StorageFields,
    },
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
    #[k::syntax("branch({condition}, {yes}, {no})")]
    Branch {
        condition: Operand,
        yes: Code,
        no: Code,
    },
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

#[k::constructors(sort = RuntimeValue, result = k::KResult)]
pub enum ValueData {
    #[k::syntax("unitValue")]
    Unit(),
    #[k::syntax("tupleValue({members})")]
    Tuple { members: List<RuntimeValue> },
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
    #[k::syntax("tupleOperand({members})")]
    Tuple { members: Operands },
    #[k::syntax("tupleElement({tuple}, {index})")]
    Element { tuple: Operand, index: Int },
    #[k::syntax("equalValues({lhs}, {rhs})")]
    Equal { lhs: Operand, rhs: Operand },
    #[k::syntax("integerOp({operator}, {width}, {lhs}, {rhs})")]
    IntegerOp {
        operator: IntegerOperator,
        width: IntegerType,
        lhs: Operand,
        rhs: Operand,
    },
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

#[k::function(total, internal)]
pub fn ZeroStorage(fields: k::Term<StorageFields>) -> k::Term<Map<string::String, Int>>;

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
    #[k::requires(HasEntry(helpers, name))]
    global_helpers: (Image::Functions(_, helpers, _), name) => Entry(helpers, name);
    #[k::requires(!HasEntry(helpers, name))]
    callable_script: (Image::Functions(scripts, helpers, _), name) => Entry(scripts, name);
    skip_resource: (Image::Resource(_, _, _, _, rest), name) => Function(rest, name);
}

k::equations! {
    for Script;
    exported_scripts: (Image::Functions(entries, _, _), name) => Entry(entries, name);
    skip_resource_for_script: (Image::Resource(_, _, _, _, rest), name) => Script(rest, name);
}

k::equations! {
    for Constructor;
    use Image::Resource;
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
    skip_functions_for_initialstorage: (Image::Functions(_, _, rest), selected) => InitialStorage(rest, selected);
    #[k::requires(string::eq(resource, selected))]
    storage_for_type: (Resource(resource, fields, _, _, _), selected) => ZeroStorage(fields);
    #[k::requires(string::ne(resource, selected))]
    other_type_storage: (Resource(resource, _, _, _, rest), selected) =>
        InitialStorage(rest, selected);
}

k::equations! {
    for ZeroStorage;
    use Storage::*;
    zero_field: (Field(name, rest)) => map::update(ZeroStorage(rest), name, 0);
    no_fields: (End()) => map::empty();
}

k::equations! {
    for Method;
    use Image::Resource;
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
    named_entry: (Entries::Entry(candidate, _, rest), name) =>
        string::eq(candidate, name) || HasEntry(rest, name);
}
