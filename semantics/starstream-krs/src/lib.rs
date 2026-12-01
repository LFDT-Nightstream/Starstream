//! Executable Starstream script, test, and UTXO semantics.
pub mod arithmetic;
pub mod effects;
pub mod resources;
pub mod structured;
use structured::{
    CompoundType, IsOptionTag, IsResultTag, ShapeFits, ShapeName, TypeShape, WildcardPatternToken,
};
pub mod token;
pub mod unsigned_utxo;
pub mod wasm_imports;

use k::KResult;
use k::builtin::{Bool, Bytes, Id, Int, KSequence, List, Map, bool, bytes, list, map, string};

k::sorts! {
    Program: RuntimeScriptDeclarations;
    RuntimeScriptDeclarations;
    Imported;
    NamedTests;
    EventDefinition;
    EventSignature;
    AbiImplementations;
    AbiImplementation: AbiImplementations;
    AbiImplementationMethod;
    ConstructorMembers;
    PlainConstructor: ConstructorMembers;
    CallArguments;
    ScriptName;
    LocalAnnotation;
    ReturnType: LocalAnnotation;
    Parameter;
    Parameters;
    RecordFields;
    VariantCase;
    VariantPatternType;
    VariantCases;
    Block;
    Statement: Block;
    MainBody;
    Assignment: Statement + MainBody;
    StorageFields;
    Constructors;
    Constructor: Constructors;
    Caller;
    Execution;
    EffectMembers;
    EffectDefinition;
    EffectHandlers;
    EffectHandler;
    EffectHandlerBody;
    EffectFrame;
    EffectInput;

    #[k::bracket("(", ")")]
    Expr: Block;
    impl Expr for RadixToken;
    impl Expr for WildcardPatternToken;
    IfExpr: Expr;
    Value: Expr + KResult;
    impl Value for Bool;
    impl Value for Int;
}

#[k::token(regex = r"#![^\r\n]*")]
pub struct Shebang(pub String);

#[k::token(regex = r"-?0(x[0-9a-fA-F]+|o[0-7]+|b[01]+)")]
pub struct RadixToken(pub String);

#[k::constructors(sort = ScriptName, result = KResult)]
#[k::precedence((Main, Named))]
pub enum Name {
    #[k::syntax("main")]
    Main(),
    #[k::syntax("{name}")]
    Named { name: Id },
}

#[k::constructors(sort = ReturnType, result = KResult)]
#[k::precedence((Boolean, Signed8, Signed16, Signed32, Signed64, Unsigned8, Unsigned16, Unsigned32, Unsigned64))]
pub enum ScriptReturn {
    #[k::syntax("bool")]
    Boolean(),
    #[k::syntax("i8")]
    Signed8(),
    #[k::syntax("i16")]
    Signed16(),
    #[k::syntax("i32")]
    Signed32(),
    #[k::syntax("i64")]
    Signed64(),
    #[k::syntax("u8")]
    Unsigned8(),
    #[k::syntax("u16")]
    Unsigned16(),
    #[k::syntax("u32")]
    Unsigned32(),
    #[k::syntax("u64")]
    Unsigned64(),
}

#[k::constructors(sort = Program, result = KResult)]
#[k::precedence((Header, Contract, Import, CardanoBlockHeightImport, RecordOnly, RecordPrefix, VariantOnly, VariantPrefix, UnitScriptPrefix, EmptyUnitFunctionPrefix, Script, TestedScript, NamedTestedScript, NamedTestedUnitScript, TestsOnly, AnonymousTestOnly, EffectAbi, TerminalAbiYieldUtxo, EventAbi, MethodAbi, I32MethodAbi, AbiImplementationProgram, UnitScript, EmptyScript, ScriptWithParameters, ParameterizedScriptPrefix, UnitScriptWithParameters, EmptyScriptWithParameters, UnitFunctionWithoutParameters, UnitFunctionPrefix, Function, FunctionWithoutParameters, FunctionPrefix, ParameterizedFunctionPrefix, CompoundFunctionPrefix, ParameterizedCompoundFunctionPrefix, CoroutineScript, StoredCoroutineScript, StoredUtxo, EmptyUtxo, EmptyUtxoPrefix, UtxoStorageWithEntry, PublicMethodUtxo, ConstructorOnlyUtxo, AbiResumingUtxo, TestedPublicUtxo))]
pub enum Declaration {
    #[k::syntax("{header} {entry}")]
    Header { header: Shebang, entry: Program },
    #[k::syntax("contract; {entry}")]
    Contract { entry: Program },
    #[k::syntax("import {{ {name} }} from {path}; {entry}")]
    Import {
        name: Id,
        path: string::String,
        entry: Program,
    },
    #[k::syntax("import {{ blockHeight }} from starstream:std/cardano; {entry}")]
    CardanoBlockHeightImport { entry: RuntimeScriptDeclarations },
    #[k::syntax("struct {name} {{ {fields} }}")]
    RecordOnly { name: Id, fields: RecordFields },
    #[k::syntax("struct {name} {{ {fields} }} {entry}")]
    RecordPrefix {
        name: Id,
        fields: RecordFields,
        entry: Program,
    },
    #[k::syntax("enum {name} {{ {cases} }}")]
    VariantOnly { name: Id, cases: VariantCases },
    #[k::syntax("enum {name} {{ {cases} }} {entry}")]
    VariantPrefix {
        name: Id,
        cases: VariantCases,
        entry: Program,
    },
    #[k::syntax("script fn {name}() {{ {body} }} {rest}")]
    UnitScriptPrefix {
        name: ScriptName,
        body: Block,
        rest: Program,
    },
    #[k::syntax("fn {name}({parameters}) {{ }} {rest}")]
    EmptyUnitFunctionPrefix {
        name: Id,
        parameters: Parameters,
        rest: Program,
    },
    #[k::syntax("script fn {name}() -> {returns} {{ {body} }}")]
    Script {
        name: ScriptName,
        returns: ReturnType,
        body: Block,
    },
    #[k::syntax(
        "script fn {name}() -> {returns} {{ {body} }} test {{ {test} }}",
        prefer
    )]
    TestedScript {
        name: ScriptName,
        returns: ReturnType,
        body: Block,
        test: Block,
    },
    #[k::syntax("script fn {name}() -> {returns} {{ {body} }} {tests}", prefer)]
    NamedTestedScript {
        name: ScriptName,
        returns: ReturnType,
        body: Block,
        tests: NamedTests,
    },
    #[k::syntax("script fn {name}() {{ {body} }} {tests}", prefer)]
    NamedTestedUnitScript {
        name: ScriptName,
        body: Block,
        tests: NamedTests,
    },
    #[k::syntax("{tests}")]
    TestsOnly { tests: NamedTests },
    #[k::syntax("test {{ {test} }}")]
    AnonymousTestOnly { test: Block },
    #[k::syntax("abi {abi} {{ {members} }} {entry}")]
    EffectAbi {
        abi: Id,
        members: EffectMembers,
        entry: Program,
    },
    #[k::syntax("abi {abi} {{ {event} }} {entry}")]
    EventAbi {
        abi: Id,
        event: EventDefinition,
        entry: Program,
    },
    #[k::syntax(
        "utxo {ty} {{ main fn {constructor}() {{ yield({yielded_abi}); }} impl {abi} {{ fn {method}() {{ {body} }} }} }} {entry}"
    )]
    TerminalAbiYieldUtxo {
        ty: Id,
        constructor: Id,
        yielded_abi: Id,
        abi: Id,
        method: Id,
        body: Block,
        entry: Program,
    },
    #[k::syntax("abi {abi} {{ fn {method}(); }} {entry}")]
    MethodAbi { abi: Id, method: Id, entry: Program },
    #[k::syntax("abi {abi} {{ fn {method}() -> i32; }} {entry}")]
    I32MethodAbi { abi: Id, method: Id, entry: Program },
    #[k::syntax("{implementations}")]
    AbiImplementationProgram { implementations: AbiImplementations },
    #[k::syntax("script fn {name}() {{ {body} }}")]
    UnitScript { name: ScriptName, body: Block },
    #[k::syntax("script fn {name}() {{ }}")]
    EmptyScript { name: ScriptName },
    #[k::syntax("script fn {name}({parameters}) -> {returns} {{ {body} }}")]
    ScriptWithParameters {
        name: ScriptName,
        parameters: Parameters,
        returns: ReturnType,
        body: Block,
    },
    #[k::syntax("script fn {name}({parameters}) -> {returns} {{ {body} }} {rest}")]
    ParameterizedScriptPrefix {
        name: ScriptName,
        parameters: Parameters,
        returns: ReturnType,
        body: Block,
        rest: Program,
    },
    #[k::syntax("script fn {name}({parameters}) {{ {body} }}")]
    UnitScriptWithParameters {
        name: ScriptName,
        parameters: Parameters,
        body: Block,
    },
    #[k::syntax("fn {name}() {{ {body} }}")]
    UnitFunctionWithoutParameters { name: ScriptName, body: Block },
    #[k::syntax("fn {name}() {{ {body} }} {rest}")]
    UnitFunctionPrefix {
        name: ScriptName,
        body: Block,
        rest: Program,
    },
    #[k::syntax("script fn {name}({parameters}) {{ }}")]
    EmptyScriptWithParameters {
        name: ScriptName,
        parameters: Parameters,
    },
    #[k::syntax("fn {name}({parameters}) -> {returns} {{ {body} }}")]
    Function {
        name: Id,
        parameters: Parameters,
        returns: ReturnType,
        body: Block,
    },
    #[k::syntax("fn {name}() -> {returns} {{ {body} }}")]
    FunctionWithoutParameters {
        name: Id,
        returns: ReturnType,
        body: Block,
    },
    #[k::syntax("fn {name}() -> {returns} {{ {body} }} {rest}")]
    FunctionPrefix {
        name: Id,
        returns: ReturnType,
        body: Block,
        rest: Program,
    },
    #[k::syntax("fn {name}({parameters}) -> {returns} {{ {body} }} {rest}")]
    ParameterizedFunctionPrefix {
        name: Id,
        parameters: Parameters,
        returns: ReturnType,
        body: Block,
        rest: Program,
    },
    #[k::syntax("fn {name}() -> {returns} {{ {body} }} {rest}")]
    CompoundFunctionPrefix {
        name: Id,
        returns: CompoundType,
        body: Block,
        rest: Program,
    },
    #[k::syntax("fn {name}({parameters}) -> {returns} {{ {body} }} {rest}")]
    ParameterizedCompoundFunctionPrefix {
        name: Id,
        parameters: Parameters,
        returns: CompoundType,
        body: Block,
        rest: Program,
    },
    #[k::syntax(
        "utxo {ty} {{ main fn {ctor}() {{ {body} }} pub fn {method}() {{ resume; }} }} script fn {script}() {{ let {handle} = {target}::{entry}(); {caller} }}"
    )]
    CoroutineScript {
        ty: Id,
        ctor: Id,
        body: MainBody,
        method: Id,
        script: Id,
        handle: Id,
        target: Id,
        entry: Id,
        caller: Caller,
    },
    #[k::syntax(
        "utxo {ty} {{ storage {{ {fields} }} main fn {ctor}() {{ {body} }} pub fn {method}() {{ resume; }} }} script fn {script}() {{ let {handle} = {target}::{entry}(); {caller} }}"
    )]
    StoredCoroutineScript {
        ty: Id,
        fields: StorageFields,
        ctor: Id,
        body: MainBody,
        method: Id,
        script: Id,
        handle: Id,
        target: Id,
        entry: Id,
        caller: Caller,
    },
    #[k::syntax("utxo {ty} {{ storage {{ {fields} }} {constructors} }}")]
    StoredUtxo {
        ty: Id,
        fields: StorageFields,
        constructors: Constructors,
    },
    #[k::syntax("utxo {ty} {{ }}")]
    EmptyUtxo { ty: Id },
    #[k::syntax("utxo {ty} {{ }} {entry}")]
    EmptyUtxoPrefix { ty: Id, entry: Program },
    #[k::syntax("utxo {ty} {{ {members} }}")]
    ConstructorOnlyUtxo { ty: Id, members: ConstructorMembers },
    #[k::syntax(
        "utxo {ty} {{ storage {{ {fields} }} pub fn {resume}() {{ resume; }} {constructors} pub fn {method}({parameter}) -> {returns} {{ {body} }} impl {abi} {{ fn {abi_method}() {{ }} }} }} {tests}"
    )]
    TestedPublicUtxo {
        ty: Id,
        fields: StorageFields,
        resume: Id,
        constructors: Constructors,
        method: Id,
        parameter: Parameter,
        returns: ReturnType,
        body: Block,
        abi: Id,
        abi_method: Id,
        tests: NamedTests,
    },
    #[k::syntax(
        "utxo {ty} {{ main fn {ctor}({parameter}: i32) {{ {body} }} impl {abi} {{ fn {method}() {{ resume; }} }} }}"
    )]
    AbiResumingUtxo {
        ty: Id,
        ctor: Id,
        parameter: Id,
        body: MainBody,
        abi: Id,
        method: Id,
    },
    #[k::syntax(
        "utxo {ty} {{ main fn {ctor}() {{ {body} }} pub fn {method}() -> {returns} {{ {value} }} }}"
    )]
    PublicMethodUtxo {
        ty: Id,
        ctor: Id,
        body: MainBody,
        method: Id,
        returns: ReturnType,
        value: Block,
    },
    #[k::syntax("utxo {ty} {{ storage {{ {fields} }} }} {entry}")]
    UtxoStorageWithEntry {
        ty: Id,
        fields: StorageFields,
        entry: Program,
    },
}

#[k::constructors(sort = AbiImplementation, result = KResult)]
#[k::precedence((ImplementMethod, EmptyImplementation))]
pub enum AbiImplementationSyntax {
    #[k::syntax("utxo {ty} {{ impl {abi} {{ {method} }} }}")]
    ImplementMethod {
        ty: Id,
        abi: Id,
        method: AbiImplementationMethod,
    },
    #[k::syntax("utxo {ty} {{ impl {abi} {{ }} }}")]
    EmptyImplementation { ty: Id, abi: Id },
}

#[k::constructors(sort = AbiImplementations, result = KResult)]
#[k::precedence(right(MoreImplementations))]
pub enum AbiImplementationList {
    #[k::syntax("{first} {rest}")]
    MoreImplementations {
        first: AbiImplementation,
        rest: AbiImplementations,
    },
}

#[k::constructors(sort = AbiImplementationMethod, result = KResult)]
#[k::precedence((ImplementUnit, ImplementUnitWithParameters, ImplementI32))]
pub enum AbiImplementationMethodSyntax {
    #[k::syntax("fn {name}() {{ }}")]
    ImplementUnit { name: Id },
    #[k::syntax("fn {name}({parameters}) {{ }}")]
    ImplementUnitWithParameters { name: Id, parameters: Parameters },
    #[k::syntax("fn {name}() -> i32 {{ {body} }}")]
    ImplementI32 { name: Id, body: Block },
}

#[k::constructors(sort = NamedTests, result = KResult)]
#[k::precedence((Last) > right (More))]
pub enum NamedTestList {
    #[k::syntax("test {label} {{ {body} }}")]
    Last { label: string::String, body: Block },
    #[k::syntax("test {label} {{ {body} }} {rest}")]
    More {
        label: string::String,
        body: Block,
        rest: NamedTests,
    },
}

#[k::constructors(sort = EventSignature, result = KResult, internal)]
#[k::precedence((Signature, EmptySignature))]
pub enum EventDeclaration {
    #[k::syntax("#eventSignature({abi}, {parameters})")]
    Signature { abi: Id, parameters: Parameters },
    #[k::syntax("#emptyEventSignature({abi})")]
    EmptySignature { abi: Id },
}

#[k::constructors(sort = EventDefinition, result = KResult)]
#[k::precedence((WithParameters, WithoutParameters, MoreEvents))]
pub enum EventSyntax {
    #[k::syntax("event {name}({parameters});")]
    WithParameters { name: Id, parameters: Parameters },
    #[k::syntax("event {name}({parameters}); {rest}")]
    MoreEvents {
        name: Id,
        parameters: Parameters,
        rest: EventDefinition,
    },
    #[k::syntax("event {name}();")]
    WithoutParameters { name: Id },
}

#[k::constructors(sort = PlainConstructor, result = KResult)]
pub enum PlainConstructorSyntax {
    #[k::syntax("main fn {name}() {{ {body} }}")]
    ConstructorBlock { name: Id, body: Block },
}

#[k::constructors(sort = ConstructorMembers, result = KResult)]
pub enum ConstructorSyntax {
    #[k::syntax("fn {name}() {{ {body} }} {constructor}")]
    WithPrivate {
        name: Id,
        body: Block,
        constructor: PlainConstructor,
    },
}

#[k::constructors(sort = Program, result = KResult, internal)]
pub enum ModuleInput {
    #[k::syntax("#noDependency")]
    NoDependency(),
}

#[k::constructors(sort = Imported, result = KResult, internal)]
#[k::precedence((Unlinked, Linked, LinkedWasmSha256, LinkedPrivate, LinkedFunction, LinkedUtxo, LocalScript))]
pub enum ImportedScript {
    #[k::syntax("#unlinked")]
    Unlinked(),
    #[k::syntax("#linked({name}, {returns}, {body})")]
    Linked {
        name: Id,
        returns: ReturnType,
        body: Block,
    },
    #[k::syntax("#linkedWasmSha256({name})")]
    LinkedWasmSha256 { name: Id },
    #[k::syntax("#linkedPrivate({name}, {body})")]
    LinkedPrivate { name: Id, body: Block },
    #[k::syntax("#linkedFunction({name}, {parameters}, {body})")]
    LinkedFunction {
        name: Id,
        parameters: Parameters,
        body: Block,
    },
    #[k::syntax("#linkedUtxo({ty}, {ctor}, {body}, {method}, {value})")]
    LinkedUtxo {
        ty: Id,
        ctor: Id,
        body: MainBody,
        method: Id,
        value: Block,
    },
    #[k::syntax("#localScript({name}, {body})")]
    LocalScript { name: ScriptName, body: Block },
}

#[k::constructors(sort = CallArguments, result = KResult)]
#[k::precedence((LastArgument) > right (MoreArguments))]
pub enum CallArgumentList {
    #[k::syntax("{expression}", avoid)]
    LastArgument { expression: Expr },
    #[k::syntax("{expression}, {rest}")]
    MoreArguments {
        expression: Expr,
        rest: CallArguments,
    },
}

#[k::constructors(sort = StorageFields, result = KResult)]
#[k::precedence((Last) > right (More))]
pub enum StorageDeclarations {
    #[k::syntax("let mut {name}: i64;")]
    Last { name: Id },
    #[k::syntax("let mut {name}: i64; {rest}")]
    More { name: Id, rest: StorageFields },
}

#[k::constructors(sort = Constructor, result = KResult)]
pub enum ConstructorDeclaration {
    #[k::syntax("main fn {name}() {{ {body} }}")]
    Main { name: Id, body: MainBody },
}

#[k::constructors(sort = Constructors, result = KResult)]
#[k::precedence(right(More))]
pub enum ConstructorList {
    #[k::syntax("{first} {rest}")]
    More {
        first: Constructor,
        rest: Constructors,
    },
}

#[k::constructors(sort = Program, result = KResult)]
#[k::precedence(right(MoreRuntimeScripts))]
pub enum RuntimeScriptDeclaration {
    #[k::syntax("script fn {name}() -> {returns} {{ {body} }} {rest}")]
    MoreRuntimeScripts {
        name: ScriptName,
        returns: ReturnType,
        body: Block,
        rest: Program,
    },
}

#[k::constructors(sort = Parameter, result = KResult)]
#[k::precedence((Bool, Signed8, Signed16, Signed32, Signed64, Unsigned8, Unsigned16, Unsigned32, Unsigned64, NamedType, ComposedType, GenericUtxo, ContextualUtxo, GenericToken))]
pub enum ParameterSyntax {
    #[k::syntax("{name}: bool")]
    Bool { name: Id },
    #[k::syntax("{name}: i8")]
    Signed8 { name: Id },
    #[k::syntax("{name}: i16")]
    Signed16 { name: Id },
    #[k::syntax("{name}: i32")]
    Signed32 { name: Id },
    #[k::syntax("{name}: i64")]
    Signed64 { name: Id },
    #[k::syntax("{name}: u8")]
    Unsigned8 { name: Id },
    #[k::syntax("{name}: u16")]
    Unsigned16 { name: Id },
    #[k::syntax("{name}: u32")]
    Unsigned32 { name: Id },
    #[k::syntax("{name}: u64")]
    Unsigned64 { name: Id },
    #[k::syntax("{name}: Token")]
    GenericToken { name: Id },
    #[k::syntax("{name}: {ty}")]
    NamedType { name: Id, ty: Id },
    #[k::syntax("{name}: {shape}")]
    ComposedType { name: Id, shape: CompoundType },
    #[k::syntax("{name}: Utxo")]
    GenericUtxo { name: Id },
    #[k::syntax("utxo: Utxo")]
    ContextualUtxo(),
}

#[k::constructors(sort = RecordFields, result = KResult)]
#[k::precedence((Last, Trailing) > right (More))]
pub enum RecordFieldList {
    #[k::syntax("{field}: {annotation}")]
    Last { field: Id, annotation: TypeShape },
    #[k::syntax("{field}: {annotation},")]
    Trailing { field: Id, annotation: TypeShape },
    #[k::syntax("{field}: {annotation}, {rest}")]
    More {
        field: Id,
        annotation: TypeShape,
        rest: RecordFields,
    },
}

#[k::constructors(sort = VariantCase, result = KResult)]
#[k::precedence((Unit, Positional, Fields))]
pub enum VariantCaseSyntax {
    #[k::syntax("{name}")]
    Unit { name: Id },
    #[k::syntax("{name}({annotation})")]
    Positional { name: Id, annotation: TypeShape },
    #[k::syntax("{name} {{ {fields} }}")]
    Fields { name: Id, fields: RecordFields },
}

#[k::constructors(sort = VariantCases, result = KResult)]
#[k::precedence((Last, Trailing) > right (More))]
pub enum VariantCaseList {
    #[k::syntax("{case}")]
    Last { case: VariantCase },
    #[k::syntax("{case},")]
    Trailing { case: VariantCase },
    #[k::syntax("{case}, {rest}")]
    More {
        case: VariantCase,
        rest: VariantCases,
    },
}

#[k::constructors(sort = Parameters, result = KResult)]
#[k::precedence((Last) > right (More))]
pub enum ParameterList {
    #[k::syntax("{parameter}")]
    Last { parameter: Parameter },
    #[k::syntax("{parameter}, {remaining}")]
    More {
        parameter: Parameter,
        remaining: Parameters,
    },
}

#[k::constructors(sort = Block, result = KResult)]
#[k::precedence(right(Then))]
pub enum Sequence {
    #[k::syntax("{first} {rest}")]
    Then { first: Statement, rest: Block },
}

#[k::constructors(sort = VariantPatternType, result = KResult)]
#[k::precedence((OptionName, ResultName, Named))]
pub enum VariantPatternTypeSyntax {
    #[k::syntax("Option")]
    OptionName(),
    #[k::syntax("Result")]
    ResultName(),
    #[k::syntax("{name}")]
    Named { name: Id },
}

#[k::constructors(sort = Block, result = KResult)]
#[k::precedence(right(LetVariantElse))]
pub enum RefutableBinding {
    #[k::syntax("let {ty}::{case}({name}) = {value} else {{ return {fallback}; }}; {rest}")]
    #[k::strict(value)]
    LetVariantElse {
        ty: VariantPatternType,
        case: Id,
        name: Id,
        value: Expr,
        fallback: Expr,
        rest: Block,
    },
}

#[k::constructors(sort = Statement, result = KResult)]
#[k::precedence((Discard, Bind, BindContextualUtxo, BindMut, BindAnnotated, BindAnnotatedMut, While, Emit, EmitEmpty, TryEffects, ReturnUnit, ReturnValue))]
pub enum StatementSyntax {
    #[k::syntax("{value};")]
    #[k::strict(value)]
    Discard { value: Expr },
    #[k::syntax("let {name} = {value};")]
    #[k::strict(value)]
    Bind { name: Id, value: Expr },
    #[k::syntax("let utxo = {value};")]
    BindContextualUtxo { value: Expr },
    #[k::syntax("let mut {name} = {value};")]
    #[k::strict(value)]
    BindMut { name: Id, value: Expr },
    #[k::syntax("let {name}: {annotation} = {value};")]
    #[k::strict(value)]
    BindAnnotated {
        name: Id,
        annotation: LocalAnnotation,
        value: Expr,
    },
    #[k::syntax("let mut {name}: {annotation} = {value};")]
    BindAnnotatedMut {
        name: Id,
        annotation: LocalAnnotation,
        value: Expr,
    },
    #[k::syntax("while ({condition}) {{ {body} }}")]
    While { condition: Expr, body: Block },
    #[k::syntax("emit {event}({arguments});")]
    Emit { event: Id, arguments: CallArguments },
    #[k::syntax("emit {event}();")]
    EmitEmpty { event: Id },
    #[k::syntax("try {{ {body} }} {handlers}")]
    TryEffects {
        body: Block,
        handlers: EffectHandlers,
    },
    #[k::syntax("return;", prefer)]
    ReturnUnit(),
    #[k::syntax("return {value};")]
    #[k::strict(value)]
    ReturnValue { value: Expr },
}

#[k::constructors(sort = Assignment, result = KResult)]
pub enum AssignmentSyntax {
    #[k::syntax("{name} = {value};")]
    #[k::strict(value)]
    Assign { name: Id, value: Expr },
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum UnitValue {
    #[k::syntax("#unit")]
    Unit(),
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum VariantValueSyntax {
    #[k::syntax("#variantValue({ty}, {case}, {payload})")]
    VariantValue { ty: Id, case: Id, payload: Value },
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum RecordArgument {
    #[k::syntax("#recordValue({fields})")]
    RecordValue { fields: Map<string::String, Value> },
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum UtxoValue {
    #[k::syntax("#utxoHandle({ty})")]
    UtxoHandle { ty: Id },
}

#[k::constructors(sort = IfExpr, result = KResult)]
#[k::precedence((Conditional, ElseIf, IfThen, IfAbi))]
pub enum Branch {
    #[k::syntax("if {receiver} is {abi} {{ {yes} }} else {{ {no} }}")]
    IfAbi {
        receiver: Id,
        abi: Id,
        yes: Block,
        no: Block,
    },
    #[k::syntax("if ({condition}) {{ {yes} }} else {{ {no} }}")]
    #[k::strict(condition)]
    Conditional {
        condition: Expr,
        yes: Block,
        no: Block,
    },
    #[k::syntax("if ({condition}) {{ {yes} }} else {no}")]
    #[k::strict(condition)]
    ElseIf {
        condition: Expr,
        yes: Block,
        no: IfExpr,
    },
    #[k::syntax("if ({condition}) {{ {yes} }}")]
    #[k::strict(condition)]
    IfThen { condition: Expr, yes: Block },
}

#[k::constructors(sort = Expr, result = KResult)]
#[k::precedence((Error, Variable, ContextualUtxoVariable, CallImported, CallMain, CallWithArguments, BlockHeight, ConstructAndCall, ConstructHandle, ConstructDefaultToken, ConstructVariant, ConstructUnitVariant, ResumeMethod, PublicCall, AttachToken, DetachToken, Disclose, FieldAccess, RaiseUnit, RaiseWithInput) > (Not, Negate) > left (Multiply, Divide, Remainder) > left (Add, Subtract) > left (Lt, Le, Gt, Ge) > left (Eq, Ne) > left (And) > left (Or))]
pub enum Expression {
    #[k::syntax("error")]
    Error(),
    #[k::syntax("raise {name}()")]
    RaiseUnit { name: Id },
    #[k::syntax("raise {name}({value})")]
    #[k::strict(value)]
    RaiseWithInput { name: Id, value: Expr },
    #[k::syntax("{name}", prefer)]
    Variable { name: Id },
    #[k::syntax("utxo")]
    ContextualUtxoVariable(),
    #[k::syntax("{name}()")]
    CallImported { name: Id },
    #[k::syntax("main()")]
    CallMain(),
    #[k::syntax("{name}({arguments})")]
    CallWithArguments { name: Id, arguments: CallArguments },
    #[k::syntax("runtime blockHeight()")]
    BlockHeight(),
    #[k::syntax("{ty}::{ctor}().{method}()")]
    ConstructAndCall { ty: Id, ctor: Id, method: Id },
    #[k::syntax("{ty}::mint()")]
    ConstructDefaultToken { ty: Id },
    #[k::syntax("{ty}::{ctor}()")]
    ConstructHandle { ty: Id, ctor: Id },
    #[k::syntax("{ty}::{case}({payload})")]
    #[k::strict(payload)]
    ConstructVariant {
        ty: VariantPatternType,
        case: Id,
        payload: Expr,
    },
    #[k::syntax("{ty}::{case}")]
    ConstructUnitVariant { ty: VariantPatternType, case: Id },
    #[k::syntax("{receiver}.{method}()")]
    ResumeMethod { receiver: Id, method: Id },
    #[k::syntax("{receiver}.{method}({argument})")]
    #[k::strict(receiver)]
    PublicCall {
        receiver: Expr,
        method: Id,
        argument: Expr,
    },
    #[k::syntax("{receiver}.{field}")]
    #[k::strict(receiver)]
    FieldAccess { receiver: Expr, field: Id },
    #[k::syntax("{receiver}.attach({target})")]
    #[k::seqstrict]
    AttachToken { receiver: Expr, target: Expr },
    #[k::syntax("{receiver}.detach({target})")]
    #[k::seqstrict]
    DetachToken { receiver: Expr, target: Expr },
    #[k::syntax("disclose({value})")]
    #[k::strict(value)]
    Disclose { value: Expr },
    #[k::syntax("!{value}")]
    #[k::strict]
    Not { value: Expr },
    #[k::syntax("-{value}")]
    #[k::strict]
    Negate { value: Expr },
    #[k::syntax("{lhs} + {rhs}")]
    #[k::seqstrict]
    Add { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} - {rhs}")]
    #[k::seqstrict]
    Subtract { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} * {rhs}")]
    #[k::seqstrict]
    Multiply { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} / {rhs}")]
    #[k::seqstrict]
    Divide { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} % {rhs}")]
    #[k::seqstrict]
    Remainder { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} && {rhs}")]
    #[k::strict(lhs)]
    And { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} || {rhs}")]
    #[k::strict(lhs)]
    Or { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} == {rhs}")]
    #[k::seqstrict]
    Eq { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} != {rhs}")]
    #[k::seqstrict]
    Ne { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} < {rhs}")]
    #[k::seqstrict]
    Lt { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} <= {rhs}")]
    #[k::seqstrict]
    Le { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} > {rhs}")]
    #[k::seqstrict]
    Gt { lhs: Expr, rhs: Expr },
    #[k::syntax("{lhs} >= {rhs}")]
    #[k::seqstrict]
    Ge { lhs: Expr, rhs: Expr },
}

/// The explicit return terminates the straight-line constructor or caller.
#[k::constructors(sort = MainBody, result = KResult)]
#[k::precedence((Yield, YieldLast, YieldAbi, YieldAbiLast, Return, Set, ConstructorBranch))]
pub enum ConstructorBody {
    #[k::syntax("yield(); {next}")]
    Yield { next: MainBody },
    #[k::syntax("yield();")]
    YieldLast(),
    #[k::syntax("yield({abi}); {next}")]
    YieldAbi { abi: Id, next: MainBody },
    #[k::syntax("yield({abi});")]
    YieldAbiLast { abi: Id },
    #[k::syntax("return;")]
    Return(),
    #[k::syntax("{assignment} {next}")]
    Set {
        assignment: Assignment,
        next: MainBody,
    },
    #[k::syntax("if ({condition}) {{ {yes} }} else {{ {no} }}")]
    ConstructorBranch {
        condition: Expr,
        yes: MainBody,
        no: MainBody,
    },
}

#[k::constructors(sort = Caller, result = KResult)]
#[k::precedence((Call, Done))]
pub enum ScriptBody {
    #[k::syntax("{receiver}.{method}(); {next}")]
    Call {
        receiver: Id,
        method: Id,
        next: Caller,
    },
    #[k::syntax("return;")]
    Done(),
}

#[k::constructors(sort = Caller, result = KResult, internal)]
pub enum PublicMethodCaller {
    #[k::syntax("#readPublicMethod({body})")]
    ReadPublicMethod { body: Block },
}

#[k::constructors(sort = Caller, result = KResult, internal)]
pub enum ConstructorCaller {
    #[k::syntax("#selectYieldedMethod")]
    SelectYieldedMethod(),
}

#[k::constructors(sort = Caller, result = KResult, internal)]
#[k::precedence((ReturnHandle, FinishResume))]
pub enum TestConstructorCaller {
    #[k::syntax("#returnHandle")]
    ReturnHandle(),
    #[k::syntax("#finishResume")]
    FinishResume(),
}

#[k::constructors(sort = Execution, result = KResult, internal)]
#[k::precedence((Running, Suspended, Live, Consumed, InvalidCall, ResumeSpent, Trap, Reject, Compiled, InspectResourceScript, AbiValidation, Next, Restore, TestLoop, BindParameters, BindParameter, EnterBody, InitializeStorage, SelectConstructor, StoreField, SelectScript, RegisterRuntimeScripts, InvokeRuntimeScript, LookupPrivateFunction, EvaluateArguments, ContinueArguments, EnterFunction, InvokeLocalFunction, SelectNamedEntry, LookupNamedTest, SelectUnitEntry, RegisterVariant, RegisterRecord, RecordProgram, RegisterEvent, PrepareEvent, EmitEmptyWithSignature, EventArguments, AppendEventArgument, FinishEvent, RecordEvent, FinishConstructor, StartAbiConstructor, SelectTestConstructor, ChooseConstructorBranch, ResumeHandle, PublicMethodArgument, FinishPublicMethod, UnusedConstructor))]
pub enum Control {
    #[k::syntax("#run({body}, {caller}, {handle}, {method})")]
    Running {
        body: MainBody,
        caller: Caller,
        handle: Id,
        method: Id,
    },
    #[k::syntax("#suspended({body}, {caller}, {handle}, {method})")]
    Suspended {
        body: MainBody,
        caller: Caller,
        handle: Id,
        method: Id,
    },
    #[k::syntax("#live({body})")]
    Live { body: MainBody },
    #[k::syntax("#consumed")]
    Consumed(),
    #[k::syntax("#callOnConsumed")]
    InvalidCall(),
    #[k::syntax("#resumeSpent")]
    ResumeSpent(),
    #[k::syntax("#trap")]
    Trap(),
    #[k::syntax("#reject({reason})")]
    Reject { reason: string::String },
    #[k::syntax("#compiled")]
    Compiled(),
    #[k::syntax("#selectUnitEntry({entry})")]
    SelectUnitEntry { entry: Program },
    #[k::syntax("#registerVariant({name}, {wit_name}, {cases}, {schema}, {next})")]
    RegisterVariant {
        name: Id,
        wit_name: string::String,
        cases: VariantCases,
        schema: List<string::String>,
        next: Execution,
    },
    #[k::syntax("#registerRecord({name}, {wit_name}, {fields}, {schema}, {next})")]
    RegisterRecord {
        name: Id,
        wit_name: string::String,
        fields: RecordFields,
        schema: List<string::String>,
        next: Execution,
    },
    #[k::syntax("#recordProgram({entry})")]
    RecordProgram { entry: Program },
    #[k::syntax("#inspectResourceScript({name}, {signature})")]
    InspectResourceScript {
        name: string::String,
        signature: List<string::String>,
    },
    #[k::syntax("#abiValidation({diagnostics}, {utxos})")]
    AbiValidation {
        diagnostics: string::String,
        utxos: Int,
    },
    #[k::syntax("#next({rest})")]
    Next { rest: Block },
    #[k::syntax("#restore({locals})")]
    Restore { locals: Map<Id, Int> },
    #[k::syntax("#testLoop({result}, {condition}, {body})")]
    #[k::strict(result)]
    TestLoop {
        result: Expr,
        condition: Expr,
        body: Block,
    },
    #[k::syntax("#bindParameters({parameters}, {body})")]
    BindParameters { parameters: Parameters, body: Block },
    #[k::syntax("#bindParameter({parameter})")]
    BindParameter { parameter: Parameter },
    #[k::syntax("#enterBody({body})")]
    EnterBody { body: Block },
    #[k::syntax("#initializeStorage({fields}, {start})")]
    InitializeStorage {
        fields: StorageFields,
        start: Execution,
    },
    #[k::syntax("#selectConstructor({constructors})")]
    SelectConstructor { constructors: Constructors },
    #[k::syntax("#storeField({value}, {name}, {rest})")]
    #[k::strict(value)]
    StoreField {
        value: Expr,
        name: Id,
        rest: Execution,
    },
    #[k::syntax("#selectScript({entry})")]
    SelectScript { entry: Program },
    #[k::syntax("#registerRuntimeScripts({entry})")]
    RegisterRuntimeScripts { entry: RuntimeScriptDeclarations },
    #[k::syntax("#invokeRuntimeScript")]
    InvokeRuntimeScript(),
    #[k::syntax("#selectNamedEntry({name}, {returns}, {body}, {tests})")]
    SelectNamedEntry {
        name: ScriptName,
        returns: ReturnType,
        body: Block,
        tests: NamedTests,
    },
    #[k::syntax("#lookupNamedTest({tests})")]
    LookupNamedTest { tests: NamedTests },
    #[k::syntax("#registerEvent({abi}, {event}, {entry})")]
    RegisterEvent {
        abi: Id,
        event: EventDefinition,
        entry: Program,
    },
    #[k::syntax("#lookupPrivateFunction({name}, {declarations}, {entry})")]
    LookupPrivateFunction {
        name: Id,
        declarations: Program,
        entry: Program,
    },
    #[k::syntax("#evaluateArguments({name}, {pending}, {evaluated})")]
    EvaluateArguments {
        name: Id,
        pending: CallArguments,
        evaluated: List<Value>,
    },
    #[k::syntax("#continueArguments({name}, {pending}, {evaluated})")]
    ContinueArguments {
        name: Id,
        pending: CallArguments,
        evaluated: List<Value>,
    },
    #[k::syntax("#enterFunction({name}, {evaluated})")]
    EnterFunction { name: Id, evaluated: List<Value> },
    #[k::syntax("#invokeLocalFunction({signature}, {evaluated})")]
    InvokeLocalFunction {
        signature: Imported,
        evaluated: List<Value>,
    },
    #[k::syntax("#prepareEvent({name}, {signature}, {arguments})")]
    PrepareEvent {
        name: Id,
        signature: EventSignature,
        arguments: CallArguments,
    },
    #[k::syntax("#emitEmptyWithSignature({name}, {signature})")]
    EmitEmptyWithSignature { name: Id, signature: EventSignature },
    #[k::syntax("#eventArguments({arguments}, {parameters}, {record})")]
    EventArguments {
        arguments: CallArguments,
        parameters: Parameters,
        record: string::String,
    },
    #[k::syntax("#appendEventArgument({parameter}, {arguments}, {parameters}, {record})")]
    AppendEventArgument {
        parameter: Parameter,
        arguments: CallArguments,
        parameters: Parameters,
        record: string::String,
    },
    #[k::syntax("#finishEvent({parameter}, {record})")]
    FinishEvent {
        parameter: Parameter,
        record: string::String,
    },
    #[k::syntax("#recordEvent({record})")]
    RecordEvent { record: string::String },
    #[k::syntax("#finishConstructor")]
    FinishConstructor(),
    #[k::syntax("#startAbiConstructor({body}, {ty}, {method})")]
    StartAbiConstructor { body: MainBody, ty: Id, method: Id },
    #[k::syntax("#selectTestConstructor({constructors}, {name}, {ty}, {resume})")]
    SelectTestConstructor {
        constructors: Constructors,
        name: Id,
        ty: Id,
        resume: Id,
    },
    #[k::syntax("#chooseConstructorBranch({yes}, {no}, {caller}, {handle}, {method})")]
    ChooseConstructorBranch {
        yes: MainBody,
        no: MainBody,
        caller: Caller,
        handle: Id,
        method: Id,
    },
    #[k::syntax("#resumeHandle({receiver}, {method})")]
    #[k::strict(receiver)]
    ResumeHandle { receiver: Expr, method: Id },
    #[k::syntax("#publicMethodArgument({ty}, {method}, {argument})")]
    #[k::strict(argument)]
    PublicMethodArgument { ty: Id, method: Id, argument: Expr },
    #[k::syntax("#finishPublicMethod")]
    FinishPublicMethod(),
    #[k::syntax("#unusedConstructor")]
    UnusedConstructor(),
}

k::rules! {
    for Machine;
    use Control::*;
    use CallArgumentList::*;
    use Declaration::*;
    use EventDeclaration::{EmptySignature, Signature};
    use EventSyntax::{MoreEvents, WithParameters, WithoutParameters};
    use Expression::{CallImported, CallMain, CallWithArguments, ConstructAndCall};
    use ImportedScript::{Linked, LinkedFunction, LinkedPrivate, LinkedUtxo, LocalScript};
    use Name::{Main, Named};
    use NamedTestList::{Last, More};
    use PublicMethodCaller::ReadPublicMethod;
    use ScriptReturn::{Signed64, Unsigned8};

    #[k::rule(priority = 30)]
    #[k::requires(value < 0)]
    reject_unsigned_negation_in_helper: {
        k: [Import(_, path, _)],
        dependency: FunctionWithoutParameters(_, Unsigned8(), value), dependency_path: path,
    } => {
        k: [Reject(string::concat("type:dependency:unsigned-negation:source=",
            string::concat(path, string::concat(":", string::from_int(0 - value)))))],
    } where value: Int;
    #[k::rule(priority = 30)]
    #[k::requires(value > 255)]
    reject_unsigned_overflow_in_helper: {
        k: [Import(_, path, _)],
        dependency: FunctionWithoutParameters(_, Unsigned8(), value), dependency_path: path,
    } => {
        k: [Reject("type:dependency:integer-literal-out-of-range")],
    } where value: Int;
    #[k::rule(priority = 40)]
    #[k::requires(ParameterCount(parameters) > 16)]
    reject_wide_dependency_script: {
        k: [Import(_, path, _)],
        dependency: FunctionPrefix(_, _, _, ScriptWithParameters(Named(name), parameters, _, _)),
        dependency_path: path,
    } => {
        k: [Reject(string::concat("codegen:dependency:too-many-flat-parameters:source=",
            string::concat(path, string::concat(":", IdentifierText(name)))))],
    };

    resolve_import: {
        k: [Import(name, path, entry), ..],
        dependency: Script(Named(name), returns, body), dependency_path: path,
        imported: _, script_exports: _,
    } => {
        k: [SelectScript(entry), ..], imported: Linked(name, returns, body), script_exports: 2,
    };
    resolve_contract_import: {
        k: [Import(name, path, entry), ..],
        dependency: Contract(Script(Named(name), returns, body)), dependency_path: path,
        imported: _, script_exports: _, external_contracts: _,
    } => {
        k: [SelectScript(entry), ..], imported: Linked(name, returns, body),
        script_exports: EntryScriptCount(entry), external_contracts: 1,
    };
    resolve_utxo_import: {
        k: [Import(ty, path, entry), ..],
        dependency: PublicMethodUtxo(ty, ctor, body, method, _, value), dependency_path: path,
        imported: _, script_exports: _, utxo_exports: _, utxo_method_exports: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedUtxo(ty, ctor, body, method, value),
        script_exports: EntryScriptCount(entry), utxo_exports: 1, utxo_method_exports: 1,
    };
    resolve_function_import: {
        k: [Import(name, path, entry), ..],
        dependency: Function(name, parameters, _, body), dependency_path: path,
        imported: _, script_exports: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedFunction(name, parameters, body), script_exports: 1,
    };
    resolve_zero_parameter_function: {
        k: [Import(name, path, entry), ..],
        dependency: FunctionWithoutParameters(name, _, body), dependency_path: path,
        imported: _, script_exports: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedPrivate(name, body), script_exports: 1,
    };
    resolve_function_before_export: {
        k: [Import(name, path, entry), ..],
        dependency: FunctionPrefix(name, _, body, ScriptWithParameters(_, _, _, _)), dependency_path: path,
        imported: _, script_exports: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedPrivate(name, body), script_exports: 2,
    };
    #[k::rule(priority = 60)]
    search_after_private_prefix: {
        k: [Import(name, path, entry), ..],
        dependency: FunctionPrefix(first, returns, body, rest), dependency_path: path,
        script_exports: _,
    } => {
        k: [LookupPrivateFunction(name, FunctionPrefix(first, returns, body, rest), entry), ..],
        script_exports: 1 + DependencyScriptCount(rest),
    };
    search_after_parameterized_prefix: {
        k: [Import(name, path, entry), ..],
        dependency: ParameterizedFunctionPrefix(first, parameters, returns, body, rest), dependency_path: path,
        script_exports: _,
    } => {
        k: [LookupPrivateFunction(name, ParameterizedFunctionPrefix(first, parameters, returns, body, rest), entry), ..],
        script_exports: 1 + DependencyScriptCount(rest),
    };
    find_private_prefix: {
        k: [LookupPrivateFunction(name, FunctionPrefix(name, returns, body, _), entry), ..],
    } => {
        k: [LookupPrivateFunction(name, FunctionWithoutParameters(name, returns, body), entry), ..],
    };
    find_parameterized_prefix: {
        k: [LookupPrivateFunction(name, ParameterizedFunctionPrefix(name, parameters, returns, body, _), entry), ..],
    } => {
        k: [LookupPrivateFunction(name, Function(name, parameters, returns, body), entry), ..],
    };
    #[k::rule(owise)]
    skip_private_prefix: {
        k: [LookupPrivateFunction(name, FunctionPrefix(_, _, _, rest), entry), ..],
    } => {
        k: [LookupPrivateFunction(name, rest, entry), ..],
    };
    #[k::rule(owise)]
    skip_parameterized_prefix: {
        k: [LookupPrivateFunction(name, ParameterizedFunctionPrefix(_, _, _, _, rest), entry), ..],
    } => {
        k: [LookupPrivateFunction(name, rest, entry), ..],
    };
    link_private_function: {
        k: [LookupPrivateFunction(name, FunctionWithoutParameters(name, _, body), entry), ..],
        imported: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedPrivate(name, body),
    };
    link_parameterized_function: {
        k: [LookupPrivateFunction(name, Function(name, parameters, _, body), entry), ..],
        imported: _,
    } => {
        k: [SelectScript(entry), ..], imported: LinkedFunction(name, parameters, body),
    };
    #[k::rule(priority = 30)]
    reject_integer_argument_to_imported_bool: {
        k: [SelectScript(Script(_, _, CallWithArguments(name, LastArgument(value))))],
        imported: LinkedFunction(name, ParameterList::Last(ParameterSyntax::Bool(_)), _),
    } => {
        k: [Reject("type:entry:argument-1-i64-to-bool:dependency-parameter")],
    } where value: Int;
    select_entry_script: {
        k: [SelectScript(Script(Named(name), returns, body)), ..], script_entry: name, arguments: [], return_type: _,
    } => {
        k: [body, ..], return_type: returns,
    };
    select_tested_script: {
        k: [SelectScript(TestedScript(Named(name), returns, body, _)), ..],
        script_entry: name, arguments: [], return_type: _, local_script: _,
    } => {
        k: [body, ..], return_type: returns, local_script: LocalScript(Named(name), body),
    };
    #[k::rule(priority = 30)]
    select_anonymous_test: {
        k: [SelectScript(TestedScript(Named(name), _, body, test)), ..],
        script_entry: k::id!("$anonymous_test"), arguments: [], local_script: _,
    } => {
        k: [test, ..], local_script: LocalScript(Named(name), body),
    };
    prepare_named_tested_script: {
        k: [SelectScript(NamedTestedScript(name, returns, body, tests)), ..],
    } => {
        k: [SelectNamedEntry(name, returns, body, tests), ..],
    };
    prepare_named_tested_unit_script: {
        k: [SelectScript(NamedTestedUnitScript(name, body, tests)), ..],
    } => {
        k: [SelectNamedEntry(name, Signed64(), body, tests), ..],
    };
    #[k::requires(string::eq(ScriptEntryName(name), IdentifierText(entry)))]
    select_named_tested_script: {
        k: [SelectNamedEntry(name, returns, body, _), ..],
        script_entry: entry, arguments: [], return_type: _, local_script: _,
    } => {
        k: [body, ..], return_type: returns, local_script: LocalScript(name, body),
    };
    #[k::rule(owise)]
    prepare_named_test_lookup: {
        k: [SelectNamedEntry(name, _, body, tests), ..], arguments: [], local_script: _,
    } => {
        k: [LookupNamedTest(tests), ..], local_script: LocalScript(name, body),
    };
    #[k::requires(IsNamedTest(entry, label))]
    select_first_named_test: {
        k: [LookupNamedTest(More(label, test, _)), ..], script_entry: entry,
    } => { k: [test, ..] };
    #[k::requires(IsNamedTest(entry, label))]
    select_last_named_test: {
        k: [LookupNamedTest(Last(label, test)), ..], script_entry: entry,
    } => { k: [test, ..] };
    #[k::rule(owise)]
    skip_named_test: {
        k: [LookupNamedTest(More(_, _, rest)), ..],
    } => { k: [LookupNamedTest(rest), ..] };
    select_after_event_abi: {
        k: [SelectScript(EventAbi(abi, event, entry)), ..],
    } => {
        k: [RegisterEvent(abi, event, entry), ..],
    };
    register_standalone_event_abi: {
        k: [EventAbi(abi, event, entry), ..], script_exports: _,
    } => {
        k: [RegisterEvent(abi, event, entry), ..],
        script_exports: EntryScriptCount(entry),
    };
    register_next_parameterized_event: {
        k: [RegisterEvent(abi, MoreEvents(name, parameters, rest), entry), ..], event_abis,
    } => {
        k: [RegisterEvent(abi, rest, entry), ..],
        event_abis: map::update(event_abis, name, Signature(abi, parameters)),
    };
    register_parameterized_event: {
        k: [RegisterEvent(abi, WithParameters(name, parameters), entry), ..], event_abis,
    } => {
        k: [SelectScript(entry), ..], event_abis: map::update(event_abis, name, Signature(abi, parameters)),
    };
    register_empty_event: {
        k: [RegisterEvent(abi, WithoutParameters(name), entry), ..], event_abis,
    } => {
        k: [SelectScript(entry), ..], event_abis: map::update(event_abis, name, EmptySignature(abi)),
    };
    select_utxo_with_constructor: {
        k: [SelectScript(ConstructorOnlyUtxo(ty, members)), ..],
    } => { k: [ConstructorOnlyUtxo(ty, members), ..] };
    #[k::rule(owise)]
    select_imported_script: {
        k: [SelectScript(_), ..], imported: Linked(name, returns, body), script_entry: name, arguments: [], return_type: _,
    } => {
        k: [body, ..], return_type: returns,
    };
    call_imported: {
        k: [CallImported(name), ..], imported: Linked(name, _, body), locals,
    } => {
        k: [body, effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty(),
    };
    #[k::rule(priority = 40)]
    call_tested_script: {
        k: [CallImported(name), ..], local_script: LocalScript(Named(name), body), locals,
    } => {
        k: [body, effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty(),
    };
    call_tested_main: {
        k: [CallMain(), ..], local_script: LocalScript(Main(), body), locals,
    } => {
        k: [body, effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty(),
    };
    call_private_no_arguments: {
        k: [CallImported(name), ..], imported: LinkedPrivate(name, body), locals,
    } => {
        k: [body, effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty(),
    };
    construct_for_public_call: {
        k: [ConstructAndCall(ty, ctor, method), ..], imported: LinkedUtxo(ty, ctor, body, method, value), public_methods: _,
    } => {
        k: [Running(body, ReadPublicMethod(value), ty, method), ..], public_methods: 1,
    };
    prepare_imported_call: { k: [CallWithArguments(name, pending), ..] } => {
        k: [EvaluateArguments(name, pending, list::empty()), ..],
    };
    evaluate_more_arguments: {
        k: [EvaluateArguments(name, MoreArguments(first, rest), evaluated), ..],
    } => {
        k: [first, ContinueArguments(name, rest, evaluated), ..],
    };
    save_argument: { k: [value, ContinueArguments(name, pending, evaluated), ..] } => {
        k: [EvaluateArguments(name, pending, list::concat(evaluated, list::item(value))), ..],
    } where value: Value;
    evaluate_last_argument: {
        k: [EvaluateArguments(name, LastArgument(last), evaluated), ..],
    } => {
        k: [last, EnterFunction(name, evaluated), ..],
    };
    #[k::rule(priority = 34)]
    call_local_private: {
        k: [CallImported(name), ..], local_functions: { name -> signature, .. }, arguments: [],
    } => { k: [InvokeLocalFunction(signature, list::empty()), ..] };
    invoke_local_private: {
        k: [InvokeLocalFunction(LinkedPrivate(_, body), _), ..], locals, arguments: [],
    } => { k: [body, effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty() };
    #[k::rule(priority = 40)]
    call_local_function: {
        k: [value, EnterFunction(name, evaluated), ..],
        local_functions: { name -> signature, .. }, arguments: [],
    } => {
        k: [InvokeLocalFunction(signature, list::concat(evaluated, list::item(value))), ..],
    } where value: Value;
    invoke_local_function: {
        k: [InvokeLocalFunction(LinkedFunction(_, parameters, body), evaluated), ..], locals, arguments: [],
    } => {
        k: [BindParameters(parameters, body), effects::EffectControl::FinishRoutine(locals), ..],
        locals: map::empty(),
        arguments: evaluated,
    };
    call_imported_function: {
        k: [value, EnterFunction(name, evaluated), ..],
        imported: LinkedFunction(name, parameters, body), locals, arguments: [],
    } => {
        k: [BindParameters(parameters, body), effects::EffectControl::FinishRoutine(locals), ..],
        locals: map::empty(),
        arguments: list::concat(evaluated, list::item(value)),
    } where value: Value;
}

#[k::function(total, internal)]
pub fn ParameterCount(parameters: k::Term<Parameters>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn AbiImplementationCount(implementations: k::Term<AbiImplementations>) -> k::Term<Int>;

k::equations! {
    for AbiImplementationCount;
    use AbiImplementationList::MoreImplementations;
    use AbiImplementationSyntax::*;
    count_abi_implementation: (ImplementMethod(_, _, _)) => 1;
    count_empty_abi_implementation: (EmptyImplementation(_, _)) => 1;
    count_more_abi_implementations: (MoreImplementations(_, rest)) => 1 + AbiImplementationCount(rest);
}

#[k::function(partial, internal)]
pub fn AbiDiagnosticSequence(
    abi: k::Term<Id>,
    name: k::Term<Id>,
    returns: k::Term<string::String>,
    implementations: k::Term<AbiImplementations>,
) -> k::Term<string::String>;

k::equations! {
    for AbiDiagnosticSequence;
    use AbiImplementationList::MoreImplementations;
    use AbiImplementationSyntax::*;
    check_abi_method: (abi, name, returns, ImplementMethod(_, abi, method)) =>
        AbiMethodDiagnostic(abi, name, returns, method);
    check_empty_abi_impl: (abi, name, _, EmptyImplementation(_, abi)) => MissingAbiMethod(abi, name);
    check_more_abi_impls: (abi, name, returns, MoreImplementations(first, rest)) =>
        JoinDiagnostics(AbiDiagnosticSequence(abi, name, returns, first), AbiDiagnosticSequence(abi, name, returns, rest));
}

#[k::function(total, internal)]
pub fn JoinDiagnostics(
    first: k::Term<string::String>,
    rest: k::Term<string::String>,
) -> k::Term<string::String> {
    if string::eq(first, "") {
        rest
    } else if string::eq(rest, "") {
        first
    } else {
        string::concat(string::concat(first, "|"), rest)
    }
}

#[k::function(total, internal)]
pub fn MissingAbiMethod(abi: k::Term<Id>, name: k::Term<Id>) -> k::Term<string::String> {
    string::concat(
        "type:entry:abi-method-not-found:",
        string::concat(
            IdentifierText(abi),
            string::concat(".", IdentifierText(name)),
        ),
    )
}

#[k::function(total, internal)]
pub fn AbiSignatureDiagnostic(
    abi: k::Term<Id>,
    expected: k::Term<Id>,
    expected_return: k::Term<string::String>,
    found: k::Term<Id>,
    found_arity: k::Term<Int>,
    found_return: k::Term<string::String>,
) -> k::Term<string::String> {
    if string::ne(IdentifierText(expected), IdentifierText(found)) {
        MissingAbiMethod(abi, found)
    } else if found_arity != 0 {
        string::concat(
            "type:entry:arity-mismatch:0:",
            string::from_int(found_arity),
        )
    } else if string::ne(expected_return, found_return) {
        string::concat(
            "type:entry:return-mismatch:",
            string::concat(expected_return, string::concat(":", found_return)),
        )
    } else {
        ""
    }
}

#[k::function(total, internal)]
pub fn AbiMethodDiagnostic(
    abi: k::Term<Id>,
    name: k::Term<Id>,
    returns: k::Term<string::String>,
    method: k::Term<AbiImplementationMethod>,
) -> k::Term<string::String>;

k::equations! {
    for AbiMethodDiagnostic;
    use AbiImplementationMethodSyntax::*;
    check_unit_abi_method: (abi, name, returns, ImplementUnit(found)) =>
        AbiSignatureDiagnostic(abi, name, returns, found, 0, "()");
    check_unit_abi_method_with_parameters: (abi, name, returns, ImplementUnitWithParameters(found, parameters)) =>
        AbiSignatureDiagnostic(abi, name, returns, found, ParameterCount(parameters), "()");
    check_i32_abi_method: (abi, name, returns, ImplementI32(found, _)) =>
        AbiSignatureDiagnostic(abi, name, returns, found, 0, "i32");
}

k::rules! {
    for Machine;
    use Declaration::{AbiImplementationProgram, I32MethodAbi, MethodAbi};
    use Control::{AbiValidation, Compiled, Reject};

    validate_unit_abi_implementations: {
        k: [MethodAbi(abi, method, AbiImplementationProgram(implementations)), ..],
    } => { k: [AbiValidation(AbiDiagnosticSequence(abi, method, "()", implementations), AbiImplementationCount(implementations)), ..] };
    validate_i32_abi_implementations: {
        k: [I32MethodAbi(abi, method, AbiImplementationProgram(implementations)), ..],
    } => { k: [AbiValidation(AbiDiagnosticSequence(abi, method, "i32", implementations), AbiImplementationCount(implementations)), ..] };
    accept_abi_implementations: {
        k: [AbiValidation("", count), ..], utxo_exports: _, utxo_method_exports: _,
    } => { k: [Compiled(), ..], utxo_exports: count, utxo_method_exports: count };
    #[k::requires(string::ne(diagnostics, ""))]
    reject_abi_implementations: {
        k: [AbiValidation(diagnostics, _), ..],
    } => { k: [Reject(diagnostics), ..] };
}

#[k::function(partial, internal)]
pub fn DependencyScriptCount(declarations: k::Term<Program>) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn EntryScriptCount(entry: k::Term<Program>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn ScriptEntryName(name: k::Term<ScriptName>) -> k::Term<string::String>;

k::equations! {
    for ScriptEntryName;
    use Name::*;
    script_main: (Main()) => "main";
    script_name: (Named(name)) => IdentifierText(name);
}

#[k::function(total, internal)]
pub fn IsNamedTest(entry: k::Term<Id>, label: k::Term<string::String>) -> k::Term<Bool> {
    string::eq(
        IdentifierText(entry),
        string::concat("starstream:test:", label),
    )
}

#[k::function(total, internal)]
pub fn NamedTestCount(tests: k::Term<NamedTests>) -> k::Term<Int>;

k::equations! {
    for NamedTestCount;
    use NamedTestList::*;
    count_last_named_test: (Last(_, _)) => 1;
    count_other_named_tests: (More(_, _, rest)) => 1 + NamedTestCount(rest);
}

k::equations! {
    for EntryScriptCount;
    use Declaration::*;
    count_unit_script: (UnitScript(_, _)) => 1;
    count_unit_script_prefix: (UnitScriptPrefix(_, _, rest)) => 1 + EntryScriptCount(rest);
    count_single_script: (Script(_, _, _)) => 1;
    count_after_scalar_script: (RuntimeScriptDeclaration::MoreRuntimeScripts(_, _, _, rest)) => 1 + EntryScriptCount(rest);
    count_parameterized_script: (ScriptWithParameters(_, _, _, _)) => 1;
    count_after_parameterized_script: (ParameterizedScriptPrefix(_, _, _, _, rest)) => 1 + EntryScriptCount(rest);
    count_script_and_test: (TestedScript(_, _, _, _)) => 2;
    count_script_and_named_tests: (NamedTestedScript(_, _, _, tests)) => 1 + NamedTestCount(tests);
    count_unit_script_and_named_tests: (NamedTestedUnitScript(_, _, tests)) => 1 + NamedTestCount(tests);
    count_named_tests_only: (TestsOnly(tests)) => NamedTestCount(tests);
    count_anonymous_test_only: (AnonymousTestOnly(_)) => 1;
    count_after_unit_function: (UnitFunctionPrefix(_, _, rest)) => EntryScriptCount(rest);
    count_after_effect_abi: (EffectAbi(_, _, entry)) => EntryScriptCount(entry);
    count_after_terminal_abi_yield: (TerminalAbiYieldUtxo(_, _, _, _, _, _, entry)) => EntryScriptCount(entry);
    count_after_method_abi: (MethodAbi(_, _, entry)) => EntryScriptCount(entry);
    count_after_event_abi: (EventAbi(_, _, entry)) => EntryScriptCount(entry);
    count_constructor_only_utxo: (ConstructorOnlyUtxo(_, _)) => 0;
    count_utxo_tests: (TestedPublicUtxo(_, _, _, _, _, _, _, _, _, _, tests)) => NamedTestCount(tests);
}

k::equations! {
    for DependencyScriptCount;
    use Declaration::*;
    dependency_private: (Function(_, _, _, _)) => 0;
    dependency_private_no_parameters: (FunctionWithoutParameters(_, _, _)) => 0;
    dependency_private_prefix: (FunctionPrefix(_, _, _, rest)) => DependencyScriptCount(rest);
    dependency_parameterized_prefix: (ParameterizedFunctionPrefix(_, _, _, _, rest)) => DependencyScriptCount(rest);
    dependency_script: (Script(_, _, _)) => 1;
    dependency_script_with_parameters: (ScriptWithParameters(_, _, _, _)) => 1;
}

k::equations! {
    for ParameterCount;
    use ParameterList::*;
    count_last_parameter: (Last(_)) => 1;
    count_remaining_parameters: (More(_, rest)) => 1 + ParameterCount(rest);
}

#[k::end(refused)]
#[k::requires(string::ne(reason, ""))]
pub fn compile_rejected(
    reason: k::Term<string::String>,
    k::cells! {
        diagnostic: k::configuration::Cell(reason),
        ..
    }: Machine,
) -> k::Term<string::String> {
    reason
}

#[k::end(finished)]
#[k::requires(string::ne(outcome, ""))]
pub fn execution_finished(
    outcome: k::Term<string::String>,
    k::cells! {
        outcome: k::configuration::Cell(outcome),
        diagnostic: k::configuration::Cell(""),
        ..
    }: Machine,
) {
}

#[k::configuration]
pub struct Machine {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell(name = "yieldIndex")]
    pub yield_index: Int,
    /// The current name bindings map to slots. Scope exit restores the bindings
    /// while keeping assignments made to any outer slots.
    #[k::cell]
    pub locals: Map<Id, Int>,
    #[k::cell]
    pub values: Map<Int, Value>,
    #[k::cell(name = "localAnnotations")]
    pub local_annotations: Map<Int, LocalAnnotation>,
    #[k::cell(name = "nextSlot")]
    pub next_slot: Int,
    #[k::cell]
    pub arguments: List<Value>,
    #[k::cell(name = "expectEmptyRuntime")]
    pub expect_empty_runtime: Bool,
    #[k::cell(name = "inspectUtxoState")]
    pub inspect_utxo_state: Bool,
    #[k::cell(name = "utxoDetails")]
    pub utxo_details: List<string::String>,
    #[k::cell(name = "replayUtxoMethods")]
    pub replay_utxo_methods: List<unsigned_utxo::ReplayCall>,
    #[k::cell(name = "constructorEntry")]
    pub constructor_entry: Id,
    #[k::cell(name = "methodEntry")]
    pub method_entry: Id,
    #[k::cell(name = "constructorAbiMethods")]
    pub constructor_abi_methods: Map<Id, Id>,
    #[k::cell(name = "publicMethods")]
    pub public_methods: Int,
    #[k::cell(name = "activeMethods")]
    pub active_methods: Int,
    #[k::cell(name = "testedUtxo")]
    pub tested_utxo: Program,
    #[k::cell(name = "savedConstructor")]
    pub saved_constructor: Execution,
    #[k::cell(name = "inPublicMethod")]
    pub in_public_method: Bool,
    #[k::cell(name = "storageSlots")]
    pub storage_slots: Map<Id, Int>,
    /// Observer keys are declaration positions, which also index the Wasm storage record.
    #[k::cell]
    pub storage: Map<Int, Int>,
    #[k::cell]
    pub dependency: Program,
    #[k::cell(name = "dependencySource")]
    pub dependency_source: Bytes,
    #[k::cell(name = "dependencyPath")]
    pub dependency_path: string::String,
    #[k::cell(name = "scriptEntry")]
    pub script_entry: Id,
    #[k::cell(name = "inspectModule")]
    pub inspect_module: Bool,
    #[k::cell(name = "resourceScriptSignatures")]
    pub resource_script_signatures: Map<string::String, List<string::String>>,
    #[k::cell(name = "borrowedUtxo")]
    pub borrowed_utxo: resources::BorrowedUtxoSpec,
    #[k::cell(name = "borrowedUtxoSource")]
    pub borrowed_utxo_source: Bytes,
    #[k::cell]
    pub imported: Imported,
    #[k::cell(name = "scriptExports")]
    pub script_exports: Int,
    #[k::cell(name = "runtimeScripts")]
    pub runtime_scripts: Map<Id, Program>,
    #[k::cell(name = "blockHeightCalls")]
    pub block_height_calls: Int,
    #[k::cell(name = "recordTypes")]
    pub record_types: Map<string::String, List<string::String>>,
    #[k::cell(name = "recordDefinitions")]
    pub record_definitions: Map<Id, RecordFields>,
    #[k::cell(name = "variantTypes")]
    pub variant_types: Map<string::String, List<string::String>>,
    #[k::cell(name = "variantDefinitions")]
    pub variant_definitions: Map<Id, VariantCases>,
    #[k::cell(name = "localFunctions")]
    pub local_functions: Map<Id, Imported>,
    #[k::cell(name = "returnType")]
    pub return_type: ReturnType,
    #[k::cell(name = "checkOverflows")]
    pub check_overflows: Bool,
    #[k::cell]
    pub diagnostic: string::String,
    #[k::cell(name = "localScript")]
    pub local_script: Imported,
    #[k::cell(name = "externalContracts")]
    pub external_contracts: Int,
    #[k::cell(name = "utxoExports")]
    pub utxo_exports: Int,
    #[k::cell(name = "utxoMethodExports")]
    pub utxo_method_exports: Int,
    #[k::cell(name = "eventAbis")]
    pub event_abis: Map<Id, EventSignature>,
    #[k::cell]
    pub events: List<string::String>,
    #[k::cell(name = "tokenDefinitions")]
    pub token_definitions: Map<Id, token::TokenDefinition>,
    #[k::cell(name = "tokenValues")]
    pub token_values: Map<Int, Int>,
    #[k::cell(name = "tokenWidth")]
    pub token_width: Int,
    #[k::cell(name = "nextTokenId")]
    pub next_token_id: Int,
    #[k::cell(name = "holderConstructors")]
    pub holder_constructors: Map<Id, Id>,
    #[k::cell(name = "nextHolderId")]
    pub next_holder_id: Int,
    #[k::cell(name = "tokenExports")]
    pub token_exports: Int,
    #[k::cell(name = "tokenMintExports")]
    pub token_mint_exports: Int,
    #[k::cell(name = "tokenBurnExports")]
    pub token_burn_exports: Int,
    #[k::cell(name = "tokenOperations")]
    pub token_operations: List<string::String>,
    #[k::cell(name = "tokenHolders")]
    pub token_holders: Map<Int, Int>,
    #[k::cell(name = "tokenStorage")]
    pub token_storage: Map<Int, Int>,
    #[k::cell(name = "multiUtxoOutputs")]
    pub multi_utxo_outputs: Map<Int, List<string::String>>,
    #[k::cell(name = "effectFrames")]
    pub effect_frames: List<EffectFrame>,

    #[k::cell(name = "privateUnitFunctions")]
    pub private_unit_functions: Map<string::String, Block>,
}

impl Machine {
    #[k::init]
    #[allow(
        clippy::too_many_arguments,
        reason = "each argument declares a KINK input"
    )]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: Program,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
        #[k::config_var(name = "ARGUMENTS", default = [])] arguments: List<Value>,
        #[k::config_var(name = "EXPECT_EMPTY_RUNTIME", default = false)] expect_empty_runtime: Bool,
        #[k::config_var(name = "INSPECT_UTXO_STATE", default = false)] inspect_utxo_state: Bool,
        #[k::config_var(name = "REPLAY_UTXO_METHODS", default = [])] replay_utxo_methods: List<
            unsigned_utxo::ReplayCall,
        >,
        #[k::config_var(name = "CONSTRUCTOR", default = k::id!("$no_constructor"))]
        constructor_entry: Id,
        #[k::config_var(name = "DEPENDENCY", default = ModuleInput::NoDependency())]
        dependency: Program,
        #[k::config_var(name = "DEPENDENCY_SOURCE", default = bytes::empty())]
        dependency_source: Bytes,
        #[k::config_var(name = "DEPENDENCY_PATH", default = "")] dependency_path: string::String,
        #[k::config_var(name = "SCRIPT_ENTRY", default = k::id!("$default_script"))]
        script_entry: Id,
        #[k::config_var(name = "INSPECT_MODULE", default = false)] inspect_module: Bool,
        #[k::config_var(name = "BORROWED_UTXO", default = resources::MissingBorrowedUtxo::NoBorrowedUtxo())]
        borrowed_utxo: resources::BorrowedUtxoSpec,
        #[k::config_var(name = "BORROWED_UTXO_SOURCE", default = bytes::empty())]
        borrowed_utxo_source: Bytes,
        #[k::config_var(name = "METHOD_ENTRY", default = k::id!("$no_method"))] method_entry: Id,
    ) -> Self {
        Self {
            k: k::k![pgm],
            outcome: "",
            yield_index: 0,
            locals: map::empty(),
            values: map::empty(),
            local_annotations: map::empty(),
            next_slot: 0,
            arguments,
            expect_empty_runtime,
            inspect_utxo_state,
            utxo_details: list::empty(),
            replay_utxo_methods,
            constructor_entry,
            method_entry,
            constructor_abi_methods: map::empty(),
            public_methods: 0,
            active_methods: 0,
            tested_utxo: ModuleInput::NoDependency(),
            saved_constructor: Control::UnusedConstructor(),
            in_public_method: false,
            storage_slots: map::empty(),
            storage: map::empty(),
            dependency,
            dependency_source,
            dependency_path,
            script_entry,
            inspect_module,
            resource_script_signatures: map::empty(),
            borrowed_utxo,
            borrowed_utxo_source,
            imported: ImportedScript::Unlinked(),
            script_exports: 0,
            runtime_scripts: map::empty(),
            block_height_calls: 0,
            record_types: map::empty(),
            record_definitions: map::empty(),
            variant_types: map::empty(),
            variant_definitions: map::empty(),
            local_functions: map::empty(),
            return_type: ScriptReturn::Signed64(),
            check_overflows,
            diagnostic: "",
            local_script: ImportedScript::Unlinked(),
            external_contracts: 0,
            utxo_exports: 0,
            utxo_method_exports: 0,
            event_abis: map::empty(),
            events: list::empty(),
            token_definitions: map::empty(),
            token_values: map::empty(),
            token_width: 0,
            next_token_id: 0,
            holder_constructors: map::empty(),
            next_holder_id: 0,
            token_exports: 0,
            token_mint_exports: 0,
            token_burn_exports: 0,
            token_operations: list::empty(),
            token_holders: map::empty(),
            token_storage: map::empty(),
            multi_utxo_outputs: map::empty(),
            effect_frames: list::empty(),
            private_unit_functions: map::empty(),
        }
    }
}

#[k::function(total, internal)]
pub fn IsPrivateModule(program: k::Term<Program>) -> k::Term<Bool>;

k::equations! {
    for IsPrivateModule;
    use Declaration::*;
    private_function: (Function(_, _, _, _)) => true;
    private_function_without_parameters: (FunctionWithoutParameters(_, _, _)) => true;
    private_unit_function: (UnitFunctionWithoutParameters(_, _)) => true;
    private_function_prefix: (FunctionPrefix(_, _, _, rest)) => IsPrivateModule(rest);
    private_parameterized_function_prefix: (ParameterizedFunctionPrefix(_, _, _, _, rest)) => IsPrivateModule(rest);
    private_unit_function_prefix: (UnitFunctionPrefix(_, _, rest)) => IsPrivateModule(rest);
    #[k::equation(owise)]
    public_module: (_) => false;
}

k::rules! {
    for Machine;
    use AssignmentSyntax::Assign;
    use Branch::*;
    use Declaration::*;
    use Control::*;
    use ConstructorBody::*;
    use Expression::{ConstructUnitVariant, ConstructVariant, Variable};
    use ImportedScript::{LinkedFunction, LinkedPrivate};
    use VariantPatternTypeSyntax::{OptionName, ResultName};
    use VariantValueSyntax::VariantValue;
    use RefutableBinding::LetVariantElse;
    use PublicMethodCaller::ReadPublicMethod;
    use ScriptBody::*;
    use ScriptReturn::Unsigned8;
    use Sequence::*;
    use StatementSyntax::*;
    use UnitValue::*;

    spawn: {
        k: [CoroutineScript(ty, ctor, body, method, _, handle, ty, ctor, caller), ..],
        arguments: [], script_exports: _, utxo_exports: _, utxo_method_exports: _, public_methods: _,
    } => {
        k: [Running(body, caller, handle, method), ..],
        script_exports: 1, utxo_exports: 1, utxo_method_exports: 1, public_methods: 1,
    };
    yield_to_caller: {
        k: [Running(Yield(body), caller, handle, method), ..],
        yield_index, public_methods, active_methods: _,
    } => {
        k: [Suspended(body, caller, handle, method), ..],
        yield_index: yield_index + 1, active_methods: public_methods,
    };
    resume: {
        k: [Suspended(body, Call(handle, method, next), handle, method), ..], active_methods: _,
    } => {
        k: [Running(body, next, handle, method), ..], active_methods: 0,
    };
    leave_live: {
        k: [Suspended(body, Done(), _, _), ..],
    } => {
        k: [Live(body), ..],
    };
    call_suspended_public_method: {
        k: [Suspended(_, ReadPublicMethod(body), _, _), ..], locals,
    } => {
        k: [body, Restore(locals), ..], locals: map::empty(),
    };
    consume: {
        k: [Running(Return(), Done(), _, _), ..],
    } => {
        k: [Consumed(), ..],
    };
    call_consumed: {
        k: [Running(Return(), Call(handle, method, _), handle, method), ..],
    } => {
        k: [InvalidCall(), ..],
    };
    contract_entry: {
        k: [Contract(entry), ..],
    } => {
        k: [entry, ..],
    };
    shebang: { k: [Header(_, entry), ..] } => { k: [entry, ..] };
    #[k::requires(IsPrivateModule(rest))]
    inspect_private_functions: {
        k: [UnitFunctionPrefix(_, _, rest), ..], arguments: [],
    } => { k: [Compiled(), ..] };
    #[k::requires(!IsPrivateModule(rest))]
    register_unit_function_before_public_entry: {
        k: [UnitFunctionPrefix(name, body, rest), ..], private_unit_functions,
    } => {
        k: [rest, ..], private_unit_functions: map::update(private_unit_functions, ScriptEntryName(name), body),
    };
    record_only: { k: [RecordOnly(name, fields), ..] } => {
        k: [RegisterRecord(name, RecordWitName(name), fields, RecordSchema(fields), Compiled()), ..],
    };
    record_prefix: { k: [RecordPrefix(name, fields, entry), ..] } => {
        k: [RegisterRecord(name, RecordWitName(name), fields, RecordSchema(fields), RecordProgram(entry)), ..],
    };
    register_record: {
        k: [RegisterRecord(name, wit_name, fields, schema, next), ..], record_types, record_definitions,
    } => {
        k: [next, ..],
        record_types: map::update(record_types, wit_name, schema),
        record_definitions: map::update(record_definitions, name, fields),
    };
    variant_only: { k: [VariantOnly(name, cases), ..] } => {
        k: [RegisterVariant(name, RecordWitName(name), cases, VariantSchema(cases), Compiled()), ..],
    };
    variant_prefix: { k: [VariantPrefix(name, cases, entry), ..] } => {
        k: [RegisterVariant(name, RecordWitName(name), cases, VariantSchema(cases), RecordProgram(entry)), ..],
    };
    register_variant: {
        k: [RegisterVariant(name, wit_name, cases, schema, next), ..], variant_types, variant_definitions,
    } => {
        k: [next, ..],
        variant_types: map::update(variant_types, wit_name, schema),
        variant_definitions: map::update(variant_definitions, name, cases),
    };
    #[k::requires(VariantCaseFits(cases, case, payload))]
    construct_variant: {
        k: [ConstructVariant(VariantPatternTypeSyntax::Named(ty), case, payload), ..], variant_definitions: { ty -> cases, .. },
    } => { k: [VariantValue(ty, case, payload), ..] } where payload: Value;
    #[k::requires(VariantCaseFits(cases, case, Unit()))]
    construct_unit_variant: {
        k: [ConstructUnitVariant(VariantPatternTypeSyntax::Named(ty), case), ..], variant_definitions: { ty -> cases, .. },
    } => { k: [VariantValue(ty, case, Unit()), ..] };
    #[k::requires(string::eq(IdentifierText(case), "Some"))]
    construct_some: {
        k: [ConstructVariant(OptionName(), case, payload), ..],
    } => { k: [VariantValue(k::id!("$Option"), case, payload), ..] } where payload: Value;
    #[k::requires(string::eq(IdentifierText(case), "None"))]
    construct_none: {
        k: [ConstructUnitVariant(OptionName(), case), ..],
    } => { k: [VariantValue(k::id!("$Option"), case, Unit()), ..] };
    #[k::requires(string::eq(IdentifierText(case), "Ok") || string::eq(IdentifierText(case), "Err"))]
    construct_result: {
        k: [ConstructVariant(ResultName(), case, payload), ..],
    } => { k: [VariantValue(k::id!("$Result"), case, payload), ..] } where payload: Value;
    #[k::requires(VariantPatternMatches(pattern_type, value_type))]
    match_let_variant: {
        k: [LetVariantElse(pattern_type, case, name, VariantValue(value_type, case, payload), _, rest), ..],
    } => { k: [Bind(name, payload), Next(rest), ..] };
    #[k::rule(owise)]
    #[k::requires(VariantPatternMatches(pattern_type, value_type))]
    mismatch_let_variant: {
        k: [LetVariantElse(pattern_type, _, _, VariantValue(value_type, _, _), fallback, _), ..],
    } => { k: [StatementSyntax::ReturnValue(fallback), ..] };
    register_local_function: {
        k: [ParameterizedFunctionPrefix(name, parameters, _, body, rest), ..], local_functions,
    } => {
        k: [rest, ..], local_functions: map::update(local_functions, name, LinkedFunction(name, parameters, body)),
    };
    register_local_compound_function: {
        k: [ParameterizedCompoundFunctionPrefix(name, parameters, _, body, rest), ..], local_functions,
    } => {
        k: [rest, ..], local_functions: map::update(local_functions, name, LinkedFunction(name, parameters, body)),
    };
    register_local_no_arg_function: {
        k: [FunctionPrefix(name, _, body, rest), ..], local_functions,
    } => {
        k: [rest, ..], local_functions: map::update(local_functions, name, LinkedPrivate(name, body)),
    };
    register_local_no_arg_compound_function: {
        k: [CompoundFunctionPrefix(name, _, body, rest), ..], local_functions,
    } => {
        k: [rest, ..], local_functions: map::update(local_functions, name, LinkedPrivate(name, body)),
    };
    inspect_local_functions_with_parameters: {
        k: [Function(_, _, _, _), ..], arguments: [],
    } => { k: [Compiled(), ..] };
    inspect_local_function_without_parameters: {
        k: [FunctionWithoutParameters(_, _, _), ..], arguments: [],
    } => { k: [Compiled(), ..] };
    register_empty_unit_function: {
        k: [EmptyUnitFunctionPrefix(name, parameters, rest), ..], local_functions,
    } => {
        k: [rest, ..], local_functions: map::update(local_functions, name, LinkedFunction(name, parameters, Unit())),
    };
    enter_unit_script_list: { k: [UnitScriptPrefix(name, body, rest), ..], script_exports: _ } => {
        k: [SelectUnitEntry(UnitScriptPrefix(name, body, rest)), ..],
        script_exports: 1 + EntryScriptCount(rest),
    };
    #[k::requires(string::eq(ScriptEntryName(name), IdentifierText(entry)))]
    select_first_unit_script: {
        k: [SelectUnitEntry(UnitScriptPrefix(name, body, _)), ..], script_entry: entry, arguments: [],
    } => { k: [body, ..] };
    #[k::requires(string::ne(ScriptEntryName(name), IdentifierText(entry)))]
    skip_other_unit_script: {
        k: [SelectUnitEntry(UnitScriptPrefix(name, _, rest)), ..], script_entry: entry,
    } => { k: [SelectUnitEntry(rest), ..] };
    #[k::requires(string::eq(ScriptEntryName(name), IdentifierText(entry)))]
    select_last_unit_script: {
        k: [SelectUnitEntry(UnitScript(name, body)), ..], script_entry: entry, arguments: [],
    } => { k: [body, ..] };
    enter_record_program: { k: [RecordProgram(entry), ..] } => { k: [entry, ..] };
    storage_is_local_to_utxo: { k: [UtxoStorageWithEntry(_, _, entry), ..], utxo_exports: _ } => {
        k: [entry, ..], utxo_exports: 1,
    };
    #[k::rule(priority = 25)]
    #[k::requires(string::ne(BindingDiagnostic(body), ""))]
    reject_annotated_script_literal: { k: [Script(_, _, body), ..] } => {
        k: [Reject(BindingDiagnostic(body)), ..],
    };
    #[k::rule(priority = 25)]
    #[k::requires(string::ne(BindingDiagnostic(body), ""))]
    reject_annotated_unit_literal: { k: [UnitScript(_, body), ..] } => {
        k: [Reject(BindingDiagnostic(body)), ..],
    };
    #[k::rule(priority = 26)]
    #[k::requires(string::ne(AnnotatedLiteralDiagnostic(returns, value), ""))]
    reject_script_result_literal: { k: [Script(_, returns, value), ..] } => {
        k: [Reject(AnnotatedLiteralDiagnostic(returns, value)), ..],
    } where value: Expr;
    #[k::rule(priority = 30)]
    reject_unbound_entry_return: { k: [Script(_, _, Variable(_))], locals: map::empty() } => {
        k: [Reject("type:entry:unbound-name")],
    };
    #[k::rule(priority = 30)]
    #[k::requires(value < 0)]
    reject_unsigned_negation_in_entry: {
        k: [Script(_, Unsigned8(), value)],
    } => {
        k: [Reject("type:entry:unsigned-negation")],
    } where value: Int;
    #[k::rule(priority = 30)]
    #[k::requires(value > 255)]
    reject_unsigned_overflow_in_entry: {
        k: [Script(_, Unsigned8(), value)],
    } => {
        k: [Reject("type:entry:integer-literal-out-of-range")],
    } where value: Int;
    invoke: {
        k: [Script(_, returns, body), ..], arguments: [], script_exports, return_type: _,
    } => {
        k: [body, ..], script_exports: k::builtin::int::max(script_exports, 1), return_type: returns,
    };
    invoke_unit: { k: [UnitScript(_, body), ..], arguments: [], script_exports: _ } => { k: [body, ..], script_exports: 1 };
    invoke_empty: { k: [EmptyScript(_), ..], arguments: [], script_exports: _ } => { k: [Unit(), ..], script_exports: 1 };
    if_true: { k: [Conditional(true, yes, _), ..], locals } => {
        k: [yes, Restore(locals), ..],
    };
    if_false: { k: [Conditional(false, _, no), ..], locals } => {
        k: [no, Restore(locals), ..],
    };
    else_if_true: { k: [ElseIf(true, yes, _), ..], locals } => {
        k: [yes, Restore(locals), ..],
    };
    else_if_false: { k: [ElseIf(false, _, no), ..] } => { k: [no, ..] };
    if_then_true: { k: [IfThen(true, yes), ..], locals } => {
        k: [yes, Restore(locals), ..],
    };
    if_then_false: { k: [IfThen(false, _), ..] } => { k: [Unit(), ..] };
    restore_scope: { k: [value, Restore(saved), ..], locals: _ } => {
        k: [value, ..], locals: saved,
    } where value: Value;
    block_sequence: { k: [Then(first, rest), ..] } => { k: [first, Next(rest), ..] };
    next_statement: { k: [Unit(), Next(rest), ..] } => { k: [rest, ..] };
    discard_value: { k: [Discard(value), ..] } => {
        k: [Unit(), ..],
    } where value: Value;
    mutable_binding: { k: [BindMut(name, value), ..] } => { k: [Bind(name, value), ..] }
    where value: Value;
    bind_local: { k: [Bind(name, value), ..], locals, values, next_slot } => {
        k: [Unit(), ..],
        locals: map::update(locals, name, next_slot),
        values: map::update(values, next_slot, value),
        next_slot: next_slot + 1,
    } where value: Value;
    normalize_mutable_annotation: {
        k: [BindAnnotatedMut(name, annotation, value), ..],
    } => { k: [BindAnnotated(name, annotation, value), ..] };
    bind_annotated_boolean: {
        k: [BindAnnotated(name, ScriptReturn::Boolean(), value), ..], next_slot, local_annotations,
    } => {
        k: [Bind(name, value), ..],
        local_annotations: map::update(local_annotations, next_slot, ScriptReturn::Boolean()),
    } where value: Bool;
    #[k::requires(FitsAnnotation(annotation, value))]
    bind_annotated_integer: {
        k: [BindAnnotated(name, annotation, value), ..], next_slot, local_annotations,
    } => {
        k: [Bind(name, value), ..], local_annotations: map::update(local_annotations, next_slot, annotation),
    } where value: Int;
    #[k::requires(IsIntegerAnnotation(annotation) && !FitsAnnotation(annotation, value))]
    annotated_arithmetic_overflow: {
        k: [BindAnnotated(_, annotation, value), ..],
    } => { k: [Expression::Error(), ..] } where value: Int;
    read_local: { k: [Variable(name), ..], locals: { name -> slot, .. }, values: { slot -> value, .. } } => {
        k: [value, ..],
    };
    #[k::rule(priority = 40)]
    #[k::requires(IsIntegerAnnotation(annotation) && !FitsAnnotation(annotation, value))]
    annotated_assignment_overflow: {
        k: [Assign(name, value), ..], locals: { name -> slot, .. },
        local_annotations: { slot -> annotation, .. },
    } => { k: [Expression::Error(), ..] } where value: Int;
    assign_local: { k: [Assign(name, value), ..], locals: { name -> slot, .. }, values } => {
        k: [Unit(), ..], values: map::update(values, slot, value),
    } where value: Value;
    while_test: { k: [While(condition, body), ..] } => {
        k: [TestLoop(condition, condition, body), ..],
    };
    while_continue: { k: [TestLoop(true, condition, body), ..], locals } => {
        k: [body, Restore(locals), Next(While(condition, body)), ..],
    };
    while_done: { k: [TestLoop(false, _, _), ..] } => { k: [Unit(), ..] };
}

#[k::function(total, internal)]
pub fn CountYields(body: k::Term<MainBody>) -> k::Term<Int>;

k::equations! {
    for CountYields;
    use AssignmentSyntax::Assign;
    use ConstructorBody::*;
    count_yield: (Yield(next)) => 1 + CountYields(next);
    count_trailing_yield: (YieldLast()) => 1;
    count_abi_yield: (YieldAbi(_, next)) => 1 + CountYields(next);
    count_trailing_abi_yield: (YieldAbiLast(_)) => 1;
    count_branch_yields: (ConstructorBranch(_, yes, no)) => CountYields(yes) + CountYields(no);
    count_assignment: (Set(_, next)) => CountYields(next);
    count_final_assignment: (Assign(_, _)) => 0;
    count_return: (Return()) => 0;
}

k::rules! {
    for Machine;
    use AssignmentSyntax::Assign;
    use ConstructorBody::*;
    use ConstructorDeclaration::Main;
    use ConstructorList::More;
    use Control::*;
    use Declaration::*;
    use Expression::Variable;
    use ScriptBody::Done;

    spawn_with_storage: {
        k: [StoredCoroutineScript(ty, fields, ctor, body, method, _, handle, ty, ctor, caller), ..],
        arguments: [], constructor_entry: k::id!("$no_constructor"), script_exports: _,
        utxo_exports: _, utxo_method_exports: _, public_methods: _,
    } => {
        k: [InitializeStorage(fields, Running(body, caller, handle, method)), ..],
        script_exports: 1, utxo_exports: 1, utxo_method_exports: 1, public_methods: 1,
    };
    inspect_empty_utxo: {
        k: [EmptyUtxo(_), ..], constructor_entry: k::id!("$no_constructor"), arguments: [], utxo_exports: _,
    } => {
        k: [Compiled(), ..], utxo_exports: 1,
    };
    #[k::rule(priority = 40)]
    inspect_stored_utxo: {
        k: [StoredUtxo(_, _, _), ..], constructor_entry: k::id!("$no_constructor"), arguments: [], utxo_exports: _,
    } => {
        k: [Compiled(), ..], utxo_exports: 1,
    };
    invoke_constructor: { k: [StoredUtxo(_, fields, constructors), ..], arguments: [], utxo_exports: _ } => {
        k: [InitializeStorage(fields, SelectConstructor(constructors)), ..], utxo_exports: 1,
    };
    init_one_field: { k: [InitializeStorage(StorageDeclarations::Last(name), start), ..], storage_slots, storage } => {
        k: [start, ..],
        storage_slots: map::update(storage_slots, name, map::size(storage)),
        storage: map::update(storage, map::size(storage), 0),
    };
    init_more_fields: { k: [InitializeStorage(StorageDeclarations::More(name, rest), start), ..], storage_slots, storage } => {
        k: [InitializeStorage(rest, start), ..],
        storage_slots: map::update(storage_slots, name, map::size(storage)),
        storage: map::update(storage, map::size(storage), 0),
    };
    select_last_constructor: {
        k: [SelectConstructor(Main(name, body)), ..], constructor_entry: name,
    } => {
        k: [Running(body, Done(), name, name), ..],
    };
    select_first_constructor: {
        k: [SelectConstructor(More(Main(name, body), _)), ..], constructor_entry: name,
    } => {
        k: [Running(body, Done(), name, name), ..],
    };
    #[k::rule(owise)]
    skip_other_constructor: { k: [SelectConstructor(More(Main(_, body), rest)), ..], yield_index } => {
        k: [SelectConstructor(rest), ..], yield_index: yield_index + CountYields(body),
    };
    trailing_yield: { k: [Running(YieldLast(), caller, handle, method), ..] } => {
        k: [Running(Yield(Return()), caller, handle, method), ..],
    };
    final_storage_assignment: { k: [Running(Assign(name, value), caller, handle, method), ..] } => {
        k: [StoreField(value, name, Running(Return(), caller, handle, method)), ..],
    };
    evaluate_storage_assignment: { k: [Running(Set(Assign(name, value), next), caller, handle, method), ..] } => {
        k: [StoreField(value, name, Running(next, caller, handle, method)), ..],
    };
    write_storage: { k: [StoreField(value, name, rest), ..], storage_slots: { name -> slot, .. }, storage } => {
        k: [rest, ..], storage: map::update(storage, slot, value),
    } where value: Int;
    #[k::rule(owise)]
    read_storage: { k: [Variable(name), ..], storage_slots: { name -> slot, .. }, storage: { slot -> value, .. } } => {
        k: [value, ..],
    };
}

#[k::function(partial, internal)]
pub fn RuntimeScriptBody(script: k::Term<Program>) -> k::Term<Block>;

k::equations! {
    for RuntimeScriptBody;
    runtime_script_body: (Declaration::Script(_, _, body)) => body;
}

k::rules! {
    for Machine;
    use Control::{InvokeRuntimeScript, RegisterRuntimeScripts, SelectScript};
    use Declaration::{CardanoBlockHeightImport, Script};
    use RuntimeScriptDeclaration::MoreRuntimeScripts;
    use Expression::{BlockHeight, CallImported};
    use Name::Named;

    import_block_height: { k: [CardanoBlockHeightImport(entry), ..] } => {
        k: [RegisterRuntimeScripts(entry), ..],
    };
    register_runtime_script_prefix: {
        k: [RegisterRuntimeScripts(MoreRuntimeScripts(Named(name), returns, body, rest)), ..],
        runtime_scripts, script_exports,
    } => {
        k: [RegisterRuntimeScripts(rest), ..],
        runtime_scripts: map::update(runtime_scripts, name, Script(Named(name), returns, body)),
        script_exports: script_exports + 1,
    };
    register_last_runtime_script: {
        k: [RegisterRuntimeScripts(Script(Named(name), returns, body)), ..],
        runtime_scripts, script_exports,
    } => {
        k: [InvokeRuntimeScript(), ..],
        runtime_scripts: map::update(runtime_scripts, name, Script(Named(name), returns, body)),
        script_exports: script_exports + 1,
    };
    invoke_runtime_script: {
        k: [InvokeRuntimeScript(), ..], script_entry: name,
        runtime_scripts: { name -> script, .. },
    } => { k: [SelectScript(script), ..] };
    #[k::rule(priority = 45)]
    call_runtime_script: {
        k: [CallImported(name), ..], runtime_scripts: { name -> script, .. }, locals,
    } => { k: [RuntimeScriptBody(script), effects::EffectControl::FinishRoutine(locals), ..], locals: map::empty() };
    #[k::requires(map::size(runtime_scripts) > 0)]
    read_block_height: {
        k: [BlockHeight(), ..], runtime_scripts, block_height_calls,
    } => { k: [0, ..], block_height_calls: block_height_calls + 1 };
}

k::rules! {
    for Machine;
    use ConstructorSyntax::WithPrivate;
    use Control::{Compiled, Consumed, FinishConstructor};
    use Declaration::ConstructorOnlyUtxo;
    use ImportedScript::LocalScript;
    use Name::Named;
    use PlainConstructorSyntax::ConstructorBlock;
    use UnitValue::Unit;

    #[k::rule(priority = 40)]
    inspect_constructor_only_utxo: {
        k: [ConstructorOnlyUtxo(_, _), ..],
        constructor_entry: k::id!("$no_constructor"), arguments: [], utxo_exports: _,
    } => { k: [Compiled(), ..], utxo_exports: 1 };
    invoke_constructor_block: {
        k: [ConstructorOnlyUtxo(_, ConstructorBlock(name, body)), ..],
        constructor_entry: name, arguments: [], utxo_exports: _,
    } => { k: [body, FinishConstructor(), ..], utxo_exports: 1 };
    invoke_constructor_with_private_function: {
        k: [ConstructorOnlyUtxo(_, WithPrivate(function, helper, ConstructorBlock(name, body))), ..],
        constructor_entry: name, arguments: [], utxo_exports: _, local_script: _,
    } => {
        k: [body, FinishConstructor(), ..], utxo_exports: 1,
        local_script: LocalScript(Named(function), helper),
    };
    finish_constructor_block: { k: [Unit(), FinishConstructor(), ..] } => {
        k: [Consumed(), ..],
    };
}

k::rules! {
    for Machine;
    use ConstructorBody::{Return, YieldAbi, YieldAbiLast};
    use ConstructorCaller::SelectYieldedMethod;
    use Control::*;
    use Declaration::{AbiResumingUtxo, MethodAbi};
    use ParameterSyntax::Signed32;
    use ScriptBody::Done;
    use UnitValue::Unit;

    #[k::rule(priority = 40)]
    inspect_abi_constructor: {
        k: [MethodAbi(abi, method, AbiResumingUtxo(_, _, _, _, abi, method)), ..],
        constructor_entry: k::id!("$no_constructor"), arguments: [], utxo_exports: _, utxo_method_exports: _,
    } => { k: [Compiled(), ..], utxo_exports: 1, utxo_method_exports: 1 };
    prepare_abi_constructor: {
        k: [MethodAbi(abi, method, AbiResumingUtxo(ty, ctor, parameter, body, abi, method)), ..],
        constructor_entry: ctor, constructor_abi_methods, utxo_exports: _, utxo_method_exports: _,
    } => {
        k: [BindParameter(Signed32(parameter)), StartAbiConstructor(body, ty, method), ..],
        constructor_abi_methods: map::update(constructor_abi_methods, abi, method),
        utxo_exports: 1, utxo_method_exports: 1,
    };
    start_abi_constructor: {
        k: [Unit(), StartAbiConstructor(body, ty, method), ..], arguments: [],
    } => { k: [Running(body, SelectYieldedMethod(), ty, method), ..] };
    trailing_abi_yield: { k: [Running(YieldAbiLast(abi), caller, handle, method), ..] } => {
        k: [Running(YieldAbi(abi, Return()), caller, handle, method), ..],
    };
    yield_with_abi: {
        k: [Running(YieldAbi(abi, body), caller, handle, method), ..],
        constructor_abi_methods: { abi -> _yielded_method, .. }, yield_index, public_methods, active_methods: _,
    } => {
        k: [Suspended(body, caller, handle, method), ..],
        yield_index: yield_index + 1, active_methods: public_methods + 1,
    };
    #[k::rule(priority = 40)]
    observe_constructor_suspension: {
        k: [Suspended(body, SelectYieldedMethod(), _, _), ..],
        method_entry: k::id!("$no_method"),
    } => { k: [Live(body), ..] };
    resume_from_yielded_abi_method: {
        k: [Suspended(body, SelectYieldedMethod(), handle, method), ..],
        method_entry: method, active_methods: 1,
    } => {
        k: [Running(body, Done(), handle, method), ..], active_methods: 0,
    };
    finish_abi_constructor_without_suspension: {
        k: [Running(Return(), SelectYieldedMethod(), _, _), ..],
        method_entry: k::id!("$no_method"),
    } => { k: [Consumed(), ..] };
}

k::rules! {
    for Machine;
    use AssignmentSyntax::Assign;
    use ConstructorBody::{ConstructorBranch, Return};
    use ConstructorDeclaration::Main;
    use ConstructorList::More;
    use Control::*;
    use Declaration::{EventAbi, MethodAbi, TestedPublicUtxo};
    use Expression::{ConstructHandle, Disclose, PublicCall, ResumeMethod, Variable};
    use ParameterList::Last;
    use TestConstructorCaller::{FinishResume, ReturnHandle};
    use UnitValue::Unit;
    use UtxoValue::UtxoHandle;

    register_method_abi_for_tests: {
        k: [MethodAbi(abi, method, EventAbi(event_abi, event, entry)), ..],
        constructor_abi_methods,
    } => {
        k: [EventAbi(event_abi, event, entry), ..],
        constructor_abi_methods: map::update(constructor_abi_methods, abi, method),
    };
    select_public_utxo_test: {
        k: [SelectScript(TestedPublicUtxo(ty, fields, resume, constructors, method,
            parameter, returns, body, abi, abi_method, tests)), ..],
        tested_utxo: _, utxo_exports: _, utxo_method_exports: _,
    } => {
        k: [LookupNamedTest(tests), ..], utxo_exports: 1, utxo_method_exports: 3,
        tested_utxo: TestedPublicUtxo(ty, fields, resume, constructors, method,
            parameter, returns, body, abi, abi_method, tests),
    };

    construct_test_utxo: {
        k: [ConstructHandle(ty, name), ..], saved_constructor: UnusedConstructor(),
        tested_utxo: TestedPublicUtxo(ty, fields, resume, constructors, _, _, _, _, _, _, _),
        public_methods: _,
    } => {
        k: [InitializeStorage(fields, SelectTestConstructor(constructors, name, ty, resume)), ..],
        public_methods: 2,
    };
    select_first_test_constructor: {
        k: [SelectTestConstructor(More(Main(name, body), _), name, ty, resume), ..],
    } => { k: [Running(body, ReturnHandle(), ty, resume), ..] };
    select_last_test_constructor: {
        k: [SelectTestConstructor(Main(name, body), name, ty, resume), ..],
    } => { k: [Running(body, ReturnHandle(), ty, resume), ..] };
    #[k::rule(owise)]
    skip_other_test_constructor: {
        k: [SelectTestConstructor(More(Main(_, body), rest), name, ty, resume), ..], yield_index,
    } => {
        k: [SelectTestConstructor(rest, name, ty, resume), ..],
        yield_index: yield_index + CountYields(body),
    };

    evaluate_constructor_branch: {
        k: [Running(ConstructorBranch(condition, yes, no), caller, handle, method), ..],
    } => {
        k: [condition, ChooseConstructorBranch(yes, no, caller, handle, method), ..],
    };
    constructor_branch_true: {
        k: [true, ChooseConstructorBranch(yes, _, caller, handle, method), ..],
    } => { k: [Running(yes, caller, handle, method), ..] };
    constructor_branch_false: {
        k: [false, ChooseConstructorBranch(yes, no, caller, handle, method), ..], yield_index,
    } => {
        k: [Running(no, caller, handle, method), ..],
        yield_index: yield_index + CountYields(yes),
    };

    return_suspended_handle: {
        k: [Suspended(body, ReturnHandle(), ty, _), ..], saved_constructor: _,
    } => { k: [UtxoHandle(ty), ..], saved_constructor: Live(body) };
    return_consumed_handle: {
        k: [Running(Return(), ReturnHandle(), ty, _), ..],
        saved_constructor: _, yield_index: _, active_methods: _,
    } => {
        k: [UtxoHandle(ty), ..], saved_constructor: Consumed(), yield_index: 0, active_methods: 0,
    };
    resolve_resume_receiver: {
        k: [ResumeMethod(receiver, method), ..],
    } => { k: [ResumeHandle(Variable(receiver), method), ..] };
    resume_test_utxo: {
        k: [ResumeHandle(UtxoHandle(ty), method), ..], saved_constructor: Live(body),
        tested_utxo: TestedPublicUtxo(ty, _, method, _, _, _, _, _, _, _, _),
        active_methods: _,
    } => {
        k: [Running(body, FinishResume(), ty, method), ..],
        saved_constructor: Consumed(), active_methods: 0,
    };
    resume_consumed_handle: {
        k: [ResumeHandle(UtxoHandle(ty), method), ..], saved_constructor: Consumed(),
        tested_utxo: TestedPublicUtxo(ty, _, method, _, _, _, _, _, _, _, _),
    } => { k: [ResumeSpent(), ..] };
    suspend_after_public_resume: {
        k: [Suspended(body, FinishResume(), _, _), ..], saved_constructor: _,
    } => { k: [Unit(), ..], saved_constructor: Live(body) };
    consume_after_public_resume: {
        k: [Running(Return(), FinishResume(), _, _), ..], saved_constructor: _, yield_index: _, active_methods: _,
    } => { k: [Unit(), ..], saved_constructor: Consumed(), yield_index: 0, active_methods: 0 };

    evaluate_public_argument: {
        k: [PublicCall(UtxoHandle(ty), method, argument), ..],
    } => { k: [PublicMethodArgument(ty, method, argument), ..] };
    enter_public_method: {
        k: [PublicMethodArgument(ty, method, argument), ..],
        tested_utxo: TestedPublicUtxo(ty, _, _, _, method, parameter, _, body, _, _, _),
        locals, arguments: [], in_public_method: false,
    } => {
        k: [BindParameters(Last(parameter), body), Restore(locals), FinishPublicMethod(), ..],
        arguments: [argument], locals: map::empty(), in_public_method: true,
    } where argument: Value;
    finish_public_method: {
        k: [value, FinishPublicMethod(), ..], in_public_method: true,
    } => { k: [value, ..], in_public_method: false } where value: Value;
    #[k::rule(owise)]
    write_public_storage: {
        k: [Assign(name, value), ..], in_public_method: true,
        storage_slots: { name -> slot, .. }, storage,
    } => { k: [Unit(), ..], storage: map::update(storage, slot, value) } where value: Int;
    disclose_runtime_value: {
        k: [Disclose(value), ..],
    } => { k: [value, ..] } where value: Value;
}

k::rules! {
    for Machine;
    use Control::{Compiled, InspectResourceScript};
    use Declaration::*;

    inspect_empty_utxo_declaration: {
        k: [EmptyUtxoPrefix(_, entry), ..], inspect_module: true, utxo_exports: _,
    } => { k: [entry, ..], utxo_exports: 1 };
    inspect_abi_guard_script: {
        k: [I32MethodAbi(_, _, ScriptWithParameters(name, parameters, returns, Branch::IfAbi(_, _, _, _))), ..],
        inspect_module: true,
    } => {
        k: [InspectResourceScript(ScriptWitName(name),
            ResourceSignature(parameters, string::concat("result:", AnnotationName(returns)))), ..],
    };
    inspect_resource_unit_script: {
        k: [EmptyScriptWithParameters(name, parameters), ..], inspect_module: true,
    } => {
        k: [InspectResourceScript(ScriptWitName(name), ResourceSignature(parameters, "result:unit")), ..],
    };
    finish_resource_script_inspection: {
        k: [InspectResourceScript(name, signature), ..], script_exports: _, resource_script_signatures,
    } => {
        k: [Compiled(), ..], script_exports: 1,
        resource_script_signatures: map::update(resource_script_signatures, name, signature),
    };
}

#[k::function(partial, internal)]
pub fn ScriptWitName(name: k::Term<ScriptName>) -> k::Term<string::String>;

k::equations! {
    for ScriptWitName;
    main_script_wit_name: (Name::Main()) => "main";
    named_script_wit_name: (Name::Named(name)) => RecordWitName(name);
}

#[k::function(partial, internal)]
pub fn ResourceSignature(
    parameters: k::Term<Parameters>,
    result: k::Term<string::String>,
) -> k::Term<List<string::String>>;

k::equations! {
    for ResourceSignature;
    use ParameterList::*;
    last_resource_parameter: (Last(parameter), result) =>
        list::concat(list::item(ResourceParameterDescription(parameter)), list::item(result));
    next_resource_parameter: (More(parameter, remaining), result) =>
        list::concat(list::item(ResourceParameterDescription(parameter)), ResourceSignature(remaining, result));
}

#[k::function(partial, internal)]
pub fn ResourceParameterDescription(parameter: k::Term<Parameter>) -> k::Term<string::String>;

k::equations! {
    for ResourceParameterDescription;
    use ParameterSyntax::*;
    generic_resource_parameter: (GenericUtxo(name)) =>
        string::concat(RecordWitName(name), ":borrow:starstream:std/builtin.utxo");
    contextual_utxo_parameter: (ContextualUtxo()) => "utxo:borrow:starstream:std/builtin.utxo";
    concrete_resource_parameter: (NamedType(name, ty)) =>
        string::concat(RecordWitName(name),
            string::concat(":borrow:starstream:self/", string::concat(RecordWitName(ty), ".utxo")));
}

k::rules! {
    for Machine;
    use Control::*;
    use Declaration::*;
    use ParameterList::*;
    use RecordArgument::RecordValue;
    use VariantValueSyntax::VariantValue;
    use StatementSyntax::Bind;
    use UnitValue::Unit;

    invoke_with_parameters: { k: [ScriptWithParameters(_, parameters, returns, body), ..], script_exports, return_type: _ } => {
        k: [BindParameters(parameters, body), ..], script_exports: k::builtin::int::max(script_exports, 1), return_type: returns,
    };
    invoke_unit_with_parameters: { k: [UnitScriptWithParameters(_, parameters, body), ..], script_exports: _ } => {
        k: [BindParameters(parameters, body), ..], script_exports: 1,
    };
    bind_more_parameters: { k: [BindParameters(More(parameter, remaining), body), ..] } => {
        k: [BindParameter(parameter), BindParameters(remaining, body), ..],
    };
    bind_last_parameter: { k: [BindParameters(Last(parameter), body), ..] } => {
        k: [BindParameter(parameter), EnterBody(body), ..],
    };
    after_parameter: { k: [Unit(), BindParameters(parameters, body), ..] } => {
        k: [BindParameters(parameters, body), ..],
    };
    enter_body: { k: [Unit(), EnterBody(body), ..], arguments: [] } => {
        k: [body, ..],
    };
    bool_argument: {
        k: [BindParameter(ParameterSyntax::Bool(name)), ..], arguments: [value, remaining @ ..],
    } => {
        k: [Bind(name, value), ..], arguments: remaining,
    } where value: Bool;
    #[k::requires(value >= -2147483648 && value <= 2147483647)]
    signed32_argument: {
        k: [BindParameter(ParameterSyntax::Signed32(name)), ..], arguments: [value, remaining @ ..],
    } => {
        k: [Bind(name, value), ..], arguments: remaining,
    } where value: Int;
    #[k::requires(FitsSigned64(value))]
    signed64_argument: {
        k: [BindParameter(ParameterSyntax::Signed64(name)), ..], arguments: [value, remaining @ ..],
    } => {
        k: [Bind(name, value), ..], arguments: remaining,
    } where value: Int;
    #[k::requires(value >= 0 && value <= 255)]
    unsigned8_argument: {
        k: [BindParameter(ParameterSyntax::Unsigned8(name)), ..], arguments: [value, remaining @ ..],
    } => {
        k: [Bind(name, value), ..], arguments: remaining,
    } where value: Int;
    #[k::requires(ShapeFits(shape, value))]
    composed_argument: {
        k: [BindParameter(ParameterSyntax::ComposedType(name, shape)), ..],
        arguments: [value, remaining @ ..],
    } => { k: [Bind(name, value), ..], arguments: remaining } where value: Value;
    #[k::requires(VariantCaseFits(cases, case, payload))]
    variant_argument: {
        k: [BindParameter(ParameterSyntax::NamedType(name, ty)), ..],
        arguments: [VariantValue(ty, case, payload), remaining @ ..],
        variant_definitions: { ty -> cases, .. },
    } => { k: [Bind(name, VariantValue(ty, case, payload)), ..], arguments: remaining };
    #[k::requires(RecordFieldCount(definition) == map::size(fields) && RecordFieldsFit(definition, fields))]
    record_argument: {
        k: [BindParameter(ParameterSyntax::NamedType(name, ty)), ..],
        arguments: [RecordValue(fields), remaining @ ..],
        record_definitions: { ty -> definition, .. },
    } => { k: [Bind(name, RecordValue(fields)), ..], arguments: remaining };
}

k::rules! {
    for Machine;
    use Control::*;
    use UnitValue::*;

    observe_true: { k: [true], outcome: "" } => { outcome: "true" };
    observe_false: { k: [false], outcome: "" } => { outcome: "false" };
    observe_unit: { k: [Unit()], outcome: "" } => { outcome: "unit" };
    observe_compiled: { k: [Compiled()], outcome: "" } => { outcome: "compiled" };
    observe_diagnostic: { k: [Reject(reason)], diagnostic: "" } => { diagnostic: reason };
    #[k::requires(IsIntegerAnnotation(returns))]
    observe_integer: { k: [value], outcome: "", return_type: returns } => {
        outcome: string::concat(AnnotationName(returns), string::concat(":", string::from_int(value))),
    } where value: Int;
    observe_trap: { k: [Trap()], outcome: "", storage, yield_index, active_methods: _, multi_utxo_outputs: _ } => {
        outcome: "trap", multi_utxo_outputs: map::empty(), storage: map::empty(), yield_index: 0, active_methods: 0,
    };
    observe_live: { k: [Live(_)], outcome: "" } => { outcome: "suspended" };
    observe_consumed: { k: [Consumed()], outcome: "", yield_index, active_methods: _ } => {
        outcome: "consumed", yield_index: 0, active_methods: 0,
    };
    observe_spent_handle: { k: [InvalidCall()], outcome: "", yield_index, storage, active_methods: _ } => {
        outcome: "spent-handle", yield_index: 0, storage: map::empty(), active_methods: 0,
    };
}

#[k::function(total, internal)]
pub fn FitsSigned64(value: k::Term<Int>) -> k::Term<Bool> {
    value >= -9223372036854775808 && value <= 9223372036854775807
}

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn IdentifierText(name: k::Term<Id>) -> k::Term<string::String>;

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn RadixTokenText(token: k::Term<RadixToken>) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn RadixIsNegative(text: k::Term<string::String>) -> k::Term<Bool> {
    string::eq(string::substr(text, 0, 1), "-")
}

#[k::function(total, internal)]
pub fn RadixPrefixBase(prefix: k::Term<string::String>) -> k::Term<Int> {
    if string::eq(prefix, "0x") {
        16
    } else if string::eq(prefix, "0o") {
        8
    } else {
        2
    }
}

#[k::function(partial, internal)]
pub fn RadixMagnitude(text: k::Term<string::String>, start: k::Term<Int>) -> k::Term<Int> {
    AccumulateRadixDigits(
        text,
        start + 2,
        RadixPrefixBase(string::substr(text, start, start + 2)),
        0,
    )
}

#[k::function(total, internal)]
pub fn RadixDigit(code: k::Term<Int>) -> k::Term<Int> {
    if code <= 57 {
        code - 48
    } else if code <= 70 {
        code - 55
    } else {
        code - 87
    }
}

#[k::function(partial, internal)]
pub fn AccumulateRadixDigits(
    text: k::Term<string::String>,
    position: k::Term<Int>,
    base: k::Term<Int>,
    accumulated: k::Term<Int>,
) -> k::Term<Int>;

k::equations! {
    for AccumulateRadixDigits;
    #[k::requires(position >= 0 && position < string::length(text))]
    accumulate_radix_digit: (text, position, base, accumulated) =>
        AccumulateRadixDigits(text, position + 1, base,
            accumulated * base + RadixDigit(string::ord(string::substr(text, position, position + 1))));
    #[k::requires(position == string::length(text))]
    finish_radix_digits: (text, position, _, accumulated) => accumulated;
}

#[k::function(partial, internal)]
pub fn RadixValue(text: k::Term<string::String>) -> k::Term<Int> {
    if RadixIsNegative(text) {
        0 - RadixMagnitude(text, 1)
    } else {
        RadixMagnitude(text, 0)
    }
}

#[k::function(total, internal)]
pub fn FitsAnnotation(annotation: k::Term<LocalAnnotation>, value: k::Term<Int>) -> k::Term<Bool>;

k::equations! {
    for FitsAnnotation;
    use ScriptReturn::*;
    signed8_annotation_range: (Signed8(), value) => value >= -128 && value <= 127;
    signed16_annotation_range: (Signed16(), value) => value >= -32768 && value <= 32767;
    signed32_annotation_range: (Signed32(), value) => value >= -2147483648 && value <= 2147483647;
    signed64_annotation_range: (Signed64(), value) => FitsSigned64(value);
    unsigned8_annotation_range: (Unsigned8(), value) => value >= 0 && value <= 255;
    unsigned16_annotation_range: (Unsigned16(), value) => value >= 0 && value <= 65535;
    unsigned32_annotation_range: (Unsigned32(), value) => effects::FitsUnsigned32(value);
    unsigned64_annotation_range: (Unsigned64(), value) => unsigned_utxo::FitsUnsigned64(value);
    boolean_annotation_has_no_integer_range: (Boolean(), _) => false;
}

#[k::function(total, internal)]
pub fn AnnotationName(annotation: k::Term<LocalAnnotation>) -> k::Term<string::String>;

k::equations! {
    for AnnotationName;
    use ScriptReturn::*;
    boolean_annotation_name: (Boolean()) => "bool";
    signed8_annotation_name: (Signed8()) => "i8";
    signed16_annotation_name: (Signed16()) => "i16";
    signed32_annotation_name: (Signed32()) => "i32";
    signed64_annotation_name: (Signed64()) => "i64";
    unsigned8_annotation_name: (Unsigned8()) => "u8";
    unsigned16_annotation_name: (Unsigned16()) => "u16";
    unsigned32_annotation_name: (Unsigned32()) => "u32";
    unsigned64_annotation_name: (Unsigned64()) => "u64";
}

#[k::function(partial, internal)]
pub fn RecordWitName(name: k::Term<Id>) -> k::Term<string::String> {
    WitName(IdentifierText(name), 0, false, "")
}

#[k::function(partial, internal)]
pub fn VariantSchema(cases: k::Term<VariantCases>) -> k::Term<List<string::String>>;

k::equations! {
    for VariantSchema;
    use VariantCaseList::*;
    variant_schema_last: (Last(case)) => list::item(VariantCaseLabel(case));
    variant_schema_trailing: (Trailing(case)) => list::item(VariantCaseLabel(case));
    variant_schema_more: (More(case, rest)) =>
        list::concat(list::item(VariantCaseLabel(case)), VariantSchema(rest));
}

#[k::function(partial, internal)]
pub fn VariantCaseLabel(case: k::Term<VariantCase>) -> k::Term<string::String>;

k::equations! {
    for VariantCaseLabel;
    use VariantCaseSyntax::*;
    variant_unit_label: (Unit(name)) => RecordWitName(name);
    variant_positional_label: (Positional(name, annotation)) =>
        string::concat(RecordWitName(name),
            string::concat(":tuple<", string::concat(ShapeName(annotation), ">")));
    variant_named_fields_label: (Fields(name, fields)) =>
        string::concat(RecordWitName(name),
            string::concat(":tuple<", string::concat(RecordTupleMembers(fields), ">")));
}

#[k::function(total, internal)]
pub fn VariantPatternMatches(ty: k::Term<VariantPatternType>, actual: k::Term<Id>)
-> k::Term<Bool>;

k::equations! {
    for VariantPatternMatches;
    use VariantPatternTypeSyntax::*;
    match_option_type: (OptionName(), actual) => IsOptionTag(actual);
    match_result_type: (ResultName(), actual) => IsResultTag(actual);
    match_named_type: (Named(name), actual) => string::eq(IdentifierText(name), IdentifierText(actual));
}

#[k::function(partial, internal)]
pub fn VariantCaseFits(
    cases: k::Term<VariantCases>,
    name: k::Term<Id>,
    payload: k::Term<Value>,
) -> k::Term<Bool>;

k::equations! {
    for VariantCaseFits;
    use VariantCaseList::*;
    variant_last_fits: (Last(case), name, payload) => VariantMemberFits(case, name, payload);
    variant_trailing_fits: (Trailing(case), name, payload) => VariantMemberFits(case, name, payload);
    variant_more_fits: (More(case, rest), name, payload) =>
        VariantMemberFits(case, name, payload) || VariantCaseFits(rest, name, payload);
}

#[k::function(partial, internal)]
pub fn VariantMemberFits(
    case: k::Term<VariantCase>,
    name: k::Term<Id>,
    payload: k::Term<Value>,
) -> k::Term<Bool>;

k::equations! {
    for VariantMemberFits;
    use VariantCaseSyntax::{Fields, Positional, Unit};
    variant_unit_member_fits: (Unit(expected), name, UnitValue::Unit()) =>
        string::eq(IdentifierText(expected), IdentifierText(name));
    variant_positional_member_fits: (Positional(expected, annotation), name, payload) =>
        string::eq(IdentifierText(expected), IdentifierText(name)) && ShapeFits(annotation, payload);
    variant_named_fields_member_fits: (Fields(expected, fields), name, RecordArgument::RecordValue(values)) =>
        string::eq(IdentifierText(expected), IdentifierText(name)) &&
            RecordFieldCount(fields) == map::size(values) && RecordFieldsFit(fields, values);
    #[k::equation(owise)]
    invalid_variant_member: (_, _, _) => false;
}

#[k::function(partial, internal)]
pub fn RecordFieldLabel(
    field: k::Term<Id>,
    annotation: k::Term<TypeShape>,
) -> k::Term<string::String> {
    string::concat(
        RecordWitName(field),
        string::concat(":", ShapeName(annotation)),
    )
}

#[k::function(partial, internal)]
pub fn RecordTupleMembers(fields: k::Term<RecordFields>) -> k::Term<string::String>;

k::equations! {
    for RecordTupleMembers;
    use RecordFieldList::*;
    last_record_tuple_type: (Last(_, annotation)) => ShapeName(annotation);
    trailing_record_tuple_type: (Trailing(_, annotation)) => ShapeName(annotation);
    more_record_tuple_types: (More(_, annotation, rest)) =>
        string::concat(ShapeName(annotation), string::concat(",", RecordTupleMembers(rest)));
}

#[k::function(partial, internal)]
pub fn RecordSchema(fields: k::Term<RecordFields>) -> k::Term<List<string::String>>;

k::equations! {
    for RecordSchema;
    use RecordFieldList::*;
    schema_last_field: (Last(field, annotation)) => list::item(RecordFieldLabel(field, annotation));
    schema_trailing_field: (Trailing(field, annotation)) => list::item(RecordFieldLabel(field, annotation));
    schema_more_fields: (More(field, annotation, rest)) =>
        list::concat(list::item(RecordFieldLabel(field, annotation)), RecordSchema(rest));
}

#[k::function(total, internal)]
pub fn RecordFieldCount(fields: k::Term<RecordFields>) -> k::Term<Int>;

k::equations! {
    for RecordFieldCount;
    use RecordFieldList::*;
    count_last_field: (Last(_, _)) => 1;
    count_trailing_field: (Trailing(_, _)) => 1;
    count_more_fields: (More(_, _, rest)) => 1 + RecordFieldCount(rest);
}

#[k::function(partial, internal)]
pub fn RecordFieldsFit(
    definition: k::Term<RecordFields>,
    values: k::Term<Map<string::String, Value>>,
) -> k::Term<Bool>;

k::equations! {
    for RecordFieldsFit;
    use RecordFieldList::*;
    check_last_field: (Last(field, annotation), values) =>
        RecordFieldFits(RecordWitName(field), annotation, values);
    check_trailing_field: (Trailing(field, annotation), values) =>
        RecordFieldFits(RecordWitName(field), annotation, values);
    check_more_fields: (More(field, annotation, rest), values) =>
        RecordFieldFits(RecordWitName(field), annotation, values) && RecordFieldsFit(rest, values);
}

#[k::function(partial, internal)]
pub fn RecordFieldFits(
    field: k::Term<string::String>,
    annotation: k::Term<TypeShape>,
    values: k::Term<Map<string::String, Value>>,
) -> k::Term<Bool> {
    if map::in_keys(field, values) {
        ShapeFits(annotation, map::get(values, field))
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn RecordMemberFits(
    annotation: k::Term<LocalAnnotation>,
    value: k::Term<Value>,
) -> k::Term<Bool>;

k::equations! {
    for RecordMemberFits;
    #[k::equation(owise)]
    record_unsupported_member: (_, _) => false;
}

#[k::equation]
fn record_integer_member(
    annotation: LocalAnnotation,
    value: Int,
    k::term![RecordMemberFits(annotation, value)]: k::Term<Bool>,
) -> k::Term<Bool> {
    FitsAnnotation(annotation, value)
}

#[k::equation]
fn record_boolean_member(
    annotation: LocalAnnotation,
    value: Bool,
    k::term![RecordMemberFits(annotation, value)]: k::Term<Bool>,
) -> k::Term<Bool> {
    !IsIntegerAnnotation(annotation)
}

#[k::function(total, internal)]
pub fn IsIntegerAnnotation(annotation: k::Term<LocalAnnotation>) -> k::Term<Bool>;

k::equations! {
    for IsIntegerAnnotation;
    boolean_annotation_is_not_integer: (ScriptReturn::Boolean()) => false;
    #[k::equation(owise)]
    integer_annotation: (_) => true;
}

#[k::function(total, internal)]
pub fn IsUnsignedAnnotation(annotation: k::Term<LocalAnnotation>) -> k::Term<Bool>;

k::equations! {
    for IsUnsignedAnnotation;
    unsigned8_annotation: (ScriptReturn::Unsigned8()) => true;
    unsigned16_annotation: (ScriptReturn::Unsigned16()) => true;
    unsigned32_annotation: (ScriptReturn::Unsigned32()) => true;
    unsigned64_annotation: (ScriptReturn::Unsigned64()) => true;
    #[k::equation(owise)]
    non_unsigned_annotation: (_) => false;
}

#[k::function(total, internal)]
pub fn LiteralRangeDiagnostic(
    annotation: k::Term<LocalAnnotation>,
    value: k::Term<Int>,
    negative: k::Term<Bool>,
) -> k::Term<string::String> {
    if IsUnsignedAnnotation(annotation) && negative {
        "type:entry:unsigned-negation"
    } else if IsIntegerAnnotation(annotation) && !FitsAnnotation(annotation, value) {
        "type:entry:integer-literal-out-of-range"
    } else {
        ""
    }
}

#[k::function(total, internal)]
pub fn FirstDiagnostic(
    first: k::Term<string::String>,
    rest: k::Term<string::String>,
) -> k::Term<string::String> {
    if string::eq(first, "") { rest } else { first }
}

#[k::function(partial, internal)]
pub fn AnnotatedLiteralDiagnostic(
    annotation: k::Term<LocalAnnotation>,
    expression: k::Term<Expr>,
) -> k::Term<string::String>;

k::equations! {
    for AnnotatedLiteralDiagnostic;
    use Expression::Add;
    check_annotation_addends: (annotation, Add(lhs, rhs)) =>
        FirstDiagnostic(AnnotatedLiteralDiagnostic(annotation, lhs), AnnotatedLiteralDiagnostic(annotation, rhs));
    #[k::equation(owise)]
    no_literal_at_annotation: (_, _) => "";
}

#[k::equation(label = "check-radix-annotation")]
fn check_radix_annotation(
    annotation: LocalAnnotation,
    token: RadixToken,
    k::term![AnnotatedLiteralDiagnostic(annotation, token)]: k::Term<string::String>,
) -> k::Term<string::String> {
    LiteralRangeDiagnostic(
        annotation,
        RadixValue(RadixTokenText(token)),
        RadixIsNegative(RadixTokenText(token)),
    )
}

#[k::equation(label = "check-decimal-annotation")]
fn check_decimal_annotation(
    annotation: LocalAnnotation,
    value: Int,
    k::term![AnnotatedLiteralDiagnostic(annotation, value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    LiteralRangeDiagnostic(annotation, value, value < 0)
}

#[k::function(partial, internal)]
pub fn BindingDiagnostic(body: k::Term<Block>) -> k::Term<string::String>;

k::equations! {
    for BindingDiagnostic;
    use Branch::*;
    use Sequence::Then;
    use StatementSyntax::{BindAnnotated, BindAnnotatedMut, While};

    check_annotated_binding: (BindAnnotated(_, annotation, value)) => AnnotatedLiteralDiagnostic(annotation, value);
    check_annotated_mutable_binding: (BindAnnotatedMut(_, annotation, value)) => AnnotatedLiteralDiagnostic(annotation, value);
    check_binding_sequence: (Then(first, rest)) => FirstDiagnostic(BindingDiagnostic(first), BindingDiagnostic(rest));
    check_bindings_in_branches: (Conditional(_, yes, no)) => FirstDiagnostic(BindingDiagnostic(yes), BindingDiagnostic(no));
    check_bindings_in_else_if: (ElseIf(_, yes, no)) => FirstDiagnostic(BindingDiagnostic(yes), BindingDiagnostic(no));
    check_bindings_in_if: (IfThen(_, yes)) => BindingDiagnostic(yes);
    check_bindings_in_loop: (While(_, body)) => BindingDiagnostic(body);
    #[k::equation(owise)]
    no_annotated_binding: (_) => "";
}

#[k::function(partial, internal)]
pub fn EventName(abi: k::Term<Id>, event: k::Term<Id>) -> k::Term<string::String> {
    string::concat(
        WitName(IdentifierText(abi), 0, false, ""),
        string::concat("/", WitName(IdentifierText(event), 0, false, "")),
    )
}

#[k::function(partial, internal)]
pub fn EventArgument(
    parameter: k::Term<Parameter>,
    value: k::Term<Value>,
) -> k::Term<string::String>;

#[k::equation]
fn boolean_event_argument(
    value: Bool,
    k::term![EventArgument(ParameterSyntax::Bool(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":bool:", string::from_bool(value))
}

#[k::equation]
#[k::requires(value >= -2147483648 && value <= 2147483647)]
fn signed32_event_argument(
    value: Int,
    k::term![EventArgument(ParameterSyntax::Signed32(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":i32:", string::from_int(value))
}

#[k::equation]
#[k::requires(FitsSigned64(value))]
fn signed64_event_argument(
    value: Int,
    k::term![EventArgument(ParameterSyntax::Signed64(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":i64:", string::from_int(value))
}

#[k::equation]
#[k::requires(value >= 0 && value <= 255)]
fn unsigned8_event_argument(
    value: Int,
    k::term![EventArgument(ParameterSyntax::Unsigned8(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":u8:", string::from_int(value))
}

#[k::equation]
#[k::requires(token::FitsTokenWidth(64, value))]
fn unsigned64_event_argument(
    value: Int,
    k::term![EventArgument(ParameterSyntax::Unsigned64(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":u64:", string::from_int(value))
}

k::rules! {
    for Machine;
    use CallArgumentList::*;
    use Control::*;
    use EventDeclaration::{EmptySignature, Signature};
    use ParameterList::*;
    use StatementSyntax::{Emit, EmitEmpty};
    use UnitValue::Unit;

    lookup_event: {
        k: [Emit(event, arguments), ..], event_abis: { event -> signature, .. },
    } => {
        k: [PrepareEvent(event, signature, arguments), ..],
    };
    begin_event: {
        k: [PrepareEvent(event, Signature(abi, parameters), arguments), ..],
    } => {
        k: [EventArguments(arguments, parameters, EventName(abi, event)), ..],
    };
    lookup_empty_event: {
        k: [EmitEmpty(event), ..], event_abis: { event -> signature, .. },
    } => {
        k: [EmitEmptyWithSignature(event, signature), ..],
    };
    emit_empty_event: {
        k: [EmitEmptyWithSignature(event, EmptySignature(abi)), ..],
    } => {
        k: [RecordEvent(EventName(abi, event)), ..],
    };
    evaluate_event_argument: {
        k: [EventArguments(MoreArguments(first, rest), More(parameter, remaining), record), ..],
    } => {
        k: [first, AppendEventArgument(parameter, rest, remaining, record), ..],
    };
    append_event_argument: {
        k: [value, AppendEventArgument(parameter, arguments, parameters, record), ..],
    } => {
        k: [EventArguments(arguments, parameters, string::concat(record, EventArgument(parameter, value))), ..],
    } where value: Value;
    evaluate_last_event_argument: {
        k: [EventArguments(LastArgument(last), Last(parameter), record), ..],
    } => {
        k: [last, FinishEvent(parameter, record), ..],
    };
    finish_event: {
        k: [value, FinishEvent(parameter, record), ..],
    } => {
        k: [RecordEvent(string::concat(record, EventArgument(parameter, value))), ..],
    } where value: Value;
    record_event: { k: [RecordEvent(record), ..], events } => {
        k: [Unit(), ..], events: list::concat(events, list::item(record)),
    };
}

// WIT names lower ASCII letters and separate lowercase-to-uppercase boundaries.
// An underscore contributes a separator, which cannot be leading, doubled, or
// followed by a digit.
#[k::function(partial, internal)]
pub fn WitName(
    name: k::Term<string::String>,
    position: k::Term<Int>,
    previous_lowercase: k::Term<Bool>,
    result: k::Term<string::String>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn WitNameCharacter(
    name: k::Term<string::String>,
    position: k::Term<Int>,
    previous_lowercase: k::Term<Bool>,
    result: k::Term<string::String>,
    code: k::Term<Int>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn DropTrailingDash(name: k::Term<string::String>) -> k::Term<string::String>;

k::equations! {
    for WitName;

    #[k::requires(position >= 0 && position < string::length(name))]
    read_name_character: (name, position, previous_lowercase, result) =>
        WitNameCharacter(name, position, previous_lowercase, result,
            string::ord(string::substr(name, position, position + 1)));
    #[k::equation(owise)]
    finish_name: (_, _, _, result) => DropTrailingDash(result);
}

k::equations! {
    for WitNameCharacter;

    #[k::requires(code >= 65 && code <= 90)]
    uppercase_after_lowercase: (name, position, true, result, code) =>
        WitName(name, position + 1, false, string::concat(result, string::concat("-", string::chr(code + 32))));
    #[k::requires(code >= 65 && code <= 90)]
    uppercase_otherwise: (name, position, false, result, code) =>
        WitName(name, position + 1, false, string::concat(result, string::chr(code + 32)));
    #[k::requires(code >= 97 && code <= 122)]
    lowercase: (name, position, _, result, code) =>
        WitName(name, position + 1, true, string::concat(result, string::chr(code)));
    #[k::requires(code >= 48 && code <= 57 && string::eq(DropTrailingDash(result), ""))]
    leading_digit: (name, position, _, result, code) =>
        WitName(name, position + 1, false, string::concat("x", string::chr(code)));
    #[k::requires(code >= 48 && code <= 57 && string::ne(DropTrailingDash(result), ""))]
    digit: (name, position, _, result, code) =>
        WitName(name, position + 1, false, string::concat(DropTrailingDash(result), string::chr(code)));
    #[k::requires(code == 95 && string::ne(result, ""))]
    separator: (name, position, _, result, code) =>
        WitName(name, position + 1, false, string::concat(DropTrailingDash(result), "-"));
    #[k::equation(owise)]
    skip_character: (name, position, _, result, _) => WitName(name, position + 1, false, result);
}

k::equations! {
    for DropTrailingDash;

    #[k::requires(string::length(name) > 0 &&
        string::eq(string::substr(name, string::length(name) - 1, string::length(name)), "-"))]
    trim: (name) => string::substr(name, 0, string::length(name) - 1);
    #[k::equation(owise)]
    keep: (name) => name;
}

k::rules! {
    for Expr;
    use Expression::*;
    use RecordArgument::RecordValue;
    decode_radix_literal: token => RadixValue(RadixTokenText(token)) where token: RadixToken;
    negate:        Not(value)                => bool::not(value);
    #[k::requires(FitsSigned64(lhs + rhs))]
    add_int:       Add(lhs, rhs)             => lhs + rhs where lhs: Int, rhs: Int;
    #[k::requires(!FitsSigned64(lhs + rhs))]
    add_overflow:  Add(lhs, rhs)             => Error() where lhs: Int, rhs: Int;
    #[k::requires(FitsSigned64(lhs * rhs))]
    multiply_int: Multiply(lhs, rhs)        => lhs * rhs where lhs: Int, rhs: Int;
    #[k::requires(!FitsSigned64(lhs * rhs))]
    multiply_overflow: Multiply(lhs, rhs)   => Error() where lhs: Int, rhs: Int;
    #[k::requires(map::in_keys(RecordWitName(field), fields))]
    field_access: FieldAccess(RecordValue(fields), field) => map::get(fields, RecordWitName(field));
    and_true:      And(true, rhs)            => rhs;
    and_false:     And(false, _)             => false;
    or_true:       Or(true, _)               => true;
    or_false:      Or(false, rhs)            => rhs;
    equal:         Eq(lhs, rhs)              => bool::eq(lhs, rhs);
    unequal:       Ne(lhs, rhs)              => bool::ne(lhs, rhs);
    less:          Lt(lhs, rhs)              => bool::and(bool::not(lhs), rhs);
    less_equal:    Le(lhs, rhs)              => bool::or(bool::not(lhs), rhs);
    greater:       Gt(lhs, rhs)              => bool::and(lhs, bool::not(rhs));
    greater_equal: Ge(lhs, rhs)              => bool::or(lhs, bool::not(rhs));
    equal_int:     Eq(lhs, rhs)              => lhs == rhs where lhs: Int, rhs: Int;
    unequal_int:   Ne(lhs, rhs)              => lhs != rhs where lhs: Int, rhs: Int;
    less_int:      Lt(lhs, rhs)              => lhs < rhs where lhs: Int, rhs: Int;
    less_equal_int: Le(lhs, rhs)             => lhs <= rhs where lhs: Int, rhs: Int;
    greater_int:   Gt(lhs, rhs)              => lhs > rhs where lhs: Int, rhs: Int;
    greater_equal_int: Ge(lhs, rhs)           => lhs >= rhs where lhs: Int, rhs: Int;
}

/// An error discards the pending expression contexts.
#[k::rule]
pub fn abort(
    k::cells! {
        k: k::configuration::KCell(Expression::Error(), tail @ ..),
        state @ ..
    }: Machine,
) -> Machine {
    k::cells! {
        k: k::configuration::KCell(Control::Trap()),
        ..state
    }
}

#[k::rule(label = "abort-spent-resume")]
pub fn abort_spent_resume(
    k::cells! {
        k: k::configuration::KCell(Control::ResumeSpent(), tail @ ..),
        state @ ..
    }: Machine,
) -> Machine {
    k::cells! {
        k: k::configuration::KCell(Control::InvalidCall()),
        ..state
    }
}
