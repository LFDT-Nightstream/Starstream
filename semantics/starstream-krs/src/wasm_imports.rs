//! Type imports and the signed storage representation of a hash-guarded UTXO.
use crate::unsigned_utxo::{FitsUnsigned64, ReadUnsignedStorage, WriteUnsignedStorage};
use crate::*;
use k::builtin::{Bytes, Id, Int, bytes, int, list, map, string};

k::sorts! {
    HashScripts;
}

#[k::constructors(sort = Program, result = KResult)]
#[k::precedence((LedgerRecordScript, HashAbi, HashUtxo))]
pub enum ImportProgram {
    #[k::syntax(
        "import {{ {ty} }} from starstream:std/ledger; script fn {script}({parameter}: {parameter_type}) {{ }}"
    )]
    LedgerRecordScript {
        ty: Id,
        script: ScriptName,
        parameter: Id,
        parameter_type: Id,
    },
    #[k::syntax("abi {abi} {{ fn {method}({preimage}: u64); }} {entry}")]
    HashAbi {
        abi: Id,
        method: Id,
        preimage: Id,
        entry: Program,
    },
    #[k::syntax(
        "utxo {ty} {{ storage {{ let mut {field}: u64; }} main fn {ctor}(pub {hash}: u64) {{ {initializer} yield({yielded}); }} impl {abi} {{ fn {method}({preimage}: u64) {{ {body} resume; }} }} }} {scripts}"
    )]
    HashUtxo {
        ty: Id,
        field: Id,
        ctor: Id,
        hash: Id,
        initializer: Assignment,
        yielded: Id,
        abi: Id,
        method: Id,
        preimage: Id,
        body: Block,
        scripts: HashScripts,
    },
}

#[k::constructors(sort = HashScripts, result = KResult)]
pub enum HashScriptList {
    #[k::syntax(
        "script fn {create}({input}: u64) -> {output} {{ {create_body} }} script fn {consume}(utxo: {resource}, {preimage}: u64) {{ {consume_body} }} {tests}"
    )]
    CreationAndConsumption {
        create: Id,
        input: Id,
        output: Id,
        create_body: Block,
        consume: Id,
        resource: Id,
        preimage: Id,
        consume_body: Block,
        tests: NamedTests,
    },
}

#[k::constructors(sort = Execution, result = KResult, internal)]
#[k::precedence((PublicKeyScript, InitializeHash, SuspendHash, ConsumeHash))]
pub enum ImportControl {
    #[k::syntax("#publicKeyScript")]
    PublicKeyScript(),
    #[k::syntax("#initializeHash({ty}, {initializer}, {captured}, {locals})")]
    InitializeHash {
        ty: Id,
        initializer: Expr,
        captured: Int,
        locals: Map<Id, Int>,
    },
    #[k::syntax("#suspendHash({ty}, {captured}, {locals})")]
    SuspendHash {
        ty: Id,
        captured: Int,
        locals: Map<Id, Int>,
    },
    #[k::syntax("#consumeHash({locals})")]
    ConsumeHash { locals: Map<Id, Int> },
}

#[k::function(total, internal, hook = krypto::sha256_raw)]
pub fn Sha256Digest(value: k::Term<Bytes>) -> k::Term<Bytes>;

#[k::function(partial, internal)]
pub fn HashWord(digest: k::Term<Bytes>, offset: k::Term<Int>) -> k::Term<Int> {
    bytes::to_int(
        bytes::substr(digest, offset, offset + 8),
        bytes::little_endian(),
        bytes::unsigned(),
    )
}

#[k::function(partial, internal)]
pub fn FoldSha256(digest: k::Term<Bytes>) -> k::Term<Int> {
    int::bit_xor(
        int::bit_xor(HashWord(digest, 0), HashWord(digest, 8)),
        int::bit_xor(HashWord(digest, 16), HashWord(digest, 24)),
    )
}

#[k::function(partial, internal)]
pub fn Sha256U64(value: k::Term<Int>) -> k::Term<Int> {
    FoldSha256(Sha256Digest(bytes::from_int(
        8,
        value,
        bytes::little_endian(),
    )))
}

k::rules! {
    for Machine;
    use AssignmentSyntax::Assign;
    use Control::{BindParameter, Compiled, Consumed, EnterFunction, Live, LookupNamedTest, PublicMethodArgument};
    use Declaration::Import;
    use HashScriptList::CreationAndConsumption;
    use ImportControl::*;
    use Expression::{ConstructVariant, ContextualUtxoVariable, Variable};
    use ImportProgram::*;
    use ImportedScript::{LinkedFunction, LinkedWasmSha256};
    use ModuleInput::NoDependency;
    use ParameterList::{Last, More};
    use ParameterSyntax::{NamedType, Unsigned64};
    use RecordArgument::RecordValue;
    use StatementSyntax::{Bind, BindContextualUtxo};
    use UnitValue::Unit;
    use UtxoValue::UtxoHandle;

    #[k::requires(string::eq(IdentifierText(ty), "PublicKey"))]
    declare_imported_public_key: {
        k: [LedgerRecordScript(ty, _, _, ty), ..], record_types, script_exports: _,
    } => {
        k: [PublicKeyScript(), ..], script_exports: 1,
        record_types: map::update(record_types, "public-key", list::item("dummy:u64")),
    };
    inspect_ledger_record_script: {
        k: [PublicKeyScript(), ..], inspect_module: true, arguments: [],
    } => { k: [Compiled(), ..] };
    #[k::requires(map::size(fields) == 1 && map::in_keys("dummy", fields) &&
        RecordMemberFits(ScriptReturn::Unsigned64(), map::get(fields, "dummy")))]
    run_ledger_record_script: {
        k: [PublicKeyScript(), ..], inspect_module: false,
        arguments: [RecordValue(fields)],
    } => { k: [Unit(), ..], arguments: [] };

    #[k::requires(string::eq(IdentifierText(name), "sha256_u64"))]
    load_sha256_import: {
        k: [Import(name, path, entry), ..], dependency: NoDependency(), dependency_path: path, imported: _,
    } => { k: [entry, ..], imported: LinkedWasmSha256(name) };
    #[k::requires(FitsUnsigned64(value))]
    apply_sha256_import: {
        k: [value, EnterFunction(name, list::empty()), ..], imported: LinkedWasmSha256(name),
    } => { k: [Sha256U64(value), ..] } where value: Int;

    prepare_hash_utxo: {
        k: [HashAbi(abi, method, _, HashUtxo(ty, field, ctor, hash, initializer, abi, abi, method, preimage, body,
            CreationAndConsumption(create, input, ty, create_body, consume, ty, argument, consume_body, tests))), ..],
        tested_utxo: _, local_functions, script_exports: _, utxo_exports: _, utxo_method_exports: _,
    } => {
        k: [LookupNamedTest(tests), ..],
        tested_utxo: HashUtxo(ty, field, ctor, hash, initializer, abi, abi, method, preimage, body,
            CreationAndConsumption(create, input, ty, create_body, consume, ty, argument, consume_body, tests)),
        local_functions: map::update(
            map::update(local_functions, create, LinkedFunction(create, Last(Unsigned64(input)), create_body)),
            consume, LinkedFunction(consume, More(NamedType(k::id!("$utxo"), ty), Last(Unsigned64(argument))), consume_body)),
        script_exports: 2 + NamedTestCount(tests), utxo_exports: 1, utxo_method_exports: 1,
    };

    bind_contextual_utxo_name: { k: [BindContextualUtxo(value), ..] } => {
        k: [Bind(k::id!("$utxo"), value), ..],
    };
    read_contextual_utxo_name: { k: [ContextualUtxoVariable(), ..] } => {
        k: [Variable(k::id!("$utxo")), ..],
    };

    #[k::requires(FitsUnsigned64(value))]
    bind_u64_argument: {
        k: [BindParameter(Unsigned64(name)), ..], arguments: [value, remaining @ ..],
    } => { k: [Bind(name, value), ..], arguments: remaining } where value: Int;
    bind_hash_utxo_argument: {
        k: [BindParameter(NamedType(name, ty)), ..], arguments: [UtxoHandle(ty), remaining @ ..],
        tested_utxo: HashUtxo(ty, _, _, _, _, _, _, _, _, _, _),
    } => { k: [Bind(name, UtxoHandle(ty)), ..], arguments: remaining };

    #[k::rule(priority = 45)]
    #[k::requires(FitsUnsigned64(value))]
    construct_hash_utxo: {
        k: [ConstructVariant(VariantPatternTypeSyntax::Named(ty), ctor, value), ..],
        tested_utxo: HashUtxo(ty, field, ctor, hash, Assign(field, initializer), _, _, _, _, _, _),
        locals, storage_slots, saved_constructor: Control::UnusedConstructor(),
    } => {
        k: [Bind(hash, value), InitializeHash(ty, initializer, value, locals), ..],
        locals: map::empty(), storage_slots: map::update(storage_slots, field, 0),
    } where value: Int;
    hash_constructor_body: { k: [Unit(), InitializeHash(ty, initializer, captured, saved), ..] } => {
        k: [initializer, SuspendHash(ty, captured, saved), ..],
    };
    #[k::requires(FitsUnsigned64(value))]
    hash_constructor_yield: {
        k: [value, SuspendHash(ty, captured, saved), ..], locals: _, storage, yield_index: _, active_methods: _, saved_constructor: _,
    } => {
        k: [UtxoHandle(ty), ..], locals: saved, storage: map::update(
            map::update(storage, 0, WriteUnsignedStorage(value)), 1, WriteUnsignedStorage(captured)),
        yield_index: 1, active_methods: 1, saved_constructor: Live(ConstructorBody::Return()),
    } where value: Int;

    #[k::rule(priority = 60)]
    #[k::requires(!map::in_keys(name, locals))]
    read_hash_storage: {
        k: [Expression::Variable(name), ..], tested_utxo: HashUtxo(_, name, _, _, _, _, _, _, _, _, _),
        storage_slots: { name -> slot, .. }, storage: { slot -> value, .. }, locals,
    } => { k: [ReadUnsignedStorage(value), ..] };
    #[k::requires(FitsUnsigned64(value))]
    enter_hash_method: {
        k: [PublicMethodArgument(ty, method, value), ..],
        tested_utxo: HashUtxo(ty, _, _, _, _, _, _, method, preimage, body, _),
        saved_constructor: Live(_), locals,
    } => {
        k: [Bind(preimage, value), Control::Next(body), ConsumeHash(locals), ..], locals: map::empty(),
    } where value: Int;
    consume_hash_utxo: {
        k: [Unit(), ConsumeHash(saved), ..], locals: _, storage, yield_index: _, active_methods: _, saved_constructor: _,
    } => {
        k: [Unit(), ..], locals: saved, storage: map::update(storage, 1, 0), yield_index: 0, active_methods: 0, saved_constructor: Consumed(),
    };
}
