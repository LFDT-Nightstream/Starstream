//! Token operations and run-local resource identities.
use crate::{
    Block, Control, Declaration, EntryScriptCount, Execution, Expr, Expression, ImportedScript,
    Machine, ParameterSyntax, Parameters, Program, UnitValue, Value,
};
use k::builtin::{Bool, Id, Int, List, Map, list, map, string};

k::sorts! {
    TokenDefinition;
    TokenMintName;
    TokenField;
    TokenMembers;
    TokenBody;
    TokenOperation;
}

#[k::constructors(sort = Program, result = k::KResult)]
#[k::precedence((Only, Prefix, Holder, ScriptPrefix))]
pub enum TokenProgram {
    #[k::syntax("token {ty} {{ storage {{ {field} }} mint fn {mint}() {body} {members} }}")]
    Only {
        ty: Id,
        field: TokenField,
        mint: TokenMintName,
        body: TokenBody,
        members: TokenMembers,
    },
    #[k::syntax("token {ty} {{ storage {{ {field} }} mint fn {mint}() {body} {members} }} {entry}")]
    Prefix {
        ty: Id,
        field: TokenField,
        mint: TokenMintName,
        body: TokenBody,
        members: TokenMembers,
        entry: Program,
    },
    #[k::syntax("utxo {ty} {{ main fn {ctor}() {{ yield(); }} }} {entry}")]
    Holder { ty: Id, ctor: Id, entry: Program },
    #[k::syntax("script fn {name}({parameters}) {{ {body} }} {entry}")]
    ScriptPrefix {
        name: Id,
        parameters: Parameters,
        body: Block,
        entry: Program,
    },
}

#[k::constructors(sort = crate::Statement, result = k::KResult)]
pub enum TokenBinding {
    #[k::syntax("let {name}: {ty} = {value};")]
    #[k::strict(value)]
    TokenTypeBinding { name: Id, ty: Id, value: Expr },
}

k::equations! {
    for EntryScriptCount;
    use TokenProgram::*;
    count_token_exports_only: (Only(_, _, _, _, _)) => 0;
    count_scripts_after_token: (Prefix(_, _, _, _, _, entry)) => EntryScriptCount(entry);
    count_scripts_after_holder: (Holder(_, _, entry)) => EntryScriptCount(entry);
    count_resource_script_and_rest: (ScriptPrefix(_, _, _, entry)) => 1 + EntryScriptCount(entry);
}

#[k::constructors(sort = TokenDefinition, result = k::KResult, internal)]
pub enum TokenDeclaration {
    #[k::syntax("#tokenDefinition({ty}, {field}, {mint}, {body}, {members})")]
    Declare {
        ty: Id,
        field: TokenField,
        mint: TokenMintName,
        body: TokenBody,
        members: TokenMembers,
    },
}

#[k::constructors(sort = TokenMintName, result = k::KResult)]
#[k::precedence((DefaultMint, CustomMint))]
pub enum MintName {
    #[k::syntax("mint")]
    DefaultMint(),
    #[k::syntax("{name}")]
    CustomMint { name: Id },
}

#[k::constructors(sort = TokenField, result = k::KResult)]
#[k::precedence((IndexedU32, Unsigned64))]
pub enum TokenStorage {
    #[k::syntax("indexed let mut {name}: u32;")]
    IndexedU32 { name: Id },
    #[k::syntax("let mut {name}: u64;")]
    Unsigned64 { name: Id },
}

#[k::constructors(sort = TokenMembers, result = k::KResult)]
#[k::precedence((AttachDetach, BurnAttachDetach))]
pub enum TokenMethodDeclarations {
    #[k::syntax(
        "impl Token {{ fn attach({to}: Utxo) {attach} fn detach({source}: Utxo) {detach} }}"
    )]
    AttachDetach {
        to: Id,
        attach: TokenBody,
        source: Id,
        detach: TokenBody,
    },
    #[k::syntax(
        "burn fn {burn}() -> u64 {body} impl Token {{ fn attach({to}: Utxo) {attach} fn detach({source}: Utxo) {detach} }}"
    )]
    BurnAttachDetach {
        burn: Id,
        body: TokenBody,
        to: Id,
        attach: TokenBody,
        source: Id,
        detach: TokenBody,
    },
}

#[k::constructors(sort = TokenBody, result = k::KResult)]
#[k::precedence((Empty, Statements))]
pub enum TokenMethodBody {
    #[k::syntax("{{ }}")]
    Empty(),
    #[k::syntax("{{ {body} }}")]
    Statements { body: Block },
}

#[k::constructors(sort = Value, result = k::KResult, internal)]
#[k::precedence((TokenHandle, HolderHandle))]
pub enum TokenHandles {
    #[k::syntax("#tokenHandle({ty}, {id})")]
    TokenHandle { ty: Id, id: Int },
    #[k::syntax("#holderHandle({id})")]
    HolderHandle { id: Int },
}

#[k::constructors(sort = Value, result = k::KResult, internal)]
#[k::precedence((HostMintedToken, HostConstructedUtxo))]
pub enum HostResourceInput {
    #[k::syntax("#hostMintedToken({ty}, {mint})")]
    HostMintedToken { ty: Id, mint: Id },
    #[k::syntax("#hostConstructedUtxo({ty}, {constructor})")]
    HostConstructedUtxo { ty: Id, constructor: Id },
}

#[k::constructors(sort = Execution, result = k::KResult, internal)]
#[k::precedence((PrepareHostArguments, SaveHostArgument, FinishHostScript))]
pub enum HostScriptControl {
    #[k::syntax("#prepareHostArguments({parameters}, {body}, {prepared})")]
    PrepareHostArguments {
        parameters: Parameters,
        body: Block,
        prepared: List<Value>,
    },
    #[k::syntax("#saveHostArgument({parameters}, {body}, {prepared})")]
    SaveHostArgument {
        parameters: Parameters,
        body: Block,
        prepared: List<Value>,
    },
    #[k::syntax("#finishHostScript")]
    FinishHostScript(),
}

#[k::constructors(sort = TokenOperation, result = k::KResult, internal)]
#[k::precedence((Mint, DirectMint, MintForBurn, Burn, NamedBurn, Attach, Detach))]
pub enum TokenCall {
    #[k::syntax("#tokenMint")]
    Mint(),
    #[k::syntax("#tokenDirectMint")]
    DirectMint(),
    #[k::syntax("#tokenMintForBurn({burn})")]
    MintForBurn { burn: Id },
    #[k::syntax("#tokenBurn")]
    Burn(),
    #[k::syntax("#tokenNamedBurn({name})")]
    NamedBurn { name: Id },
    #[k::syntax("#tokenAttach({holder})")]
    Attach { holder: Int },
    #[k::syntax("#tokenDetach({holder})")]
    Detach { holder: Int },
}

#[k::constructors(sort = Execution, result = k::KResult, internal)]
#[k::precedence((MintToken, ResolveMint, StartToken, FinishToken, RestoreToken, PublishToken, DispatchToken, VerifyTokenCleanup))]
pub enum TokenControl {
    #[k::syntax("#startMint({ty}, {name}, {operation})")]
    MintToken {
        ty: Id,
        name: TokenMintName,
        operation: TokenOperation,
    },
    #[k::syntax("#resolveMint({definition}, {name}, {operation})")]
    ResolveMint {
        definition: TokenDefinition,
        name: TokenMintName,
        operation: TokenOperation,
    },
    #[k::syntax("#startToken({ty}, {id}, {field}, {width}, {body}, {operation}, {initial})")]
    StartToken {
        ty: Id,
        id: Int,
        field: Id,
        width: Int,
        body: TokenBody,
        operation: TokenOperation,
        initial: Int,
    },
    #[k::syntax("#finishToken({ty}, {id}, {field}, {operation}, {locals})")]
    FinishToken {
        ty: Id,
        id: Int,
        field: Id,
        operation: TokenOperation,
        locals: Map<Id, Int>,
    },
    #[k::syntax("#restoreToken({locals}, {continuation})")]
    RestoreToken {
        locals: Map<Id, Int>,
        continuation: Execution,
    },
    #[k::syntax("#publishToken({ty}, {id}, {width}, {operation}, {storage}, {result})")]
    PublishToken {
        ty: Id,
        id: Int,
        width: Int,
        operation: TokenOperation,
        storage: Int,
        result: Value,
    },
    #[k::syntax("#dispatchToken({definition}, {id}, {operation}, {stored})")]
    DispatchToken {
        definition: TokenDefinition,
        id: Int,
        operation: TokenOperation,
        stored: Int,
    },
    #[k::syntax("#verifyTokenCleanup")]
    VerifyTokenCleanup(),
}

#[k::function(total, internal)]
pub fn TokenBurnCount(members: k::Term<TokenMembers>) -> k::Term<Int>;

k::equations! {
    for TokenBurnCount;
    use TokenMethodDeclarations::*;
    token_without_burn: (AttachDetach(_, _, _, _)) => 0;
    token_with_burn: (BurnAttachDetach(_, _, _, _, _, _)) => 1;
}

#[k::function(partial, internal)]
pub fn IsMintSelection(selection: k::Term<Id>, mint: k::Term<TokenMintName>) -> k::Term<Bool> {
    string::eq(
        crate::IdentifierText(selection),
        string::concat("token:", TokenMintNameText(mint)),
    )
}

#[k::function(total, internal)]
pub fn TokenMintNameText(mint: k::Term<TokenMintName>) -> k::Term<string::String>;

k::equations! {
    for TokenMintNameText;
    use MintName::*;
    token_default_mint_name: (DefaultMint()) => "mint";
    token_custom_mint_name: (CustomMint(name)) => crate::IdentifierText(name);
}

#[k::function(total, internal)]
pub fn FitsTokenWidth(width: k::Term<Int>, value: k::Term<Int>) -> k::Term<Bool> {
    value >= 0
        && ((width == 32 && value <= 4294967295) || (width == 64 && value <= 18446744073709551615))
}

#[k::function(total, internal)]
pub fn TokenStorageWord(width: k::Term<Int>, value: k::Term<Int>) -> k::Term<Int> {
    if width == 32 && value > 2147483647 {
        value - 4294967296
    } else {
        crate::unsigned_utxo::WriteUnsignedStorage(value)
    }
}

#[k::function(partial, internal)]
pub fn MintOperation(id: k::Term<Int>, ty: k::Term<Id>) -> k::Term<string::String> {
    TokenCreationOperation("mint", id, ty)
}

#[k::function(partial, internal)]
pub fn TokenCreationOperation(
    verb: k::Term<string::String>,
    id: k::Term<Int>,
    ty: k::Term<Id>,
) -> k::Term<string::String> {
    string::concat(
        string::concat(verb, ":"),
        string::concat(
            string::from_int(id),
            string::concat(":", crate::RecordWitName(ty)),
        ),
    )
}

#[k::function(total, internal)]
pub fn AttachmentOperation(
    verb: k::Term<string::String>,
    id: k::Term<Int>,
    holder: k::Term<Int>,
) -> k::Term<string::String> {
    string::concat(
        verb,
        string::concat(
            ":",
            string::concat(
                string::from_int(id),
                string::concat(":", string::from_int(holder)),
            ),
        ),
    )
}

#[k::function(total, internal)]
pub fn TokenActionValue(body: k::Term<TokenBody>) -> k::Term<Block>;

k::equations! {
    for TokenActionValue;
    use TokenMethodBody::*;
    token_method_statements: (Statements(body)) => body;
    token_method_empty: (Empty()) => UnitValue::Unit();
}

k::rules! {
    for Machine;
    use Control::{BindParameter, Compiled, ResumeHandle, SelectScript};
    use Declaration::UnitScript;
    use Expression::{Add, AttachToken, ConstructHandle, ConstructDefaultToken, DetachToken, Error, Subtract};
    use MintName::*;
    use TokenCall::*;
    use TokenControl::*;
    use TokenDeclaration::Declare;
    use TokenHandles::*;
    use TokenMethodDeclarations::*;
    use TokenProgram::*;
    use TokenStorage::*;
    use UnitValue::Unit;

    start_standalone_token_prefix: {
        k: [Prefix(ty, field, mint, body, members, entry), ..], script_exports: _,
    } => {
        k: [SelectScript(Prefix(ty, field, mint, body, members, entry)), ..],
        script_exports: EntryScriptCount(entry),
    };
    register_token_prefix: {
        k: [SelectScript(Prefix(ty, field, mint, body, members, entry)), ..], token_definitions,
        token_exports: _, token_mint_exports: _, token_burn_exports: _,
    } => {
        k: [SelectScript(entry), ..],
        token_definitions: map::update(token_definitions, ty, Declare(ty, field, mint, body, members)),
        token_exports: 1, token_mint_exports: 1, token_burn_exports: TokenBurnCount(members),
    };
    #[k::rule(priority = 35)]
    #[k::requires(IsMintSelection(selection, mint) && string::ne(crate::IdentifierText(burn), "$no_method"))]
    register_host_mint_and_burn: {
        k: [SelectScript(Prefix(ty, field, mint, body, members, _)), ..],
        constructor_entry: selection, method_entry: burn, arguments: [], token_definitions,
        token_exports: _, token_mint_exports: _, token_burn_exports: _, return_type: _,
    } => {
        k: [MintToken(ty, mint, MintForBurn(burn)), VerifyTokenCleanup(), ..],
        token_definitions: map::update(token_definitions, ty, Declare(ty, field, mint, body, members)),
        token_exports: 1, token_mint_exports: 1, token_burn_exports: TokenBurnCount(members),
        return_type: crate::ScriptReturn::Unsigned64(),
    };
    #[k::rule(priority = 35)]
    #[k::requires(FitsTokenWidth(64, initial))]
    register_host_load_and_burn: {
        k: [SelectScript(Prefix(ty, Unsigned64(field), mint, body, members, _)), ..],
        constructor_entry: k::id!("$load_token"), method_entry: burn, arguments: [initial],
        token_definitions, token_values, next_token_id: id, token_operations, token_storage: _,
        token_exports: _, token_mint_exports: _, token_burn_exports: _, return_type: _,
    } => {
        k: [ResumeHandle(TokenHandle(ty, id), burn), VerifyTokenCleanup(), ..],
        arguments: [],
        token_definitions: map::update(token_definitions, ty, Declare(ty, Unsigned64(field), mint, body, members)),
        token_values: map::update(token_values, id, initial), next_token_id: id + 1,
        token_operations: list::concat(token_operations, list::item(TokenCreationOperation("load", id, ty))),
        token_storage: map::update(map::empty(), 0, TokenStorageWord(64, initial)),
        token_exports: 1, token_mint_exports: 1, token_burn_exports: TokenBurnCount(members),
        return_type: crate::ScriptReturn::Unsigned64(),
    } where initial: Int;
    #[k::rule(priority = 40)]
    #[k::requires(IsMintSelection(selection, mint))]
    register_direct_token_mint: {
        k: [Only(ty, field, mint, body, members), ..], constructor_entry: selection,
        arguments: [], token_definitions, token_exports: _, token_mint_exports: _, token_burn_exports: _,
    } => {
        k: [MintToken(ty, mint, DirectMint()), ..],
        token_definitions: map::update(token_definitions, ty, Declare(ty, field, mint, body, members)),
        token_exports: 1, token_mint_exports: 1, token_burn_exports: TokenBurnCount(members),
    };
    inspect_token_only: {
        k: [Only(_, _, _, _, members), ..], constructor_entry: k::id!("$no_constructor"),
        arguments: [], token_exports: _, token_mint_exports: _, token_burn_exports: _,
    } => {
        k: [Compiled(), ..], token_exports: 1, token_mint_exports: 1, token_burn_exports: TokenBurnCount(members),
    };
    select_declared_token: {
        k: [SelectScript(Only(ty, field, mint, body, members)), ..],
    } => { k: [Only(ty, field, mint, body, members), ..] };
    #[k::rule(priority = 40)]
    run_token_unit_script: {
        k: [SelectScript(UnitScript(_, body)), ..], token_exports: 1,
        script_exports: _, arguments: [],
    } => { k: [body, ..], script_exports: 1 };
    #[k::rule(priority = 35)]
    check_token_script_cleanup: {
        k: [SelectScript(UnitScript(_, body)), ..], token_exports: 1,
        script_exports: _, arguments: [], expect_empty_runtime: true,
    } => { k: [body, VerifyTokenCleanup(), ..], script_exports: 1 };
    register_holder: {
        k: [SelectScript(Holder(ty, ctor, entry)), ..], holder_constructors, utxo_exports: _,
    } => {
        k: [SelectScript(entry), ..],
        holder_constructors: map::update(holder_constructors, ty, ctor),
        utxo_exports: 1,
    };
    register_token_script: {
        k: [SelectScript(ScriptPrefix(name, parameters, body, entry)), ..], local_functions,
    } => {
        k: [SelectScript(entry), ..],
        local_functions: map::update(local_functions, name, ImportedScript::LinkedFunction(name, parameters, body)),
    };
    #[k::rule(priority = 35)]
    #[k::requires(string::eq(crate::IdentifierText(ctor), crate::IdentifierText(expected)))]
    construct_token_holder: {
        k: [ConstructHandle(ty, ctor), ..], holder_constructors: { ty -> expected, .. },
        next_holder_id: id, yield_index: _, multi_utxo_outputs: outputs,
    } => {
        k: [HolderHandle(id), ..], next_holder_id: id + 1, yield_index: LegacyHolderYield(id),
        multi_utxo_outputs: AddHolderSummary(outputs, id),
    };
    bind_holder_argument: {
        k: [BindParameter(ParameterSyntax::GenericUtxo(name)), ..],
        arguments: [HolderHandle(id), remaining @ ..],
    } => {
        k: [crate::StatementSyntax::Bind(name, HolderHandle(id)), ..], arguments: remaining,
    };
    bind_concrete_token: {
        k: [TokenBinding::TokenTypeBinding(name, ty, TokenHandle(ty, id)), ..],
    } => { k: [crate::StatementSyntax::Bind(name, TokenHandle(ty, id)), ..] };
    bind_generic_token_argument: {
        k: [BindParameter(ParameterSyntax::GenericToken(name)), ..],
        arguments: [TokenHandle(ty, id), remaining @ ..],
    } => {
        k: [crate::StatementSyntax::Bind(name, TokenHandle(ty, id)), ..], arguments: remaining,
    };

    #[k::rule(priority = 34)]
    mint_token_handle: {
        k: [ConstructHandle(ty, name), ..], token_definitions: { ty -> definition, .. },
    } => { k: [ResolveMint(definition, CustomMint(name), Mint()), ..] };
    mint_with_default_name: {
        k: [ConstructDefaultToken(ty), ..], token_definitions: { ty -> definition, .. },
    } => { k: [ResolveMint(definition, DefaultMint(), Mint()), ..] };
    resolve_direct_token_mint: {
        k: [MintToken(ty, name, operation), ..], token_definitions: { ty -> definition, .. },
    } => { k: [ResolveMint(definition, name, operation), ..] };
    mint_indexed_token: {
        k: [ResolveMint(Declare(ty, IndexedU32(field), mint, body, _), mint, operation), ..], next_token_id: id,
    } => { k: [StartToken(ty, id, field, 32, body, operation, 0), ..], next_token_id: id + 1 };
    mint_unsigned_token: {
        k: [ResolveMint(Declare(ty, Unsigned64(field), mint, body, _), mint, operation), ..], next_token_id: id,
    } => { k: [StartToken(ty, id, field, 64, body, operation, 0), ..], next_token_id: id + 1 };
    burn_token_handle: {
        k: [ResumeHandle(TokenHandle(ty, id), burn), ..],
        token_values: { id -> stored, .. }, token_definitions: { ty -> definition, .. },
    } => { k: [DispatchToken(definition, id, NamedBurn(burn), stored), ..] };
    attach_token_holder: {
        k: [AttachToken(TokenHandle(ty, id), HolderHandle(holder)), ..],
        token_values: { id -> stored, .. }, token_definitions: { ty -> definition, .. },
    } => { k: [DispatchToken(definition, id, Attach(holder), stored), ..] };
    detach_token_holder: {
        k: [DetachToken(TokenHandle(ty, id), HolderHandle(holder)), ..],
        token_values: { id -> stored, .. }, token_definitions: { ty -> definition, .. },
    } => { k: [DispatchToken(definition, id, Detach(holder), stored), ..] };
    call_token_burn: {
        k: [DispatchToken(Declare(ty, Unsigned64(field), _, _, BurnAttachDetach(burn, body, _, _, _, _)),
            id, NamedBurn(burn), stored), ..],
    } => { k: [StartToken(ty, id, field, 64, body, Burn(), stored), ..] };
    call_token_attach: {
        k: [DispatchToken(Declare(ty, Unsigned64(field), _, _, AttachDetach(_, body, _, _)),
            id, Attach(holder), stored), ..],
    } => { k: [StartToken(ty, id, field, 64, body, Attach(holder), stored), ..] };
    call_token_detach: {
        k: [DispatchToken(Declare(ty, Unsigned64(field), _, _, AttachDetach(_, _, _, body)),
            id, Detach(holder), stored), ..],
    } => { k: [StartToken(ty, id, field, 64, body, Detach(holder), stored), ..] };

    start_token_body: {
        k: [StartToken(ty, id, field, width, body, operation, initial), ..],
        locals, values, next_slot: slot, token_width: 0,
    } => {
        k: [TokenActionValue(body), FinishToken(ty, id, field, operation, locals), ..],
        locals: map::update(map::empty(), field, slot),
        values: map::update(values, slot, initial), next_slot: slot + 1, token_width: width,
    };
    #[k::requires(FitsTokenWidth(width, stored))]
    finish_token_body: {
        k: [result, FinishToken(ty, id, field, operation, saved), ..],
        locals: { field -> slot, .. }, values: { slot -> stored, .. }, token_width: width,
    } => {
        k: [RestoreToken(saved, PublishToken(ty, id, width, operation, stored, result)), ..], token_width: 0,
    } where result: Value, stored: Int;

    restore_token_environment: {
        k: [RestoreToken(saved, continuation), ..], locals: _,
    } => { k: [continuation, ..], locals: saved };

    #[k::rule(priority = 35)]
    #[k::requires(width > 0 && FitsTokenWidth(width, lhs + rhs))]
    add_token_integers: {
        k: [Add(lhs, rhs), ..], token_width: width,
    } => { k: [lhs + rhs, ..] } where lhs: Int, rhs: Int;
    #[k::rule(priority = 35)]
    #[k::requires(width > 0 && !FitsTokenWidth(width, lhs + rhs))]
    trap_token_addition: {
        k: [Add(lhs, rhs), ..], token_width: width,
    } => { k: [Error(), ..] } where lhs: Int, rhs: Int;
    #[k::rule(priority = 35)]
    #[k::requires(width > 0 && FitsTokenWidth(width, lhs - rhs))]
    subtract_token_integers: {
        k: [Subtract(lhs, rhs), ..], token_width: width,
    } => { k: [lhs - rhs, ..] } where lhs: Int, rhs: Int;
    #[k::rule(priority = 35)]
    #[k::requires(width > 0 && !FitsTokenWidth(width, lhs - rhs))]
    trap_token_subtraction: {
        k: [Subtract(lhs, rhs), ..], token_width: width,
    } => { k: [Error(), ..] } where lhs: Int, rhs: Int;

    publish_minted_token: {
        k: [PublishToken(ty, id, _, Mint(), stored, Unit()), ..], token_values, token_operations,
    } => {
        k: [TokenHandle(ty, id), ..], token_values: map::update(token_values, id, stored),
        token_operations: list::concat(token_operations, list::item(MintOperation(id, ty))),
    };
    observe_direct_token_mint: {
        k: [PublishToken(ty, id, width, DirectMint(), stored, Unit())], outcome: "",
        token_operations, token_storage: _,
    } => {
        outcome: "minted", token_storage: map::update(map::empty(), 0, TokenStorageWord(width, stored)),
        token_operations: list::concat(token_operations, list::item(MintOperation(id, ty))),
    };
    publish_host_minted_token: {
        k: [PublishToken(ty, id, width, MintForBurn(burn), stored, Unit()), ..],
        token_values, token_operations, token_storage: _,
    } => {
        k: [ResumeHandle(TokenHandle(ty, id), burn), ..],
        token_values: map::update(token_values, id, stored),
        token_operations: list::concat(token_operations, list::item(MintOperation(id, ty))),
        token_storage: map::update(map::empty(), 0, TokenStorageWord(width, stored)),
    };
    publish_burned_token: {
        k: [PublishToken(_, id, _, Burn(), _, result), ..], token_values, token_operations, token_holders,
    } => {
        k: [result, ..], token_values: map::remove(token_values, id), token_holders: map::remove(token_holders, id),
        token_operations: list::concat(token_operations,
            list::item(string::concat("burn:", string::from_int(id)))),
    };
    verify_token_cleanup: {
        k: [result, VerifyTokenCleanup(), ..], token_values: map::empty(),
        token_holders: map::empty(), effect_frames: [],
    } => { k: [result, ..] } where result: Value;
    publish_token_attach: {
        k: [PublishToken(_, id, _, Attach(holder), stored, Unit()), ..], token_values, token_operations, token_holders,
    } => {
        k: [Unit(), ..], token_values: map::update(token_values, id, stored),
        token_holders: map::update(token_holders, id, holder),
        token_operations: list::concat(token_operations, list::item(AttachmentOperation("attach", id, holder))),
    };
    publish_token_detach: {
        k: [PublishToken(_, id, _, Detach(holder), stored, Unit()), ..], token_values, token_operations, token_holders,
    } => {
        k: [Unit(), ..], token_values: map::update(token_values, id, stored),
        token_holders: map::remove(token_holders, id),
        token_operations: list::concat(token_operations, list::item(AttachmentOperation("detach", id, holder))),
    };
}

k::rules! {
    for Machine;
    use crate::Control::{BindParameters, SelectScript};
    use HostResourceInput::*;
    use HostScriptControl::*;
    use MintName::CustomMint;
    use TokenCall::Mint;
    use TokenControl::MintToken;
    use TokenHandles::HolderHandle;
    use TokenProgram::ScriptPrefix;

    #[k::rule(priority = 35)]
    #[k::requires(string::eq(crate::RecordWitName(name), crate::IdentifierText(entry)))]
    select_exported_token_script: {
        k: [SelectScript(ScriptPrefix(name, parameters, body, _)), ..], script_entry: entry,
    } => {
        k: [PrepareHostArguments(parameters, body, list::empty()), FinishHostScript(), ..],
    };
    prepare_minted_token_argument: {
        k: [PrepareHostArguments(parameters, body, prepared), ..],
        arguments: [HostMintedToken(ty, mint), remaining @ ..],
    } => {
        k: [MintToken(ty, CustomMint(mint), Mint()), SaveHostArgument(parameters, body, prepared), ..],
        arguments: remaining,
    };
    #[k::requires(string::eq(crate::IdentifierText(ctor), crate::IdentifierText(expected)))]
    prepare_constructed_utxo_argument: {
        k: [PrepareHostArguments(parameters, body, prepared), ..],
        arguments: [HostConstructedUtxo(ty, ctor), remaining @ ..],
        holder_constructors: { ty -> expected, .. }, next_holder_id: id,
    } => {
        k: [HolderHandle(id), SaveHostArgument(parameters, body, prepared), ..],
        arguments: remaining, next_holder_id: id + 1,
    };
    save_host_script_argument: {
        k: [value, SaveHostArgument(parameters, body, prepared), ..],
    } => {
        k: [PrepareHostArguments(parameters, body, list::concat(prepared, list::item(value))), ..],
    } where value: Value;
    bind_prepared_script_arguments: {
        k: [PrepareHostArguments(parameters, body, prepared), ..], arguments: [],
    } => { k: [BindParameters(parameters, body), ..], arguments: prepared };
    finish_host_script: {
        k: [result, FinishHostScript(), ..], effect_frames: [],
    } => { k: [result, ..] } where result: Value;
}

#[k::function(total, internal)]
pub fn HolderSummary() -> k::Term<k::builtin::List<string::String>> {
    list::concat(
        list::item("suspended"),
        list::concat(list::item("yield:1"), list::item("methods:0")),
    )
}

#[k::function(total, internal)]
pub fn LegacyHolderYield(id: k::Term<Int>) -> k::Term<Int> {
    if id == 0 { 1 } else { 0 }
}

#[k::function(total, internal)]
pub fn AddHolderSummary(
    outputs: k::Term<Map<Int, k::builtin::List<string::String>>>,
    id: k::Term<Int>,
) -> k::Term<Map<Int, k::builtin::List<string::String>>> {
    if id == 0 {
        outputs
    } else if id == 1 {
        map::update(map::update(outputs, 0, HolderSummary()), 1, HolderSummary())
    } else {
        map::update(outputs, id, HolderSummary())
    }
}
