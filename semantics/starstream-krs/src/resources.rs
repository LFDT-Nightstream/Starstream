//! Borrowed UTXOs supplied by a script caller.

use crate::*;

k::sorts! {
    BorrowedUtxoSpec;
}

#[k::constructors(sort = BorrowedUtxoSpec, result = KResult, internal)]
pub enum MissingBorrowedUtxo {
    #[k::syntax("#noBorrowedUtxo")]
    NoBorrowedUtxo(),
}

#[k::constructors(sort = BorrowedUtxoSpec, result = KResult)]
#[k::precedence((PlainInput, AbiInput))]
pub enum BorrowedUtxoProvider {
    #[k::syntax("utxo {ty} {{ main fn {constructor}() {{ yield(); }} }}")]
    PlainInput { ty: Id, constructor: Id },
    #[k::syntax(
        "abi {abi} {{ fn {declared}() -> i32; }} utxo {ty} {{ main fn {constructor}() {{ yield({yielded}); }} impl {implemented} {{ fn {method}() -> i32 {{ {body} }} }} }}"
    )]
    AbiInput {
        abi: Id,
        declared: Id,
        ty: Id,
        constructor: Id,
        yielded: Id,
        implemented: Id,
        method: Id,
        body: Block,
    },
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum BorrowedUtxoValue {
    #[k::syntax("#inputUtxo({index})")]
    InputUtxo { index: Int },
}

#[k::function(total, internal)]
pub fn BorrowedProvidesMethod(
    input: k::Term<BorrowedUtxoSpec>,
    method: k::Term<Id>,
) -> k::Term<Bool>;

k::equations! {
    for BorrowedProvidesMethod;
    use BorrowedUtxoProvider::*;
    provided_method: (AbiInput(abi, declared, _, _, yielded, implemented, method, _), required) =>
        string::eq(IdentifierText(abi), IdentifierText(yielded))
            && string::eq(IdentifierText(abi), IdentifierText(implemented))
            && string::eq(IdentifierText(declared), IdentifierText(method))
            && string::eq(IdentifierText(method), IdentifierText(required));
    no_provided_method: (PlainInput(_, _), _) => false;
    no_input_method: (MissingBorrowedUtxo::NoBorrowedUtxo(), _) => false;
}

#[k::function(total, internal)]
pub fn IsBorrowedUtxoArgument(value: k::Term<Value>) -> k::Term<Bool>;

k::equations! {
    for IsBorrowedUtxoArgument;
    is_borrowed_utxo_argument: (BorrowedUtxoValue::InputUtxo(0)) => true;
    #[k::equation(owise)]
    is_other_argument: (_) => false;
}

k::rules! {
    for Machine;
    use BorrowedUtxoValue::InputUtxo;
    use Branch::{Conditional, IfAbi};
    use Control::{BindParameter, BindParameters, Restore, ResumeHandle};
    use Declaration::{I32MethodAbi, ScriptWithParameters};
    use ParameterSyntax::GenericUtxo;
    use StatementSyntax::Bind;

    #[k::requires(bytes::length(borrowed_utxo_source) > 0)]
    invoke_script_with_borrowed_utxo: {
        k: [I32MethodAbi(abi, method, ScriptWithParameters(_, parameters, returns, body)), ..],
        inspect_module: false, borrowed_utxo_source, arguments: [],
        return_type: _, script_exports: _, constructor_abi_methods,
    } => {
        k: [BindParameters(parameters, body), ..],
        arguments: list::item(InputUtxo(0)), return_type: returns, script_exports: 1,
        constructor_abi_methods: map::update(constructor_abi_methods, abi, method),
    };
    bind_borrowed_utxo: {
        k: [BindParameter(GenericUtxo(name)), ..], arguments: [InputUtxo(index), remaining @ ..],
    } => { k: [Bind(name, InputUtxo(index)), ..], arguments: remaining };

    #[k::requires(IsBorrowedUtxoArgument(value))]
    check_borrowed_abi_capability: {
        k: [IfAbi(receiver, abi, yes, no), ..], locals: { receiver -> slot, .. },
        values: { slot -> value, .. }, constructor_abi_methods: { abi -> method, .. },
        borrowed_utxo,
    } => { k: [Conditional(BorrowedProvidesMethod(borrowed_utxo, method), yes, no), ..] };

    call_borrowed_abi_method: {
        k: [ResumeHandle(InputUtxo(0), method), ..],
        borrowed_utxo: BorrowedUtxoProvider::AbiInput(abi, method, _, _, abi, abi, method, body),
        locals,
    } => { k: [body, Restore(locals), ..], locals: map::empty() };
}
