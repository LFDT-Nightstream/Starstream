//! Bind a decoded transaction to the public statement supplied by its backend.

use crate::OutputRef;
use crate::reference::{ValidDigest, ValidIndex};
use crate::snapshot::{Method, MethodHash, Origin, Output, OutputSnapshot, PreviousInput};
use crate::transaction::{Published, PublishedTransaction};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Set, kequal, list, set, string};

k::sorts! {
    StatementRequest: k::KItem;
    StatementStep: k::KItem;
    DeclaredStatement;
    DeclaredInput;
    DeclaredOutput;
    InputWitness;
    StorageWitness;
    StatementResult;
}

#[k::constructors(sort = StatementRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("bindStatement({entry_resources}, {transaction}, {statement}, {loaded}, {stored})")]
    Bind {
        entry_resources: List<Int>,
        transaction: PublishedTransaction,
        statement: DeclaredStatement,
        loaded: List<InputWitness>,
        stored: List<StorageWitness>,
    },
}

#[k::constructors(sort = DeclaredStatement, result = k::KResult)]
pub enum Statement {
    #[k::syntax(
        "declaredStatement({resource_ids}, {script}, {arguments}, {inputs}, {outputs}, {signers})"
    )]
    Declared {
        resource_ids: List<Int>,
        script: Bytes,
        arguments: Bytes,
        inputs: List<DeclaredInput>,
        outputs: List<DeclaredOutput>,
        signers: Set<Int>,
    },
}

#[k::constructors(sort = DeclaredInput, result = k::KResult)]
pub enum Input {
    #[k::syntax("statementInput({root}, {methods})")]
    Input {
        root: Bytes,
        methods: List<MethodHash>,
    },
}

#[k::constructors(sort = DeclaredOutput, result = k::KResult)]
pub enum Survivor {
    #[k::syntax("statementOutput({id}, {root}, {registrations})")]
    Output {
        id: Int,
        root: Bytes,
        registrations: List<MethodHash>,
    },
}

#[k::constructors(sort = InputWitness, result = k::KResult)]
pub enum Loaded {
    #[k::syntax("statementLoadedInput({reference}, {snapshot}, {root})")]
    Input {
        reference: OutputRef,
        snapshot: OutputSnapshot,
        root: Bytes,
    },
}

#[k::constructors(sort = StorageWitness, result = k::KResult)]
pub enum Stored {
    #[k::syntax("statementStoredValue({contract}, {instance}, {storage}, {root})")]
    Value {
        contract: Bytes,
        instance: string::String,
        storage: Bytes,
        root: Bytes,
    },
}

#[k::constructors(sort = StatementResult, result = k::KResult, internal)]
pub enum Binding {
    #[k::syntax("#statementPending")]
    Pending(),
    #[k::syntax("#boundStatement({transaction}, {statement})")]
    Bound {
        transaction: PublishedTransaction,
        statement: DeclaredStatement,
    },
    #[k::syntax("#statementRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::constructors(sort = StatementStep, result = k::KResult)]
enum Step {
    #[k::syntax("#validateStatementInputs({references}, {loaded}, {inputs})")]
    Inputs {
        references: List<OutputRef>,
        loaded: List<InputWitness>,
        inputs: List<DeclaredInput>,
    },
    #[k::syntax(
        "#validateStatementOutputs({snapshots}, {stored}, {outputs}, {loaded}, {previous})"
    )]
    Outputs {
        snapshots: List<OutputSnapshot>,
        stored: List<StorageWitness>,
        outputs: List<DeclaredOutput>,
        loaded: List<InputWitness>,
        previous: Int,
    },
    #[k::syntax("#publishStatementBinding({transaction}, {statement})")]
    Finish {
        transaction: PublishedTransaction,
        statement: DeclaredStatement,
    },
}

#[k::configuration]
pub struct StatementBinding {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: StatementResult,
}

impl StatementBinding {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] request: StatementRequest) -> Self {
        Self {
            k: k::k![request],
            result: Binding::Pending(),
        }
    }
}

#[k::function(total)]
fn HeaderError(
    observed: k::Term<List<Int>>,
    transaction: k::Term<PublishedTransaction>,
    statement: k::Term<DeclaredStatement>,
    loaded: k::Term<List<InputWitness>>,
    stored: k::Term<List<StorageWitness>>,
) -> k::Term<string::String>;

k::equations! {
    for HeaderError;
    validate_shape: (observed, Published::Contents(references, snapshots, _, _, expected_signers),
        Statement::Declared(ids, script, arguments, inputs, outputs, signers), loaded, stored) =>
        CheckHeader(ValidDigest(script) && ValidDigest(arguments)
                && kequal::eq(observed, ids) && ValidResources(ids, list::size(references)),
            kequal::eq(expected_signers, signers),
            list::size(references) == list::size(inputs) && list::size(references) == list::size(loaded),
            list::size(snapshots) == list::size(outputs) && list::size(snapshots) == list::size(stored));
}

// The ledger declaration currently has UTXO inputs only. Public IDs are
// packed u32 words (input index << 2 | tag). A zero lane carries no resource.
#[k::function(total)]
fn ValidResources(ids: k::Term<List<Int>>, count: k::Term<Int>) -> k::Term<Bool>;

k::equations! {
    for ValidResources;
    four_lanes: ([a, b, c, d], count) =>
        ValidLane(a, count) && ValidLane(b, count) && ValidLane(c, count) && ValidLane(d, count);
    #[k::equation(owise)]
    other_width: (_, _) => false;
}

#[k::function(total)]
fn ValidLane(id: k::Term<Int>, count: k::Term<Int>) -> k::Term<Bool> {
    id == 0 || (ValidIndex(id) && id % 4 == 1 && id / 4 < count)
}

#[k::function(total)]
fn CheckHeader(
    entry_matches: k::Term<Bool>,
    signers_match: k::Term<Bool>,
    inputs_match: k::Term<Bool>,
    outputs_match: k::Term<Bool>,
) -> k::Term<string::String> {
    if !entry_matches {
        "invalid-statement-entry"
    } else if !signers_match {
        "statement-signer-mismatch"
    } else if !inputs_match {
        "statement-input-count-mismatch"
    } else if !outputs_match {
        "statement-output-count-mismatch"
    } else {
        ""
    }
}

#[k::function(total)]
fn InputMatches(
    reference: k::Term<OutputRef>,
    loaded: k::Term<InputWitness>,
    declared: k::Term<DeclaredInput>,
) -> k::Term<Bool>;

k::equations! {
    for InputMatches;
    loaded_input: (reference, Loaded::Input(loaded, Output::Snapshot(_, _, active, _, _, _), observed),
        Input::Input(root, methods)) =>
        kequal::eq(reference, loaded) && ValidDigest(root) && kequal::eq(observed, root)
            && kequal::eq(active, set::from_list(methods)) && list::size(methods) == set::size(active)
            && OrderedMethods(methods, -1);
}

#[k::function(total)]
fn MethodOrderKey(method: k::Term<MethodHash>) -> k::Term<Int>;

k::equations! {
    for MethodOrderKey;
    method_word_order: (Method::Hash(first, second, third, fourth)) =>
        ((first * 18_446_744_073_709_551_616 + second) * 18_446_744_073_709_551_616 + third)
            * 18_446_744_073_709_551_616 + fourth;
}

#[k::function(total)]
fn OrderedMethods(methods: k::Term<List<MethodHash>>, previous: k::Term<Int>) -> k::Term<Bool>;

k::equations! {
    for OrderedMethods;
    all_methods_ordered: ([], _) => true;
    #[k::requires(previous < MethodOrderKey(method))]
    next_method: ([method, rest @ ..], previous) =>
        OrderedMethods(rest, MethodOrderKey(method));
    #[k::equation(owise)]
    method_out_of_order: (_, _) => false;
}

#[k::function(partial)]
fn MatchesLineage(
    id: k::Term<Int>,
    origin: k::Term<PreviousInput>,
    contract: k::Term<Bytes>,
    instance: k::Term<string::String>,
    loaded: k::Term<List<InputWitness>>,
) -> k::Term<Bool>;

#[k::function(total)]
fn OriginalIdentity(
    loaded: k::Term<InputWitness>,
    contract: k::Term<Bytes>,
    instance: k::Term<string::String>,
) -> k::Term<Bool>;

k::equations! {
    for MatchesLineage;
    newly_created: (id, Origin::New(), _, _, loaded) => id >= list::size(loaded);
    #[k::requires(id == index && index < list::size(loaded))]
    continued: (id, Origin::Continued(index), contract, instance, loaded) =>
        OriginalIdentity(list::get(loaded, index), contract, instance);
    #[k::equation(owise)]
    wrong_previous_input: (_, Origin::Continued(_), _, _, _) => false;
}

k::equations! {
    for OriginalIdentity;
    original_export: (Loaded::Input(_, Output::Snapshot(artifact, export, _, _, _, _), _), contract, instance) =>
        kequal::eq(artifact, contract) && string::eq(export, instance);
}

#[k::function(partial)]
fn OutputError(
    snapshot: k::Term<OutputSnapshot>,
    stored: k::Term<StorageWitness>,
    output: k::Term<DeclaredOutput>,
    loaded: k::Term<List<InputWitness>>,
    previous: k::Term<Int>,
) -> k::Term<string::String>;

k::equations! {
    for OutputError;
    validate_survivor: (Output::Snapshot(contract, instance, active, storage, _, origin),
        Stored::Value(artifact, export, encoded, observed), Survivor::Output(id, root, registrations), loaded, previous) =>
        CheckOutput(ValidIndex(id) && id > previous, MatchesLineage(id, origin, contract, instance, loaded),
            kequal::eq(active, set::from_list(registrations)), ValidDigest(root) && kequal::eq(root, observed)
                && kequal::eq(contract, artifact) && string::eq(instance, export) && kequal::eq(storage, encoded));
}

#[k::function(total)]
fn CheckOutput(
    id_matches: k::Term<Bool>,
    lineage_matches: k::Term<Bool>,
    methods_match: k::Term<Bool>,
    storage_matches: k::Term<Bool>,
) -> k::Term<string::String> {
    if !id_matches {
        "invalid-statement-output-id"
    } else if !lineage_matches {
        "statement-output-lineage-mismatch"
    } else if !methods_match {
        "statement-output-method-mismatch"
    } else if !storage_matches {
        "statement-output-storage-mismatch"
    } else {
        ""
    }
}

k::rules! {
    for StatementBinding;
    #[k::requires(string::eq(HeaderError(observed, transaction, statement, loaded, stored), ""))]
    bind_decoded_statement: {
        k: [Request::Bind(observed, transaction @ Published::Contents(references, snapshots, _, _, _),
            statement @ Statement::Declared(_, _, _, inputs, outputs, _), loaded, stored)],
    } => {
        k: [Step::Inputs(references, loaded, inputs), Step::Outputs(snapshots, stored, outputs, loaded, -1),
            Step::Finish(transaction, statement)],
    };
    #[k::requires(string::ne(HeaderError(observed, transaction, statement, loaded, stored), ""))]
    refuse_header: {
        k: [Request::Bind(observed, transaction, statement, loaded, stored)], result: _,
    } => { k: [], result: Binding::Rejected(HeaderError(observed, transaction, statement, loaded, stored)) };

    #[k::requires(InputMatches(reference, loaded, declared))]
    verify_input: {
        k: [Step::Inputs([reference, references @ ..], [loaded, witnesses @ ..], [declared, inputs @ ..]), ..],
    } => { k: [Step::Inputs(references, witnesses, inputs), ..] };
    #[k::requires(!InputMatches(reference, loaded, declared))]
    refuse_input: {
        k: [Step::Inputs([reference, ..], [loaded, ..], [declared, ..]), Step::Outputs(_, _, _, _, _),
            Step::Finish(_, _)], result: _,
    } => { k: [], result: Binding::Rejected("statement-input-mismatch") };
    finish_inputs: { k: [Step::Inputs([], [], []), ..] } => { k: [..] };

    #[k::requires(string::eq(OutputError(snapshot, stored, output, loaded, previous), ""))]
    verify_output: {
        k: [Step::Outputs([snapshot, snapshots @ ..], [stored, witnesses @ ..],
            [output @ Survivor::Output(id, _, _), outputs @ ..], loaded, previous), ..],
    } => { k: [Step::Outputs(snapshots, witnesses, outputs, loaded, id), ..] };
    #[k::requires(string::ne(OutputError(snapshot, stored, output, loaded, previous), ""))]
    refuse_output: {
        k: [Step::Outputs([snapshot, ..], [stored, ..], [output, ..], loaded, previous), Step::Finish(_, _)],
        result: _,
    } => { k: [], result: Binding::Rejected(OutputError(snapshot, stored, output, loaded, previous)) };
    finish_outputs: { k: [Step::Outputs([], [], [], _, _), ..] } => { k: [..] };

    finish_binding: {
        k: [Step::Finish(transaction, statement)], result: _,
    } => { k: [], result: Binding::Bound(transaction, statement) };
}

#[k::end(finished)]
pub fn bound(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Binding::Bound(_, _)), .. }: StatementBinding,
) {
}

#[k::end(refused)]
pub fn refused(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Binding::Rejected(reason)), .. }: StatementBinding,
) -> k::Term<string::String> {
    reason
}
