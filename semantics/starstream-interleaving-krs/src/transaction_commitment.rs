//! Canonical verifier-side transaction commitment blocks.

use k::builtin::{Bool, Int, KSequence, List, Map, bool, list, map};

k::sorts! {
    CommitmentOwner;
    CommitmentEntry;
    CommitmentUtxoInput;
    CommitmentTokenInput;
    CommitmentUtxoOutput;
    CommitmentTokenOutput;
    CommitmentStatement;
    CommitmentRequest: k::KItem;
    CommitmentRefusal;
    CommitmentResult;
}

#[k::constructors(sort = CommitmentOwner, result = k::KResult, internal)]
pub enum Owner {
    #[k::syntax("#commitmentCoordinator({index})")]
    Coord { index: Int },
    #[k::syntax("#commitmentUtxo({index})")]
    Utxo { index: Int },
    #[k::syntax("#commitmentToken({index})")]
    Token { index: Int },
}

#[k::constructors(sort = CommitmentEntry, result = k::KResult, internal)]
pub enum Entry {
    #[k::syntax("#commitmentEntry({resource_ids}, {script}, {arguments})")]
    Entry {
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
    },
}

#[k::constructors(sort = CommitmentUtxoInput, result = k::KResult, internal)]
pub enum UtxoInput {
    #[k::syntax("#commitmentUtxoInput({storage}, {methods})")]
    Input {
        storage: List<Int>,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = CommitmentTokenInput, result = k::KResult, internal)]
pub enum TokenInput {
    #[k::syntax("#commitmentTokenInput({owner}, {storage})")]
    Input { owner: Int, storage: List<Int> },
}

#[k::constructors(sort = CommitmentUtxoOutput, result = k::KResult, internal)]
pub enum UtxoOutput {
    #[k::syntax("#commitmentUtxoOutput({utxo}, {storage}, {methods})")]
    Output {
        utxo: Int,
        storage: List<Int>,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = CommitmentTokenOutput, result = k::KResult, internal)]
pub enum TokenOutput {
    #[k::syntax("#commitmentTokenOutput({token}, {owner}, {storage})")]
    Output {
        token: Int,
        owner: Int,
        storage: List<Int>,
    },
}

#[k::constructors(sort = CommitmentStatement, result = k::KResult, internal)]
pub enum Statement {
    #[k::syntax(
        "#commitmentStatement({entry}, {inputs}, {input_tokens}, {outputs}, {output_tokens}, {signers})"
    )]
    Statement {
        entry: CommitmentEntry,
        inputs: List<CommitmentUtxoInput>,
        input_tokens: List<CommitmentTokenInput>,
        outputs: List<CommitmentUtxoOutput>,
        output_tokens: List<CommitmentTokenOutput>,
        signers: List<Int>,
    },
}

#[k::constructors(sort = CommitmentRequest, result = k::KResult, internal)]
pub enum Request {
    #[k::syntax("#encodeTransactionCommitment({statement}, {roots})")]
    Encode {
        statement: CommitmentStatement,
        roots: Map<Int, List<Int>>,
    },
}

#[k::constructors(sort = CommitmentRefusal, result = k::KResult, internal)]
pub enum Refusal {
    #[k::syntax("#invalidCommitmentStatement")]
    TransactionStatement(),
    #[k::syntax("#invalidTransactionCommitment")]
    TransactionCommitment(),
}

#[k::constructors(sort = CommitmentResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#pendingTransactionCommitment")]
    Pending(),
    #[k::syntax("#transactionCommitmentBlocks({blocks})")]
    Transcript { blocks: List<List<Int>> },
    #[k::syntax("#refusedTransactionCommitment({reason})")]
    Refused { reason: CommitmentRefusal },
}

#[k::configuration]
pub struct TransactionCommitment {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: CommitmentResult,
}

impl TransactionCommitment {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] request: CommitmentRequest) -> Self {
        Self {
            k: k::k![request],
            result: Result::Pending(),
        }
    }
}

k::rules! {
    for TransactionCommitment;

    encode_transaction_commitment: { k: [Request::Encode(statement, roots)], result: Result::Pending() }
        => { k: [], result: Encode(statement, roots) };
}

#[k::end(finished)]
pub fn encoded(
    k::cells! { result: k::configuration::Cell(Result::Transcript(_)), .. }: TransactionCommitment,
) {
}

#[k::end(refused)]
pub fn refused(
    reason: k::Term<CommitmentRefusal>,
    k::cells! { result: k::configuration::Cell(Result::Refused(reason)), .. }: TransactionCommitment,
) -> k::Term<CommitmentRefusal> {
    reason
}

// The encoder reads typed collections after checking their allocation and shape.
// KRS collections can also be formed outside this entry point, so helpers that
// perform indexed reads do not assert totality on arbitrary terms.
#[k::function(partial)]
fn Encode(
    statement: k::Term<CommitmentStatement>,
    roots: k::Term<Map<Int, List<Int>>>,
) -> k::Term<CommitmentResult>;

k::equations! {
    for Encode;
    prepare: (Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots) =>
        AfterTokenCheck(ValidTokenRecords(inputs, input_tokens, outputs, output_tokens),
            Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots);
}

#[k::function(partial)]
fn ValidTokenRecords(
    inputs: k::Term<List<CommitmentUtxoInput>>,
    input_tokens: k::Term<List<CommitmentTokenInput>>,
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    output_tokens: k::Term<List<CommitmentTokenOutput>>,
) -> k::Term<Bool> {
    bool::and(
        list::size(input_tokens) <= list::size(output_tokens),
        bool::and(
            CheckTokenInputs(input_tokens, 0, list::size(inputs)),
            CheckTokenOutputs(output_tokens, 0, outputs),
        ),
    )
}

#[k::function(partial)]
fn AfterTokenCheck(
    valid_tokens: k::Term<Bool>,
    statement: k::Term<CommitmentStatement>,
    roots: k::Term<Map<Int, List<Int>>>,
) -> k::Term<CommitmentResult>;

k::equations! {
    for AfterTokenCheck;
    refuse_token_records: (false, _, _) => Result::Refused(Refusal::TransactionStatement());
    count_owners: (true, statement, roots) =>
        EncodeLayout(statement, roots, CountRoots(roots, Owner::Utxo(0)),
            CountRoots(roots, Owner::Coord(1)), CountRoots(roots, Owner::Token(0)));
}

#[k::function(partial)]
fn EncodeLayout(
    statement: k::Term<CommitmentStatement>,
    roots: k::Term<Map<Int, List<Int>>>,
    utxos: k::Term<Int>,
    coordinators: k::Term<Int>,
    tokens: k::Term<Int>,
) -> k::Term<CommitmentResult>;

k::equations! {
    for EncodeLayout;
    validate_owners: (Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots, utxos, coordinators, tokens) =>
        AfterOwnerCheck(ValidOwners(roots, list::size(inputs), list::size(output_tokens), utxos, coordinators, tokens),
            Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots, utxos, coordinators, tokens);
}

#[k::function(total)]
fn ValidOwners(
    roots: k::Term<Map<Int, List<Int>>>,
    input_count: k::Term<Int>,
    output_token_count: k::Term<Int>,
    utxos: k::Term<Int>,
    coordinators: k::Term<Int>,
    tokens: k::Term<Int>,
) -> k::Term<Bool> {
    CheckPackedKeys(roots)
        && coordinators > 0
        && utxos + coordinators + tokens == map::size(roots)
        && tokens == output_token_count
        && input_count <= utxos
}

#[k::function(partial)]
fn AfterOwnerCheck(
    valid_owners: k::Term<Bool>,
    statement: k::Term<CommitmentStatement>,
    roots: k::Term<Map<Int, List<Int>>>,
    utxos: k::Term<Int>,
    coordinators: k::Term<Int>,
    tokens: k::Term<Int>,
) -> k::Term<CommitmentResult>;

k::equations! {
    for AfterOwnerCheck;
    refuse_owner_layout: (false, _, _, _, _, _) => Result::Refused(Refusal::TransactionCommitment());
    validate_words: (true, Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots, utxos, coordinators, _) =>
        AfterLayoutCheck(ValidLayout(entry, inputs, input_tokens, outputs, roots, utxos),
            Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, signers), roots, utxos, coordinators);
}

#[k::function(partial)]
fn ValidLayout(
    entry: k::Term<CommitmentEntry>,
    inputs: k::Term<List<CommitmentUtxoInput>>,
    input_tokens: k::Term<List<CommitmentTokenInput>>,
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    roots: k::Term<Map<Int, List<Int>>>,
    utxos: k::Term<Int>,
) -> k::Term<Bool> {
    bool::and(
        CheckRootWords(roots),
        bool::and(
            bool::and(
                CheckEntry(entry, list::size(inputs), list::size(input_tokens)),
                CheckInputs(inputs),
            ),
            bool::and(
                CheckTokenInputStorage(input_tokens),
                CheckOutputs(outputs, -1, utxos),
            ),
        ),
    )
}

#[k::function(partial)]
fn AfterLayoutCheck(
    valid_layout: k::Term<Bool>,
    statement: k::Term<CommitmentStatement>,
    roots: k::Term<Map<Int, List<Int>>>,
    utxos: k::Term<Int>,
    coordinators: k::Term<Int>,
) -> k::Term<CommitmentResult>;

k::equations! {
    for AfterLayoutCheck;
    refuse_commitment_layout: (false, _, _, _, _) => Result::Refused(Refusal::TransactionCommitment());
    encode_records: (true, Statement::Statement(entry, inputs, input_tokens, outputs, output_tokens, _), roots, utxos, coordinators) =>
        Result::Transcript(InputBlocks(inputs, 0, TokenInputBlocks(input_tokens, 0,
            EntryBlocks(entry, UtxoBlocks(roots, outputs, 0, utxos, 0,
                TokenOutputBlocks(output_tokens, 0, roots, CoordinatorBlocks(roots, 1, coordinators + 1)))))));
}

// Native TraceCommitments keys have type u32. KRS Int is unbounded, so
// enforce the domain once for each supplied key before accepting the layout.
#[k::function(total)]
fn CheckPackedKeys(roots: k::Term<Map<Int, List<Int>>>) -> k::Term<Bool> {
    match roots {
        map![key -> _, ..] if key < 0 || key > 4_294_967_295 => false,
        _ => true,
    }
}

#[k::function(total)]
fn NextOwner(owner: k::Term<CommitmentOwner>) -> k::Term<CommitmentOwner>;

k::equations! {
    for NextOwner;
    next_coordinator: (Owner::Coord(index)) => Owner::Coord(index + 1);
    next_utxo: (Owner::Utxo(index)) => Owner::Utxo(index + 1);
    next_token: (Owner::Token(index)) => Owner::Token(index + 1);
}

#[k::function(total)]
fn CountRoots(
    roots: k::Term<Map<Int, List<Int>>>,
    owner: k::Term<CommitmentOwner>,
) -> k::Term<Int> {
    if map::in_keys(Packed(owner), roots) {
        1 + CountRoots(roots, NextOwner(owner))
    } else {
        0
    }
}

#[k::function(partial)]
fn CheckRootWords(roots: k::Term<Map<Int, List<Int>>>) -> k::Term<Bool>;

k::equations! {
    for CheckRootWords;
    #[k::requires(!FieldRoot(root))]
    check_root_words: (map![_ -> root, ..]) => false;
    #[k::equation(owise)]
    all_root_words_valid: (_) => true;
}

#[k::function(partial)]
fn FieldRoot(words: k::Term<List<Int>>) -> k::Term<Bool> {
    bool::and(
        list::size(words) == 4,
        WordsBelow(words, 0, 18_446_744_073_709_551_557),
    )
}

#[k::function(partial)]
fn MethodSelector(words: k::Term<List<Int>>) -> k::Term<Bool> {
    bool::and(list::size(words) == 8, WordsBelow(words, 0, 4_294_967_296))
}

#[k::function(partial)]
fn WordsBelow(
    words: k::Term<List<Int>>,
    index: k::Term<Int>,
    bound: k::Term<Int>,
) -> k::Term<Bool> {
    if index == list::size(words) {
        true
    } else {
        bool::and(
            bool::and(
                list::get(words, index) >= 0,
                list::get(words, index) < bound,
            ),
            WordsBelow(words, index + 1, bound),
        )
    }
}

#[k::function(partial)]
fn ValidMethods(methods: k::Term<List<List<Int>>>) -> k::Term<Bool>;

k::equations! {
    for ValidMethods;
    no_methods_to_check: ([]) => true;
    check_method: ([method, rest @ ..]) => bool::and(MethodSelector(method), ValidMethods(rest));
}

#[k::function(partial)]
fn CheckEntry(
    entry: k::Term<CommitmentEntry>,
    input_count: k::Term<Int>,
    input_token_count: k::Term<Int>,
) -> k::Term<Bool>;

k::equations! {
    for CheckEntry;
    entry: (Entry::Entry(resource_ids, script, arguments), input_count, input_token_count) =>
        bool::and(
            CheckEntryResources(resource_ids, input_count, input_token_count),
            bool::and(MethodSelector(script), FieldRoot(arguments)),
        );
}

#[k::function(partial)]
fn CheckEntryResources(
    resource_ids: k::Term<List<Int>>,
    input_count: k::Term<Int>,
    input_token_count: k::Term<Int>,
) -> k::Term<Bool> {
    bool::and(
        list::size(resource_ids) == 4,
        ValidEntryResources(resource_ids, input_count, input_token_count),
    )
}

#[k::function(partial)]
fn ValidEntryResources(
    resource_ids: k::Term<List<Int>>,
    input_count: k::Term<Int>,
    input_token_count: k::Term<Int>,
) -> k::Term<Bool>;

k::equations! {
    for ValidEntryResources;
    no_entry_resources: ([], _, _) => true;
    check_entry_resource: ([id, rest @ ..], input_count, input_token_count) =>
        bool::and(
            ValidEntryResource(id, input_count, input_token_count),
            ValidEntryResources(rest, input_count, input_token_count),
        );
}

#[k::function(total)]
fn ValidEntryResource(
    id: k::Term<Int>,
    input_count: k::Term<Int>,
    input_token_count: k::Term<Int>,
) -> k::Term<Bool> {
    if id == 0 {
        true
    } else if id < 0 || id > 4_294_967_295 {
        false
    } else if id % 4 == 1 {
        id / 4 < input_count
    } else if id % 4 == 2 {
        id / 4 < input_token_count
    } else {
        false
    }
}

#[k::function(partial)]
fn CheckInputs(inputs: k::Term<List<CommitmentUtxoInput>>) -> k::Term<Bool>;

k::equations! {
    for CheckInputs;
    no_inputs_to_check: ([]) => true;
    check_input: ([input, rest @ ..]) => bool::and(ValidInput(input), CheckInputs(rest));
}

#[k::function(partial)]
fn ValidInput(input: k::Term<CommitmentUtxoInput>) -> k::Term<Bool>;

k::equations! {
    for ValidInput;
    input: (UtxoInput::Input(storage, methods)) => bool::and(FieldRoot(storage), ValidMethods(methods));
}

#[k::function(partial)]
fn CheckTokenInputs(
    inputs: k::Term<List<CommitmentTokenInput>>,
    index: k::Term<Int>,
    count: k::Term<Int>,
) -> k::Term<Bool> {
    if index == list::size(inputs) {
        true
    } else {
        bool::and(
            ValidTokenInput(list::get(inputs, index), count),
            CheckTokenInputs(inputs, index + 1, count),
        )
    }
}

#[k::function(total)]
fn ValidTokenInput(input: k::Term<CommitmentTokenInput>, count: k::Term<Int>) -> k::Term<Bool>;

k::equations! {
    for ValidTokenInput;
    owner: (TokenInput::Input(owner, _), count) => bool::and(owner >= 0, owner < count);
}

#[k::function(partial)]
fn CheckTokenInputStorage(inputs: k::Term<List<CommitmentTokenInput>>) -> k::Term<Bool>;

k::equations! {
    for CheckTokenInputStorage;
    no_token_input_storage_to_check: ([]) => true;
    check_token_input_storage: ([input, rest @ ..]) =>
        bool::and(ValidTokenInputStorage(input), CheckTokenInputStorage(rest));
}

#[k::function(partial)]
fn ValidTokenInputStorage(input: k::Term<CommitmentTokenInput>) -> k::Term<Bool>;

k::equations! {
    for ValidTokenInputStorage;
    storage: (TokenInput::Input(_, storage)) => FieldRoot(storage);
}

#[k::function(partial)]
fn CheckTokenOutputs(
    tokens: k::Term<List<CommitmentTokenOutput>>,
    index: k::Term<Int>,
    outputs: k::Term<List<CommitmentUtxoOutput>>,
) -> k::Term<Bool> {
    if index == list::size(tokens) {
        true
    } else {
        bool::and(
            ValidTokenOutput(list::get(tokens, index), index, outputs),
            CheckTokenOutputs(tokens, index + 1, outputs),
        )
    }
}

#[k::function(partial)]
fn ValidTokenOutput(
    token: k::Term<CommitmentTokenOutput>,
    index: k::Term<Int>,
    outputs: k::Term<List<CommitmentUtxoOutput>>,
) -> k::Term<Bool>;

k::equations! {
    for ValidTokenOutput;
    valid_token_output: (TokenOutput::Output(token, owner, storage), index, outputs) =>
        bool::and(token == index, bool::and(FieldRoot(storage), FindOutput(outputs, owner, 0, list::size(outputs))));
}

#[k::function(total)]
fn OutputIndex(output: k::Term<CommitmentUtxoOutput>) -> k::Term<Int>;

k::equations! {
    for OutputIndex;
    slot: (UtxoOutput::Output(index, _, _)) => index;
}

// Use the native owner's binary search before checking the full output order.
#[k::function(partial)]
fn FindOutput(
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    owner: k::Term<Int>,
    base: k::Term<Int>,
    size: k::Term<Int>,
) -> k::Term<Bool> {
    if size <= 0 {
        false
    } else if size == 1 {
        OutputIndex(list::get(outputs, base)) == owner
    } else {
        FindOutputStep(
            outputs,
            owner,
            base,
            size,
            OutputIndex(list::get(outputs, base + size / 2)),
        )
    }
}

#[k::function(partial)]
fn FindOutputStep(
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    owner: k::Term<Int>,
    base: k::Term<Int>,
    size: k::Term<Int>,
    mid_owner: k::Term<Int>,
) -> k::Term<Bool> {
    if mid_owner > owner {
        FindOutput(outputs, owner, base, size - size / 2)
    } else {
        FindOutput(outputs, owner, base + size / 2, size - size / 2)
    }
}

#[k::function(partial)]
fn CheckOutputs(
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    previous: k::Term<Int>,
    count: k::Term<Int>,
) -> k::Term<Bool>;

k::equations! {
    for CheckOutputs;
    no_outputs_to_check: ([], _, _) => true;
    valid_utxo_output: ([UtxoOutput::Output(slot, storage, methods), rest @ ..], previous, count) =>
        bool::and(bool::and(slot > previous, slot < count),
            bool::and(FieldRoot(storage), bool::and(ValidMethods(methods),
                CheckOutputs(rest, slot, count))));
}

#[k::function(total)]
fn Packed(owner: k::Term<CommitmentOwner>) -> k::Term<Int>;

k::equations! {
    for Packed;
    packed_coordinator: (Owner::Coord(index)) => 4 * index;
    packed_utxo: (Owner::Utxo(index)) => 4 * index + 1;
    packed_token: (Owner::Token(index)) => 4 * index + 2;
}

// Each record starts a fresh block. The tag has the native ASCII ST prefix.
#[k::function(partial)]
fn RecordBlocks(
    tag: k::Term<Int>,
    payload: k::Term<List<Int>>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    SplitRecord(list::concat([1_398_013_952 + tag], payload), following)
}

#[k::function(partial)]
fn SplitRecord(
    record: k::Term<List<Int>>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if list::size(record) <= 8 {
        list::concat(list::item(PadBlock(record)), following)
    } else {
        list::concat(
            list::item(list::range(record, 0, list::size(record) - 8)),
            SplitRecord(list::range(record, 8, 0), following),
        )
    }
}

#[k::function(total)]
fn PadBlock(block: k::Term<List<Int>>) -> k::Term<List<Int>> {
    if list::size(block) >= 8 {
        block
    } else {
        PadBlock(list::concat(block, [0]))
    }
}

#[k::function(partial)]
fn InputBlocks(
    inputs: k::Term<List<CommitmentUtxoInput>>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if index == list::size(inputs) {
        following
    } else {
        InputRecord(
            list::get(inputs, index),
            index,
            InputBlocks(inputs, index + 1, following),
        )
    }
}

#[k::function(partial)]
fn InputRecord(
    input: k::Term<CommitmentUtxoInput>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for InputRecord;
    utxo_input_record: (UtxoInput::Input(storage, methods), index, following) =>
        RecordBlocks(1, list::concat([Packed(Owner::Utxo(index))], storage),
            MethodBlocks(2, methods, 0, following));
}

#[k::function(partial)]
fn MethodBlocks(
    tag: k::Term<Int>,
    methods: k::Term<List<List<Int>>>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if index == list::size(methods) {
        following
    } else {
        RecordBlocks(
            tag,
            list::get(methods, index),
            MethodBlocks(tag, methods, index + 1, following),
        )
    }
}

#[k::function(partial)]
fn TokenInputBlocks(
    inputs: k::Term<List<CommitmentTokenInput>>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if index == list::size(inputs) {
        following
    } else {
        TokenInputRecord(
            list::get(inputs, index),
            index,
            TokenInputBlocks(inputs, index + 1, following),
        )
    }
}

#[k::function(partial)]
fn TokenInputRecord(
    input: k::Term<CommitmentTokenInput>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for TokenInputRecord;
    token_input_record: (TokenInput::Input(_, storage), index, following) =>
        RecordBlocks(1, list::concat([Packed(Owner::Token(index))], storage), following);
}

#[k::function(partial)]
fn EntryBlocks(
    entry: k::Term<CommitmentEntry>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for EntryBlocks;
    entry_record: (Entry::Entry(resource_ids, script, arguments), following) =>
        RecordBlocks(
            8,
            list::concat(script, list::concat(arguments, resource_ids)),
            following,
        );
}

#[k::function(partial)]
fn AtOutputSlot(
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    index: k::Term<Int>,
    slot: k::Term<Int>,
) -> k::Term<Bool> {
    if index < list::size(outputs) {
        OutputIndex(list::get(outputs, index)) == slot
    } else {
        false
    }
}

#[k::function(partial)]
fn UtxoBlocks(
    roots: k::Term<Map<Int, List<Int>>>,
    outputs: k::Term<List<CommitmentUtxoOutput>>,
    slot: k::Term<Int>,
    count: k::Term<Int>,
    index: k::Term<Int>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if slot == count {
        following
    } else if AtOutputSlot(outputs, index, slot) {
        UtxoOutputRecord(
            list::get(outputs, index),
            map::get(roots, Packed(Owner::Utxo(slot))),
            UtxoBlocks(roots, outputs, slot + 1, count, index + 1, following),
        )
    } else {
        RecordBlocks(
            5,
            list::concat(
                [Packed(Owner::Utxo(slot))],
                map::get(roots, Packed(Owner::Utxo(slot))),
            ),
            UtxoBlocks(roots, outputs, slot + 1, count, index, following),
        )
    }
}

#[k::function(partial)]
fn UtxoOutputRecord(
    output: k::Term<CommitmentUtxoOutput>,
    root: k::Term<List<Int>>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for UtxoOutputRecord;
    utxo_output_record: (UtxoOutput::Output(slot, storage, methods), root, following) =>
        RecordBlocks(3, list::concat([Packed(Owner::Utxo(slot))], list::concat(storage, root)),
            MethodBlocks(4, methods, 0, following));
}

#[k::function(partial)]
fn TokenOutputBlocks(
    outputs: k::Term<List<CommitmentTokenOutput>>,
    index: k::Term<Int>,
    roots: k::Term<Map<Int, List<Int>>>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>> {
    if index == list::size(outputs) {
        following
    } else {
        TokenOutputRecord(
            list::get(outputs, index),
            map::get(roots, Packed(Owner::Token(index))),
            TokenOutputBlocks(outputs, index + 1, roots, following),
        )
    }
}

#[k::function(partial)]
fn TokenOutputRecord(
    output: k::Term<CommitmentTokenOutput>,
    root: k::Term<List<Int>>,
    following: k::Term<List<List<Int>>>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for TokenOutputRecord;
    token_output_record: (TokenOutput::Output(token, owner, storage), root, following) =>
        RecordBlocks(9, list::concat([Packed(Owner::Token(token)), Packed(Owner::Utxo(owner))],
            list::concat(storage, root)), following);
}

#[k::function(partial)]
fn CoordinatorBlocks(
    roots: k::Term<Map<Int, List<Int>>>,
    index: k::Term<Int>,
    end: k::Term<Int>,
) -> k::Term<List<List<Int>>> {
    if index == end {
        RecordBlocks(7, [], [])
    } else {
        RecordBlocks(
            6,
            list::concat(
                [Packed(Owner::Coord(index))],
                map::get(roots, Packed(Owner::Coord(index))),
            ),
            CoordinatorBlocks(roots, index + 1, end),
        )
    }
}
