use super::*;
use starstream_interleaving_spec::{EntryCall, MethodHash, OutputUtxo, StarstreamValue};

const COORDINATOR: CoroutineId = CoroutineId::Coord(1);
const UTXO: CoroutineId = CoroutineId::Utxo(0);
const COORDINATOR_ROOT: [u64; 4] = [11, 12, 13, 14];
const UTXO_ROOT: [u64; 4] = [21, 22, 23, 24];
const METHODS: usize = 3;

const TERMINAL_ZERO: [&str; 7] = [
    "COL_HOST_FRAME_DEPTH",
    "COL_HOST_AWAITING",
    "COL_HOST_SUSPEND_PENDING",
    "COL_OBJECT_ACTIVE",
    "COL_HOST_EVENTS_REMAINING",
    "COL_HOST_EVENT_SLOT_CURSOR",
    "COL_TRAPPED",
];

fn indexed(family: &str) -> Vec<String> {
    (0..4).map(|i| format!("{family}[{i}]")).collect()
}

fn statement() -> TransactionStatement {
    TransactionStatement {
        input_tokens: Vec::new(),
        output_tokens: Vec::new(),
        signers: Default::default(),
        entry: EntryCall {
            resource_ids: [0; 4],
            script: MethodHash([1; 8]),
            arguments: StarstreamValue::UNIT_VALUE,
        },
        inputs: vec![],
        outputs: vec![OutputUtxo {
            utxo: 0,
            storage: StarstreamValue([5, 6, 7, 8]),
            methods: vec![MethodHash([9; 8])],
        }],
    }
}

fn commitment(statement: &TransactionStatement) -> [u64; 4] {
    let roots = TraceCommitments::from([
        (COORDINATOR.encoded(), COORDINATOR_ROOT),
        (UTXO.encoded(), UTXO_ROOT),
    ]);
    transaction_commitment(statement, &roots).unwrap()
}

/// Named states in the shape of verified claims: a terminal coordinator and UTXO, and an
/// interleaving that starts at the verifier's state for a dictionary of `methods` entries and
/// ends a finished transaction whose IO words commit to [`statement`].
struct Fixture {
    methods: usize,
    wasm_names: Vec<String>,
    wasm_initial: Vec<Fq>,
    wasm_last: [Vec<Fq>; 2],
    il_names: Vec<String>,
    il_initial: Vec<Fq>,
    il_last: Vec<Fq>,
    coroutines: [CoroutineId; 2],
}

impl Fixture {
    fn new() -> Self {
        let mut wasm_names = vec!["COL_PC".to_owned(), "COL_ACTIVATION_FINISHED".to_owned()];
        wasm_names.extend(TERMINAL_ZERO.map(str::to_owned));
        wasm_names.extend(indexed("COL_COMM_CHAIN"));
        let wasm_last = |root: [u64; 4]| {
            let mut words = vec![Fq::reduce(7), Fq::ONE];
            words.extend([Fq::ZERO; 7]);
            words.extend(root.map(Fq::reduce));
            words
        };
        let mut il_names: Vec<String> = [
            "COL_METHOD_DICTIONARY_LEN",
            "COL_CURR",
            "COL_CALL_SP",
            "COL_INSTANCE_DEPTH",
            "COL_TX_PHASE",
            "COL_LAST_INPUT_HAS_ABI",
            "COL_NEXT_COORD_ID",
            "COL_COORD_CURSOR",
        ]
        .map(str::to_owned)
        .into();
        il_names.extend(indexed("COL_IO"));
        let il_initial = il_names
            .iter()
            .map(|name| initial_word(name, METHODS).unwrap())
            .collect();
        let mut il_last = vec![
            Fq::reduce(METHODS as u64),
            Fq::reduce(COORDINATOR.encoded().into()),
            Fq::ZERO,
            Fq::ZERO,
            Fq::reduce(FINISHED),
            Fq::ONE,
            Fq::reduce(2),
            Fq::reduce(2),
        ];
        il_last.extend(commitment(&statement()).map(Fq::reduce));
        Self {
            methods: METHODS,
            wasm_initial: vec![Fq::ZERO; wasm_names.len()],
            wasm_names,
            wasm_last: [wasm_last(COORDINATOR_ROOT), wasm_last(UTXO_ROOT)],
            il_names,
            il_initial,
            il_last,
            coroutines: [COORDINATOR, UTXO],
        }
    }

    fn check(&self, statement: &TransactionStatement) -> Result<(), TransactionReject> {
        let wasm: Vec<(CoroutineId, Run<'_>)> = self
            .coroutines
            .iter()
            .zip(&self.wasm_last)
            .map(|(&coroutine, last)| {
                let run = Run {
                    names: &self.wasm_names,
                    initial: &self.wasm_initial,
                    last,
                };
                (coroutine, run)
            })
            .collect();
        let interleaving = Run {
            names: &self.il_names,
            initial: &self.il_initial,
            last: &self.il_last,
        };
        check(statement, self.methods, &wasm, interleaving)
    }

    fn set_wasm(&mut self, run: usize, name: &str, word: Fq) {
        let k = self.wasm_names.iter().position(|n| n == name).unwrap();
        self.wasm_last[run][k] = word;
    }

    fn set_il(&mut self, name: &str, word: Fq) {
        let k = self.il_names.iter().position(|n| n == name).unwrap();
        self.il_last[k] = word;
    }
}

#[test]
fn accepts_a_finished_transaction_under_its_statement() {
    assert_eq!(Fixture::new().check(&statement()), Ok(()));
}

#[test]
fn refuses_a_state_of_the_wrong_width_or_without_a_checked_word() {
    let mut short = Fixture::new();
    short.wasm_last[1].pop();
    assert_eq!(
        short.check(&statement()),
        Err(TransactionReject::State { run: 1 })
    );
    let mut unnamed = Fixture::new();
    let k = unnamed
        .wasm_names
        .iter()
        .position(|n| n == "COL_TRAPPED")
        .unwrap();
    unnamed.wasm_names[k] = "COL_OTHER".to_owned();
    assert_eq!(
        unnamed.check(&statement()),
        Err(TransactionReject::State { run: 0 })
    );
    let mut interleaving = Fixture::new();
    interleaving.il_initial.pop();
    assert_eq!(
        interleaving.check(&statement()),
        Err(TransactionReject::State { run: 2 })
    );
}

#[test]
fn refuses_a_wasm_run_that_is_not_terminal_or_trapped() {
    let mut running = Fixture::new();
    running.set_wasm(1, "COL_ACTIVATION_FINISHED", Fq::ZERO);
    assert_eq!(
        running.check(&statement()),
        Err(TransactionReject::Unfinished { run: 1 })
    );
    for name in TERMINAL_ZERO {
        let mut busy = Fixture::new();
        busy.set_wasm(0, name, Fq::ONE);
        assert_eq!(
            busy.check(&statement()),
            Err(TransactionReject::Unfinished { run: 0 }),
            "{name}"
        );
    }
}

#[test]
fn refuses_a_coroutine_claimed_twice_or_that_does_not_pack() {
    let mut twice = Fixture::new();
    twice.coroutines = [COORDINATOR, COORDINATOR];
    assert_eq!(
        twice.check(&statement()),
        Err(TransactionReject::Coroutine { run: 1 })
    );
    let mut wide = Fixture::new();
    wide.coroutines[0] = CoroutineId::Coord(u32::MAX);
    assert_eq!(
        wide.check(&statement()),
        Err(TransactionReject::Coroutine { run: 0 })
    );
}

#[test]
fn refuses_an_interleaving_that_starts_elsewhere() {
    let mut moved = Fixture::new();
    moved.il_initial[1] = Fq::ONE;
    assert_eq!(moved.check(&statement()), Err(TransactionReject::Start));
    let mut unknown = Fixture::new();
    unknown.il_names[0] = "COL_UNKNOWN".to_owned();
    assert_eq!(unknown.check(&statement()), Err(TransactionReject::Start));
    let mut dictionary = Fixture::new();
    dictionary.methods = METHODS + 1;
    assert_eq!(
        dictionary.check(&statement()),
        Err(TransactionReject::Start)
    );
}

#[test]
fn refuses_an_interleaving_that_does_not_finish_the_transaction() {
    let unfinished = [
        ("COL_CALL_SP", Fq::ONE),
        ("COL_CURR", Fq::reduce(UTXO.encoded().into())),
        (
            "COL_CURR",
            Fq::reduce(CoroutineId::Token(0).encoded().into()),
        ),
        ("COL_CURR", Fq::reduce(3)),
        ("COL_CURR", Fq::reduce(u64::from(u32::MAX) + 2)),
        ("COL_INSTANCE_DEPTH", Fq::ONE),
        ("COL_TX_PHASE", Fq::ONE),
    ];
    for (name, word) in unfinished {
        let mut fixture = Fixture::new();
        fixture.set_il(name, word);
        assert_eq!(
            fixture.check(&statement()),
            Err(TransactionReject::Finish),
            "{name}"
        );
    }
}

#[test]
fn refuses_roots_the_statement_does_not_frame() {
    let mut wide = statement();
    wide.outputs[0].storage.0[0] = u64::MAX;
    assert_eq!(
        Fixture::new().check(&wide),
        Err(TransactionReject::Statement)
    );
    let mut two_coordinators = Fixture::new();
    two_coordinators.coroutines = [COORDINATOR, CoroutineId::Coord(2)];
    assert_eq!(
        two_coordinators.check(&statement()),
        Err(TransactionReject::Statement)
    );
}

#[test]
fn refuses_io_words_other_than_the_commitment() {
    let mut changed = statement();
    changed.entry.arguments.0[0] = 1;
    assert_eq!(
        Fixture::new().check(&changed),
        Err(TransactionReject::Commitment),
        "a changed statement"
    );
    let mut root = Fixture::new();
    let changed_root = Fq::reduce(COORDINATOR_ROOT[2] + 1);
    root.set_wasm(0, "COL_COMM_CHAIN[2]", changed_root);
    assert_eq!(
        root.check(&statement()),
        Err(TransactionReject::Commitment),
        "a changed root"
    );
    let mut swapped = Fixture::new();
    swapped.coroutines = [UTXO, COORDINATOR];
    assert_eq!(
        swapped.check(&statement()),
        Err(TransactionReject::Commitment),
        "the coroutines swapped"
    );
    let mut io = Fixture::new();
    io.set_il("COL_IO[3]", Fq::ZERO);
    assert_eq!(
        io.check(&statement()),
        Err(TransactionReject::Commitment),
        "changed IO words"
    );
}

#[test]
fn linked_create_roles_follow_the_ledger_order() {
    let (coordinator, utxo) = (CoroutineId::Coord(1), CoroutineId::Utxo(3));
    assert!(check_roles(&[coordinator, utxo]).is_ok());
    assert!(check_roles(&[coordinator]).is_ok());
    assert!(check_roles(&[coordinator, utxo, CoroutineId::Utxo(4)]).is_ok());
    assert!(check_roles(&[coordinator, CoroutineId::Coord(2)]).is_ok());
    let refused = [
        &[][..],
        &[CoroutineId::Coord(2), coordinator],
        &[utxo, coordinator],
        &[CoroutineId::Coord(u32::MAX), utxo],
    ];
    for roles in refused {
        assert!(matches!(
            check_roles(roles),
            Err(VerifyError::Transaction(TransactionReject::Roles))
        ));
    }
}

#[test]
fn a_rejected_rule_reads_as_the_ledger_reports_it() {
    let error = VerifyError::from(TransactionReject::Commitment);
    assert_eq!(error.to_string(), "Transaction(Commitment)");
}
