//! Storage read at the post-scheduling token output boundary.

use k::builtin::{Int, KSequence, List, String, list};

k::sorts! {
    TokenOutputTailStep;
    TokenOutputTailRequest: k::KItem;
    TokenOutputTailResult;
}

#[k::constructors(sort = TokenOutputTailStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#tokenTailGetter({interface}, {storage})")]
    GetTokenStorage { interface: Int, storage: List<Int> },
    #[k::syntax("#tokenTailOther({event})")]
    Other { event: String },
}

#[k::constructors(sort = TokenOutputTailRequest, result = k::KResult, internal)]
pub enum Request {
    #[k::syntax("#scanTokenOutputTail({process}, {remaining})")]
    Scan {
        process: Int,
        remaining: List<TokenOutputTailStep>,
    },
}

#[k::constructors(sort = TokenOutputTailResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#pendingTokenOutputTail")]
    Pending(),
    #[k::syntax("#readTokenOutput({interface}, {storage})")]
    Read { interface: Int, storage: List<Int> },
    #[k::syntax("#missingTokenStorageRead({process}, {remaining})")]
    MissingStorageRead { process: Int, remaining: Int },
}

#[k::configuration]
pub struct TokenOutputTail {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: TokenOutputTailResult,
}

impl TokenOutputTail {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] request: TokenOutputTailRequest) -> Self {
        Self {
            k: k::k![request],
            result: Result::Pending(),
        }
    }
}

k::rules! {
    for TokenOutputTail;

    scan_token_tail: { k: [Request::Scan(process, remaining)], result: Result::Pending() }
        => { k: [], result: ReadTail(process, remaining) };
}

#[k::end(finished)]
pub fn storage_read(
    k::cells! { result: k::configuration::Cell(Result::Read(_, _)), .. }: TokenOutputTail,
) {
}

#[k::end(finished)]
pub fn storage_read_missing(
    k::cells! { result: k::configuration::Cell(Result::MissingStorageRead(_, _)), .. }: TokenOutputTail,
) {
}

#[k::function(total)]
fn ReadTail(
    process: k::Term<Int>,
    remaining: k::Term<List<TokenOutputTailStep>>,
) -> k::Term<TokenOutputTailResult>;

k::equations! {
    for ReadTail;

    singleton_getter: (_, [Step::GetTokenStorage(interface, storage)]) => Result::Read(interface, storage);
    #[k::equation(owise)]
    missing_or_extra_step: (process, remaining) => Result::MissingStorageRead(process, list::size(remaining));
}
