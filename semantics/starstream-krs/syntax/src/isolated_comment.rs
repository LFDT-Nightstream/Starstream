use k::builtin::KSequence;

// The LF belongs to the isolated token, so this match is longer than skipped line layout.
#[k::token(regex = r"{StarstreamLineComment}\n")]
pub struct IsolatedLineComment(pub String);

#[k::configuration]
pub struct IsolatedComment {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub comment: IsolatedLineComment,
}

impl IsolatedComment {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] comment: IsolatedLineComment) -> Self {
        Self {
            k: k::k![],
            comment,
        }
    }
}

#[k::end(finished)]
pub fn parsed(
    comment: k::Term<IsolatedLineComment>,
    k::cells! { comment: k::configuration::Cell(comment), .. }: IsolatedComment,
) {
}
