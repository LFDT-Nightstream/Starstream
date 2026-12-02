use crate::SourceProgram;
use k::builtin::KSequence;

#[k::configuration]
pub struct Parse {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub ast: SourceProgram,
}

impl Parse {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] ast: SourceProgram) -> Self {
        Self { k: k::k![], ast }
    }
}

#[k::end(finished)]
pub fn parsed(
    ast: k::Term<SourceProgram>,
    k::cells! { ast: k::configuration::Cell(ast), .. }: Parse,
) {
}
