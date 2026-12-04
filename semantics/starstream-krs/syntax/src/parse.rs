use crate::{SourceDeclaration, SourceDeclarations, SourceProgram};
use k::builtin::KSequence;

mod identifier_lexicals;

// Use the pinned Unicode source classes while preserving the builtin Id term.
#[k::token(regex = r"{StarstreamXidStart}{StarstreamXidContinue}*")]
pub type UnicodeId = k::builtin::Id;

// Match Starstream's White_Space characters while preserving K's comment boundaries.
k::layout! {
    r"(\/\*([^\*]|(\*+([^\*\/])))*\*+\/)",
    "(\\/\\/[^\\n-\\r\u{0085}\u{2028}\u{2029}]*)",
    "[\\ \\t\\n-\\r\u{0085}\u{00A0}\u{1680}\u{2000}-\u{200A}\u{2028}\u{2029}\u{202F}\u{205F}\u{3000}]",
}

k::sorts! {
    SourceFile;
    impl SourceFile for ParsedDeclarations;
}

#[k::syntax_list(separator = "")]
pub enum ParsedDeclarations {
    Cons {
        head: SourceDeclaration,
        tail: ParsedDeclarations,
    },
    Nil(),
}

#[k::token(regex = r"#![^\n]*\n")]
pub struct Shebang(pub String);

#[k::constructors(sort = SourceFile, result = k::KResult)]
pub enum File {
    #[k::syntax("{shebang}{program}")]
    WithShebang {
        shebang: Shebang,
        program: ParsedDeclarations,
    },
}

#[k::function(total, internal)]
pub fn ProgramOf(file: k::Term<SourceFile>) -> k::Term<SourceProgram>;

#[k::function(total, internal)]
pub fn ProgramFromDeclarations(declarations: k::Term<ParsedDeclarations>)
-> k::Term<SourceProgram>;

k::equations! {
    for ProgramOf;
    with_shebang: (File::WithShebang(_, program)) => ProgramFromDeclarations(program);
}

k::equations! {
    for ProgramFromDeclarations;
    empty: (ParsedDeclarations::Nil()) => SourceDeclarations::Empty();
    single: (ParsedDeclarations::Cons(head, ParsedDeclarations::Nil())) => head;
    more: (ParsedDeclarations::Cons(head, ParsedDeclarations::Cons(next, rest))) =>
        SourceDeclarations::More(head, ProgramFromDeclarations(ParsedDeclarations::Cons(next, rest)));
}

#[k::equation]
fn without_shebang(
    program: ParsedDeclarations,
    k::term![ProgramOf(program)]: k::Term<SourceProgram>,
) -> k::Term<SourceProgram> {
    ProgramFromDeclarations(program)
}

#[k::configuration]
pub struct Parse {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub ast: SourceProgram,
}

impl Parse {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] ast: SourceFile) -> Self {
        Self {
            k: k::k![],
            ast: ProgramOf(ast),
        }
    }
}

#[k::end(finished)]
pub fn parsed(
    ast: k::Term<SourceProgram>,
    k::cells! { ast: k::configuration::Cell(ast), .. }: Parse,
) {
}
