use starstream_types::{Span, ast::IntegerRadix};

/// A single lexical token with its byte span in source.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

/// All token kinds produced by the Starstream lexer.
///
/// Strict keywords are dedicated variants and cannot be used as identifiers.
/// Contextual keywords (`contract`, `script`, `utxo`, `token`, `test`,
/// `storage`, `main`, `impl`, `event`, `effect`, `indexed`, `mint`, `burn`)
/// lex as [`TokenKind::Ident`] and are matched by text only in their valid
/// grammatical positions.
///
/// Standalone `_` is reserved as [`TokenKind::Underscore`] and cannot be used
/// as an identifier. Names like `_0`, `_foo`, or `__` lex as [`TokenKind::Ident`].
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum TokenKind {
    // Identifiers & wildcard
    Ident,
    Underscore,

    // Literals
    Int(IntegerRadix),
    String,

    // Strict keywords
    KwLet,
    KwPub,
    KwMut,
    KwIf,
    KwElse,
    KwWhile,
    KwTrue,
    KwFalse,
    KwFn,
    KwReturn,
    KwResume,
    KwStruct,
    KwEnum,
    KwMatch,
    KwAbi,
    KwEmit,
    KwImport,
    KwFrom,
    KwAs,
    KwRaise,
    KwRuntime,
    KwDisclose,
    KwIs,
    KwYield,
    KwTry,
    KwWith,
    KwError,

    // Delimiters
    LParen,
    RParen,
    LBrace,
    RBrace,

    // Multi-character operators & punctuation
    ColonColon, // ::
    Arrow,      // ->
    FatArrow,   // =>
    Shl,        // <<
    Shr,        // >>
    LtEq,       // <=
    GtEq,       // >=
    EqEq,       // ==
    BangEq,     // !=
    AndAnd,     // &&
    OrOr,       // ||

    // Single-character operators & punctuation
    Comma,   // ,
    Semi,    // ;
    Colon,   // :
    Dot,     // .
    Eq,      // =
    Lt,      // <
    Gt,      // >
    Plus,    // +
    Minus,   // -
    Star,    // *
    Slash,   // /
    Percent, // %
    Bang,    // !
    Amp,     // &
    Caret,   // ^
    Pipe,    // |

    // End of input
    Eof,
}

impl TokenKind {
    /// Look up whether an identifier slice is a strict reserved keyword.
    #[must_use]
    pub fn keyword_from_str(text: &str) -> Option<Self> {
        Some(match text {
            "let" => Self::KwLet,
            "pub" => Self::KwPub,
            "mut" => Self::KwMut,
            "if" => Self::KwIf,
            "else" => Self::KwElse,
            "while" => Self::KwWhile,
            "true" => Self::KwTrue,
            "false" => Self::KwFalse,
            "fn" => Self::KwFn,
            "return" => Self::KwReturn,
            "resume" => Self::KwResume,
            "struct" => Self::KwStruct,
            "enum" => Self::KwEnum,
            "match" => Self::KwMatch,
            "abi" => Self::KwAbi,
            "emit" => Self::KwEmit,
            "import" => Self::KwImport,
            "from" => Self::KwFrom,
            "as" => Self::KwAs,
            "raise" => Self::KwRaise,
            "runtime" => Self::KwRuntime,
            "disclose" => Self::KwDisclose,
            "is" => Self::KwIs,
            "yield" => Self::KwYield,
            "try" => Self::KwTry,
            "with" => Self::KwWith,
            "error" => Self::KwError,
            _ => return None,
        })
    }

    /// Returns true if this token is one of the strict reserved keywords.
    #[must_use]
    pub const fn is_keyword(self) -> bool {
        matches!(
            self,
            Self::KwLet
                | Self::KwPub
                | Self::KwMut
                | Self::KwIf
                | Self::KwElse
                | Self::KwWhile
                | Self::KwTrue
                | Self::KwFalse
                | Self::KwFn
                | Self::KwReturn
                | Self::KwResume
                | Self::KwStruct
                | Self::KwEnum
                | Self::KwMatch
                | Self::KwAbi
                | Self::KwEmit
                | Self::KwImport
                | Self::KwFrom
                | Self::KwAs
                | Self::KwRaise
                | Self::KwRuntime
                | Self::KwDisclose
                | Self::KwIs
                | Self::KwYield
                | Self::KwTry
                | Self::KwWith
                | Self::KwError
        )
    }

    /// Short display label used in error messages (e.g. `` `;` ``, `` `fn` ``).
    #[must_use]
    pub const fn expected_label(self) -> &'static str {
        match self {
            Self::Ident => "an identifier",
            Self::Underscore => "`_`",
            Self::Int(_) => "a number",
            Self::String => "a string literal",
            Self::KwLet => "`let`",
            Self::KwPub => "`pub`",
            Self::KwMut => "`mut`",
            Self::KwIf => "`if`",
            Self::KwElse => "`else`",
            Self::KwWhile => "`while`",
            Self::KwTrue => "`true`",
            Self::KwFalse => "`false`",
            Self::KwFn => "`fn`",
            Self::KwReturn => "`return`",
            Self::KwResume => "`resume`",
            Self::KwStruct => "`struct`",
            Self::KwEnum => "`enum`",
            Self::KwMatch => "`match`",
            Self::KwAbi => "`abi`",
            Self::KwEmit => "`emit`",
            Self::KwImport => "`import`",
            Self::KwFrom => "`from`",
            Self::KwAs => "`as`",
            Self::KwRaise => "`raise`",
            Self::KwRuntime => "`runtime`",
            Self::KwDisclose => "`disclose`",
            Self::KwIs => "`is`",
            Self::KwYield => "`yield`",
            Self::KwTry => "`try`",
            Self::KwWith => "`with`",
            Self::KwError => "`error`",
            Self::LParen => "`(`",
            Self::RParen => "`)`",
            Self::LBrace => "`{`",
            Self::RBrace => "`}`",
            Self::ColonColon => "`::`",
            Self::Arrow => "`->`",
            Self::FatArrow => "`=>`",
            Self::Shl => "`<<`",
            Self::Shr => "`>>`",
            Self::LtEq => "`<=`",
            Self::GtEq => "`>=`",
            Self::EqEq => "`==`",
            Self::BangEq => "`!=`",
            Self::AndAnd => "`&&`",
            Self::OrOr => "`||`",
            Self::Comma => "`,`",
            Self::Semi => "`;`",
            Self::Colon => "`:`",
            Self::Dot => "`.`",
            Self::Eq => "`=`",
            Self::Lt => "`<`",
            Self::Gt => "`>`",
            Self::Plus => "`+`",
            Self::Minus => "`-`",
            Self::Star => "`*`",
            Self::Slash => "`/`",
            Self::Percent => "`%`",
            Self::Bang => "`!`",
            Self::Amp => "`&`",
            Self::Caret => "`^`",
            Self::Pipe => "`|`",
            Self::Eof => "the end of the file",
        }
    }

    /// Friendly description of an unexpected token actually found in source.
    #[must_use]
    pub fn describe_found(self, text: &str) -> String {
        match self {
            Self::Ident => format!("`{text}`"),
            Self::Int(_) => format!("number `{text}`"),
            Self::String => "a string literal".to_string(),
            Self::Eof => "the end of the file".to_string(),
            _ => self.expected_label().to_string(),
        }
    }
}
