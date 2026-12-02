//! Source-level test declarations and their contextual keyword.

use k::builtin::string;

use crate::{Body, SourceDeclaration};

#[k::token(regex = r"test", prec = 4)]
pub struct TestKeyword(pub String);

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum TestDeclaration {
    #[k::syntax("{keyword} {description} {{ {body} }}")]
    NamedTest {
        keyword: TestKeyword,
        description: string::String,
        body: Body,
    },
    #[k::syntax("{keyword} {{ {body} }}")]
    AnonymousTest { keyword: TestKeyword, body: Body },
    #[k::syntax("{keyword} {description} {{}}")]
    EmptyNamedTest {
        keyword: TestKeyword,
        description: string::String,
    },
    #[k::syntax("{keyword} {{}}")]
    EmptyAnonymousTest { keyword: TestKeyword },
}
