//! Source-level test declarations and their contextual keyword.

use k::builtin::string;

#[cfg(not(syntax_mode = "ast_only"))]
use crate::quoted::{DecodeQuotedSource, QuotedSource};
use crate::{Body, SourceDeclaration};

#[k::token(regex = r"test", prec = 4)]
pub struct TestKeyword(pub String);

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum TestDeclaration {
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("{keyword} {description} {{ {body} }}")]
    #[k::desugar]
    ParsedNamedTest {
        keyword: TestKeyword,
        description: QuotedSource,
        body: Body,
    },
    #[k::syntax("#namedTest({keyword}, {description}, {body})", internal)]
    NamedTest {
        keyword: TestKeyword,
        description: string::String,
        body: Body,
    },
    #[k::syntax("{keyword} {{ {body} }}")]
    AnonymousTest { keyword: TestKeyword, body: Body },
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("{keyword} {description} {{}}")]
    #[k::desugar]
    ParsedEmptyNamedTest {
        keyword: TestKeyword,
        description: QuotedSource,
    },
    #[k::syntax("#emptyNamedTest({keyword}, {description})", internal)]
    EmptyNamedTest {
        keyword: TestKeyword,
        description: string::String,
    },
    #[k::syntax("{keyword} {{}}")]
    EmptyAnonymousTest { keyword: TestKeyword },
}

#[cfg(not(syntax_mode = "ast_only"))]
#[k::desugar]
fn named_test(
    k::term![TestDeclaration::ParsedNamedTest(keyword, name, body)]: k::Term<SourceDeclaration>,
) -> k::Term<SourceDeclaration> {
    TestDeclaration::NamedTest(keyword, DecodeQuotedSource(name), body)
}

#[cfg(not(syntax_mode = "ast_only"))]
#[k::desugar]
fn empty_named_test(
    k::term![TestDeclaration::ParsedEmptyNamedTest(keyword, name)]: k::Term<SourceDeclaration>,
) -> k::Term<SourceDeclaration> {
    TestDeclaration::EmptyNamedTest(keyword, DecodeQuotedSource(name))
}
