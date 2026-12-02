//! Token declarations, indexed storage, and lifecycle functions.

use crate::abi::{AbiImplementation, AbiImplementations};
use crate::{SourceDeclaration, SourceIdentifier, TypeAnnotation};

#[k::token(regex = r"token", prec = 4)]
pub struct TokenKeyword(pub String);
#[k::token(regex = r"mint", prec = 4)]
pub struct MintKeyword(pub String);
#[k::token(regex = r"burn", prec = 4)]
pub struct BurnKeyword(pub String);
#[k::token(regex = r"indexed", prec = 4)]
pub struct IndexedKeyword(pub String);

k::sorts! {
    TokenParts;
    TokenPart: TokenParts;
    impl TokenPart for AbiImplementation;
    TokenFields;
    TokenField: TokenFields;
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Token {
    #[k::syntax("{keyword} {name} {{ {parts} }}")]
    Token {
        keyword: TokenKeyword,
        name: SourceIdentifier,
        parts: TokenParts,
    },
    #[k::syntax("{keyword} {name} {{}}")]
    EmptyToken {
        keyword: TokenKeyword,
        name: SourceIdentifier,
    },
}

#[k::constructors(sort = TokenParts, result = k::KResult)]
#[k::precedence(right(MoreParts))]
pub enum Parts {
    #[k::syntax("{part} {rest}")]
    MoreParts { part: TokenPart, rest: TokenParts },
}

#[k::constructors(sort = TokenPart, result = k::KResult)]
pub enum Part {
    #[k::syntax("storage {{ {fields} }}")]
    TokenStorage { fields: TokenFields },
    #[k::syntax("storage {{}}")]
    EmptyTokenStorage(),
    #[k::syntax("{keyword} {function}")]
    Mint {
        keyword: MintKeyword,
        function: AbiImplementation,
    },
    #[k::syntax("{keyword} {function}")]
    Burn {
        keyword: BurnKeyword,
        function: AbiImplementation,
    },
    #[k::syntax("impl {abi} {{ {methods} }}")]
    TokenAbiImpl {
        abi: SourceIdentifier,
        methods: AbiImplementations,
    },
    #[k::syntax("impl {abi} {{}}")]
    TokenAbiImplEmpty { abi: SourceIdentifier },
}

#[k::constructors(sort = TokenField, result = k::KResult)]
pub enum Field {
    #[k::syntax("let mut {name}: {ty};")]
    TokenField {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("{keyword} let mut {name}: {ty};")]
    IndexedTokenField {
        keyword: IndexedKeyword,
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
}

#[k::constructors(sort = TokenFields, result = k::KResult)]
#[k::precedence(right(MoreFields))]
pub enum Fields {
    #[k::syntax("{field} {rest}")]
    MoreFields {
        field: TokenField,
        rest: TokenFields,
    },
}
