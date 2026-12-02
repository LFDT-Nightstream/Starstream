//! Source declarations, implementations, and lists of yielded ABIs.

use crate::{Body, SourceDeclaration, SourceIdentifier, TypeAnnotation};

k::sorts! {
    AbiSignatures;
    AbiSignature: AbiSignatures;
    AbiImplementations;
    AbiImplementation: AbiImplementations;
    YieldAbis;
    impl YieldAbis for SourceIdentifier;
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum AbiDeclaration {
    #[k::syntax("abi {name} {{ {signatures} }}")]
    Declare {
        name: SourceIdentifier,
        signatures: AbiSignatures,
    },
}

#[k::constructors(sort = AbiSignatures, result = k::KResult)]
#[k::precedence(right(More))]
pub enum SignatureList {
    #[k::syntax("{method} {rest}")]
    More {
        method: AbiSignature,
        rest: AbiSignatures,
    },
}

#[k::constructors(sort = AbiSignature, result = k::KResult)]
pub enum Signature {
    #[k::syntax("fn {name}();")]
    Unit { name: SourceIdentifier },
    #[k::syntax("fn {name}() -> {result};")]
    Value {
        name: SourceIdentifier,
        result: TypeAnnotation,
    },
}

#[k::constructors(sort = AbiImplementations, result = k::KResult)]
#[k::precedence(right(More))]
pub enum ImplementationList {
    #[k::syntax("{method} {rest}")]
    More {
        method: AbiImplementation,
        rest: AbiImplementations,
    },
}

#[k::constructors(sort = AbiImplementation, result = k::KResult)]
pub enum Implementation {
    #[k::syntax("fn {name}() {{ {body} }}")]
    UnitBody { name: SourceIdentifier, body: Body },
    #[k::syntax("fn {name}() {{}}")]
    EmptyBody { name: SourceIdentifier },
    #[k::syntax("fn {name}() -> {result} {{ {body} }}")]
    ValueBody {
        name: SourceIdentifier,
        result: TypeAnnotation,
        body: Body,
    },
}

#[k::constructors(sort = YieldAbis, result = k::KResult)]
#[k::precedence(right(More))]
pub enum YieldAbiList {
    #[k::syntax("{abi}, {rest}")]
    More {
        abi: SourceIdentifier,
        rest: YieldAbis,
    },
}
