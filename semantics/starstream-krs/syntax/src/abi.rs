//! Source declarations, implementations, and lists of yielded ABIs.

use crate::utxo::{PublicParameters, UtxoParameters};
use crate::{Body, Parameters, SourceDeclaration, SourceExpr, SourceIdentifier, TypeAnnotation};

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
    #[k::syntax("abi {name} {{}}")]
    EmptyAbi { name: SourceIdentifier },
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
    #[k::syntax("fn {name}({parameters});")]
    UnitWithParameters {
        name: SourceIdentifier,
        parameters: Parameters,
    },
    #[k::syntax("fn {name}() -> {result};")]
    Value {
        name: SourceIdentifier,
        result: TypeAnnotation,
    },
    #[k::syntax("fn {name}({parameters}) -> {result};")]
    ValueWithParameters {
        name: SourceIdentifier,
        parameters: Parameters,
        result: TypeAnnotation,
    },
    #[k::syntax("event {name}({parameters});")]
    Event {
        name: SourceIdentifier,
        parameters: Parameters,
    },
    #[k::syntax("event {name}({parameters});")]
    EventWithPublicParameters {
        name: SourceIdentifier,
        parameters: PublicParameters,
    },
    #[k::syntax("event {name}();")]
    EventWithoutParameters { name: SourceIdentifier },
    #[k::syntax("effect {name}();")]
    UnitEffect { name: SourceIdentifier },
    #[k::syntax("effect {name}({parameters});")]
    UnitEffectWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
    },
    #[k::syntax("effect {name}() -> {result};")]
    ValueEffect {
        name: SourceIdentifier,
        result: TypeAnnotation,
    },
    #[k::syntax("effect {name}({parameters}) -> {result};")]
    ValueEffectWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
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
    #[k::syntax("fn {name}({parameters}) {{ {body} }}")]
    UnitBodyWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
        body: Body,
    },
    #[k::syntax("fn {name}() {{}}")]
    EmptyBody { name: SourceIdentifier },
    #[k::syntax("fn {name}({parameters}) {{}}")]
    EmptyBodyWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
    },
    #[k::syntax("fn {name}() -> {result} {{ {body} }}")]
    ValueBody {
        name: SourceIdentifier,
        result: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("fn {name}({parameters}) -> {result} {{ {body} }}")]
    ValueBodyWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
        result: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("fn {name}() -> {result} {{}}")]
    EmptyValueBody {
        name: SourceIdentifier,
        result: TypeAnnotation,
    },
    #[k::syntax("fn {name}({parameters}) -> {result} {{}}")]
    EmptyValueBodyWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
        result: TypeAnnotation,
    },
}

#[k::constructors(sort = YieldAbis, result = k::KResult)]
#[k::precedence((TrailingAbi) > right(More))]
pub enum YieldAbiList {
    #[k::syntax("{abi}, {rest}")]
    More {
        abi: SourceIdentifier,
        rest: YieldAbis,
    },
    #[k::syntax("{abi},")]
    TrailingAbi { abi: SourceIdentifier },
}

#[k::constructors(sort = SourceExpr, result = k::KResult)]
pub enum YieldExpression {
    #[k::syntax("yield()")]
    YieldNoAbis(),
    #[k::syntax("yield({abis})")]
    YieldWithAbis { abis: YieldAbis },
}
