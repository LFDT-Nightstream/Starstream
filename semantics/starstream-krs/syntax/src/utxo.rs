//! UTXO declarations and storage layout syntax.

use crate::abi::{AbiImplementation, AbiImplementations};
use crate::{Body, BracedBlock, Parameters, SourceDeclaration, SourceIdentifier, TypeAnnotation};

// `main` selects the constructor production and also remains an identifier.
#[k::token(regex = r"main", prec = 4)]
pub struct MainKeyword(pub String);

k::sorts! {
    UtxoFields;
    UtxoParameters;
    PublicParameters: UtxoParameters;
    impl UtxoParameters for Parameters;
    UtxoMembers;
    UtxoMember: UtxoMembers;
    impl UtxoMember for AbiImplementation;
}

#[k::constructors(sort = PublicParameters, result = k::KResult)]
#[k::precedence((PublicLast, PublicTrailingParameter) > right (PublicMore, PrivateMore))]
pub enum UtxoFormalParameters {
    #[k::syntax("pub {name}: {ty}")]
    PublicLast {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("pub {name}: {ty},")]
    PublicTrailingParameter { name: SourceIdentifier, ty: TypeAnnotation },
    #[k::syntax("pub {name}: {ty}, {rest}")]
    PublicMore {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        rest: UtxoParameters,
    },
    #[k::syntax("{name}: {ty}, {rest}")]
    PrivateMore {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        rest: PublicParameters,
    },
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Utxo {
    #[k::syntax("utxo {name} {{}}")]
    EmptyUtxo { name: SourceIdentifier },
    #[k::syntax("utxo {name} {{ {members} }}")]
    Declaration {
        name: SourceIdentifier,
        members: UtxoMembers,
    },
}

#[k::constructors(sort = UtxoFields, result = k::KResult)]
#[k::precedence((Last) > right(Another))]
pub enum StorageFields {
    #[k::syntax("let mut {name}: {ty}; {rest}")]
    Another {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        rest: UtxoFields,
    },
    #[k::syntax("let mut {name}: {ty};")]
    Last {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
}

#[k::constructors(sort = UtxoMembers, result = k::KResult)]
#[k::precedence(right(More))]
pub enum UtxoMemberList {
    #[k::syntax("{member} {rest}")]
    More {
        member: UtxoMember,
        rest: UtxoMembers,
    },
}

#[k::constructors(sort = UtxoMember, result = k::KResult)]
pub enum Member {
    #[k::syntax("storage {{ {fields} }}")]
    Storage { fields: UtxoFields },
    #[k::syntax("storage {{}}")]
    EmptyStorage(),
    #[k::syntax("impl {abi} {{ {methods} }}")]
    AbiImpl {
        abi: SourceIdentifier,
        methods: AbiImplementations,
    },
    #[k::syntax("impl {abi} {{}}")]
    AbiImplEmpty { abi: SourceIdentifier },
    #[k::syntax("{main} fn {name}() {{ {body} }}")]
    Constructor {
        main: MainKeyword,
        name: SourceIdentifier,
        body: Body,
    },
    #[k::syntax("{main} fn {name}({parameters}) {{ {body} }}")]
    ConstructorWithParameters {
        main: MainKeyword,
        name: SourceIdentifier,
        parameters: Parameters,
        body: Body,
    },
    #[k::syntax("{main} fn {name}({parameters}) {{ {body} }}")]
    ConstructorWithPublicParameters {
        main: MainKeyword,
        name: SourceIdentifier,
        parameters: PublicParameters,
        body: Body,
    },
    #[k::syntax("pub fn {name}() {body}")]
    UnitMethod { name: SourceIdentifier, body: BracedBlock },
    #[k::syntax("pub fn {name}({parameters}) {body}")]
    UnitMethodWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
        body: BracedBlock,
    },
    #[k::syntax("pub fn {name}() -> {ty} {body}")]
    Method {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        body: BracedBlock,
    },
    #[k::syntax("pub fn {name}({parameters}) -> {ty} {body}")]
    MethodWithParameters {
        name: SourceIdentifier,
        parameters: UtxoParameters,
        ty: TypeAnnotation,
        body: BracedBlock,
    },
}
