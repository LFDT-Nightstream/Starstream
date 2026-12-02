//! UTXO declarations and storage layout syntax.

use crate::abi::AbiImplementations;
use crate::{Body, Parameters, SourceDeclaration, SourceIdentifier, TypeAnnotation};

// `main` selects the constructor production and also remains an identifier.
#[k::token(regex = r"main", prec = 4)]
pub struct MainKeyword(pub String);

k::sorts! {
    UtxoFields;
    UtxoMembers;
    UtxoMember: UtxoMembers;
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Utxo {
    #[k::syntax("utxo {name} {{ storage {{ {fields} }} {members} }}")]
    WithStorage {
        name: SourceIdentifier,
        fields: UtxoFields,
        members: UtxoMembers,
    },
    #[k::syntax("utxo {name} {{ {members} }}")]
    WithoutStorage {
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
    #[k::syntax("impl {abi} {{ {methods} }}")]
    AbiImpl {
        abi: SourceIdentifier,
        methods: AbiImplementations,
    },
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
    #[k::syntax("pub fn {name}() {{ {body} }}")]
    UnitMethod { name: SourceIdentifier, body: Body },
    #[k::syntax("pub fn {name}() -> {ty} {{ {body} }}")]
    Method {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        body: Body,
    },
}
