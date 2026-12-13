//! Resolved callable targets shared by checked code and its consumers.

use crate::host::HostFunction;
use crate::token::TokenOperation;
use k::builtin::{Int, string};

k::sorts! {
    CallTarget;
    DeclarationId;
    DeclarationKind;
    SourceOrigin;
}

#[k::constructors(sort = DeclarationId, result = k::KResult, internal)]
pub enum DeclId {
    #[k::syntax("#declared({module}, {kind}, {name})")]
    Declared {
        module: string::String,
        kind: DeclarationKind,
        name: string::String,
    },
    /// A source event belongs to the ABI that declares it.
    #[k::symbol("checkedAbiEventDeclaration")]
    #[k::syntax("#declaredAbiEvent({module}, {abi}, {name})")]
    AbiEvent {
        module: string::String,
        abi: string::String,
        name: string::String,
    },
    #[k::syntax("#declaredAbiEffect({module}, {abi}, {name})")]
    AbiEffect {
        module: string::String,
        abi: string::String,
        name: string::String,
    },
    /// Private helpers can shadow earlier helpers in the same UTXO.
    #[k::syntax("#utxoHelperDeclaration({owner}, {index})")]
    UtxoHelper { owner: DeclarationId, index: Int },
    /// The ordinal is the member's position in the checked token declaration.
    #[k::syntax("#tokenMemberDeclaration({owner}, {index})")]
    TokenMember { owner: DeclarationId, index: Int },
    /// Different implemented ABIs may declare methods with the same source name.
    #[k::syntax("#utxoAbiMethodDeclaration({owner}, {abi}, {name})")]
    UtxoAbiMethod {
        owner: DeclarationId,
        abi: DeclarationId,
        name: string::String,
    },
    /// Tests have module-local ordinal identities. The optional description is display text.
    #[k::syntax("#embeddedTest({module}, {index})")]
    EmbeddedTest { module: string::String, index: Int },
}

#[k::constructors(sort = DeclarationKind, result = k::KResult, internal)]
pub enum DeclKind {
    #[k::syntax("#declHelper")]
    Helper(),
    #[k::syntax("#declCoordinator")]
    Coordinator(),
    #[k::syntax("#declUtxo")]
    Utxo(),
    #[k::syntax("#declAbi")]
    Abi(),
    #[k::syntax("#declEnum")]
    Enum(),
    #[k::syntax("#declToken")]
    Token(),
    #[k::syntax("#declTokenMint")]
    TokenMint(),
    #[k::syntax("#declTokenBurn")]
    TokenBurn(),
    #[k::syntax("#declConstructor")]
    Constructor(),
    #[k::syntax("#declMethod")]
    Method(),
}

#[k::constructors(sort = SourceOrigin, result = k::KResult, internal)]
pub enum Origin {
    #[k::syntax("#sourceUnlocated")]
    Unlocated(),
    /// A half-open byte range in the named source module.
    #[k::syntax("#sourceSpan({module}, {start}, {end})")]
    Span {
        module: string::String,
        start: Int,
        end: Int,
    },
}

#[k::constructors(sort = CallTarget, result = k::KResult, internal)]
pub enum Callee {
    #[k::syntax("#callScriptTarget({name})")]
    Script { name: string::String },
    #[k::syntax("#callHostTarget({function})")]
    Host { function: HostFunction },
    #[k::syntax("#callLocalTarget({declaration})")]
    Local { declaration: DeclarationId },
    #[k::syntax("#callCoordinatorTarget({declaration})")]
    Coordinator { declaration: DeclarationId },
    #[k::syntax("#callConstructorTarget({declaration})")]
    Constructor { declaration: DeclarationId },
    #[k::syntax("#callMethodTarget({declaration})")]
    Method { declaration: DeclarationId },
    #[k::syntax("#callAbiMethodTarget({abi}, {name})")]
    AbiMethod {
        abi: DeclarationId,
        name: string::String,
    },
    #[k::syntax("#callTokenOperation({operation})")]
    TokenOperation { operation: TokenOperation },
    #[k::syntax("#callTokenMint({declaration})")]
    TokenMint { declaration: DeclarationId },
    #[k::syntax("#callTokenBurn({declaration})")]
    TokenBurn { declaration: DeclarationId },
    #[k::syntax("#callWasmTarget({artifact}, {export})")]
    Wasm {
        artifact: string::String,
        export: string::String,
    },
    #[k::syntax("#callEnumVariantConstructor({declaration}, {variant})")]
    EnumVariantConstructor {
        declaration: DeclarationId,
        variant: Int,
    },
}
