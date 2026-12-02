//! Source handler scopes and the patterns bound by handlers.

use crate::pattern::PatternArguments;
use crate::{Body, BodySort, ScopedName};

k::sorts! {
    TryStatement: Body;
    Handlers;
    EffectHandler: Handlers;
}

#[k::constructors(sort = TryStatement, result = k::KResult)]
pub enum HandlerScope {
    #[k::syntax("try {{ {subject} }} {handlers}")]
    Try { subject: Body, handlers: Handlers },
    #[k::syntax("try {{ {subject} }}")]
    TryWithoutHandlers { subject: Body },
    #[k::syntax("try {{}} {handlers}")]
    TryEmpty { handlers: Handlers },
    #[k::syntax("try {{}}")]
    TryEmptyWithoutHandlers(),
}

#[k::constructors(sort = Handlers, result = k::KResult)]
#[k::precedence(right(More))]
pub enum HandlerList {
    #[k::syntax("{handler} {rest}")]
    More {
        handler: EffectHandler,
        rest: Handlers,
    },
}

#[k::constructors(sort = EffectHandler, result = k::KResult)]
pub enum Handler {
    #[k::syntax("with {effect}({parameters}) {{ {body} }}")]
    With {
        effect: ScopedName,
        parameters: PatternArguments,
        body: Body,
    },
    #[k::syntax("with {effect}() {{ {body} }}")]
    WithNoParameters { effect: ScopedName, body: Body },
    #[k::syntax("with {effect}({parameters}) {{}}")]
    WithEmpty {
        effect: ScopedName,
        parameters: PatternArguments,
    },
    #[k::syntax("with {effect}() {{}}")]
    WithNoParametersEmpty { effect: ScopedName },
}
