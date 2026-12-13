//! Project a resolved event declaration to its component ABI spelling.

use crate::call::{DeclId, DeclarationId};
use crate::effect::ComponentName;
use k::builtin::{KSequence, string};

k::sorts! { ComponentEvent; }

#[k::constructors(sort = ComponentEvent, result = k::KResult, internal)]
pub enum Name {
    #[k::syntax("#componentEventName({abi}, {name})")]
    Event {
        abi: string::String,
        name: string::String,
    },
}

#[k::function(partial, internal)]
pub fn ProjectEvent(declaration: k::Term<DeclarationId>) -> k::Term<ComponentEvent>;

k::equations! {
    for ProjectEvent;
    project_event: (DeclId::AbiEvent(_, abi, name)) => Name::Event(ComponentName(abi), ComponentName(name));
}

#[k::configuration]
pub struct EventInterface {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub name: ComponentEvent,
}

impl EventInterface {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] declaration: DeclarationId) -> Self {
        Self {
            k: k::k![],
            name: ProjectEvent(declaration),
        }
    }
}
