//! Guest state used by the interpreter rules and by integration configurations.

use crate::host::HostStatus;
use crate::image::{Program, RuntimeValue};
use crate::runtime::effect::EffectScope;
use crate::runtime::observation::{ApplicationEvent, InstanceEvent};
use crate::runtime::token::TokenState;
use crate::runtime::utxo::Instance;
use k::builtin::{Bool, Int, KSequence, List, Map};

#[k::cell]
pub struct Resources {
    #[k::cell]
    pub instances: Map<Int, Instance>,
    #[k::cell(name = "nextIdentity")]
    pub next_identity: Int,
    #[k::cell]
    pub tokens: Map<Int, TokenState>,
    #[k::cell(name = "nextTokenIndex")]
    pub next_token_index: Int,
}

#[k::cell]
pub struct Host {
    #[k::cell(name = "hostStatus")]
    pub host_status: HostStatus,
    #[k::cell(name = "nextRequestId")]
    pub next_request_id: Int,
}

#[k::cell]
pub struct Trace {
    #[k::cell(name = "nextCallInstance")]
    pub next_call_instance: Int,
    #[k::cell(name = "instanceEvents")]
    pub instance_events: List<InstanceEvent>,
    #[k::cell(name = "applicationEvents")]
    pub application_events: List<ApplicationEvent>,
}

#[k::cell]
pub struct Guest {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub image: Program,
    #[k::cell]
    pub checked: Bool,
    #[k::cell(name = "effectScopes")]
    pub effect_scopes: List<EffectScope>,
    #[k::cell(name = "livePlaces")]
    pub live_places: Map<Int, RuntimeValue>,
    #[k::cell(name = "nextPlace")]
    pub next_place: Int,
    #[k::cell(nested)]
    pub resources: Resources,
    #[k::cell(nested)]
    pub host: Host,
    #[k::cell(nested)]
    pub trace: Trace,
}
