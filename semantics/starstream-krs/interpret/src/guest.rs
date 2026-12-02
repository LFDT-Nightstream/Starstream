//! Guest state used by the interpreter rules and by integration configurations.

use crate::host::HostStatus;
use crate::image::Program;
use crate::runtime::utxo::Instance;
use k::builtin::{Bool, Int, KSequence, Map};

#[k::cell]
pub struct Resources {
    #[k::cell]
    pub instances: Map<Int, Instance>,
    #[k::cell(name = "nextIdentity")]
    pub next_identity: Int,
}

#[k::cell]
pub struct Host {
    #[k::cell(name = "hostStatus")]
    pub host_status: HostStatus,
    #[k::cell(name = "nextRequestId")]
    pub next_request_id: Int,
}

#[k::cell]
pub struct Guest {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub image: Program,
    #[k::cell]
    pub checked: Bool,
    #[k::cell(nested)]
    pub resources: Resources,
    #[k::cell(nested)]
    pub host: Host,
}
