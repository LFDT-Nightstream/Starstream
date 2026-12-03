//! Component registry entries shared by publication and reads.

use crate::rpc_interface::RpcInstance;
use k::builtin::{Bytes, List};

k::sorts! { PublishedComponent; }

#[k::constructors(sort = PublishedComponent, result = k::KResult, internal)]
pub enum Published {
    #[k::syntax("#publishedComponent({component}, {interfaces})")]
    Contract {
        component: Bytes,
        interfaces: List<RpcInstance>,
    },
}
