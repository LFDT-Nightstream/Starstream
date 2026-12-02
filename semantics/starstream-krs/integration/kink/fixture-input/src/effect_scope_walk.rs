//! Source input and typed facts for comparing effect-scope traces.

use crate::Request;
use k::builtin::{Bytes, Int, KSequence, List, bytes, string};

k::sorts! { SearchStep; }

#[k::constructors(sort = SearchStep, result = k::KResult, internal)]
pub enum Search {
    #[k::syntax("#skipHandler")]
    Skip(),
    #[k::syntax("#enterHandler({effect})")]
    Enter { effect: Bytes },
}

#[k::configuration]
pub struct EffectScopeWalk {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub script: string::String,
    #[k::cell(name = "searchSteps")]
    pub search_steps: List<SearchStep>,
    #[k::cell(name = "instancesTraced")]
    pub instances_traced: Int,
    #[k::cell(name = "instanceScopeSkips")]
    pub instance_scope_skips: Int,
}

impl EffectScopeWalk {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "SCRIPT", default = "main")] script: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            script,
            search_steps: [],
            instances_traced: 0,
            instance_scope_skips: 0,
        }
    }
}
