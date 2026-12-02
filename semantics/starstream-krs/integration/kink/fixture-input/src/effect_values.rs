//! Types for observing scalar effects in independent executions.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes, string};

k::sorts! { EffectSignature; EffectStep; ObservedStorage; }

#[k::constructors(sort = EffectSignature, result = k::KResult, internal)]
pub enum SignatureView {
    #[k::syntax("#effectScalarSignature({parameters}, {result})")]
    Signature {
        parameters: List<string::String>,
        result: string::String,
    },
}

#[k::constructors(sort = EffectStep, result = k::KResult, internal)]
pub enum EffectEvent {
    #[k::syntax("#effectRaiseValue({effect}, {root})")]
    Raise { effect: Bytes, root: Bytes },
    #[k::syntax("#effectEnterValue({effect}, {root})")]
    Enter { effect: Bytes, root: Bytes },
    #[k::syntax("#effectReturnValue({handled}, {root})")]
    Return { handled: Bool, root: Bytes },
    #[k::syntax("#effectResumeValue({root})")]
    Resume { root: Bytes },
}

#[k::constructors(sort = ObservedStorage, result = k::KResult, internal)]
pub enum StorageView {
    #[k::syntax("#effectFinalField({name}, {value})")]
    Field { name: string::String, value: Int },
}

#[k::configuration]
pub struct EffectValues {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub script: string::String,
    #[k::cell]
    pub signature: EffectSignature,
    #[k::cell(name = "effectSteps")]
    pub effect_steps: List<EffectStep>,
    #[k::cell(name = "finalStorage")]
    pub final_storage: List<ObservedStorage>,
}

impl EffectValues {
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
            signature: SignatureView::Signature([], ""),
            effect_steps: [],
            final_storage: [],
        }
    }
}
