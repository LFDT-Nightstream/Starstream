//! Source fixture and observations of typed input preparation.

use crate::Request;
use k::builtin::{Bytes, KSequence, bytes, string};

k::sorts! { SetterAdmission; }

#[k::constructors(sort = SetterAdmission, result = k::KResult, internal)]
pub enum Admission {
    #[k::syntax("#setterAdmissionPending")]
    Pending(),
    #[k::syntax("#settersPrepared")]
    Prepared(),
    #[k::syntax("#wrongSetterKind")]
    WrongSetterKind(),
}

#[k::configuration]
pub struct InputSetterKinds {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub utxo: string::String,
    #[k::cell]
    pub token: string::String,
    #[k::cell]
    pub admission: SetterAdmission,
    #[k::cell]
    pub reason: string::String,
}

impl InputSetterKinds {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "UTXO", default = "Holder")] utxo: string::String,
        #[k::config_var(name = "TOKEN", default = "MyToken")] token: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            utxo,
            token,
            admission: Admission::Pending(),
            reason: "",
        }
    }
}
