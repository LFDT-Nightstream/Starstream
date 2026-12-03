//! Source inputs and observations at the token output getter.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, bytes, string};

k::sorts! { MissingOwnerCheck; }

#[k::constructors(sort = MissingOwnerCheck, result = k::KResult, internal)]
pub enum MissingOwner {
    #[k::syntax("#missingOwnerPending")]
    Pending(),
    #[k::syntax("#missingOwnerRejectedAtGetter")]
    RejectedAtGetter(),
    #[k::syntax("#missingOwnerRequiresStateMutation")]
    RequiresStateMutation(),
}

#[k::configuration]
pub struct TokenFinalization {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell(name = "paymentSource")]
    pub payment_source: Bytes,
    #[k::cell(name = "tokenSource")]
    pub token_source: Bytes,
    #[k::cell(name = "mintSource")]
    pub mint_source: Bytes,
    #[k::cell]
    pub extension: Bytes,
    #[k::cell]
    pub script: string::String,
    #[k::cell]
    pub token: Int,
    #[k::cell]
    pub loaded: Bool,
    #[k::cell(name = "getterIndex")]
    pub getter_index: Int,
    #[k::cell(name = "missingOwner")]
    pub missing_owner: MissingOwnerCheck,
    #[k::cell(name = "wrongOwner")]
    pub wrong_owner: Bool,
    #[k::cell(name = "wrongInterface")]
    pub wrong_interface: Bool,
    #[k::cell(name = "wrongStorage")]
    pub wrong_storage: Bool,
}

impl TokenFinalization {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "MINT_SOURCE", default = bytes::empty())] mint_source: Bytes,
        #[k::config_var(name = "EXTENSION", default = bytes::empty())] extension: Bytes,
        #[k::config_var(name = "SCRIPT", default = "mint-payment")] script: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            mint_source,
            extension,
            script,
            token: 0,
            loaded: false,
            getter_index: 0,
            missing_owner: MissingOwner::Pending(),
            wrong_owner: false,
            wrong_interface: false,
            wrong_storage: false,
        }
    }
}
