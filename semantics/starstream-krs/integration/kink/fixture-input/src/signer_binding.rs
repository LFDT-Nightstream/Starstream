//! Fixture transport for signer collection and replay observations.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes, string};

#[k::configuration]
pub struct SignerBinding {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "createExport")]
    pub create_export: string::String,
    #[k::cell(name = "spendExport")]
    pub spend_export: string::String,
    #[k::cell(name = "consumedCreatedOutput")]
    pub consumed_created_output: Bool,
    #[k::cell(name = "outputCount")]
    pub output_count: Int,
    #[k::cell(name = "requiredSigners")]
    pub required_signers: List<Int>,
    #[k::cell(name = "statementSigners")]
    pub statement_signers: List<Int>,
    #[k::cell(name = "assertedSigners")]
    pub asserted_signers: List<Int>,
    #[k::cell(name = "removedSigner")]
    pub removed_signer: Int,
    #[k::cell(name = "rejectedStep")]
    pub rejected_step: Int,
}

impl SignerBinding {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "CREATE_EXPORT", default = "create")] create_export: string::String,
        #[k::config_var(name = "SPEND_EXPORT", default = "spend")] spend_export: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            create_export,
            spend_export,
            consumed_created_output: false,
            output_count: 0,
            required_signers: [],
            statement_signers: [],
            asserted_signers: [],
            removed_signer: 0,
            rejected_step: 0,
        }
    }
}
