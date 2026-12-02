//! Typed input and output fields for the archived native AST snapshots.

use k::builtin::{Bytes, KSequence, bytes, string};

k::sorts! { SnapshotRequest; }

#[k::constructors(sort = SnapshotRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("read-source")]
    ReadSource(),
}

#[k::configuration]
pub struct SnapshotInput {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub request: SnapshotRequest,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub ast: string::String,
}

impl SnapshotInput {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: SnapshotRequest,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
    ) -> Self {
        Self {
            k: k::k![],
            request,
            source,
            ast: "",
        }
    }
}

#[k::end(finished)]
pub fn snapshot_input_bound(k::cells! { ast: k::configuration::Cell(""), .. }: SnapshotInput) {}
