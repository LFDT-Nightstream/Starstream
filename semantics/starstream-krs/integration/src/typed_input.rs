//! Load checked artifacts into the integration configuration.

use crate::Machine;
use crate::testing::driver::Control;
use starstream_interpret::prepare::{ExecutionArtifact, Preparation, Prepare};

pub use starstream_interpret::prepare::ExecutionArtifact as RuntimeInput;

k::sorts! { TypedInputStep: k::KItem; }

#[k::constructors(sort = TypedInputStep, result = k::KResult, internal)]
pub enum Start {
    #[k::syntax("#loadCheckedFixture({artifact})")]
    Load { artifact: ExecutionArtifact },
}

#[k::constructors(sort = TypedInputStep, result = k::KResult, internal)]
pub enum LoadResult {
    #[k::syntax("#applyFixtureImage({result})")]
    Apply { result: starstream_interpret::prepare::PreparedImage },
}

k::rules! {
    for Machine;

    prepare_typed_input: {
        k: [Start::Load(artifact), ..],
    } => { k: [LoadResult::Apply(Prepare(artifact, "")), ..] };
    load_typed_image: {
        k: [LoadResult::Apply(Preparation::Ready(prepared, _)), ..], image: _,
    } => { k: [..], image: prepared };
    reject_typed_input: {
        k: [LoadResult::Apply(Preparation::Refused(reason)), Control::Dispatch()], outcome: _,
    } => { k: [], outcome: reason };
}
