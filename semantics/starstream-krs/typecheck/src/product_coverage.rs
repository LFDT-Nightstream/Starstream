//! Express Boolean product tests using the same residual domains as enum tags.

use crate::pattern_coverage::{Discriminant, Path, PatternPath, Subtract, Test};
use crate::plan::{BindingPlace, Place};
use crate::product::{ProductTest, ProductTests};
use k::builtin::{List, kequal};

pub use crate::pattern_coverage::{Coverage, PatternCoverage as ProductCoverage, PatternRegion as ProductRegion, Region};

#[k::function(partial, internal)]
pub fn PathOf(place: k::Term<Place>) -> k::Term<PatternPath>;

k::equations! {
    for PathOf;
    subject_path: (BindingPlace::Local(_)) => Path::Subject();
    element_path: (BindingPlace::Element(parent, _, index)) => Path::TupleField(PathOf(parent), index);
}

#[k::function(partial, internal)]
pub fn SubtractProductTests(regions: k::Term<List<ProductRegion>>, tests: k::Term<ProductTests>) -> k::Term<ProductCoverage> {
    Subtract(regions, ProductDiscriminants(tests))
}

#[k::function(partial)]
fn ProductDiscriminants(tests: k::Term<ProductTests>) -> k::Term<List<Discriminant>>;

k::equations! {
    for ProductDiscriminants;
    tests_consumed: (ProductTest::End()) => [];
    next_product_discriminant: (ProductTest::Boolean(place, _, expected, rest)) =>
        k::builtin::list::concat(k::builtin::list::item(Test::Tag(PathOf(place), kequal::ite(expected, 1, 0), 2)), ProductDiscriminants(rest));
}
