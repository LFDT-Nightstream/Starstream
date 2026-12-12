//! Express product tests on the same residual domains as enum tags.

use crate::pattern_coverage::{Discriminant, Path, PatternPath, Subtract, Test};
use crate::plan::{BindingPlace, Pending, Place};
use crate::product::{ProductTest, ProductTests};
use k::builtin::{List, kequal, list};

pub use crate::pattern_coverage::{
    Coverage, PatternCoverage as ProductCoverage, PatternRegion as ProductRegion, Region,
};

#[k::function(partial)]
fn PathOf(place: k::Term<Place>, base: k::Term<PatternPath>) -> k::Term<PatternPath>;

k::equations! {
    for PathOf;
    subject_path: (BindingPlace::Local(_), base) => base;
    element_path: (BindingPlace::Element(parent, _, index), base) => Path::TupleField(PathOf(parent, base), index);
    record_element_path: (BindingPlace::RecordElement(parent, _, index), base) => Path::RecordField(PathOf(parent, base), index);
}

#[k::function(partial, internal)]
pub fn SubtractProductTests(
    regions: k::Term<List<ProductRegion>>,
    tests: k::Term<ProductTests>,
) -> k::Term<ProductCoverage> {
    Subtract(regions, ProductDiscriminants(tests, Path::Subject()))
}

#[k::function(partial, internal)]
pub fn ProductDiscriminants(
    tests: k::Term<ProductTests>,
    base: k::Term<PatternPath>,
) -> k::Term<List<Discriminant>>;

k::equations! {
    for ProductDiscriminants;
    tests_consumed: (ProductTest::End(), _) => [];
    next_variant_discriminant: (ProductTest::Variant(place, _, tag, count, fields, rest), base) =>
        list::concat(crate::control::VariantTests(PathOf(place, base), tag, count, fields), ProductDiscriminants(rest, base));
    next_product_discriminant: (ProductTest::Boolean(place, _, expected, rest), base) =>
        list::concat(list::item(Test::Tag(PathOf(place, base), kequal::ite(expected, 1, 0), 2)), ProductDiscriminants(rest, base));
    next_integer_discriminant: (ProductTest::Integer(place, _, Pending::Number(value, _), rest), base) =>
        list::concat(list::item(Test::Integer(PathOf(place, base), value)), ProductDiscriminants(rest, base));
}
