//! Subtract typed discriminant tests from the portions not covered by earlier arms.

use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set};

k::sorts! { PatternPath; Discriminant; DiscriminantDomain; Restriction; PatternRegion; PatternCoverage; }

#[k::constructors(sort = PatternPath, result = k::KResult, internal)]
pub enum Path {
    #[k::syntax("#patternSubject")]
    Subject(),
    #[k::syntax("#patternVariantField({parent}, {tag}, {field})")]
    VariantField {
        parent: PatternPath,
        tag: Int,
        field: Int,
    },
    #[k::syntax("#patternTupleField({parent}, {field})")]
    TupleField { parent: PatternPath, field: Int },
    #[k::syntax("#patternRecordField({parent}, {field})")]
    RecordField { parent: PatternPath, field: Int },
}

#[k::constructors(sort = Discriminant, result = k::KResult, internal)]
pub enum Test {
    #[k::syntax("#patternTag({path}, {tag}, {count})")]
    Tag {
        path: PatternPath,
        tag: Int,
        count: Int,
    },
    #[k::syntax("#patternInteger({path}, {value})")]
    Integer { path: PatternPath, value: Int },
}

#[k::constructors(sort = DiscriminantDomain, result = k::KResult)]
enum Domain {
    #[k::syntax("#finitePatternDomain({count})")]
    Finite { count: Int },
    #[k::syntax("#openIntegerPatternDomain")]
    OpenInteger(),
}

#[k::constructors(sort = Restriction, result = k::KResult, internal)]
pub enum Limit {
    #[k::syntax("#patternOnly({tag})")]
    Only { tag: Int },
    #[k::syntax("#patternExcept({tags})")]
    Except { tags: Set<Int> },
}

#[k::constructors(sort = PatternRegion, result = k::KResult, internal)]
pub enum Region {
    #[k::syntax("#patternRegion({limits})")]
    Region {
        limits: Map<PatternPath, Restriction>,
    },
}

#[k::constructors(sort = PatternCoverage, result = k::KResult, internal)]
pub enum Coverage {
    #[k::syntax("#patternRemaining({intersects}, {regions})")]
    Remaining {
        intersects: Bool,
        regions: List<PatternRegion>,
    },
}

#[k::function(partial, internal)]
pub fn Subtract(
    regions: k::Term<List<PatternRegion>>,
    tests: k::Term<List<Discriminant>>,
) -> k::Term<PatternCoverage>;

#[k::function(partial)]
fn SubtractRegion(
    limits: k::Term<Map<PatternPath, Restriction>>,
    tests: k::Term<List<Discriminant>>,
) -> k::Term<PatternCoverage>;

#[k::function(partial)]
fn SubtractTag(
    bound: k::Term<Restriction>,
    limits: k::Term<Map<PatternPath, Restriction>>,
    path: k::Term<PatternPath>,
    tag: k::Term<Int>,
    domain: k::Term<DiscriminantDomain>,
    rest: k::Term<List<Discriminant>>,
) -> k::Term<PatternCoverage>;

#[k::function(total)]
fn Merge(
    first: k::Term<PatternCoverage>,
    rest: k::Term<PatternCoverage>,
) -> k::Term<PatternCoverage>;

#[k::function(total)]
fn KeepComplement(
    original: k::Term<PatternRegion>,
    complement: k::Term<List<PatternRegion>>,
    intersection: k::Term<PatternCoverage>,
) -> k::Term<PatternCoverage>;

#[k::function(total)]
fn ExceptTag(
    limits: k::Term<Map<PatternPath, Restriction>>,
    path: k::Term<PatternPath>,
    omitted: k::Term<Set<Int>>,
    domain: k::Term<DiscriminantDomain>,
) -> k::Term<List<PatternRegion>> {
    if HasUncoveredAxisValues(omitted, domain) {
        [Region::Region(map::update(
            limits,
            path,
            Limit::Except(omitted),
        ))]
    } else {
        []
    }
}

#[k::function(total)]
fn HasUncoveredAxisValues(
    omitted: k::Term<Set<Int>>,
    domain: k::Term<DiscriminantDomain>,
) -> k::Term<Bool>;

k::equations! {
    for HasUncoveredAxisValues;
    finite_values_left: (omitted, Domain::Finite(count)) => set::size(omitted) < count;
    integer_literals_leave_values: (_, Domain::OpenInteger()) => true;
}

#[k::function(partial)]
fn AxisLimit(
    limits: k::Term<Map<PatternPath, Restriction>>,
    path: k::Term<PatternPath>,
) -> k::Term<Restriction>;

k::equations! {
    for AxisLimit;
    #[k::requires(map::in_keys(path, limits))]
    known_axis_limit: (limits, path) => map::get(limits, path);
    #[k::requires(!map::in_keys(path, limits))]
    unrestricted_axis: (limits, path) => Limit::Except(set::empty());
}

k::equations! {
    for Subtract;
    no_regions: ([], _) => Coverage::Remaining(false, []);
    each_region: ([Region::Region(limits), rest @ ..], tests) =>
        Merge(SubtractRegion(limits, tests), Subtract(rest, tests));
}

k::equations! {
    for SubtractRegion;
    covered_region: (_, []) => Coverage::Remaining(true, []);
    finite_axis: (limits, [Test::Tag(path, tag, count), rest @ ..]) =>
        SubtractTag(AxisLimit(limits, path), limits, path, tag, Domain::Finite(count), rest);
    open_integer_axis: (limits, [Test::Integer(path, value), rest @ ..]) =>
        SubtractTag(AxisLimit(limits, path), limits, path, value, Domain::OpenInteger(), rest);
}

k::equations! {
    for SubtractTag;
    #[k::requires(kequal::eq(actual, tag))]
    known_match: (Limit::Only(actual), limits, _, tag, _, rest) => SubtractRegion(limits, rest);
    #[k::requires(!kequal::eq(actual, tag))]
    known_mismatch: (Limit::Only(actual), limits, _, tag, _, _) =>
        Coverage::Remaining(false, [Region::Region(limits)]);
    #[k::requires(set::contains(tag, tags))]
    excluded_tag: (Limit::Except(tags), limits, _, tag, _, _) => Coverage::Remaining(false, [Region::Region(limits)]);
    #[k::requires(!set::contains(tag, tags))]
    split_tag: (Limit::Except(tags), limits, path, tag, domain, rest) =>
        KeepComplement(Region::Region(limits),
            ExceptTag(limits, path, set::union(tags, set::item(tag)), domain),
            SubtractRegion(map::update(limits, path, Limit::Only(tag)), rest));
}

k::equations! {
    for Merge;
    merge_remaining: (Coverage::Remaining(first, left), Coverage::Remaining(rest, right)) =>
        Coverage::Remaining(first || rest, list::concat(left, right));
}

k::equations! {
    for KeepComplement;
    disjoint_original: (original, _, Coverage::Remaining(false, _)) => Coverage::Remaining(false, [original]);
    intersecting_complement: (_, complement, Coverage::Remaining(true, regions)) =>
        Coverage::Remaining(true, list::concat(complement, regions));
}
