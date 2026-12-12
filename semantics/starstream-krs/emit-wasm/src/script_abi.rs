//! Validate flat parameter budgets for script exports in a checked contract.

use k::builtin::{Int, KSequence, List, Set, list, set, string};
use starstream_syntax::PrimitiveType;
use starstream_typed_ast::aggregate::{EnumVariant, Field, Payload, RecordField, Variant};
use starstream_typed_ast::module_graph::{
    Graph, Module, ReachableFrom, TypedModule, TypedModuleGraph,
};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};
use starstream_typed_ast::{Definition, Parameter, Program, TypedDefinition, TypedParameter};

k::sorts! { ScriptAbiDiagnostic; }

#[k::constructors(sort = ScriptAbiDiagnostic, result = k::KResult, internal)]
pub enum Diagnostic {
    #[k::syntax("#tooManyFlatParameters({module}, {declaration}, {count})")]
    TooManyFlatParameters {
        module: string::String,
        declaration: string::String,
        count: Int,
    },
}

// The pinned Starstream wrapper supports direct export parameters only.
#[k::function(total)]
fn ScriptParameterBudget() -> k::Term<Int> {
    16
}

#[k::function(partial)]
fn ModuleDiagnostics(
    modules: k::Term<List<TypedModule>>,
    reachable: k::Term<Set<string::String>>,
) -> k::Term<List<ScriptAbiDiagnostic>>;

#[k::function(partial)]
fn ScriptDiagnostics(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
) -> k::Term<List<ScriptAbiDiagnostic>>;

#[k::function(total)]
fn ParameterBudget(
    module: k::Term<string::String>,
    declaration: k::Term<string::String>,
    count: k::Term<Int>,
) -> k::Term<List<ScriptAbiDiagnostic>> {
    if count > ScriptParameterBudget() {
        list::item(Diagnostic::TooManyFlatParameters(
            module,
            declaration,
            count,
        ))
    } else {
        []
    }
}

k::equations! {
    for ModuleDiagnostics;
    #[k::requires(set::contains(id, reachable))]
    source_module: ([Module::Module(id, Program::Definitions(definitions), _), rest @ ..], reachable) =>
        list::concat(ScriptDiagnostics(id, definitions), ModuleDiagnostics(rest, reachable));
    #[k::requires(set::contains(id, reachable))]
    linked_module: ([Module::Linked(id, Program::Definitions(definitions), _, _), rest @ ..], reachable) =>
        list::concat(ScriptDiagnostics(id, definitions), ModuleDiagnostics(rest, reachable));
    #[k::equation(owise)]
    skip_module: ([_, rest @ ..], reachable) => ModuleDiagnostics(rest, reachable);
    end_modules: ([], _) => [];
}

k::equations! {
    for ScriptDiagnostics;
    script_export: (module, [Definition::Script(name, parameters, _, _), rest @ ..]) =>
        list::concat(ParameterBudget(module, name, FlatParameters(parameters)), ScriptDiagnostics(module, rest));
    #[k::equation(owise)]
    private_or_non_function: (module, [_, rest @ ..]) => ScriptDiagnostics(module, rest);
    end_definitions: (_, []) => [];
}

#[k::function(partial)]
fn FlatParameters(parameters: k::Term<List<TypedParameter>>) -> k::Term<Int>;

#[k::function(partial)]
fn FlatSize(ty: k::Term<ValueType>) -> k::Term<Int>;

#[k::function(partial)]
fn FlatMembers(types: k::Term<ValueTypes>) -> k::Term<Int>;

#[k::function(partial)]
fn FlatFields(fields: k::Term<List<RecordField>>) -> k::Term<Int>;

#[k::function(partial)]
fn FlatVariants(variants: k::Term<List<EnumVariant>>, widest: k::Term<Int>) -> k::Term<Int>;

#[k::function(total)]
fn Wider(a: k::Term<Int>, b: k::Term<Int>) -> k::Term<Int> {
    if a > b { a } else { b }
}

k::equations! {
    for FlatParameters;
    scalar: ([Parameter::Parameter(_, _, _), rest @ ..]) => 1 + FlatParameters(rest);
    structural: ([Parameter::Value(_, _, ty), rest @ ..]) => FlatSize(ty) + FlatParameters(rest);
    wit_record: ([Parameter::WitRecord(_, _, ty, _, _), rest @ ..]) => FlatSize(ty) + FlatParameters(rest);
    handle: ([Parameter::Resource(_, _, _), rest @ ..]) => 1 + FlatParameters(rest);
    no_parameters: ([]) => 0;
}

k::equations! {
    for FlatSize;
    unit: (AggregateType::Unit()) => 0;
    tuple: (AggregateType::Tuple(types)) => FlatMembers(types);
    record: (AggregateType::Record(fields)) => FlatFields(fields);
    sum: (AggregateType::Enum(_, variants)) => 1 + FlatVariants(variants, 0);
    concrete_utxo: (AggregateType::Resource(_)) => 1;
    erased_utxo: (AggregateType::AnyUtxo()) => 1;
    concrete_token: (AggregateType::ConcreteToken(_)) => 1;
    erased_token: (AggregateType::AnyToken()) => 1;
    abi: (AggregateType::Abi(_)) => 1;
}

#[k::equation]
fn primitive_width(ty: PrimitiveType, k::term![FlatSize(ty)]: k::Term<Int>) -> k::Term<Int> {
    1
}

k::equations! {
    for FlatMembers;
    member: (Members::More(ty, rest)) => FlatSize(ty) + FlatMembers(rest);
    no_members: (Members::End()) => 0;
}

k::equations! {
    for FlatFields;
    field: ([Field::Named(_, ty), rest @ ..]) => FlatSize(ty) + FlatFields(rest);
    no_fields: ([]) => 0;
}

k::equations! {
    for FlatVariants;
    unit_variant: ([Variant::Case(_, Payload::Unit()), rest @ ..], widest) => FlatVariants(rest, widest);
    tuple_variant: ([Variant::Case(_, Payload::Tuple(types)), rest @ ..], widest) =>
        FlatVariants(rest, Wider(FlatMembers(types), widest));
    record_variant: ([Variant::Case(_, Payload::Record(fields)), rest @ ..], widest) =>
        FlatVariants(rest, Wider(FlatFields(fields), widest));
    all_variants: ([], widest) => widest;
}

#[k::configuration]
pub struct ScriptAbi {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub diagnostics: List<ScriptAbiDiagnostic>,
}

impl ScriptAbi {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] graph: TypedModuleGraph,
        #[k::config_var(name = "ENTRY")] entry: string::String,
    ) -> Self {
        Self {
            k: [],
            diagnostics: CheckGraph(graph, entry),
        }
    }
}

#[k::function(partial)]
fn CheckGraph(
    graph: k::Term<TypedModuleGraph>,
    entry: k::Term<string::String>,
) -> k::Term<List<ScriptAbiDiagnostic>>;

k::equations! {
    for CheckGraph;
    #[k::requires(set::contains(entry, set::from_list(entries)))]
    component: (Graph::Modules(modules, entries), entry) =>
        ModuleDiagnostics(modules, ReachableFrom(modules, entries, entry));
}

#[k::end(finished)]
pub fn checked(
    diagnostics: k::Term<List>,
    k::cells! { diagnostics: k::configuration::Cell(diagnostics), .. }: ScriptAbi,
) {
}
