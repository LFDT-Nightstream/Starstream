//! Unsigned storage and ABI methods for a single suspended UTXO.
use crate::ProgramSort;
use crate::{
    Control, EventName, Expr, Expression, Machine, ModuleInput, Program, UnitValue, UtxoValue,
};
use k::builtin::{Bool, Bytes, Id, Int, List, Map, bytes, list, map, string};

pub mod replay;

k::sorts! {
    UnsignedAbiMembers;
    UnsignedUtxoDefinition: Program;
    UnsignedFields;
    UnsignedMethods;
    ReplayCall;
}

#[k::constructors(sort = ReplayCall, result = k::KResult, internal)]
#[k::precedence((ReplayWithoutArgument, ReplayWithArgument))]
pub enum ReplayInput {
    #[k::syntax("#replayWithoutArgument({method})")]
    ReplayWithoutArgument { method: Id },
    #[k::syntax("#replayWithArgument({method}, {argument})")]
    ReplayWithArgument { method: Id, argument: Int },
}

#[k::constructors(sort = Program, result = k::KResult)]
#[k::precedence((UnsignedAbi))]
pub enum UnsignedUtxoProgram {
    #[k::syntax("abi {abi} {{ {members} }} {utxo}")]
    UnsignedAbi {
        abi: Id,
        members: UnsignedAbiMembers,
        utxo: UnsignedUtxoDefinition,
    },
}

#[k::constructors(sort = UnsignedUtxoDefinition, result = k::KResult)]
#[k::precedence((UnsignedUtxo))]
pub enum UnsignedUtxoDeclaration {
    #[k::syntax(
        "utxo {ty} {{ storage {{ {fields} }} main fn {constructor}() {{ yield({yielded}); emit {event}({value}); }} impl {abi} {{ {methods} }} }} {entry}"
    )]
    UnsignedUtxo {
        ty: Id,
        fields: UnsignedFields,
        constructor: Id,
        yielded: Id,
        event: Id,
        value: Expr,
        abi: Id,
        methods: UnsignedMethods,
        entry: Program,
    },
}

#[k::constructors(sort = UnsignedAbiMembers, result = k::KResult)]
#[k::precedence((Signature, UnitSignature, GetterSignature, Event))]
pub enum UnsignedAbiMember {
    #[k::syntax("fn {name}({parameter}: u64); {rest}")]
    Signature {
        name: Id,
        parameter: Id,
        rest: UnsignedAbiMembers,
    },
    #[k::syntax("fn {name}(); {rest}")]
    UnitSignature { name: Id, rest: UnsignedAbiMembers },
    #[k::syntax("fn {name}() -> u64; {rest}")]
    GetterSignature { name: Id, rest: UnsignedAbiMembers },
    #[k::syntax("event {name}({parameter}: u64);")]
    Event { name: Id, parameter: Id },
}

#[k::constructors(sort = UnsignedFields, result = k::KResult)]
#[k::precedence((Last, More))]
pub enum UnsignedStorage {
    #[k::syntax("let mut {name}: u64;")]
    Last { name: Id },
    #[k::syntax("let mut {name}: u64; {rest}")]
    More { name: Id, rest: UnsignedFields },
}

#[k::constructors(sort = UnsignedMethods, result = k::KResult)]
#[k::precedence((Resume, Assign, Getter))]
pub enum UnsignedMethod {
    #[k::syntax("fn {name}() {{ resume; }}")]
    Resume { name: Id },
    #[k::syntax("fn {name}(pub {argument}: u64) {{ {target} = {value}; }} {rest}")]
    Assign {
        name: Id,
        argument: Id,
        target: Id,
        value: Expr,
        rest: UnsignedMethods,
    },
    #[k::syntax("fn {name}() -> u64 {{ return {value}; }} {rest}")]
    Getter {
        name: Id,
        value: Expr,
        rest: UnsignedMethods,
    },
}

#[k::constructors(sort = crate::Execution, result = k::KResult, internal)]
#[k::precedence((Initialize, Suspend, Call, ReadGetter, Write, Complete, DirectSuspended, DirectConsumed))]
pub enum UnsignedControl {
    #[k::syntax("#u64Init({fields}, {next})")]
    Initialize {
        fields: UnsignedFields,
        next: crate::Execution,
    },
    #[k::syntax("#u64Suspend({ty}, {abi}, {event}, {value}, {direct})")]
    Suspend {
        ty: Id,
        abi: Id,
        event: Id,
        value: Expr,
        direct: Bool,
    },
    #[k::syntax("#u64Call({methods}, {method}, {argument})")]
    Call {
        methods: UnsignedMethods,
        method: Id,
        argument: Int,
    },
    #[k::syntax("#u64ReadGetter({methods}, {method})")]
    ReadGetter {
        methods: UnsignedMethods,
        method: Id,
    },
    #[k::syntax("#u64Write({slot}, {value})")]
    Write { slot: Int, value: Int },
    #[k::syntax("#u64Complete({event}, {value})")]
    Complete { event: string::String, value: Int },
    #[k::syntax("#u64ConstructorSuspended")]
    DirectSuspended(),
    #[k::syntax("#u64ConstructorConsumed")]
    DirectConsumed(),
}

#[k::function(total, internal)]
pub fn UnsignedMethodCount(members: k::Term<UnsignedAbiMembers>) -> k::Term<Int>;

k::equations! {
    for UnsignedMethodCount;
    use UnsignedAbiMember::*;
    count_u64_signature: (Signature(_, _, rest)) => 1 + UnsignedMethodCount(rest);
    count_unit_signature: (UnitSignature(_, rest)) => 1 + UnsignedMethodCount(rest);
    count_getter_signature: (GetterSignature(_, rest)) => 1 + UnsignedMethodCount(rest);
    count_no_methods_at_event: (Event(_, _)) => 0;
}

#[k::function(total, internal)]
pub fn FitsUnsigned64(value: k::Term<Int>) -> k::Term<Bool> {
    value >= 0 && value <= 18446744073709551615
}

/// A negative result is an arithmetic trap. It propagates through every operator.
#[k::function(partial, internal)]
pub fn EvaluateUnsigned(
    expression: k::Term<Expr>,
    arguments: k::Term<Map<Id, Int>>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
) -> k::Term<Int>;

#[k::equation]
fn evaluate_unsigned_literal(
    value: Int,
    k::term![EvaluateUnsigned(value, _, _, _)]: k::Term<Int>,
) -> k::Term<Int> {
    UnsignedLiteral(value)
}

#[k::function(total, internal)]
pub fn UnsignedLiteral(value: k::Term<Int>) -> k::Term<Int> {
    if FitsUnsigned64(value) { value } else { -1 }
}

#[k::function(partial, internal)]
pub fn UnsignedVariable(
    name: k::Term<Id>,
    arguments: k::Term<Map<Id, Int>>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
) -> k::Term<Int> {
    if map::in_keys(name, arguments) {
        map::get(arguments, name)
    } else {
        ReadUnsignedStorage(map::get(storage, map::get(slots, name)))
    }
}

// The native storage projection exposes u64 fields as signed i64 bit patterns.
#[k::function(total, internal)]
pub fn WriteUnsignedStorage(value: k::Term<Int>) -> k::Term<Int> {
    if value > 9223372036854775807 {
        value - 18446744073709551616
    } else {
        value
    }
}

#[k::function(total, internal)]
pub fn ReadUnsignedStorage(value: k::Term<Int>) -> k::Term<Int> {
    if value < 0 {
        value + 18446744073709551616
    } else {
        value
    }
}

k::equations! {
    for EvaluateUnsigned;
    use Expression::*;
    u64_variable: (Variable(name), arguments, slots, storage) =>
        UnsignedVariable(name, arguments, slots, storage);
    u64_add: (Add(lhs, rhs), arguments, slots, storage) => AddUnsigned(
        EvaluateUnsigned(lhs, arguments, slots, storage), EvaluateUnsigned(rhs, arguments, slots, storage));
    u64_multiply: (Multiply(lhs, rhs), arguments, slots, storage) => MultiplyUnsigned(
        EvaluateUnsigned(lhs, arguments, slots, storage), EvaluateUnsigned(rhs, arguments, slots, storage));
    u64_divide: (Divide(lhs, rhs), arguments, slots, storage) => DivideUnsigned(
        EvaluateUnsigned(lhs, arguments, slots, storage), EvaluateUnsigned(rhs, arguments, slots, storage));
}

#[k::function(total, internal)]
pub fn AddUnsigned(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Int> {
    if lhs >= 0 && rhs >= 0 && FitsUnsigned64(lhs + rhs) {
        lhs + rhs
    } else {
        -1
    }
}

#[k::function(total, internal)]
pub fn MultiplyUnsigned(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Int> {
    if lhs >= 0 && rhs >= 0 && FitsUnsigned64(lhs * rhs) {
        lhs * rhs
    } else {
        -1
    }
}

#[k::function(partial, internal)]
pub fn DivideUnsigned(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Int> {
    if lhs >= 0 && rhs > 0 { lhs / rhs } else { -1 }
}

#[k::function(total, internal)]
pub fn IsUnsignedResumeMethod(
    methods: k::Term<UnsignedMethods>,
    name: k::Term<Id>,
) -> k::Term<Bool>;

k::equations! {
    for IsUnsignedResumeMethod;
    use UnsignedMethod::*;
    find_unsigned_resume: (Resume(name), candidate) =>
        string::eq(crate::IdentifierText(name), crate::IdentifierText(candidate));
    skip_unsigned_assignment_method: (Assign(_, _, _, _, rest), name) => IsUnsignedResumeMethod(rest, name);
    skip_unsigned_getter_method: (Getter(_, _, rest), name) => IsUnsignedResumeMethod(rest, name);
}

k::rules! {
    for Machine;
    use Control::{PublicMethodArgument, ResumeHandle, SelectScript};
    use Expression::{ConstructHandle, Error};
    use UnitValue::Unit;
    use UnsignedControl::*;
    use UnsignedMethod::{Assign, Getter, Resume};
    use UnsignedUtxoDeclaration::UnsignedUtxo;
    use UnsignedUtxoProgram::UnsignedAbi;
    use UtxoValue::UtxoHandle;

    enter_unsigned_utxo_program: {
        k: [UnsignedAbi(abi, members, UnsignedUtxo(ty, fields, ctor, abi, event, value, abi, methods, entry)), ..],
        tested_utxo: ModuleInput::NoDependency(), constructor_entry: k::id!("$no_constructor"), arguments: [],
        utxo_exports: _, utxo_method_exports: _, public_methods: _, script_exports: _,
        inspect_utxo_state: inspect, utxo_details: _,
    } => {
        k: [SelectScript(entry), ..],
        tested_utxo: UnsignedUtxo(ty, fields, ctor, abi, event, value, abi, methods, entry),
        utxo_exports: 1, utxo_method_exports: UnsignedMethodCount(members), public_methods: UnsignedMethodCount(members),
        script_exports: crate::EntryScriptCount(entry),
        utxo_details: OptionalUnsignedMethodHashes(inspect, members),
    };
    #[k::rule(priority = 40)]
    enter_unsigned_constructor: {
        k: [UnsignedAbi(abi, members, UnsignedUtxo(ty, fields, ctor, abi, event, value, abi, methods, entry)), ..],
        tested_utxo: ModuleInput::NoDependency(), constructor_entry: ctor, arguments: [],
        utxo_exports: _, utxo_method_exports: _, public_methods: _, script_exports: _,
    } => {
        k: [Initialize(fields, Suspend(ty, abi, event, value, true)), ..],
        tested_utxo: UnsignedUtxo(ty, fields, ctor, abi, event, value, abi, methods, entry),
        utxo_exports: 1, utxo_method_exports: UnsignedMethodCount(members), public_methods: UnsignedMethodCount(members),
        script_exports: crate::EntryScriptCount(entry),
    };
    construct_unsigned_handle: {
        k: [ConstructHandle(ty, ctor), ..], saved_constructor: Control::UnusedConstructor(),
        tested_utxo: UnsignedUtxo(ty, fields, ctor, abi, event, value, abi, _, _),
    } => { k: [Initialize(fields, Suspend(ty, abi, event, value, false)), ..] };
    initialize_unsigned_last_field: {
        k: [Initialize(UnsignedStorage::Last(name), next), ..], storage_slots, storage,
    } => {
        k: [next, ..],
        storage_slots: map::update(storage_slots, name, map::size(storage)),
        storage: map::update(storage, map::size(storage), 0),
    };
    initialize_unsigned_next_field: {
        k: [Initialize(UnsignedStorage::More(name, rest), next), ..], storage_slots, storage,
    } => {
        k: [Initialize(rest, next), ..],
        storage_slots: map::update(storage_slots, name, map::size(storage)),
        storage: map::update(storage, map::size(storage), 0),
    };
    suspend_unsigned_handle: {
        k: [Suspend(ty, abi, event, value, false), ..], saved_constructor: Control::UnusedConstructor(),
        yield_index: _, active_methods: _, public_methods,
    } => {
        k: [UtxoHandle(ty), ..], saved_constructor: Suspend(ty, abi, event, value, false),
        yield_index: 1, active_methods: public_methods,
    };
    #[k::rule(priority = 40)]
    observe_unsigned_direct_suspension: {
        k: [Suspend(_, _, _, _, true), ..], method_entry: k::id!("$no_method"),
        yield_index: _, active_methods: _, public_methods, outcome: "",
    } => {
        k: [DirectSuspended(), ..], yield_index: 1, active_methods: public_methods, outcome: "suspended",
    };
    match_unsigned_method: {
        k: [PublicMethodArgument(ty, method, argument), ..],
        tested_utxo: UnsignedUtxo(ty, _, _, _, _, _, _, methods, _),
        saved_constructor: Suspend(ty, _, _, _, false),
    } => { k: [Call(methods, method, argument), ..] } where argument: Int;
    apply_unsigned_assignment: {
        k: [Call(Assign(method, parameter, target, value, _), method, argument), ..],
        storage_slots, storage,
    } => {
        k: [Write(map::get(storage_slots, target), EvaluateUnsigned(value, map::update(map::empty(), parameter, argument),
            storage_slots, storage)), ..],
    };
    #[k::rule(owise)]
    search_unsigned_method: {
        k: [Call(Assign(_, _, _, _, rest), method, argument), ..],
    } => { k: [Call(rest, method, argument), ..] };
    skip_unsigned_getter: {
        k: [Call(Getter(_, _, rest), method, argument), ..],
    } => { k: [Call(rest, method, argument), ..] };
    #[k::requires(FitsUnsigned64(value))]
    write_unsigned_storage: {
        k: [Write(slot, value), ..], storage,
    } => { k: [Unit(), ..], storage: map::update(storage, slot, WriteUnsignedStorage(value)) };
    #[k::requires(!FitsUnsigned64(value))]
    trap_unsigned_storage: {
        k: [Write(_, value), ..],
    } => { k: [Error(), ..] };

    #[k::requires(IsUnsignedResumeMethod(methods, method))]
    resume_unsigned_handle: {
        k: [ResumeHandle(UtxoHandle(ty), method), ..],
        tested_utxo: UnsignedUtxo(ty, _, _, abi, event, value, abi, methods, _),
        saved_constructor: Suspend(ty, abi, event, value, false),
        storage_slots, storage, active_methods: _, yield_index: _,
    } => {
        k: [Complete(EventName(abi, event), EvaluateUnsigned(value, map::empty(), storage_slots, storage)), ..],
        saved_constructor: Control::Consumed(), yield_index: 0, active_methods: 0,
    };
    #[k::requires(IsUnsignedResumeMethod(methods, method))]
    resume_unsigned_direct: {
        k: [Suspend(ty, abi, event, value, true), ..], method_entry: method,
        tested_utxo: UnsignedUtxo(ty, _, _, abi, event, value, abi, methods, _),
        storage_slots, storage, active_methods: _, yield_index: _,
    } => {
        k: [Complete(EventName(abi, event), EvaluateUnsigned(value, map::empty(), storage_slots, storage)),
            DirectConsumed(), ..],
        yield_index: 0, active_methods: 0,
    };
    #[k::requires(!IsUnsignedResumeMethod(methods, method))]
    read_unsigned_handle_getter: {
        k: [ResumeHandle(UtxoHandle(ty), method), ..],
        tested_utxo: UnsignedUtxo(ty, _, _, abi, event, value, abi, methods, _),
        saved_constructor: Suspend(ty, abi, event, value, false),
    } => { k: [ReadGetter(methods, method), ..] };
    #[k::requires(string::ne(crate::IdentifierText(method), "$no_method") &&
        !IsUnsignedResumeMethod(methods, method))]
    read_unsigned_direct_getter: {
        k: [Suspend(ty, abi, event, value, true), ..], method_entry: method,
        tested_utxo: UnsignedUtxo(ty, _, _, abi, event, value, abi, methods, _),
        yield_index: _, active_methods: _, public_methods, return_type: _,
    } => {
        k: [ReadGetter(methods, method), ..],
        yield_index: 1, active_methods: public_methods, return_type: crate::ScriptReturn::Unsigned64(),
    };
    read_matching_unsigned_getter: {
        k: [ReadGetter(Getter(method, value, _), method), ..], storage_slots, storage,
    } => { k: [EvaluateUnsigned(value, map::empty(), storage_slots, storage), ..] };
    #[k::rule(owise)]
    read_later_unsigned_getter: {
        k: [ReadGetter(Getter(_, _, rest), method), ..],
    } => { k: [ReadGetter(rest, method), ..] };
    skip_unsigned_assignment_during_read: {
        k: [ReadGetter(Assign(_, _, _, _, rest), method), ..],
    } => { k: [ReadGetter(rest, method), ..] };
    #[k::requires(FitsUnsigned64(value))]
    complete_unsigned_constructor: {
        k: [Complete(event, value), ..], events,
    } => {
        k: [Unit(), ..],
        events: list::concat(events, list::item(
            string::concat(event, string::concat(":u64:", string::from_int(value))))),
    };
    #[k::requires(!FitsUnsigned64(value))]
    trap_unsigned_constructor: {
        k: [Complete(_, value), ..],
    } => { k: [Error(), ..] };
    #[k::rule(priority = 40)]
    #[k::requires(string::eq(crate::ScriptEntryName(name), crate::IdentifierText(entry)))]
    observe_unsigned_script_suspension: {
        k: [Unit()], outcome: "", script_entry: entry,
        tested_utxo: UnsignedUtxo(_, _, _, _, _, _, _, _, crate::Declaration::NamedTestedUnitScript(name, _, _)),
        saved_constructor: Suspend(_, _, _, _, false),
    } => { outcome: "suspended" };

    #[k::rule(priority = 40)]
    #[k::requires(string::eq(crate::ScriptEntryName(name), crate::IdentifierText(entry)))]
    observe_unsigned_plain_script: {
        k: [Unit()], outcome: "", script_entry: entry,
        tested_utxo: UnsignedUtxo(_, _, _, _, _, _, _, _, crate::Declaration::UnitScript(name, _)),
        saved_constructor: Suspend(_, _, _, _, false), inspect_utxo_state: false,
    } => { outcome: "suspended" };
    #[k::rule(priority = 40)]
    #[k::requires(string::eq(crate::ScriptEntryName(name), crate::IdentifierText(entry)))]
    observe_unsigned_script_details: {
        k: [Unit()], outcome: "", script_entry: entry,
        tested_utxo: UnsignedUtxo(_, fields, _, _, _, _, _, _, crate::Declaration::UnitScript(name, _)),
        saved_constructor: Suspend(_, _, _, _, false), inspect_utxo_state: true,
        storage_slots, storage, utxo_details: hashes,
    } => {
        outcome: "suspended",
        utxo_details: list::concat(UnsignedStorageDetails(fields, storage_slots, storage),
            list::concat(list::item("dropped:false"), hashes)),
    };
    observe_unsigned_consumption: {
        k: [Unit(), DirectConsumed()], outcome: "",
    } => { outcome: "consumed" };
}

#[k::function(partial, internal)]
pub fn OptionalUnsignedMethodHashes(
    inspect: k::Term<Bool>,
    members: k::Term<UnsignedAbiMembers>,
) -> k::Term<List<string::String>> {
    if inspect {
        UnsignedMethodHashes(members)
    } else {
        list::empty()
    }
}

#[k::function(partial, internal)]
pub fn UnsignedMethodHashes(members: k::Term<UnsignedAbiMembers>) -> k::Term<List<string::String>>;

k::equations! {
    for UnsignedMethodHashes;
    use UnsignedAbiMember::*;
    hash_unsigned_value_method: (Signature(name, _, rest)) =>
        list::concat(list::item(UnsignedMethodHash(name)), UnsignedMethodHashes(rest));
    hash_unsigned_unit_method: (UnitSignature(name, rest)) =>
        list::concat(list::item(UnsignedMethodHash(name)), UnsignedMethodHashes(rest));
    hash_unsigned_getter: (GetterSignature(name, rest)) =>
        list::concat(list::item(UnsignedMethodHash(name)), UnsignedMethodHashes(rest));
    stop_hashing_at_event: (Event(_, _)) => list::empty();
}

#[k::function(partial, internal)]
pub fn UnsignedMethodHash(name: k::Term<Id>) -> k::Term<string::String> {
    DescribeMethodHash(crate::wasm_imports::Sha256Digest(bytes::from_string(
        crate::IdentifierText(name),
    )))
}

#[k::function(partial, internal)]
pub fn DescribeMethodHash(digest: k::Term<Bytes>) -> k::Term<string::String> {
    string::concat(
        "method:",
        string::concat(
            string::from_int(crate::wasm_imports::HashWord(digest, 0)),
            string::concat(
                ":",
                string::concat(
                    string::from_int(crate::wasm_imports::HashWord(digest, 8)),
                    string::concat(
                        ":",
                        string::concat(
                            string::from_int(crate::wasm_imports::HashWord(digest, 16)),
                            string::concat(
                                ":",
                                string::from_int(crate::wasm_imports::HashWord(digest, 24)),
                            ),
                        ),
                    ),
                ),
            ),
        ),
    )
}

#[k::function(partial, internal)]
pub fn UnsignedStorageDetails(
    fields: k::Term<UnsignedFields>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
) -> k::Term<List<string::String>> {
    list::concat(
        list::item("yield:i32:1"),
        list::concat(
            UnsignedStorageWords(fields, slots, storage),
            list::concat(list::item("yield1:i32:1"), list::item("yield1-v1:i32:2")),
        ),
    )
}

#[k::function(partial, internal)]
pub fn UnsignedStorageWords(
    fields: k::Term<UnsignedFields>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
) -> k::Term<List<string::String>>;

k::equations! {
    for UnsignedStorageWords;
    use UnsignedStorage::*;
    describe_unsigned_storage_word: (Last(name), slots, storage) =>
        list::item(UnsignedStorageWord(name, slots, storage));
    describe_unsigned_storage_fields: (More(name, rest), slots, storage) =>
        list::concat(list::item(UnsignedStorageWord(name, slots, storage)),
            UnsignedStorageWords(rest, slots, storage));
}

#[k::function(partial, internal)]
pub fn UnsignedStorageWord(
    name: k::Term<Id>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
) -> k::Term<string::String> {
    string::concat(
        crate::RecordWitName(name),
        string::concat(
            ":i64:",
            string::from_int(map::get(storage, map::get(slots, name))),
        ),
    )
}
