//! Derive the ledger's freestanding RPC methods from a validated component inventory.

#[cfg(ledger_mode = "rpc_interface")]
use k::builtin::{Bool, KSequence, list};
use k::builtin::{List, string::String};

#[cfg(ledger_mode = "rpc_interface")]
k::sorts! {
    DeriveInterface: k::KItem;
    UtxoInstance;
    ComponentMethod;
    MethodMode;
    ParameterError;
    DeriveStep: k::KItem;
}

k::sorts! {
    MethodParameter;
    ValueType;
    OptionalType;
    HandleAccess;
    ComponentResource;
    RpcInstance;
    RpcMethod;
}

#[cfg(any(ledger_mode = "rpc_interface", ledger_mode = "publication"))]
k::sorts! {
    InterfaceResult;
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = DeriveInterface, result = k::KResult)]
pub enum Derive {
    #[k::syntax("deriveRpcInterfaces")]
    Interfaces(),
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = UtxoInstance, result = k::KResult)]
pub enum Exported {
    #[k::syntax("utxoInstance({name}, {methods})")]
    Instance {
        name: String,
        methods: List<ComponentMethod>,
    },
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = ComponentMethod, result = k::KResult)]
pub enum Export {
    #[k::syntax("componentMethod({name}, {mode}, {receiver}, {parameters}, {result})")]
    Method {
        name: String,
        mode: MethodMode,
        receiver: ValueType,
        parameters: List<MethodParameter>,
        result: OptionalType,
    },
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = MethodMode, result = k::KResult)]
pub enum Mode {
    #[k::syntax("syncMethod")]
    Sync(),
    #[k::syntax("asyncMethod")]
    Async(),
}

#[k::constructors(sort = MethodParameter, result = k::KResult)]
pub enum Argument {
    #[k::syntax("rpcArgument({name}, {ty})")]
    Parameter { name: String, ty: ValueType },
}

#[k::constructors(sort = OptionalType, result = k::KResult)]
pub enum Slot {
    #[k::syntax("noRpcValue")]
    Absent(),
    #[k::syntax("rpcValue({ty})")]
    Present { ty: ValueType },
}

#[k::constructors(sort = ValueType, result = k::KResult)]
pub enum Type {
    #[k::syntax("componentBoolean")]
    Boolean(),
    #[k::syntax("componentSigned({width})")]
    Signed { width: k::builtin::Int },
    #[k::syntax("componentUnsigned({width})")]
    Unsigned { width: k::builtin::Int },
    #[k::syntax("componentOption({element})")]
    Option { element: ValueType },
    #[k::syntax("componentResult({ok}, {err})")]
    Result { ok: OptionalType, err: OptionalType },
    #[k::syntax("componentTuple({members})")]
    Tuple { members: List<ValueType> },
    #[k::syntax("componentHandle({access}, {resource})")]
    Handle {
        access: HandleAccess,
        resource: ComponentResource,
    },
    #[k::syntax("otherComponentType({kind})")]
    Other { kind: String },
}

#[k::constructors(sort = HandleAccess, result = k::KResult)]
pub enum Access {
    #[k::syntax("borrowHandle")]
    Borrow(),
    #[k::syntax("ownHandle")]
    Own(),
}

#[k::constructors(sort = ComponentResource, result = k::KResult)]
pub enum Resource {
    #[k::syntax("instanceResource({instance}, {name})")]
    Instance { instance: String, name: String },
    #[k::syntax("importedResource({package}, {interface}, {name})")]
    Imported {
        package: String,
        interface: String,
        name: String,
    },
}

#[k::constructors(sort = RpcInstance, result = k::KResult, internal)]
pub enum Public {
    #[k::syntax("#rpcUtxoInterface({name}, {methods})")]
    Instance {
        name: String,
        methods: List<RpcMethod>,
    },
}

#[k::constructors(sort = RpcMethod, result = k::KResult, internal)]
pub enum Function {
    #[k::syntax("#rpcFreestanding({name}, {parameters}, {result})")]
    Freestanding {
        name: String,
        parameters: List<MethodParameter>,
        result: OptionalType,
    },
}

#[cfg(any(ledger_mode = "rpc_interface", ledger_mode = "publication"))]
#[k::constructors(sort = InterfaceResult, result = k::KResult, internal)]
pub enum Policy {
    #[k::syntax("#rpcInterfacePending")]
    Pending(),
    #[k::syntax("#rpcInterfaceDerived({instances})")]
    Derived { instances: List<RpcInstance> },
    #[k::syntax("#rpcUnsupportedParameter({instance}, {method}, {parameter})")]
    UnsupportedParameter {
        instance: String,
        method: String,
        parameter: String,
    },
    #[k::syntax("#rpcUnsupportedResult({instance}, {method})")]
    UnsupportedResult { instance: String, method: String },
    #[k::syntax("#rpcAsynchronous({instance}, {method})")]
    Asynchronous { instance: String, method: String },
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = ParameterError, result = k::KResult)]
enum Failure {
    #[k::syntax("#noRpcParameterError")]
    None(),
    #[k::syntax("#unsupportedRpcParameter({name})")]
    Named { name: String },
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::constructors(sort = DeriveStep, result = k::KResult)]
enum Step {
    #[k::syntax("#checkRpcInstances")]
    Instances(),
    #[k::syntax("#checkRpcMethods({instance})")]
    Methods { instance: String },
    #[k::syntax("#checkRpcMethod({instance}, {method}, {parameters}, {result}, {failure})")]
    Method {
        instance: String,
        method: String,
        parameters: List<MethodParameter>,
        result: OptionalType,
        failure: ParameterError,
    },
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::configuration]
pub struct RpcInterfacePolicy {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub instances: List<UtxoInstance>,
    #[k::cell]
    pub methods: List<ComponentMethod>,
    #[k::cell]
    pub interfaces: List<RpcInstance>,
    #[k::cell]
    pub functions: List<RpcMethod>,
    #[k::cell]
    pub rpc: InterfaceResult,
}

#[cfg(ledger_mode = "rpc_interface")]
impl RpcInterfacePolicy {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: DeriveInterface,
        #[k::config_var(name = "INSTANCES")] instances: List<UtxoInstance>,
    ) -> Self {
        Self {
            k: k::k![request],
            instances,
            methods: [],
            interfaces: [],
            functions: [],
            rpc: Policy::Pending(),
        }
    }
}

#[cfg(ledger_mode = "rpc_interface")]
k::rules! {
    for RpcInterfacePolicy;

    start: {
        k: [Derive::Interfaces()],
    } => { k: [Step::Instances()] };

    check_instance: {
        k: [Step::Instances()], instances: [Exported::Instance(instance, methods), remaining @ ..], methods: _,
    } => { k: [Step::Methods(instance)], instances: remaining, methods };

    end_instance: {
        k: [Step::Methods(instance)], methods: [], interfaces, functions,
    } => {
        k: [Step::Instances()],
        interfaces: list::concat(interfaces, list::item(Public::Instance(instance, functions))),
        functions: [],
    };

    check_method: {
        k: [Step::Methods(instance)],
        methods: [Export::Method(method, Mode::Sync(), _, parameters, result), remaining @ ..],
    } => {
        k: [Step::Method(instance, method, parameters, result, FirstUnsupported(parameters))],
        methods: remaining,
    };

    reject_async: {
        k: [Step::Methods(instance)], methods: [Export::Method(method, Mode::Async(), _, _, _), remaining @ ..],
        interfaces: _, functions: _, rpc: _,
    } => { k: [], interfaces: [], functions: [], rpc: Policy::Asynchronous(instance, method) };

    reject_parameter: {
        k: [Step::Method(instance, method, _, _, Failure::Named(parameter))],
        interfaces: _, functions: _, rpc: _,
    } => { k: [], interfaces: [], functions: [], rpc: Policy::UnsupportedParameter(instance, method, parameter) };

    #[k::requires(SupportedSlot(result))]
    append_method: {
        k: [Step::Method(instance, method, parameters, result, Failure::None())], functions,
    } => {
        k: [Step::Methods(instance)],
        functions: list::concat(functions, list::item(Function::Freestanding(method, parameters, result))),
    };

    #[k::requires(!SupportedSlot(result))]
    reject_result: {
        k: [Step::Method(instance, method, _, result, Failure::None())],
        interfaces: _, functions: _, rpc: _,
    } => { k: [], interfaces: [], functions: [], rpc: Policy::UnsupportedResult(instance, method) };

    finish: {
        k: [Step::Instances()], instances: [], interfaces, rpc: _,
    } => { k: [], interfaces: [], rpc: Policy::Derived(interfaces) };
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::end(finished)]
pub fn derived(
    k::cells! { k: k::configuration::KCell(), rpc: k::configuration::Cell(Policy::Derived(_)), .. }: RpcInterfacePolicy,
) {
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::end(refused)]
pub fn rejected_parameter(
    k::cells! { k: k::configuration::KCell(), rpc: k::configuration::Cell(Policy::UnsupportedParameter(_, _, _)), .. }: RpcInterfacePolicy,
) -> k::Term<String> {
    "unsupported-parameter"
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::end(refused)]
pub fn rejected_result(
    k::cells! { k: k::configuration::KCell(), rpc: k::configuration::Cell(Policy::UnsupportedResult(_, _)), .. }: RpcInterfacePolicy,
) -> k::Term<String> {
    "unsupported-result"
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::end(refused)]
pub fn rejected_async(
    k::cells! { k: k::configuration::KCell(), rpc: k::configuration::Cell(Policy::Asynchronous(_, _)), .. }: RpcInterfacePolicy,
) -> k::Term<String> {
    "asynchronous"
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn FirstUnsupported(parameters: k::Term<List<MethodParameter>>) -> k::Term<ParameterError>;

#[cfg(ledger_mode = "rpc_interface")]
k::equations! {
    for FirstUnsupported;

    all_parameters_supported: ([]) => Failure::None();
    check_parameter: ([Argument::Parameter(name, ty), remaining @ ..]) =>
        UnsupportedOrNext(SupportedType(ty), name, remaining);
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn UnsupportedOrNext(
    supported: k::Term<Bool>,
    name: k::Term<String>,
    remaining: k::Term<List<MethodParameter>>,
) -> k::Term<ParameterError>;

#[cfg(ledger_mode = "rpc_interface")]
k::equations! {
    for UnsupportedOrNext;

    next_parameter: (true, _, remaining) => FirstUnsupported(remaining);
    unsupported_parameter: (false, name, _) => Failure::Named(name);
}

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn SupportedType(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn SupportedSlot(ty: k::Term<OptionalType>) -> k::Term<Bool>;

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn SupportedMembers(members: k::Term<List<ValueType>>) -> k::Term<Bool>;

#[cfg(ledger_mode = "rpc_interface")]
#[k::function(total)]
fn SupportedWidth(width: k::Term<k::builtin::Int>) -> k::Term<Bool> {
    width == 8 || width == 16 || width == 32 || width == 64
}

#[cfg(ledger_mode = "rpc_interface")]
k::equations! {
    for SupportedType;

    boolean: (Type::Boolean()) => true;
    signed: (Type::Signed(width)) => SupportedWidth(width);
    unsigned: (Type::Unsigned(width)) => SupportedWidth(width);
    option: (Type::Option(element)) => SupportedType(element);
    result: (Type::Result(ok, err)) => SupportedSlot(ok) && SupportedSlot(err);
    tuple: (Type::Tuple(members)) => SupportedMembers(members);
    resource: (Type::Handle(_, _)) => false;
    other: (Type::Other(_)) => false;
}

#[cfg(ledger_mode = "rpc_interface")]
k::equations! {
    for SupportedSlot;

    absent: (Slot::Absent()) => true;
    present: (Slot::Present(ty)) => SupportedType(ty);
}

#[cfg(ledger_mode = "rpc_interface")]
k::equations! {
    for SupportedMembers;

    empty: ([]) => true;
    next: ([head, rest @ ..]) => SupportedType(head) && SupportedMembers(rest);
}
