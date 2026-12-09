//! Cooperative scheduling of per-instance semantic traces.

use std::collections::{HashMap, HashSet};

use crate::{
    EntryCall, InputUtxo, MethodHash, OutputUtxo, ResourceHandle, Step, Trace,
    TransactionStatement, TypeIdentity,
};

/// A registered `try` scope in the transaction-wide, append-only arena.
struct EffectScope {
    parent: Option<usize>,
    owner: usize,
    effects: HashSet<MethodHash>,
}

/// A raised effect awaiting a handler, with the raiser's visible head.
struct PendingEffect {
    raiser: usize,
    saved_head: Option<usize>,
}

/// Walk outward from `head`, emitting a skip for every scope that does not
/// register `effect`. Returns the matching scope, which becomes the cursor.
fn search_handler(
    arena: &[EffectScope],
    mut head: Option<usize>,
    effect: MethodHash,
    merged: &mut Vec<Step>,
) -> Result<usize, InterleavingError> {
    loop {
        let id = head.ok_or(InterleavingError::UnhandledEffect { effect })?;
        if arena[id].effects.contains(&effect) {
            return Ok(id);
        }
        merged.push(Step::SkipEffectHandler);
        head = arena[id].parent;
    }
}

/// Index in the supplied trace list, not a guest-visible handle.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct ProcessIndex(pub usize);

/// A transaction trace with the statement it must be checked against.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InterleavedTransaction {
    /// Execution-only trace, ending at the entrypoint's return.
    pub execution: Trace,
    /// The full transaction: execution, then the finalization scan.
    pub trace: Trace,
    /// Loaded inputs and synthesized outputs.
    pub statement: TransactionStatement,
    /// For each UTXO id, the position in the supplied trace list of the
    /// process that became that UTXO.
    pub utxos: Vec<ProcessIndex>,
    /// Token processes in allocation order, with loaded inputs first.
    pub tokens: Vec<ProcessIndex>,
    /// The same for coordinators, in allocation order: the entry script
    /// first, then each called coordinator.
    pub coordinators: Vec<ProcessIndex>,
}

/// Merge process-local semantic traces in cooperative control-flow order.
///
/// `traces[0]` is the coordinator. The caller must supply subsequent traces in
/// instantiation order, starting with any loaded input tokens.
/// Input loads, constructor returns and attach callbacks bind local handles;
/// coordinator calls move them to the callee, script returns back to the
/// caller, and casts keep them. Input loads and type declarations give each
/// UTXO and token its type.
/// All steps must be consumed when
/// the coordinator returns; use [`interleave_transaction`] for storage reads.
pub fn interleave_execution_only(traces: &[Trace]) -> Result<Trace, InterleavingError> {
    let scheduled = schedule_execution(traces, &[])?;
    for (process, (cursor, trace)) in scheduled.cursors.iter().zip(traces).enumerate() {
        if *cursor != trace.0.len() {
            return Err(InterleavingError::UnconsumedSteps {
                process: ProcessIndex(process),
                next_step_index: *cursor,
                remaining: trace.0.len() - *cursor,
            });
        }
    }
    Ok(Trace(scheduled.merged))
}

/// Schedule execution, then finalize UTXOs and coordinators in allocation order.
/// Live UTXOs must have one trailing `GetStorage`; consumed UTXOs have none.
/// ABI reads and transaction completion are synthesized. Inputs aren't supported.
pub fn interleave_transaction(
    traces: &[Trace],
) -> Result<InterleavedTransaction, InterleavingError> {
    interleave_transaction_with_inputs(traces, &[], &[])
}

/// Input traces follow the root, in loading order, then constructor and
/// coordinator traces in instantiation order.
/// Each input starts with `SetStorage`. The ledger supplies the UTXO method lists
/// and each input token’s owner as an index into the loaded UTXOs.
pub fn interleave_transaction_with_inputs(
    traces: &[Trace],
    input_methods: &[Vec<MethodHash>],
    input_token_owners: &[u32],
) -> Result<InterleavedTransaction, InterleavingError> {
    let Scheduled {
        mut merged,
        cursors,
        utxo_processes,
        coordinators,
        registrations,
        inputs,
        entry,
        token_destinations,
        token_processes,
        input_token_count,
    } = schedule_execution(traces, input_methods)?;
    if input_token_count != input_token_owners.len() {
        return Err(InterleavingError::InputTokenOwners);
    }
    for &process in &coordinators {
        if cursors[process] != traces[process].0.len() {
            return Err(InterleavingError::UnconsumedSteps {
                process: ProcessIndex(process),
                next_step_index: cursors[process],
                remaining: traces[process].0.len() - cursors[process],
            });
        }
    }
    let execution = Trace(merged.clone());
    let mut outputs = Vec::new();
    for (utxo, &process) in utxo_processes.iter().enumerate() {
        let remaining = &traces[process].0[cursors[process]..];
        let methods = &registrations[process];
        if methods.is_empty() {
            if !remaining.is_empty() {
                return Err(InterleavingError::UnconsumedSteps {
                    process: ProcessIndex(process),
                    next_step_index: cursors[process],
                    remaining: remaining.len(),
                });
            }
            merged.push(Step::SkipConsumed);
            continue;
        }
        let [Step::GetStorage { storage }] = remaining else {
            return Err(InterleavingError::MissingStorageRead {
                process: ProcessIndex(process),
                remaining: remaining.len(),
            });
        };
        merged.push(Step::GetStorage {
            storage: storage.clone(),
        });
        merged.extend(methods.iter().map(|&method| Step::ReadAbi { method }));
        outputs.push(OutputUtxo {
            utxo: u32::try_from(utxo).map_err(|_| InterleavingError::TooManyUtxos)?,
            storage: storage.0.clone(),
            methods: methods.clone(),
        });
    }
    let mut input_tokens = Vec::new();
    let mut output_tokens = Vec::new();
    for (index, (&process, destination)) in
        token_processes.iter().zip(token_destinations).enumerate()
    {
        let initial_owner = input_token_owners.get(index).copied();
        if let Some(owner) = initial_owner {
            if owner as usize >= inputs.len() {
                return Err(InterleavingError::InputTokenOwners);
            }
            let Step::SetStorage { storage, .. } = &traces[process].0[0] else {
                unreachable!("the scheduler consumed the input token setter")
            };
            input_tokens.push(crate::InputToken {
                owner,
                storage: storage.clone(),
            });
        }
        let remaining = &traces[process].0[cursors[process]..];
        let [step @ Step::GetTokenStorage { storage, .. }] = remaining else {
            return Err(InterleavingError::MissingStorageRead {
                process: ProcessIndex(process),
                remaining: remaining.len(),
            });
        };
        let owner = match destination {
            Some(utxo) => u32::try_from(utxo).map_err(|_| InterleavingError::TooManyUtxos)?,
            None => initial_owner.ok_or(InterleavingError::DetachedOutputToken)?,
        };
        output_tokens.push(crate::OutputToken {
            token: u32::try_from(index).map_err(|_| InterleavingError::TooManyTokens)?,
            owner,
            storage: storage.0.clone(),
        });
        merged.push(step.clone());
    }
    merged.extend(coordinators.iter().map(|_| Step::FinalizeCoordinator));
    merged.push(Step::FinishTransaction);

    let signers = execution
        .0
        .iter()
        .filter_map(|step| match step {
            Step::AssertSignedBy { key } => Some(*key),
            _ => None,
        })
        .collect();
    Ok(InterleavedTransaction {
        execution,
        trace: Trace(merged),
        statement: TransactionStatement {
            input_tokens,
            output_tokens,
            signers,
            entry,
            inputs,
            outputs,
        },
        tokens: token_processes.into_iter().map(ProcessIndex).collect(),
        utxos: utxo_processes.into_iter().map(ProcessIndex).collect(),
        coordinators: coordinators.into_iter().map(ProcessIndex).collect(),
    })
}

struct Scheduled {
    entry: EntryCall,
    inputs: Vec<InputUtxo>,
    merged: Vec<Step>,
    cursors: Vec<usize>,
    /// Process index of each allocated UTXO, by UTXO id.
    utxo_processes: Vec<usize>,
    coordinators: Vec<usize>,
    /// Final-generation method registrations of each process.
    registrations: Vec<Vec<MethodHash>>,
    /// Last attach destination, as a UTXO index, for each allocated token.
    token_destinations: Vec<Option<usize>>,
    token_processes: Vec<usize>,
    input_token_count: usize,
}

fn bind_resource(
    targets: &mut HashMap<(usize, ResourceHandle), usize>,
    holder: usize,
    resource: ResourceHandle,
    process: usize,
) -> Result<(), InterleavingError> {
    if targets.insert((holder, resource), process).is_some() {
        return Err(InterleavingError::DuplicateResource {
            holder: ProcessIndex(holder),
            resource,
        });
    }
    Ok(())
}

fn resource_kind<'a>(
    process: usize,
    tokens: impl IntoIterator<Item = &'a usize>,
    utxos: impl IntoIterator<Item = &'a usize>,
) -> u8 {
    if tokens.into_iter().any(|&token| token == process) {
        2
    } else if utxos.into_iter().any(|&utxo| utxo == process) {
        1
    } else {
        0
    }
}

fn schedule_execution(
    traces: &[Trace],
    input_methods: &[Vec<MethodHash>],
) -> Result<Scheduled, InterleavingError> {
    if traces.is_empty() {
        return Err(InterleavingError::MissingEntrypoint);
    }

    let step_count = traces
        .iter()
        .fold(0_usize, |count, trace| count.saturating_add(trace.0.len()));
    let mut merged = Vec::with_capacity(step_count);

    let mut cursors = vec![0_usize; traces.len()];
    let mut registrations = vec![Vec::new(); traces.len()];
    let mut utxo_processes = Vec::with_capacity(traces.len().saturating_sub(1));
    let mut coordinators = vec![0];
    let mut current = 0_usize;
    let mut next_process = 1_usize;
    let mut call_stack = Vec::new();
    let mut instance_stack = vec![0_usize];
    // Scope bookkeeping mirrors the spec only far enough to route control:
    // ownership and balance are checked by Quint and the circuit, not here.
    let mut arena = Vec::<EffectScope>::new();
    // The visible chain while executing; the search cursor while an effect is pending.
    let mut head = None::<usize>;
    let mut effects = Vec::<PendingEffect>::new();
    // A coordinator's handler can call another UTXO constructor while an earlier
    // constructor call is suspended, so each caller needs a stack of pending targets.
    let mut pending_constructors = HashMap::<usize, Vec<usize>>::new();
    let mut pending_attach_destinations = HashMap::new();
    let mut resource_targets = HashMap::<(usize, ResourceHandle), usize>::new();
    let mut types = HashMap::<usize, TypeIdentity>::default();
    let mut constructing = HashSet::<usize>::default();
    let mut returned_resource = None::<(u8, usize)>;

    let mut input_handles = HashMap::new();
    let mut inputs = Vec::with_capacity(input_methods.len());
    for methods in input_methods {
        let process = next_process;
        let Some(Step::SetStorage {
            kind: crate::StorageKind::Utxo,
            ty,
            storage,
            entry_handle,
        }) = traces.get(process).and_then(|trace| trace.0.first())
        else {
            return Err(InterleavingError::MissingStorageLoad {
                process: ProcessIndex(process),
            });
        };
        merged.push(traces[process].0[0].clone());
        // PreloadMethod is not witnessed by the utxo
        merged.extend(methods.iter().map(|&method| Step::PreloadMethod { method }));
        inputs.push(InputUtxo {
            storage: storage.clone(),
            methods: methods.clone(),
        });
        registrations[process] = methods.clone();
        types.insert(process, *ty);
        cursors[process] = 1;
        utxo_processes.push(process);
        bind_resource(&mut input_handles, 0, *entry_handle, process)?;
        // SetStorage takes the role of NewUtxo for inputs
        // so new coroutines get ids after the inputs
        next_process += 1;
    }

    let first_token = next_process;
    while let Some(Step::SetStorage {
        kind: crate::StorageKind::Token { .. },
        ty,
        entry_handle,
        ..
    }) = traces.get(next_process).and_then(|trace| trace.0.first())
    {
        merged.push(traces[next_process].0[0].clone());
        types.insert(next_process, *ty);
        cursors[next_process] = 1;
        bind_resource(&mut input_handles, 0, *entry_handle, next_process)?;
        next_process += 1;
    }
    let mut token_processes = (first_token..next_process).collect::<Vec<_>>();
    let input_token_count = token_processes.len();
    let mut token_destinations = vec![None; input_token_count];

    // The transaction context calls the entry script with the identity and
    // arguments its own entry event commits to; the statement binds them.
    let Some(Step::EnterCall {
        resources,
        method,
        arguments,
    }) = traces[0].0.first()
    else {
        return Err(InterleavingError::MissingEntry);
    };
    let mut resource_ids = [0; 4];
    for (lane, id) in resource_ids.iter_mut().enumerate() {
        let inputs = match resources.kind(lane) {
            0 => continue,
            1 => &utxo_processes,
            2 => &token_processes,
            _ => return Err(InterleavingError::InvalidCallResources),
        };
        let handle = ResourceHandle(resources.handles[lane]);
        let target = input_handles
            .get(&(0, handle))
            .ok_or(InterleavingError::UnknownResource {
                holder: ProcessIndex(0),
                resource: handle,
            })?;
        let pos = inputs
            .iter()
            .position(|p| p == target)
            .ok_or(InterleavingError::InvalidCallResources)?;
        *id = u32::try_from(pos)
            .ok()
            .and_then(|idx| idx.checked_mul(4))
            .ok_or(InterleavingError::InvalidCallResources)?
            | u32::from(resources.kind(lane));
        bind_resource(&mut resource_targets, 0, handle, *target)?;
    }
    let entry = EntryCall {
        resource_ids,
        script: *method,
        arguments: arguments.clone(),
    };
    merged.push(Step::BeginExecution {
        resource_ids: entry.resource_ids,
        script: entry.script,
        arguments: entry.arguments.clone(),
    });

    loop {
        let step_index = cursors[current];
        let Some(step) = traces[current].0.get(step_index).cloned() else {
            return Err(InterleavingError::UnexpectedEndOfTrace {
                process: ProcessIndex(current),
            });
        };
        cursors[current] += 1;
        let returned = returned_resource.take();
        if returned.is_some() && !matches!(step, Step::ReceiveCallResult { .. }) {
            return Err(InterleavingError::InvalidCallResources);
        }

        match step {
            Step::CallCoordinator { resources, .. } => {
                if next_process >= traces.len() {
                    return Err(InterleavingError::MissingCoordinatorTrace {
                        caller: ProcessIndex(current),
                        step_index,
                    });
                }
                let target = next_process;
                next_process += 1;
                let Some(Step::EnterCall {
                    resources: incoming,
                    ..
                }) = traces[target].0.first()
                else {
                    return Err(InterleavingError::MissingEntry);
                };
                if resources.kinds != incoming.kinds {
                    return Err(InterleavingError::InvalidCallResources);
                }
                for lane in 0..4 {
                    if resources.kind(lane) == 0 {
                        continue;
                    }
                    let handle = ResourceHandle(resources.handles[lane]);
                    let process = resource_targets.remove(&(current, handle)).ok_or(
                        InterleavingError::UnknownResource {
                            holder: ProcessIndex(current),
                            resource: handle,
                        },
                    )?;
                    if resources.kind(lane)
                        != resource_kind(process, &token_processes, &utxo_processes)
                    {
                        return Err(InterleavingError::InvalidCallResources);
                    }
                    bind_resource(
                        &mut resource_targets,
                        target,
                        ResourceHandle(incoming.handles[lane]),
                        process,
                    )?;
                }
                coordinators.push(target);
                instance_stack.push(target);
                call_stack.push(current);
                merged.push(step);
                current = target;
            }
            Step::Mint { .. } | Step::NewUtxo { .. } => {
                if let Some(&target) = pending_constructors
                    .get(&current)
                    .and_then(|pending| pending.last())
                    && effects.is_empty()
                {
                    return Err(InterleavingError::ConstructorAlreadyPending {
                        caller: ProcessIndex(current),
                        target: ProcessIndex(target),
                    });
                }
                if next_process >= traces.len() {
                    return Err(InterleavingError::MissingConstructorTrace {
                        caller: ProcessIndex(current),
                        step_index,
                    });
                }

                let target = next_process;
                next_process += 1;
                if matches!(step, Step::Mint { .. }) {
                    token_processes.push(target);
                    token_destinations.push(None);
                } else {
                    utxo_processes.push(target);
                }
                pending_constructors
                    .entry(current)
                    .or_default()
                    .push(target);
                instance_stack.push(target);
                call_stack.push(current);
                merged.push(step);
                current = target;
            }
            Step::Attach {
                token: resource, ..
            }
            | Step::CallMethod { resource, .. } => {
                let Some(&target) = resource_targets.get(&(current, resource)) else {
                    return Err(InterleavingError::UnknownResource {
                        holder: ProcessIndex(current),
                        resource,
                    });
                };
                let token_index = token_processes.binary_search(&target).ok();
                if let Step::Attach { destination, .. } = step {
                    let token_index = token_index.ok_or(InterleavingError::InvalidAttachment)?;
                    let destination_process = resource_targets.get(&(current, destination)).ok_or(
                        InterleavingError::UnknownResource {
                            holder: ProcessIndex(current),
                            resource: destination,
                        },
                    )?;
                    let Some(utxo) = utxo_processes
                        .iter()
                        .position(|process| process == destination_process)
                    else {
                        return Err(InterleavingError::InvalidAttachment);
                    };
                    token_destinations[token_index] = Some(utxo);
                    if pending_attach_destinations
                        .insert(target, *destination_process)
                        .is_some()
                    {
                        return Err(InterleavingError::InvalidAttachment);
                    }
                } else if token_index.is_some() {
                    return Err(InterleavingError::TokenMethodTarget {
                        holder: ProcessIndex(current),
                        resource,
                    });
                }
                instance_stack.push(target);
                call_stack.push(current);
                merged.push(step);
                current = target;
            }
            Step::Return { resources, .. } => {
                constructing.remove(&current);
                if resources.kinds > 3
                    || resources.handles[usize::from(resources.kinds != 0)..]
                        .iter()
                        .any(|&handle| handle != 0)
                    || (resources.kinds != 0 && !coordinators.contains(&current))
                {
                    return Err(InterleavingError::InvalidCallResources);
                }
                if resources.kind(0) != 0 {
                    let handle = ResourceHandle(resources.handles[0]);
                    let process = resource_targets.remove(&(current, handle)).ok_or(
                        InterleavingError::UnknownResource {
                            holder: ProcessIndex(current),
                            resource: handle,
                        },
                    )?;
                    if resources.kind(0)
                        != resource_kind(process, &token_processes, &utxo_processes)
                    {
                        return Err(InterleavingError::InvalidCallResources);
                    }
                    returned_resource = Some((resources.kinds, process));
                }
                merged.push(step);
                let Some(caller) = call_stack.pop() else {
                    if current != 0 {
                        return Err(InterleavingError::ReturnWithoutCaller {
                            process: ProcessIndex(current),
                        });
                    }
                    // The entrypoint returned to the transaction context.
                    break;
                };
                current = caller;
            }
            Step::ReceiveNewResourceHandle { resource } => {
                instance_stack.pop();
                let Some(target) = pending_constructors.get_mut(&current).and_then(Vec::pop) else {
                    return Err(InterleavingError::ConstructorResumeWithoutPendingCall {
                        process: ProcessIndex(current),
                    });
                };
                bind_resource(&mut resource_targets, current, resource.0, target)?;
                merged.push(step);
            }
            Step::ReceiveCallResult { resources, .. } => {
                instance_stack.pop();
                if resources.kinds != returned.map_or(0, |(kinds, ..)| kinds)
                    || resources.handles[usize::from(resources.kinds != 0)..]
                        .iter()
                        .any(|&handle| handle != 0)
                {
                    return Err(InterleavingError::InvalidCallResources);
                }
                if let Some((.., process)) = returned {
                    bind_resource(
                        &mut resource_targets,
                        current,
                        ResourceHandle(resources.handles[0]),
                        process,
                    )?;
                }
                merged.push(step);
            }
            Step::Upcast { source, result } => {
                if !resource_targets.contains_key(&(current, source)) {
                    return Err(InterleavingError::UnknownResource {
                        holder: ProcessIndex(current),
                        resource: source,
                    });
                }
                if result.0 != source {
                    return Err(InterleavingError::UpcastHandleChanged {
                        holder: ProcessIndex(current),
                        resource: source,
                        result: result.0,
                    });
                }
                merged.push(step);
            }
            Step::DeclareType { ty } => {
                if !constructing.contains(&current) {
                    return Err(InterleavingError::TypeDeclaredOutsideConstructor {
                        process: ProcessIndex(current),
                    });
                }
                if types.insert(current, ty).is_some() {
                    return Err(InterleavingError::TypeRedeclared {
                        process: ProcessIndex(current),
                    });
                }
                merged.push(step);
            }
            Step::HasType {
                resource,
                ty,
                present,
            } => {
                let Some(target) = resource_targets.get(&(current, resource)) else {
                    return Err(InterleavingError::UnknownResource {
                        holder: ProcessIndex(current),
                        resource,
                    });
                };
                if present.0 != (types.get(target) == Some(&ty)) {
                    return Err(InterleavingError::TypeMismatch {
                        holder: ProcessIndex(current),
                        resource,
                    });
                }
                merged.push(step);
            }
            Step::Downcast { source, ty, result } => {
                let Some(target) = resource_targets.get(&(current, source)) else {
                    return Err(InterleavingError::UnknownResource {
                        holder: ProcessIndex(current),
                        resource: source,
                    });
                };
                if types.get(target) != Some(&ty) {
                    return Err(InterleavingError::TypeMismatch {
                        holder: ProcessIndex(current),
                        resource: source,
                    });
                }
                if result.0 != source {
                    return Err(InterleavingError::UpcastHandleChanged {
                        holder: ProcessIndex(current),
                        resource: source,
                        result: result.0,
                    });
                }
                merged.push(step);
            }
            Step::EnterAttach { destination, .. } => {
                let destination_process = pending_attach_destinations
                    .remove(&current)
                    .ok_or(InterleavingError::InvalidAttachment)?;
                bind_resource(
                    &mut resource_targets,
                    current,
                    destination,
                    destination_process,
                )?;
                merged.push(step);
            }
            Step::YieldBegin => {
                constructing.remove(&current);
                registrations[current].clear();
                merged.push(step);
            }
            Step::PushEffectHandlerFrame { .. } => {
                arena.push(EffectScope {
                    parent: head,
                    owner: current,
                    effects: HashSet::new(),
                });
                head = Some(arena.len() - 1);
                merged.push(step);
            }
            Step::AddEffectHandler { effect } => {
                let id = head.ok_or(InterleavingError::InvalidEffectDispatch)?;
                arena[id].effects.insert(effect);
                merged.push(step);
            }
            Step::PopEffectHandlerFrame => {
                let id = head.ok_or(InterleavingError::InvalidEffectDispatch)?;
                head = arena[id].parent;
                merged.push(step);
            }
            Step::RaiseEffect { effect, .. } => {
                effects.push(PendingEffect {
                    raiser: current,
                    saved_head: head,
                });
                merged.push(step);
                let id = search_handler(&arena, head, effect, &mut merged)?;
                head = Some(id);
                current = arena[id].owner;
            }
            Step::EnterEffectHandler { .. } => {
                let id = head.ok_or(InterleavingError::InvalidEffectDispatch)?;
                head = arena[id].parent;
                merged.push(step);
            }
            Step::ExitEffectHandler { .. } => {
                let pending = effects
                    .last()
                    .ok_or(InterleavingError::InvalidEffectDispatch)?;
                head = pending.saved_head;
                current = pending.raiser;
                merged.push(step);
            }
            Step::ResumeEffect { .. } => {
                let pending = effects
                    .pop()
                    .ok_or(InterleavingError::InvalidEffectDispatch)?;
                if current != pending.raiser {
                    return Err(InterleavingError::InvalidEffectDispatch);
                }
                merged.push(step);
            }
            Step::RegisterMethod { method } => {
                constructing.remove(&current);
                registrations[current].push(method);
                merged.push(step);
            }
            Step::EnterMint { .. } | Step::EnterConstructor { .. } => {
                constructing.insert(current);
                merged.push(step);
            }
            Step::HasMethod { .. } | Step::AssertSignedBy { .. } | Step::EnterCall { .. } => {
                merged.push(step)
            }
            Step::GetStorage { .. }
            | Step::GetTokenStorage { .. }
            | Step::BeginExecution { .. }
            | Step::SetStorage { .. }
            | Step::SkipEffectHandler
            | Step::PreloadMethod { .. }
            | Step::ReadAbi { .. }
            | Step::SkipConsumed
            | Step::FinalizeCoordinator
            | Step::FinishTransaction => {
                return Err(InterleavingError::UnexpectedTransactionStep {
                    process: ProcessIndex(current),
                    step_index,
                });
            }
        }
    }

    if next_process != traces.len() {
        return Err(InterleavingError::UnassignedProcessTrace {
            process: ProcessIndex(next_process),
        });
    }

    Ok(Scheduled {
        token_destinations,
        token_processes,
        input_token_count,
        entry,
        inputs,
        merged,
        cursors,
        utxo_processes,
        coordinators,
        registrations,
    })
}

/// Scheduling failure. Quint or the circuit must still validate the merged trace.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum InterleavingError {
    #[error("each loaded token needs an input UTXO owner")]
    InputTokenOwners,
    #[error("minted token has no output owner")]
    DetachedOutputToken,
    #[error("too many token outputs")]
    TooManyTokens,
    #[error("invalid token attach handoff or destination UTXO")]
    InvalidAttachment,
    #[error("the entry coordinator's trace does not start with its entry event")]
    MissingEntry,
    #[error("no coordinator trace for call from {caller:?} at step {step_index}")]
    MissingCoordinatorTrace {
        caller: ProcessIndex,
        step_index: usize,
    },
    #[error("effect dispatch has no matching pending search or resumption")]
    InvalidEffectDispatch,
    #[error("no registered scope handles effect {effect:?}")]
    UnhandledEffect { effect: MethodHash },
    #[error("input process {process:?} must start with SetStorage")]
    MissingStorageLoad { process: ProcessIndex },
    #[error("no entrypoint coordination-script trace was supplied")]
    MissingEntrypoint,

    #[error("process {process:?} exhausted its trace before the transaction returned")]
    UnexpectedEndOfTrace { process: ProcessIndex },

    #[error("process {process:?} resumed a constructor without a pending constructor call")]
    ConstructorResumeWithoutPendingCall { process: ProcessIndex },

    #[error("process {caller:?} began a constructor while process {target:?} was still pending")]
    ConstructorAlreadyPending {
        caller: ProcessIndex,
        target: ProcessIndex,
    },

    #[error(
        "process {caller:?} began a constructor at local step {step_index}, \
         but no unassigned process trace remains"
    )]
    MissingConstructorTrace {
        caller: ProcessIndex,
        step_index: usize,
    },

    #[error("resource {resource:?} is already bound in {holder:?}")]
    DuplicateResource {
        holder: ProcessIndex,
        resource: ResourceHandle,
    },

    #[error("process {process:?} declares its type twice")]
    TypeRedeclared { process: ProcessIndex },
    #[error("process {process:?} declares its type outside its constructor or mint")]
    TypeDeclaredOutsideConstructor { process: ProcessIndex },
    #[error("type of resource {resource:?} held by {holder:?} differs from the claimed one")]
    TypeMismatch {
        holder: ProcessIndex,
        resource: ResourceHandle,
    },
    #[error("cast in {holder:?} moved resource {resource:?} to a different handle {result:?}")]
    UpcastHandleChanged {
        holder: ProcessIndex,
        resource: ResourceHandle,
        result: ResourceHandle,
    },

    #[error("CallMethod requires a UTXO, but resource {resource:?} in {holder:?} is a token")]
    TokenMethodTarget {
        holder: ProcessIndex,
        resource: ResourceHandle,
    },

    #[error("process {holder:?} called through unknown caller-local resource {resource:?}")]
    UnknownResource {
        holder: ProcessIndex,
        resource: ResourceHandle,
    },

    #[error("non-entrypoint process {process:?} returned control without a waiting caller")]
    ReturnWithoutCaller { process: ProcessIndex },

    #[error(
        "process {process:?} has {remaining} unconsumed step(s), starting at local step \
         {next_step_index}"
    )]
    UnconsumedSteps {
        process: ProcessIndex,
        next_step_index: usize,
        remaining: usize,
    },

    #[error("process trace {process:?} was never assigned by a constructor call")]
    UnassignedProcessTrace { process: ProcessIndex },

    #[error(
        "process {process:?} emitted a transaction-boundary step at local step {step_index} \
         during execution"
    )]
    UnexpectedTransactionStep {
        process: ProcessIndex,
        step_index: usize,
    },

    #[error(
        "live process {process:?} must end with exactly its storage read, found {remaining} \
         remaining step(s)"
    )]
    MissingStorageRead {
        process: ProcessIndex,
        remaining: usize,
    },

    #[error("more UTXOs were allocated than the statement can number")]
    TooManyUtxos,
    #[error("coordinator resource arguments do not match their WIT kinds")]
    InvalidCallResources,
}

#[cfg(test)]
mod tests {
    use crate::{Out, ResourceArguments, StarstreamValue};

    use super::*;

    fn method(value: u32) -> MethodHash {
        MethodHash([value, 0, 0, 0, 0, 0, 0, 0])
    }

    fn value(words: impl Into<Vec<u32>>) -> StarstreamValue {
        StarstreamValue::from(words.into())
    }

    const ENTRY: MethodHash = MethodHash([0xe, 0, 0, 0, 0, 0, 0, 0xe]);
    const CONSTRUCTOR: MethodHash = MethodHash([0xc, 0, 0, 0, 0, 0, 0, 0xc]);

    /// The entry coordinator's own entry event.
    fn entry() -> Step {
        enter_call(ENTRY, [])
    }

    /// The host-synthesized call that the entry event answers.
    fn begin() -> Step {
        Step::BeginExecution {
            resource_ids: [0; 4],
            script: ENTRY,
            arguments: value([]),
        }
    }

    fn ret() -> Step {
        Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(StarstreamValue::default()),
        }
    }

    fn enter_call(method: MethodHash, arguments: impl Into<Vec<u32>>) -> Step {
        Step::EnterCall {
            resources: ResourceArguments::EMPTY,
            method,
            arguments: value(arguments),
        }
    }

    fn enter_constructor(arguments: impl Into<Vec<u32>>) -> Step {
        Step::EnterConstructor {
            constructor: CONSTRUCTOR,
            arguments: value(arguments),
        }
    }

    fn new_utxo(arguments: impl Into<Vec<u32>>) -> Step {
        Step::NewUtxo {
            constructor: CONSTRUCTOR,
            arguments: value(arguments),
        }
    }

    fn receive_new_resource_handle(resource: ResourceHandle) -> Step {
        Step::ReceiveNewResourceHandle {
            resource: Out(resource),
        }
    }

    fn call_method(
        resource: ResourceHandle,
        method: MethodHash,
        arguments: impl Into<Vec<u32>>,
    ) -> Step {
        Step::CallMethod {
            resource,
            method,
            arguments: value(arguments),
        }
    }

    fn receive_call_result() -> Step {
        Step::ReceiveCallResult {
            resources: ResourceArguments::EMPTY,
            result: Out(StarstreamValue::default()),
        }
    }

    fn register(method: MethodHash) -> Step {
        Step::RegisterMethod { method }
    }

    fn get_storage(words: impl Into<Vec<u32>>) -> Step {
        Step::GetStorage {
            storage: Out(value(words)),
        }
    }

    fn transaction_traces() -> Vec<Trace> {
        let live = ResourceHandle(7);
        let consumed = ResourceHandle(8);
        let coordinator = Trace::new([
            entry(),
            new_utxo([1]),
            receive_new_resource_handle(live),
            new_utxo([2]),
            receive_new_resource_handle(consumed),
            call_method(live, method(9), [13]),
            receive_call_result(),
            ret(),
        ]);
        let live_utxo = Trace::new([
            enter_constructor([1]),
            register(method(9)),
            ret(),
            enter_call(method(9), [13]),
            Step::YieldBegin,
            register(method(1)),
            register(method(2)),
            ret(),
            get_storage([21, 22]),
        ]);
        let consumed_utxo = Trace::new([enter_constructor([2]), ret()]);

        vec![coordinator, live_utxo, consumed_utxo]
    }

    fn loaded_input_transaction() -> InterleavedTransaction {
        let handle = ResourceHandle(7);
        interleave_transaction_with_inputs(
            &[
                Trace::new([
                    Step::EnterCall {
                        method: ENTRY,
                        arguments: value([]),
                        resources: ResourceArguments {
                            kinds: 1,
                            handles: [handle.0, 0, 0, 0],
                        },
                    },
                    call_method(handle, method(9), [13]),
                    receive_call_result(),
                    ret(),
                ]),
                Trace::new([
                    Step::SetStorage {
                        kind: crate::StorageKind::Utxo,
                        ty: method(1),
                        storage: value([42]),
                        entry_handle: handle,
                    },
                    enter_call(method(9), [13]),
                    ret(),
                    get_storage([55]),
                ]),
            ],
            &[vec![method(9)]],
            &[],
        )
        .unwrap()
    }

    #[test]
    fn loaded_input_is_bound_and_its_abi_is_preloaded() {
        let transaction = loaded_input_transaction();
        assert!(matches!(
            transaction.trace.0[0],
            Step::SetStorage {
                entry_handle: ResourceHandle(7),
                ..
            }
        ));
        assert_eq!(
            transaction.trace.0[1],
            Step::PreloadMethod { method: method(9) }
        );
        assert_eq!(
            transaction.statement.inputs,
            [InputUtxo {
                storage: value([42]),
                methods: vec![method(9)]
            }]
        );
        assert_eq!(
            transaction.statement.outputs,
            [OutputUtxo {
                utxo: 0,
                storage: value([55]),
                methods: vec![method(9)]
            }]
        );
    }

    #[test]
    #[cfg(feature = "quint")]
    #[ignore = "requires Quint; run through npm test"]
    fn quint_accepts_loaded_input_transaction() {
        let transaction = loaded_input_transaction();
        crate::QuintVerifier::new()
            .unwrap()
            .verify_transaction(&transaction.trace, &transaction.statement)
            .unwrap();
    }

    #[test]
    fn transaction_finalizes_live_and_consumed_utxos() {
        let transaction = interleave_transaction(&transaction_traces()).unwrap();
        assert_eq!(transaction.execution.0.len(), 19);
        assert_eq!(
            transaction.trace.0[19..],
            [
                get_storage([21, 22]),
                Step::ReadAbi { method: method(1) },
                Step::ReadAbi { method: method(2) },
                Step::SkipConsumed,
                Step::FinalizeCoordinator,
                Step::FinishTransaction,
            ]
        );
        assert_eq!(
            transaction.statement,
            TransactionStatement {
                input_tokens: Vec::new(),
                output_tokens: Vec::new(),
                signers: Default::default(),
                entry: EntryCall {
                    resource_ids: [0; 4],
                    script: ENTRY,
                    arguments: value([]),
                },
                inputs: vec![],
                outputs: vec![OutputUtxo {
                    utxo: 0,
                    storage: value([21, 22]),
                    methods: vec![method(1), method(2)],
                }],
            }
        );
    }

    #[test]
    fn transaction_requires_exactly_one_storage_read_per_live_utxo() {
        let resource = ResourceHandle(7);
        let coordinator = Trace::new([
            entry(),
            new_utxo([1]),
            receive_new_resource_handle(resource),
            ret(),
        ]);
        let without_read = Trace::new([enter_constructor([1]), register(method(1)), ret()]);
        assert_eq!(
            interleave_transaction(&[coordinator.clone(), without_read]),
            Err(InterleavingError::MissingStorageRead {
                process: ProcessIndex(1),
                remaining: 0
            })
        );
        let consumed_with_read = Trace::new([enter_constructor([1]), ret(), get_storage([1])]);
        assert_eq!(
            interleave_transaction(&[coordinator, consumed_with_read]),
            Err(InterleavingError::UnconsumedSteps {
                process: ProcessIndex(1),
                next_step_index: 2,
                remaining: 1
            })
        );
    }

    #[test]
    fn execution_rejects_transaction_boundary_steps() {
        let coordinator = Trace::new([entry(), Step::FinishTransaction, ret()]);
        assert_eq!(
            interleave_execution_only(&[coordinator]),
            Err(InterleavingError::UnexpectedTransactionStep {
                process: ProcessIndex(0),
                step_index: 1
            })
        );
    }

    fn reentered_method_traces() -> Vec<Trace> {
        let resource = ResourceHandle(7);
        let coordinator = Trace::new([
            entry(),
            new_utxo([55]),
            receive_new_resource_handle(resource),
            call_method(resource, method(1), [13]),
            receive_call_result(),
            call_method(resource, method(2), []),
            receive_call_result(),
            ret(),
        ]);
        let utxo = Trace::new([
            enter_constructor([55]),
            Step::RegisterMethod { method: method(1) },
            Step::RegisterMethod { method: method(2) },
            ret(),
            enter_call(method(1), [13]),
            ret(),
            enter_call(method(2), []),
            Step::YieldBegin,
            Step::RegisterMethod { method: method(3) },
            ret(),
        ]);

        vec![coordinator, utxo]
    }

    #[test]
    fn interleaves_constructor_and_reentered_method_turns() {
        let resource = ResourceHandle(7);
        let merged = interleave_execution_only(&reentered_method_traces())
            .expect("traces should interleave");

        assert_eq!(
            merged,
            Trace::new([
                begin(),
                entry(),
                new_utxo([55]),
                enter_constructor([55]),
                Step::RegisterMethod { method: method(1) },
                Step::RegisterMethod { method: method(2) },
                ret(),
                receive_new_resource_handle(resource),
                call_method(resource, method(1), [13]),
                enter_call(method(1), [13]),
                ret(),
                receive_call_result(),
                call_method(resource, method(2), []),
                enter_call(method(2), []),
                Step::YieldBegin,
                Step::RegisterMethod { method: method(3) },
                ret(),
                receive_call_result(),
                ret(),
            ])
        );
    }

    fn two_utxo_traces() -> Vec<Trace> {
        let coordinator = Trace::new([
            entry(),
            new_utxo([1]),
            receive_new_resource_handle(ResourceHandle(0)),
            new_utxo([2]),
            receive_new_resource_handle(ResourceHandle(1)),
            call_method(ResourceHandle(1), method(2), []),
            receive_call_result(),
            call_method(ResourceHandle(0), method(1), []),
            receive_call_result(),
            ret(),
        ]);
        let first = Trace::new([
            enter_constructor([1]),
            Step::RegisterMethod { method: method(1) },
            ret(),
            enter_call(method(1), []),
            ret(),
        ]);
        let second = Trace::new([
            enter_constructor([2]),
            Step::RegisterMethod { method: method(2) },
            ret(),
            enter_call(method(2), []),
            ret(),
        ]);

        vec![coordinator, first, second]
    }

    #[test]
    fn binds_each_constructor_handle_to_its_own_process() {
        let merged = interleave_execution_only(&two_utxo_traces()).expect("traces interleave");

        assert_eq!(
            merged.0[12..],
            [
                call_method(ResourceHandle(1), method(2), []),
                enter_call(method(2), []),
                ret(),
                receive_call_result(),
                call_method(ResourceHandle(0), method(1), []),
                enter_call(method(1), []),
                ret(),
                receive_call_result(),
                ret(),
            ]
        );
    }

    #[test]
    #[cfg(feature = "quint")]
    #[ignore = "requires Quint; run through npm test"]
    fn positive_interleavings_satisfy_quint() {
        let verifier = crate::QuintVerifier::new().unwrap();
        for (name, traces) in [
            ("reentered methods", reentered_method_traces()),
            ("separate handle bindings", two_utxo_traces()),
        ] {
            let merged = interleave_execution_only(&traces).unwrap();
            verifier
                .verify(&merged)
                .unwrap_or_else(|error| panic!("{name}: {error}"));
        }
        let transaction = interleave_transaction(&transaction_traces()).unwrap();
        verifier.verify(&transaction.execution).unwrap();
        verifier
            .verify_transaction(&transaction.trace, &transaction.statement)
            .unwrap();
    }

    fn effect(value: u32) -> MethodHash {
        MethodHash([value, 0, 0, 0, 0, 0, 0, 7])
    }

    fn raise(effect: MethodHash) -> Step {
        Step::RaiseEffect {
            effect,
            arguments: value([5]),
        }
    }

    fn enter_handler(frame_id: u32, effect: MethodHash) -> Step {
        Step::EnterEffectHandler {
            frame_id,
            effect,
            arguments: value([5]),
        }
    }

    fn exit_handler() -> Step {
        Step::ExitEffectHandler {
            result: Out(value([6])),
        }
    }

    fn resume() -> Step {
        Step::ResumeEffect {
            result: Out(value([6])),
        }
    }

    // The UTXO's own scope registers a different effect, so the search skips
    // it and dispatches to the coordinator's scope.
    fn skipped_scope_traces() -> Vec<Trace> {
        let coordinator = Trace::new([
            entry(),
            Step::PushEffectHandlerFrame { frame_id: 1 },
            Step::AddEffectHandler { effect: effect(1) },
            new_utxo([]),
            enter_handler(1, effect(1)),
            exit_handler(),
            receive_new_resource_handle(ResourceHandle(0)),
            Step::PopEffectHandlerFrame,
            ret(),
        ]);
        let utxo = Trace::new([
            enter_constructor([]),
            Step::PushEffectHandlerFrame { frame_id: 2 },
            Step::AddEffectHandler { effect: effect(2) },
            raise(effect(1)),
            resume(),
            Step::PopEffectHandlerFrame,
            ret(),
        ]);
        vec![coordinator, utxo]
    }

    #[test]
    fn effect_search_skips_scopes_without_the_effect() {
        let merged = interleave_execution_only(&skipped_scope_traces()).unwrap();
        assert_eq!(
            merged.0[6..14],
            [
                Step::PushEffectHandlerFrame { frame_id: 2 },
                Step::AddEffectHandler { effect: effect(2) },
                raise(effect(1)),
                Step::SkipEffectHandler,
                enter_handler(1, effect(1)),
                exit_handler(),
                resume(),
                Step::PopEffectHandlerFrame,
            ]
        );
    }

    // Both scopes register the effect; the inner one handles it and the outer
    // one is never entered.
    fn nested_handler_traces() -> Vec<Trace> {
        vec![Trace::new([
            entry(),
            Step::PushEffectHandlerFrame { frame_id: 1 },
            Step::AddEffectHandler { effect: effect(1) },
            Step::PushEffectHandlerFrame { frame_id: 2 },
            Step::AddEffectHandler { effect: effect(1) },
            raise(effect(1)),
            enter_handler(2, effect(1)),
            exit_handler(),
            resume(),
            Step::PopEffectHandlerFrame,
            Step::PopEffectHandlerFrame,
            ret(),
        ])]
    }

    #[test]
    fn innermost_registering_scope_handles_the_effect() {
        let traces = nested_handler_traces();
        let mut expected = vec![begin()];
        expected.extend(traces[0].0.iter().cloned());
        assert_eq!(interleave_execution_only(&traces).unwrap(), Trace(expected));
    }

    #[test]
    fn unhandled_effect_is_rejected() {
        let coordinator = Trace::new([entry(), raise(effect(1)), ret()]);
        assert_eq!(
            interleave_execution_only(&[coordinator]),
            Err(InterleavingError::UnhandledEffect { effect: effect(1) })
        );
    }

    #[test]
    #[cfg(feature = "quint")]
    #[ignore = "requires Quint; run through npm test"]
    fn effect_interleavings_satisfy_quint() {
        let verifier = crate::QuintVerifier::new().unwrap();
        for (name, traces) in [
            ("skipped scope", skipped_scope_traces()),
            ("nested handler", nested_handler_traces()),
        ] {
            let merged = interleave_execution_only(&traces).unwrap();
            verifier
                .verify(&merged)
                .unwrap_or_else(|error| panic!("{name}: {error}"));
        }
    }

    #[test]
    fn rejects_calls_through_unbound_resources() {
        let coordinator = Trace::new([
            entry(),
            call_method(ResourceHandle(3), method(1), []),
            ret(),
        ]);

        assert_eq!(
            interleave_execution_only(&[coordinator]),
            Err(InterleavingError::UnknownResource {
                holder: ProcessIndex(0),
                resource: ResourceHandle(3),
            })
        );
    }

    #[test]
    fn rejects_constructors_without_a_process_trace() {
        let coordinator = Trace::new([entry(), new_utxo([]), ret()]);

        assert_eq!(
            interleave_execution_only(&[coordinator]),
            Err(InterleavingError::MissingConstructorTrace {
                caller: ProcessIndex(0),
                step_index: 1,
            })
        );
    }

    #[test]
    fn entry_call_is_synthesized_from_the_entry_event() {
        let arguments = [3, 4];
        let coordinator = Trace::new([enter_call(method(5), arguments), ret()]);
        let transaction = interleave_transaction(std::slice::from_ref(&coordinator)).unwrap();
        assert_eq!(
            transaction.execution.0[0],
            Step::BeginExecution {
                resource_ids: [0; 4],
                script: method(5),
                arguments: value(arguments),
            }
        );
        assert_eq!(transaction.execution.0[1..], coordinator.0[..]);
        assert_eq!(
            transaction.statement.entry,
            EntryCall {
                resource_ids: [0; 4],
                script: method(5),
                arguments: value(arguments),
            }
        );
        assert_eq!(
            interleave_execution_only(&[Trace::new([ret()])]),
            Err(InterleavingError::MissingEntry)
        );
    }

    #[test]
    fn rejects_unassigned_traces() {
        let coordinator = Trace::new([entry(), ret()]);
        let utxo = Trace::new([enter_constructor([]), ret()]);
        assert_eq!(
            interleave_execution_only(&[coordinator, utxo]),
            Err(InterleavingError::UnassignedProcessTrace {
                process: ProcessIndex(1),
            })
        );
    }

    #[test]
    fn rejects_an_entrypoint_that_never_returns() {
        let coordinator = Trace::new([entry(), new_utxo([])]);
        let utxo = Trace::new([enter_constructor([]), ret()]);

        assert_eq!(
            interleave_execution_only(&[coordinator, utxo]),
            Err(InterleavingError::UnexpectedEndOfTrace {
                process: ProcessIndex(0),
            })
        );
    }

    #[test]
    fn rejects_unconsumed_trailing_utxo_return() {
        let coordinator = Trace::new([entry(), new_utxo([]), ret()]);
        let utxo = Trace::new([enter_constructor([]), ret(), ret()]);

        assert_eq!(
            interleave_execution_only(&[coordinator, utxo]),
            Err(InterleavingError::UnconsumedSteps {
                process: ProcessIndex(1),
                next_step_index: 2,
                remaining: 1,
            })
        );
    }
}
