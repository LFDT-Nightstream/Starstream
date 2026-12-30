import { isDeepStrictEqual } from "node:util";
import type { Checkpoint } from "../handoffs/guest-transaction";
import { inputCapabilities, methods, observeSignerAssertions, type Capabilities, type Declaration, type InstanceEvent, type Receiver, type ReplayEncoding, type Root, type Step } from "../handoffs/interleave";

export type TokenState = { Declared: {
  declaration: Declaration;
  index: number;
  owner: "Detached" | { Attached: { utxo: number } };
  storage: Record<string, unknown>;
} };

type History = { steps: Step[]; aliases: Map<string, number> };
type Construction = {
  caller: History;
  history: History;
  fields: Map<string, unknown>;
};
type UtxoHistory = Construction & { checkpoint: Checkpoint; methods?: Capabilities };
type TokenHistory = Construction & {
  state: TokenState["Declared"];
  token_type_id: number;
  mintReturned: boolean;
  initialStorage?: Root;
  attachment?: { caller: History; destination: number; result?: Root };
  owner?: number;
};

const unit = [0, 0, 0, 0] as const;

// Aliases are local to the instance receiving the observed resource handle.
// Their numbers carry no claim about a compiled component's resource table.
function bindAlias(history: History, resource: string) {
  if (history.aliases.has(resource)) throw new Error(`Repeated handle binding for ${resource}`);
  const alias = history.aliases.size + 1;
  history.aliases.set(resource, alias);
  return alias;
}

function scalarStorage(storage: Record<string, unknown>): Root {
  const [amount] = Object.values(storage);
  if (Object.keys(storage).length !== 1 || typeof amount !== "number" || !Number.isSafeInteger(amount) || amount < 0) {
    throw new Error("Expected one nonnegative scalar token storage field");
  }
  return [amount, 0, 0, 0];
}

export function projectTokenReplay(
  events: readonly InstanceEvent[],
  checkpoints: ReadonlyMap<number, Checkpoint>,
  tokenStates: Record<string, TokenState>,
  encoding: ReplayEncoding,
  boundary: "transaction" | "execution-only",
) {
  const root: History = { steps: [], aliases: new Map() };
  const histories = [root];
  const utxos = new Map<number, UtxoHistory>();
  const tokens = new Map<number, TokenHistory>();
  const tokenTypeIds = new Map<string, number>();
  const inputUtxos: number[] = [];
  const inputMethods: ReturnType<typeof methods>[] = [];
  const inputTokenOwners: number[] = [];
  const { answered: signerAssertions, required_signers } = observeSignerAssertions(events);

  function newConstruction(caller: History): Construction {
    const history: History = { steps: [], aliases: new Map() };
    histories.push(history);
    return { caller, history, fields: new Map() };
  }

  function utxoHistory(id: number) {
    const utxo = utxos.get(id);
    if (!utxo) throw new Error(`Unknown UTXO ${id}`);
    return utxo;
  }

  function tokenHistory(id: number) {
    const token = tokens.get(id);
    if (!token) throw new Error(`Unknown token ${id}`);
    return token;
  }

  function processHistory(process: Receiver): History {
    if ("Token" in process) return tokenHistory(process.Token.id).history;
    if ("Utxo" in process) return utxoHistory(process.Utxo.id).history;
    if (process.Coordinator.id !== 0) throw new Error("Expected the entry coordinator");
    return root;
  }

  function newToken(id: number, index: number, caller: History): TokenHistory {
    const state = tokenStates[id]?.Declared;
    if (tokens.has(id) || !state || index !== tokens.size || index !== state.index) {
      throw new Error(`Invalid allocation of token ${id}`);
    }
    const type = JSON.stringify(state.declaration);
    const tokenTypeId = tokenTypeIds.get(type) ?? tokenTypeIds.size;
    tokenTypeIds.set(type, tokenTypeId);
    const token = { ...newConstruction(caller), state, token_type_id: tokenTypeId, mintReturned: false };
    tokens.set(id, token);
    return token;
  }

  for (const event of events) {
    if ("Load" in event) {
      const { handle, resource, storage, methods: capabilities } = event.Load;
      const checkpoint = checkpoints.get(handle);
      if (boundary !== "transaction" || root.steps.length || tokens.size || utxos.has(handle) ||
          !checkpoint || !isDeepStrictEqual(resource, checkpoint.resource)) {
        throw new Error(`Invalid preload of UTXO ${handle}`);
      }
      const utxo = { ...newConstruction(root), fields: new Map(Object.entries(storage)), checkpoint, methods: capabilities };
      utxo.history.steps.push({
        event: "set_storage", kind: "utxo", storage: encoding.storage(resource, utxo.fields),
        entry_handle: bindAlias(root, `utxo:${handle}`),
      });
      utxos.set(handle, utxo);
      inputUtxos.push(handle);
      inputMethods.push(inputCapabilities(methods(resource, capabilities, encoding)));
    } else if ("DeclaredTokenLoaded" in event) {
      const { id, index, declaration, storage, owner } = event.DeclaredTokenLoaded;
      if (root.steps.length) throw new Error("A token must be preloaded before entry");
      const token = newToken(id, index, root);
      if (boundary === "transaction") {
        if (owner === "Detached" || !inputUtxos.includes(owner.Attached.utxo)) {
          throw new Error("A transaction input token needs an owner in the UTXO inputs");
        }
        token.owner = owner.Attached.utxo;
        inputTokenOwners.push(inputUtxos.indexOf(token.owner));
      } else if (owner !== "Detached") {
        throw new Error("Execution-only replay loads detached token arguments");
      }
      if (!isDeepStrictEqual(declaration, token.state.declaration)) {
        throw new Error(`Token ${id} loaded a different declaration`);
      }
      token.fields = new Map(Object.entries(storage));
      token.initialStorage = scalarStorage(storage);
      token.history.steps.push({
        event: "set_storage",
        kind: { token: { token_type_id: token.token_type_id } },
        storage: token.initialStorage,
        entry_handle: bindAlias(root, `token:${id}`),
      });
    } else if ("TokenMintStarted" in event) {
      const { process, id, index, constructor, arguments: values } = event.TokenMintStarted;
      const token = newToken(id, index, processHistory(process));
      token.caller.steps.push({ event: "mint", constructor: encoding.target(constructor), arguments: encoding.arguments(constructor, values) });
    } else if ("Create" in event) {
      const { caller, handle, constructor, arguments: values } = event.Create;
      const checkpoint = checkpoints.get(handle);
      if (utxos.has(handle) || !checkpoint) throw new Error(`Invalid construction of UTXO ${handle}`);
      const utxo = { ...newConstruction(processHistory(caller)), checkpoint };
      utxos.set(handle, utxo);
      utxo.caller.steps.push({ event: "new_utxo", constructor: encoding.target(constructor), arguments: encoding.arguments(constructor, values) });
    } else if ("Enter" in event) {
      const { process, target, arguments: values } = event.Enter;
      if ("Coordinator" in process) {
        for (const handle of inputUtxos) {
          const resource = utxoHistory(handle).checkpoint.resource;
          if (!values.some((value) => isDeepStrictEqual(value, { Handle: { id: handle, resource } }))) {
            throw new Error(`Loaded UTXO ${handle} was not an entry argument`);
          }
        }
        for (const [id, token] of tokens) {
          if (token.initialStorage && !values.some((value) => isDeepStrictEqual(value, { TokenHandle: { id } }))) {
            throw new Error(`Loaded token ${id} was not an entry argument`);
          }
        }
      }
      const identity = encoding.target(target);
      const args = encoding.arguments(target, values);
      const step: Step = "Token" in process
        ? { event: "enter_mint", constructor: identity, arguments: args, token_type_id: tokenHistory(process.Token.id).token_type_id }
        : "Utxo" in process
          ? { event: "enter_constructor", constructor: identity, arguments: args }
          : { event: "enter_call", method: identity, arguments: args };
      processHistory(process).steps.push(step);
    } else if ("TokenWrite" in event) {
      const { id, field, value } = event.TokenWrite;
      tokenHistory(id).fields.set(field, value);
    } else if ("Write" in event) {
      const { handle, field, value } = event.Write;
      utxoHistory(handle).fields.set(field, value);
    } else if ("Suspend" in event) {
      const { handle, methods: capabilities } = event.Suspend;
      const utxo = utxoHistory(handle);
      if (utxo.methods !== undefined) throw new Error(`UTXO ${handle} already suspended`);
      utxo.methods = capabilities;
      for (const method of methods(utxo.checkpoint.resource, capabilities, encoding)) {
        utxo.history.steps.push({ event: "register_method", method });
      }
    } else if ("Receive" in event) {
      const { caller: receiver, callee, value } = event.Receive;
      const caller = processHistory(receiver);
      if ("Token" in callee) {
        const { id } = callee.Token;
        const token = tokenHistory(id);
        if (token.caller !== caller || !token.mintReturned || !isDeepStrictEqual(value, { TokenHandle: { id } })) {
          throw new Error(`Invalid receive of minted token ${id}`);
        }
        caller.steps.push({ event: "receive_new_resource_handle", resource: bindAlias(caller, `token:${id}`) });
      } else if ("Utxo" in callee) {
        const { id } = callee.Utxo;
        const utxo = utxoHistory(id);
        if (utxo.caller !== caller || utxo.methods === undefined ||
            !isDeepStrictEqual(value, { Handle: { id, resource: utxo.checkpoint.resource } })) {
          throw new Error(`Invalid receive of constructed UTXO ${id}`);
        }
        // The guest suspends the constructor and then returns its handle to the caller.
        utxo.history.steps.push({ event: "return", result: unit });
        caller.steps.push({ event: "receive_new_resource_handle", resource: bindAlias(caller, `utxo:${id}`) });
      } else {
        throw new Error("Unexpected coordinator call result in mint replay");
      }
    } else if ("TokenCallbackEntered" in event) {
      const { caller: receiver, id, index, operation, utxo } = event.TokenCallbackEntered;
      const token = tokenHistory(id);
      const caller = processHistory(receiver);
      const source = caller.aliases.get(`token:${id}`);
      const destination = caller.aliases.get(`utxo:${utxo}`);
      if (operation !== "Attach" || token.state.index !== index || token.attachment || token.owner !== undefined ||
          source === undefined || destination === undefined) {
        throw new Error(`Invalid attachment entry for token ${id}`);
      }
      token.attachment = { caller, destination: utxo };
      caller.steps.push({ event: "attach", token: source, destination });
      token.history.steps.push({ event: "enter_attach", token_type_id: token.token_type_id, destination: bindAlias(token.history, `utxo:${utxo}`) });
    } else if ("Return" in event) {
      const { process, ty, value } = event.Return;
      const result = encoding.result(ty, value);
      if ("Token" in process) {
        const token = tokenHistory(process.Token.id);
        if (value !== "Unit") throw new Error("Token constructor and callback must return unit");
        if (token.attachment) token.attachment.result = result;
        else if (!token.initialStorage && !token.mintReturned) token.mintReturned = true;
        else throw new Error("Unexpected token return without a callback entry");
      }
      processHistory(process).steps.push({ event: "return", result });
    } else if ("TokenAttached" in event) {
      const { process, id, index, destination } = event.TokenAttached;
      const token = tokenHistory(id);
      const caller = processHistory(process);
      const attachment = token.attachment;
      if (token.state.index !== index || attachment?.caller !== caller ||
          attachment.destination !== destination || !attachment.result) {
        throw new Error(`Missing successful callback for attached token ${id}`);
      }
      token.owner = destination;
      token.attachment = undefined;
      caller.steps.push({ event: "receive_call_result", result: attachment.result });
    } else if ("HostRequested" in event) {
      const { process, request: { Call: { id } } } = event.HostRequested;
      const key = signerAssertions.get(id);
      if (key === undefined) throw new Error("Host request outside the token replay slice");
      processHistory(process).steps.push({ event: "assert_signed_by", key });
    } else if ("HostReplied" in event) {
      const { reply } = event.HostReplied;
      if (!("Result" in reply) || !signerAssertions.has(reply.Result.id)) {
        throw new Error("Host reply outside the token replay slice");
      }
    } else {
      throw new Error(`Guest event outside the token attachment replay slice: ${Object.keys(event).join(", ")}`);
    }
  }

  if (utxos.size !== checkpoints.size || tokens.size !== Object.keys(tokenStates).length) {
    throw new Error("Final resources disagree with observed constructions");
  }
  for (const [id, { history, fields, checkpoint, methods: observed }] of utxos) {
    if (!observed || !isDeepStrictEqual(observed, checkpoint.methods) ||
        !isDeepStrictEqual(Object.fromEntries(fields), checkpoint.storage)) {
      throw new Error(`Constructor observations disagree with the checkpoint of UTXO ${id}`);
    }
    if (boundary === "transaction") {
      history.steps.push({ event: "get_storage", storage: encoding.storage(checkpoint.resource, fields) });
    }
  }
  const attachments = [];
  const utxoOrder = [...utxos.keys()];
  for (const [id, token] of tokens) {
    const { state, fields, history, owner } = token;
    if (token.attachment || owner === undefined || !utxos.has(owner) || state.owner === "Detached" || state.owner.Attached.utxo !== owner ||
        !isDeepStrictEqual(Object.fromEntries(fields), state.storage)) {
      throw new Error(`Token observations disagree with the final state of token ${id}`);
    }
    const storage = scalarStorage(state.storage);
    if (boundary === "transaction") {
      history.steps.push({ event: "get_token_storage", token_type_id: token.token_type_id, storage });
    }
    attachments.push({
      initial: token.initialStorage?.[0],
      final: storage[0],
      target: {
        token: state.index,
        token_process: histories.indexOf(history),
        utxo: utxoOrder.indexOf(owner),
        utxo_process: histories.indexOf(utxoHistory(owner).history),
      },
    });
  }
  return {
    instances: histories.map(({ steps }) => steps),
    input_methods: inputMethods,
    input_token_owners: inputTokenOwners,
    required_signers,
    attachments,
  };
}
