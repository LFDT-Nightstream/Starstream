// JS bindings to the Starstream runtime.

// ----------------------------------------------------------------------------
// Ledgers

export { Ledger, type FuncType } from "./ledger.ts";
export { WasmLedger, type WasmLedgerOptions } from "./wasm-ledger.ts";
export { WasmCompiler, type Compiled } from "./wasm-compiler.ts";
export {
  WasmClient,
  type CoordinationScriptCall,
  type CoordinationScriptOptions,
  type EnvelopeOptions,
  type NonceOptions,
  type Signature,
  UtxoOutput,
} from "./wasm-client.ts";
export { t, type Type } from "@bytecodealliance/wrpc";

// ----------------------------------------------------------------------------
// Transactions

export type {
  CoroutineId,
  DataState,
  GlobalValue,
  ModuleState,
  TokenId,
  TokenOrigin,
  Transaction,
  TransactionEvent,
  TransactionOutput,
  TransactionToken,
} from "./bindings/starstream/ledger/types.js";
export { TransactionInput } from "./bindings/starstream/ledger/types.js";

export { digest, encodeDigest, parseDigest } from "./digest.ts";

// ----------------------------------------------------------------------------
// Wasm embedding

export {
  promising,
  RuntimeWeb,
  suspending,
  type RuntimeWebExports,
  type RuntimeWebImports,
  unusedImports,
} from "./runtime-web.ts";
