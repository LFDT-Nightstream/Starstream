#!/usr/bin/env bun
/**
 * Importer & filter for official Core Wasm (`WebAssembly/spec/test/core`) and
 * Wasmtime Component Model (`wasmtime/tests/misc_testsuite/component-model`)
 * `.wast` test suites into `semantics/wasm-krs/kink/upstream/`.
 *
 * Filters out commands and features outside `wasm-krs`'s operational fragment
 * (floats f32/f64, SIMD v128, GC, threads/atomics, exceptions, memory64,
 * async/streams/futures, utf16/latin1+utf16, assert_invalid, assert_unlinkable,
 * assert_exhaustion, assert_malformed, etc.) while preserving module/register
 * dependency integrity so every emitted `.wast` file is self-contained.
 *
 * Usage:
 *   bun semantics/wasm-krs/scripts/import-upstream-wast.ts <source-dir-or-file...> [options]
 *
 * Options:
 *   --out <dir>            Output directory (default: semantics/wasm-krs/kink/upstream)
 *   --prefix <str>         Filename prefix for emitted files (e.g. "core_" or "comp_")
 *   --verify-wasmtime      Verify each emitted file passes on Wasmtime 51 before writing
 *   --run                  After emitting, immediately run triage-upstream.ts on emitted files
 *   --wasmtime-only        When used with --run, run Wasmtime 51 only (skip krs)
 *   --allow-spectest       Do not drop modules importing "spectest"
 *   --keep-unasserted      Keep modules that have no surviving assertions/invokes
 *   --max-assertions <n>   Cap assertions/invokes per emitted file (default: 60; 0 = unlimited)
 *   --limit <n>            Cap number of input `.wast` files scanned
 *   --dry-run              Analyze and print summary without writing files
 *   --json                 Output summary report as JSON
 *   -h, --help             Show help
 */

import { existsSync, mkdirSync, readdirSync, statSync, writeFileSync } from "node:fs";
import { basename, join, relative, resolve } from "node:path";
import {
  DEFAULT_UPSTREAM_DIR,
  REPO_ROOT,
  WasmtimeServeClient,
  triageFiles,
} from "./triage-upstream.ts";

interface TopForm {
  raw: string;
  stripped: string;
  tokens: Token[];
  head: string;
}

type Token =
  | { kind: "lparen" }
  | { kind: "rparen" }
  | { kind: "string"; raw: string; value: string }
  | { kind: "atom"; value: string };

/**
 * Split a `.wast` file into top-level S-expression strings, handling WAT
 * string literals, `;;` line comments, and arbitrarily nested `(; ... ;)`
 * block comments.
 */
function splitTopLevelForms(source: string): string[] {
  const forms: string[] = [];
  const n = source.length;
  let i = 0;

  const skipWsAndComments = () => {
    while (i < n) {
      const ch = source[i]!;
      if (ch === " " || ch === "\t" || ch === "\n" || ch === "\r") {
        i++;
        continue;
      }
      if (ch === ";" && source[i + 1] === ";") {
        i += 2;
        while (i < n && source[i] !== "\n" && source[i] !== "\r") i++;
        continue;
      }
      if (ch === "(" && source[i + 1] === ";") {
        i += 2;
        let depth = 1;
        while (i < n && depth > 0) {
          if (source[i] === "(" && source[i + 1] === ";") {
            depth++;
            i += 2;
          } else if (source[i] === ";" && source[i + 1] === ")") {
            depth--;
            i += 2;
          } else {
            i++;
          }
        }
        continue;
      }
      break;
    }
  };

  while (i < n) {
    skipWsAndComments();
    if (i >= n) break;
    if (source[i] !== "(") {
      // Skip unexpected bare token to stay resilient on malformed upstream files
      while (i < n && !/\s/.test(source[i]!)) i++;
      continue;
    }
    const start = i;
    let parenDepth = 0;
    while (i < n) {
      const ch = source[i]!;
      if (ch === '"') {
        i++;
        while (i < n) {
          if (source[i] === "\\") {
            i += 2;
          } else if (source[i] === '"') {
            i++;
            break;
          } else {
            i++;
          }
        }
        continue;
      }
      if (ch === ";" && source[i + 1] === ";") {
        i += 2;
        while (i < n && source[i] !== "\n" && source[i] !== "\r") i++;
        continue;
      }
      if (ch === "(" && source[i + 1] === ";") {
        i += 2;
        let bdepth = 1;
        while (i < n && bdepth > 0) {
          if (source[i] === "(" && source[i + 1] === ";") {
            bdepth++;
            i += 2;
          } else if (source[i] === ";" && source[i + 1] === ")") {
            bdepth--;
            i += 2;
          } else {
            i++;
          }
        }
        continue;
      }
      if (ch === "(") {
        parenDepth++;
        i++;
      } else if (ch === ")") {
        parenDepth--;
        i++;
        if (parenDepth === 0) {
          forms.push(source.slice(start, i));
          break;
        }
      } else {
        i++;
      }
    }
  }

  return forms;
}

/**
 * Strip nested `(; ... ;)` block comments (replacing with a single space)
 * while preserving strings and `;;` line comments so emitted files never trip
 * non-nested regex block comment lexing in K `#Layout`.
 */
function stripBlockComments(text: string): string {
  let out = "";
  const n = text.length;
  let i = 0;
  while (i < n) {
    const ch = text[i]!;
    if (ch === '"') {
      const start = i++;
      while (i < n) {
        if (text[i] === "\\") i += 2;
        else if (text[i] === '"') {
          i++;
          break;
        } else i++;
      }
      out += text.slice(start, i);
      continue;
    }
    if (ch === ";" && text[i + 1] === ";") {
      const start = i;
      i += 2;
      while (i < n && text[i] !== "\n" && text[i] !== "\r") i++;
      out += text.slice(start, i);
      continue;
    }
    if (ch === "(" && text[i + 1] === ";") {
      i += 2;
      let depth = 1;
      while (i < n && depth > 0) {
        if (text[i] === "(" && text[i + 1] === ";") {
          depth++;
          i += 2;
        } else if (text[i] === ";" && text[i + 1] === ")") {
          depth--;
          i += 2;
        } else {
          i++;
        }
      }
      out += " ";
      continue;
    }
    out += ch;
    i++;
  }
  return out;
}

/**
 * Tokenize a single S-expression form into parens, strings, and atoms.
 */
function tokenizeForm(text: string): Token[] {
  const tokens: Token[] = [];
  const n = text.length;
  let i = 0;

  while (i < n) {
    const ch = text[i]!;
    if (ch === " " || ch === "\t" || ch === "\n" || ch === "\r") {
      i++;
      continue;
    }
    if (ch === ";" && text[i + 1] === ";") {
      i += 2;
      while (i < n && text[i] !== "\n" && text[i] !== "\r") i++;
      continue;
    }
    if (ch === "(" && text[i + 1] === ";") {
      i += 2;
      let depth = 1;
      while (i < n && depth > 0) {
        if (text[i] === "(" && text[i + 1] === ";") {
          depth++;
          i += 2;
        } else if (text[i] === ";" && text[i + 1] === ")") {
          depth--;
          i += 2;
        } else {
          i++;
        }
      }
      continue;
    }
    if (ch === "(") {
      tokens.push({ kind: "lparen" });
      i++;
      continue;
    }
    if (ch === ")") {
      tokens.push({ kind: "rparen" });
      i++;
      continue;
    }
    if (ch === '"') {
      const start = i++;
      let val = "";
      while (i < n) {
        if (text[i] === "\\") {
          val += text.slice(i, i + 2);
          i += 2;
        } else if (text[i] === '"') {
          i++;
          break;
        } else {
          val += text[i]!;
          i++;
        }
      }
      tokens.push({ kind: "string", raw: text.slice(start, i), value: val });
      continue;
    }
    const start = i;
    while (
      i < n &&
      !/[\s()"';]/.test(text[i]!)
    ) {
      i++;
    }
    if (i === start) {
      // Punctuation like standalone `'` or `;` inside idchar
      i++;
    }
    tokens.push({ kind: "atom", value: text.slice(start, i) });
  }

  return tokens;
}

const UNSUPPORTED_DIRECTIVES = new Set([
  "assert_invalid",
  "assert_invalid_custom",
  "assert_malformed",
  "assert_malformed_custom",
  "assert_unlinkable",
  "assert_exhaustion",
  "assert_exception",
  "assert_suspension",
  "assert_return_canonical_nan",
  "assert_return_arithmetic_nan",
  "thread",
  "wait",
]);

const FLOAT_ATOM_RE =
  /^(?:f32|f64|float32|float64|(?:f32|f64)\.[a-z0-9_]+|i(?:32|64)\.(?:trunc|trunc_sat|reinterpret)_f(?:32|64)[a-z0-9_]*|nan:(?:canonical|arithmetic)|[+-]?(?:inf|nan)(?::0x[0-9a-fA-F_]+)?)$/;

const SIMD_ATOM_RE =
  /^(?:v128|s128|(?:v128|i8x16|i16x8|i32x4|i64x2|f32x4|f64x2)\.[a-z0-9_]+)$/;

const GC_ATOM_RE =
  /^(?:anyref|eqref|i31ref|structref|arrayref|nullref|nullfuncref|nullexternref|struct|array|rec|(?:struct|array|i31)\.[a-z0-9_]+|ref\.(?:test|cast|eq|as_non_null|i31)|br_on_(?:cast|cast_fail|null|non_null)|(?:return_)?call_ref|extern\.convert_any|any\.convert_extern)$/;

const THREAD_ATOM_RE = /^(?:shared|atomic\.fence|memory\.atomic\.[a-z0-9_]+|i(?:32|64)\.atomic\.[a-z0-9_]+)$/;

const EXCEPTION_ATOM_RE = /^(?:try|try_table|catch|catch_all|throw|throw_ref|rethrow|delegate|tag|exnref)$/;

const COMP_UNSUPPORTED_ATOM_RE =
  /^(?:string-encoding=(?:utf16|latin1\+utf16)|async|stream|future|error-context|fixed-length-list|(?:task|waitable|subtask|thread|context)\.[a-z0-9_.-]+)$/;

function detectUnsupportedFeature(tokens: Token[], isComponent: boolean): string | null {
  let depth = 0;
  let coreModuleDepth: number | null = null;

  for (let i = 0; i < tokens.length; i++) {
    const tok = tokens[i]!;
    if (tok.kind === "lparen") {
      depth++;
      const t1 = tokens[i + 1];
      const t2 = tokens[i + 2];
      if (
        isComponent &&
        coreModuleDepth === null &&
        t1?.kind === "atom" &&
        t1.value === "core" &&
        t2?.kind === "atom" &&
        t2.value === "module"
      ) {
        coreModuleDepth = depth;
      }
      continue;
    }
    if (tok.kind === "rparen") {
      if (coreModuleDepth !== null && depth === coreModuleDepth) {
        coreModuleDepth = null;
      }
      depth--;
      continue;
    }
    if (tok.kind !== "atom") continue;
    const v = tok.value;

    // Skip symbolic `$id` identifiers — names like `$f32` or `$try` are valid ids!
    if (v.startsWith("$")) continue;

    if (FLOAT_ATOM_RE.test(v)) return `float:${v}`;
    if (SIMD_ATOM_RE.test(v)) return `simd:${v}`;
    if (GC_ATOM_RE.test(v)) return `gc:${v}`;
    if (THREAD_ATOM_RE.test(v)) return `threads:${v}`;
    if (EXCEPTION_ATOM_RE.test(v)) return `exceptions:${v}`;

    const prev = tokens[i - 1];
    const next = tokens[i + 1];
    const next2 = tokens[i + 2];

    // GC `(sub ...)` vs Component Model `(sub resource)`
    if (v === "sub" && prev?.kind === "lparen") {
      if (!(next?.kind === "atom" && next.value === "resource")) {
        return "gc:sub";
      }
    }

    // Typed reference `(ref ...)` (GC / function-references)
    if (v === "ref" && prev?.kind === "lparen") {
      return "gc:ref-type";
    }

    // Memory64 / table64 / custom pagesize / GC table initializer expression
    if ((v === "memory" || v === "table") && prev?.kind === "lparen") {
      // Scan direct children of this `(memory ...)` or `(table ...)` form
      let subDepth = 0;
      let sawRefType = false;
      for (let j = i + 1; j < tokens.length; j++) {
        const t = tokens[j]!;
        if (t.kind === "rparen") {
          if (subDepth === 0) break;
          subDepth--;
          continue;
        }
        if (t.kind === "lparen") {
          if (subDepth === 0) {
            const subHead = tokens[j + 1];
            // `(table ... funcref (<init-expr>))` where `<init-expr>` is not `(elem ...)`
            // is the Wasm 3.0 function-references / GC table initializer syntax.
            if (
              v === "table" &&
              sawRefType &&
              !(subHead?.kind === "atom" && subHead.value === "elem")
            ) {
              return "gc:table-init";
            }
          }
          subDepth++;
          continue;
        }
        if (subDepth === 0 && t.kind === "atom") {
          if (t.value === "i64") {
            return "memory64/table64";
          }
          if (v === "table" && (t.value === "funcref" || t.value === "externref")) {
            sawRefType = true;
          }
        }
      }
    }
    if (v === "pagesize" && prev?.kind === "lparen") {
      return "custom-page-sizes";
    }

    // Bare `(ref.null)` without heap type is unsupported in wasm-krs script.rs
    if (v === "ref.null" && prev?.kind === "lparen" && next?.kind === "rparen") {
      return "script:bare-ref.null";
    }

    // Component Model out-of-scope features (only outside nested `(core module ...)`)
    if (isComponent && coreModuleDepth === null) {
      if (COMP_UNSUPPORTED_ATOM_RE.test(v)) return `component:${v}`;
      if (v === "start" && prev?.kind === "lparen") {
        // Component `(start ...)` is unimplemented in Wasmtime 51
        return "component:start";
      }
      if (v === "map" && prev?.kind === "lparen") {
        return "component:map";
      }
      // Fixed-length list type: `(list <elem-type> <nat>)` has 2 arguments instead of 1
      if (v === "list" && prev?.kind === "lparen") {
        let subDepth = 0;
        let argCount = 0;
        for (let j = i + 1; j < tokens.length; j++) {
          const t = tokens[j]!;
          if (t.kind === "rparen") {
            if (subDepth === 0) break;
            subDepth--;
            continue;
          }
          if (t.kind === "lparen") {
            if (subDepth === 0) argCount++;
            subDepth++;
            continue;
          }
          if (subDepth === 0) argCount++;
        }
        if (argCount >= 2) {
          return "component:fixed-length-list";
        }
      }
    }
  }
  return null;
}

function extractModuleImports(tokens: Token[]): string[] {
  const mods: string[] = [];
  for (let i = 0; i + 2 < tokens.length; i++) {
    const t0 = tokens[i]!;
    const t1 = tokens[i + 1]!;
    const t2 = tokens[i + 2]!;
    if (t0.kind === "lparen" && t1.kind === "atom" && t1.value === "import" && t2.kind === "string") {
      mods.push(t2.value);
    }
  }
  return mods;
}

function getOptionalName(tokens: Token[], index: number): string | null {
  const tok = tokens[index];
  if (tok?.kind === "atom" && tok.value.startsWith("$")) return tok.value;
  return null;
}

function getInvokeTarget(tokens: Token[]): { moduleId: string | null; ok: boolean; reason?: string } {
  // Expected: `(` `invoke` [$id] "name" ... `)`
  if (tokens[0]?.kind !== "lparen" || tokens[1]?.kind !== "atom" || tokens[1].value !== "invoke") {
    return { moduleId: null, ok: false, reason: `unsupported action: ${tokens[1]?.kind === "atom" ? tokens[1].value : "?"}` };
  }
  if (tokens[2]?.kind === "atom" && tokens[2].value.startsWith("$")) {
    return { moduleId: tokens[2].value, ok: true };
  }
  return { moduleId: null, ok: true };
}

function getAssertActionTokens(tokens: Token[]): Token[] | null {
  // Expected: `(` `assert_return`|`assert_trap` `(` <action...> `)` ... `)`
  if (tokens[2]?.kind !== "lparen") return null;
  let depth = 0;
  const sub: Token[] = [];
  for (let i = 2; i < tokens.length; i++) {
    const t = tokens[i]!;
    sub.push(t);
    if (t.kind === "lparen") depth++;
    else if (t.kind === "rparen") {
      depth--;
      if (depth === 0) return sub;
    }
  }
  return null;
}

interface FilterResult {
  sourceFile: string;
  emittedContent: string | null;
  keptForms: number;
  keptAssertions: number;
  originalAssertions: number;
  droppedReasons: Record<string, number>;
}

interface FilterOptions {
  allowSpectest: boolean;
  keepUnasserted: boolean;
  maxAssertions: number;
}

function filterWastDocument(sourceFile: string, source: string, opts: FilterOptions): FilterResult {
  const rawForms = splitTopLevelForms(source);
  const droppedReasons: Record<string, number> = {};
  const bump = (reason: string) => {
    droppedReasons[reason] = (droppedReasons[reason] ?? 0) + 1;
  };

  interface KeptItem {
    kind: "def" | "register" | "action";
    text: string;
    defIndex?: number;
    targetDefIdx?: number;
    registeredName?: string;
    isComponent?: boolean;
  }

  const kept: KeptItem[] = [];
  const droppedNamed = new Set<string>();
  const keptNamed = new Set<string>();
  const droppedRegistered = new Set<string>();
  const registeredDefs = new Set<number>();
  const assertedDefs = new Set<number>();

  let activeDefIdx: number | null = null;
  let activeIsComponent = false;
  let activeDropped = false;
  let nextDefIdx = 0;
  const namedToDefIdx = new Map<string, number>();

  for (const raw of rawForms) {
    const stripped = stripBlockComments(raw);
    const tokens = tokenizeForm(stripped);
    if (tokens.length < 2 || tokens[0]?.kind !== "lparen" || tokens[1]?.kind !== "atom") {
      bump("malformed-form");
      continue;
    }
    const head = tokens[1].value;

    if (UNSUPPORTED_DIRECTIVES.has(head)) {
      bump(`directive:${head}`);
      continue;
    }

    if (head === "module" || head === "component") {
      const isComp = head === "component";
      const name = getOptionalName(tokens, 2);
      const kindTok = tokens[name ? 3 : 2];
      if (
        kindTok?.kind === "atom" &&
        (kindTok.value === "binary" ||
          kindTok.value === "quote" ||
          kindTok.value === "definition" ||
          kindTok.value === "instance")
      ) {
        bump(`${head}:${kindTok.value}`);
        activeDropped = true;
        if (name) droppedNamed.add(name);
        continue;
      }

      const unsup = detectUnsupportedFeature(tokens, isComp);
      if (unsup) {
        bump(unsup);
        activeDropped = true;
        if (name) droppedNamed.add(name);
        continue;
      }

      if (!isComp) {
        const imports = extractModuleImports(tokens);
        if (!opts.allowSpectest && imports.includes("spectest")) {
          bump("import:spectest");
          activeDropped = true;
          if (name) droppedNamed.add(name);
          continue;
        }
        const badImport = imports.find((m) => droppedRegistered.has(m));
        if (badImport) {
          bump("import:dropped-register");
          activeDropped = true;
          if (name) droppedNamed.add(name);
          continue;
        }
      }

      const idx = nextDefIdx++;
      activeDefIdx = idx;
      activeIsComponent = isComp;
      activeDropped = false;
      if (name) {
        droppedNamed.delete(name);
        keptNamed.add(name);
        namedToDefIdx.set(name, idx);
      }
      kept.push({ kind: "def", text: stripped, defIndex: idx, isComponent: isComp });
      continue;
    }

    if (head === "register") {
      const regNameTok = tokens[2];
      const modId = getOptionalName(tokens, 3);
      const regName = regNameTok?.kind === "string" ? regNameTok.value : null;

      if (modId) {
        if (droppedNamed.has(modId) || !keptNamed.has(modId)) {
          bump("register:dropped-target");
          if (regName) droppedRegistered.add(regName);
          continue;
        }
        const targetIdx = namedToDefIdx.get(modId)!;
        const targetItem = kept.find((k) => k.defIndex === targetIdx);
        if (targetItem?.isComponent) {
          bump("register:component-unsupported");
          if (regName) droppedRegistered.add(regName);
          continue;
        }
        registeredDefs.add(targetIdx);
      } else {
        if (activeDropped || activeDefIdx === null) {
          bump("register:dropped-active");
          if (regName) droppedRegistered.add(regName);
          continue;
        }
        if (activeIsComponent) {
          bump("register:component-unsupported");
          if (regName) droppedRegistered.add(regName);
          continue;
        }
        registeredDefs.add(activeDefIdx);
      }
      kept.push({ kind: "register", text: stripped, registeredName: regName ?? undefined });
      continue;
    }

    if (head === "invoke" || head === "assert_return" || head === "assert_trap") {
      const unsup = detectUnsupportedFeature(tokens, activeIsComponent);
      if (unsup) {
        bump(unsup);
        continue;
      }

      const actionTokens = head === "invoke" ? tokens : getAssertActionTokens(tokens);
      if (!actionTokens) {
        bump(`${head}:malformed-action`);
        continue;
      }
      const target = getInvokeTarget(actionTokens);
      if (!target.ok) {
        bump(`${head}:${target.reason}`);
        continue;
      }

      // Check trap message string is present for assert_trap (wasm-krs script.rs requires msg string)
      if (head === "assert_trap") {
        const lastBeforeClose = tokens[tokens.length - 2];
        if (lastBeforeClose?.kind !== "string") {
          bump("assert_trap:missing-msg");
          continue;
        }
      }

      let targetDefIdx: number;
      if (target.moduleId) {
        if (droppedNamed.has(target.moduleId) || !keptNamed.has(target.moduleId)) {
          bump(`${head}:dropped-target`);
          continue;
        }
        const idx = namedToDefIdx.get(target.moduleId);
        if (idx === undefined) {
          bump(`${head}:dropped-target`);
          continue;
        }
        targetDefIdx = idx;
        assertedDefs.add(idx);
      } else {
        if (activeDropped || activeDefIdx === null) {
          bump(`${head}:dropped-active`);
          continue;
        }
        targetDefIdx = activeDefIdx;
        assertedDefs.add(activeDefIdx);
      }

      kept.push({ kind: "action", text: stripped, targetDefIdx });
      continue;
    }

    bump(`directive:${head}`);
  }

  const originalAssertions = kept.filter((i) => i.kind === "action").length;

  // Fairly cap assertions per emitted file using water-filling across defs,
  // always preserving a contiguous prefix of actions per module/component so
  // stateful test sequences remain valid.
  let cappedItems = kept;
  if (opts.maxAssertions > 0 && originalAssertions > opts.maxAssertions) {
    const countsByDef = new Map<number, number>();
    const defOrder: number[] = [];
    for (const item of kept) {
      if (item.kind === "action" && item.targetDefIdx !== undefined) {
        if (!countsByDef.has(item.targetDefIdx)) {
          defOrder.push(item.targetDefIdx);
          countsByDef.set(item.targetDefIdx, 0);
        }
        countsByDef.set(item.targetDefIdx, countsByDef.get(item.targetDefIdx)! + 1);
      }
    }

    const budgets = new Map<number, number>();
    if (defOrder.length >= opts.maxAssertions) {
      // More asserted defs than total budget: keep 1 action for the first maxAssertions defs
      for (let i = 0; i < opts.maxAssertions; i++) {
        budgets.set(defOrder[i]!, 1);
      }
    } else {
      // Water-filling: give smaller defs all their actions, split remainder among larger defs
      const sorted = [...countsByDef.entries()].sort((a, b) => a[1] - b[1]);
      let remainingBudget = opts.maxAssertions;
      for (let i = 0; i < sorted.length; i++) {
        const [defIdx, count] = sorted[i]!;
        const remainingDefs = sorted.length - i;
        const share = Math.floor(remainingBudget / remainingDefs);
        const alloc = Math.min(count, Math.max(1, share));
        budgets.set(defIdx, alloc);
        remainingBudget -= alloc;
      }
    }

    const usedByDef = new Map<number, number>();
    const survivingAssertedDefs = new Set<number>();
    cappedItems = [];
    for (const item of kept) {
      if (item.kind !== "action") {
        cappedItems.push(item);
        continue;
      }
      const defIdx = item.targetDefIdx!;
      const budget = budgets.get(defIdx) ?? 0;
      const used = usedByDef.get(defIdx) ?? 0;
      if (used < budget) {
        usedByDef.set(defIdx, used + 1);
        survivingAssertedDefs.add(defIdx);
        cappedItems.push(item);
      } else {
        bump("capped:max-assertions");
      }
    }
    assertedDefs.clear();
    for (const d of survivingAssertedDefs) assertedDefs.add(d);
  }

  // Prune unasserted & unregistered orphan modules/components unless --keep-unasserted
  const finalItems = opts.keepUnasserted
    ? cappedItems
    : cappedItems.filter((item) => {
        if (item.kind !== "def") return true;
        return assertedDefs.has(item.defIndex!) || registeredDefs.has(item.defIndex!);
      });

  const keptAssertions = finalItems.filter((i) => i.kind === "action").length;
  if (keptAssertions === 0) {
    return {
      sourceFile,
      emittedContent: null,
      keptForms: 0,
      keptAssertions: 0,
      originalAssertions,
      droppedReasons,
    };
  }

  const capNote =
    keptAssertions < originalAssertions
      ? `, capped from ${originalAssertions}`
      : "";
  const header =
    `;; Auto-imported from ${basename(sourceFile)} by import-upstream-wast.ts\n` +
    `;; Filtered to wasm-krs fragment (${finalItems.length} forms, ${keptAssertions} assertions/invokes${capNote}).\n\n`;
  const emittedContent = header + finalItems.map((i) => i.text).join("\n\n") + "\n";

  return {
    sourceFile,
    emittedContent,
    keptForms: finalItems.length,
    keptAssertions,
    originalAssertions,
    droppedReasons,
  };
}

function collectInputFiles(inputs: string[]): string[] {
  const out: string[] = [];
  const walk = (p: string) => {
    const abs = resolve(p);
    if (!existsSync(abs)) {
      throw new Error(`Input path does not exist: ${p}`);
    }
    const st = statSync(abs);
    if (st.isFile()) {
      if (abs.endsWith(".wast")) out.push(abs);
      return;
    }
    if (st.isDirectory()) {
      for (const entry of readdirSync(abs).sort()) {
        // Skip proposals/ subdirectories that are entirely out-of-scope
        if (
          entry === "simd" ||
          entry === "relaxed-simd" ||
          entry === "threads" ||
          entry === "thread-transparency" ||
          entry === "gc" ||
          entry === "memory64" ||
          entry === "multi-memory" ||
          entry === "exceptions" ||
          entry === "async"
        ) {
          continue;
        }
        walk(join(abs, entry));
      }
    }
  };
  for (const inp of inputs) walk(inp);
  return out;
}

function sanitizeOutputName(sourcePath: string, roots: string[], prefix: string): string {
  for (const r of roots) {
    const absRoot = resolve(r);
    if (sourcePath.startsWith(absRoot + "/")) {
      const rel = relative(absRoot, sourcePath).replace(/[/\\]/g, "__");
      return prefix + rel;
    }
  }
  return prefix + basename(sourcePath);
}

function printUsage(): void {
  console.log(`Usage: bun semantics/wasm-krs/scripts/import-upstream-wast.ts <source-dir-or-file...> [options]

Options:
  --out <dir>            Output directory (default: semantics/wasm-krs/kink/upstream)
  --prefix <str>         Filename prefix for emitted files (e.g. "core_" or "comp_")
  --verify-wasmtime      Verify each candidate file passes Wasmtime 51 before writing
  --run                  Immediately run triage-upstream.ts on emitted files
  --wasmtime-only        When used with --run, only run Wasmtime 51 (skip krs)
  --allow-spectest       Do not drop modules importing "spectest"
  --keep-unasserted      Keep modules with zero surviving assertions
  --max-assertions <n>   Cap assertions/invokes per emitted file (default: 60; 0 = unlimited)
  --limit <n>            Cap number of input .wast files scanned
  --dry-run              Do not write output files
  --json                 Print machine-readable JSON summary
  -h, --help             Show help`);
}

if (import.meta.main) {
  const argv = Bun.argv.slice(2);
  let outDir = DEFAULT_UPSTREAM_DIR;
  let prefix = "";
  let verifyWasmtime = false;
  let runTriage = false;
  let wasmtimeOnly = false;
  let allowSpectest = false;
  let keepUnasserted = false;
  let maxAssertions = 60;
  let limit: number | undefined;
  let dryRun = false;
  let jsonOut = false;
  const inputs: string[] = [];

  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i]!;
    if (arg === "-h" || arg === "--help") {
      printUsage();
      process.exit(0);
    } else if (arg === "--out") {
      outDir = resolve(argv[++i]!);
    } else if (arg === "--prefix") {
      prefix = argv[++i]!;
    } else if (arg === "--verify-wasmtime") {
      verifyWasmtime = true;
    } else if (arg === "--run") {
      runTriage = true;
    } else if (arg === "--wasmtime-only") {
      wasmtimeOnly = true;
    } else if (arg === "--allow-spectest") {
      allowSpectest = true;
    } else if (arg === "--keep-unasserted") {
      keepUnasserted = true;
    } else if (arg === "--max-assertions") {
      maxAssertions = Number.parseInt(argv[++i]!, 10);
    } else if (arg === "--limit") {
      limit = Number.parseInt(argv[++i]!, 10);
    } else if (arg === "--dry-run") {
      dryRun = true;
    } else if (arg === "--json") {
      jsonOut = true;
    } else if (arg.startsWith("-")) {
      console.error(`Unknown option: ${arg}`);
      process.exit(2);
    } else {
      inputs.push(arg);
    }
  }

  if (inputs.length === 0) {
    printUsage();
    process.exit(2);
  }

  let files = collectInputFiles(inputs);
  if (limit !== undefined && limit >= 0) {
    files = files.slice(0, limit);
  }

  if (!dryRun) {
    mkdirSync(outDir, { recursive: true });
  }

  let wtClient: WasmtimeServeClient | null = null;
  if (verifyWasmtime) {
    wtClient = await WasmtimeServeClient.start();
  }

  const emittedFiles: string[] = [];
  const summary = {
    scanned: files.length,
    emitted: 0,
    skippedEmpty: 0,
    rejectedByWasmtime: 0,
    totalAssertions: 0,
    dropReasons: {} as Record<string, number>,
    wasmtimeRejects: [] as { file: string; reason: string }[],
    files: [] as { source: string; out: string; forms: number; assertions: number }[],
  };

  try {
    for (const file of files) {
      const source = await Bun.file(file).text();
      const res = filterWastDocument(file, source, { allowSpectest, keepUnasserted, maxAssertions });
      for (const [k, v] of Object.entries(res.droppedReasons)) {
        summary.dropReasons[k] = (summary.dropReasons[k] ?? 0) + v;
      }

      if (!res.emittedContent) {
        summary.skippedEmpty++;
        continue;
      }

      if (wtClient) {
        const outcome = await wtClient.runSource(res.emittedContent);
        if (outcome.kind !== "final") {
          summary.rejectedByWasmtime++;
          summary.wasmtimeRejects.push({
            file: basename(file),
            reason: `${outcome.kind}: ${outcome.message.slice(0, 200)}`,
          });
          continue;
        }
      }

      const outName = sanitizeOutputName(file, inputs, prefix);
      const outPath = join(outDir, outName);
      if (!dryRun) {
        writeFileSync(outPath, res.emittedContent, "utf8");
      }
      emittedFiles.push(outPath);
      summary.emitted++;
      summary.totalAssertions += res.keptAssertions;
      summary.files.push({
        source: file,
        out: relative(REPO_ROOT, outPath),
        forms: res.keptForms,
        assertions: res.keptAssertions,
      });
    }
  } finally {
    if (wtClient) await wtClient.close();
  }

  let triageReport = null;
  if (runTriage && !dryRun && emittedFiles.length > 0) {
    triageReport = await triageFiles({
      files: emittedFiles,
      wasmtimeOnly,
    });
  }

  if (jsonOut) {
    console.log(JSON.stringify({ import: summary, triage: triageReport }, null, 2));
  } else {
    console.log(
      `Scanned ${summary.scanned} file(s): emitted ${summary.emitted} (${summary.totalAssertions} assertions), skipped ${summary.skippedEmpty} empty, rejected ${summary.rejectedByWasmtime} by Wasmtime.`,
    );
    if (Object.keys(summary.dropReasons).length > 0) {
      console.log("Top drop reasons:");
      for (const [k, v] of Object.entries(summary.dropReasons)
        .sort((a, b) => b[1] - a[1])
        .slice(0, 15)) {
        console.log(`  ${k.padEnd(32)} ${v}`);
      }
    }
    if (summary.wasmtimeRejects.length > 0) {
      console.log("Rejected by Wasmtime:");
      for (const r of summary.wasmtimeRejects.slice(0, 15)) {
        console.log(`  ${r.file}: ${r.reason}`);
      }
    }
    if (triageReport) {
      console.log(`\nTriage (${triageReport.total} emitted file(s)):`);
      for (const [b, c] of Object.entries(triageReport.counts).sort()) {
        console.log(`  ${b.padEnd(28)} ${c}`);
      }
    }
  }
}
