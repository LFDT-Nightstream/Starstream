import assert from "node:assert/strict";
import { withWorkspaceFixture } from "../../workspace-fixture";
import { nativeSnapshotSource } from "../native-source-fixture";

type Span = [number, number];
type Leaf = {
  kind: "name" | "integer" | "boolean";
  value: string | boolean;
  range: Span;
  path?: number[];
};
type MemberOwner =
  | { kind: "test"; ordinal: number; description: string | null }
  | { kind: "utxo-constructor" | "utxo-private-method" | "utxo-public-method" | "utxo-abi-method";
      utxo: string; utxoOrdinal: number; memberOrdinal: number; name: string; abi?: string; methodOrdinal?: number }
  | { kind: "token-mint" | "token-burn" | "token-private-method" | "token-abi-method";
      token: string; tokenOrdinal: number; memberOrdinal: number; name: string; abi?: string; methodOrdinal?: number };
type Callable = { owner: string | MemberOwner; leaves: Leaf[] };
type NativeReport = { source: string; declarations: Callable[] };

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; needs_sha256lib?: boolean };
};
assert.equal(request.protocol, "kink-implementation/6");
const { source, needs_sha256lib = false } = request.inputs;
const bytes = Buffer.from(source.$hex, "hex");
const native = Bun.argv.includes("--native");
const members = Bun.argv.includes("--members");
const combined = Bun.argv.includes("--top-level-and-members");
const tokens = Bun.argv.includes("--token-bodies");
let callables: Callable[];

if (native) {
  const oracle = Bun.env.STARSTREAM_NATIVE_EXPRESSION_LOCATIONS;
  assert.ok(oracle, "Set STARSTREAM_NATIVE_EXPRESSION_LOCATIONS to the pinned native AST observer");
  const digest = combined ? "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468" : undefined;
  const fixture = await nativeSnapshotSource(source, needs_sha256lib, digest);
  callables = await withWorkspaceFixture(fixture, (_root, entry) => {
    const scope = tokens ? ["--token-bodies"] : combined ? ["--top-level-and-members"] : members ? ["--members"] : [];
    const result = Bun.spawnSync([oracle, ...scope, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return (JSON.parse(result.stdout.toString()) as NativeReport).declarations;
  });
} else {
  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  const mode = tokens ? "--token-expression-leaves" : combined ? "--top-level-and-member-expression-leaves"
    : members ? "--member-expression-leaves" : "--expression-leaves";
  const result = Bun.spawnSync([bridge, ir, "input.star", mode], { stdin: bytes });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  callables = JSON.parse(result.stdout.toString()) as Callable[];
}

const decoder = new TextDecoder("utf-8", { fatal: true });
if (combined) callables = callables.filter(({ leaves }) => leaves.length !== 0);
else assert.ok(callables.some(callable => callable.leaves.length), "Expected expression leaves");
const identities = new Set<string>();
const projected = callables.map(({ owner, leaves }) => {
  const paths = new Set<string>();
  if (typeof owner === "object") {
    assert.ok(members || combined || tokens);
    const identity = JSON.stringify(Object.entries(owner).sort(([left], [right]) => left.localeCompare(right)));
    assert.ok(!identities.has(identity), `Repeated owner identity ${identity}`);
    identities.add(identity);
    owner = Object.fromEntries(JSON.parse(identity)) as MemberOwner;
  } else if (!combined) {
    assert.ok(!members && !tokens);
    assert.ok(leaves.length, `Expected expression leaves for ${owner}`);
  }
  return { owner, leaves: leaves.map(({ kind, value, range, path }) => {
    if (!native) {
      assert.ok(path && path.every(index => Number.isSafeInteger(index) && index >= 0));
      const key = path.join(".");
      assert.ok(!paths.has(key), `Repeated occurrence ${key} in ${owner}`);
      paths.add(key);
    }
    const [start, end] = range;
    assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end));
    assert.ok(start >= 0 && start < end && end <= bytes.length);
    const spelling = String(value);
    assert.equal(decoder.decode(bytes.subarray(start, end)), spelling);
    return { kind, spelling, range };
  }) };
});
const cell = members || combined || tokens ? "diagnostic" : "ast";
console.log(JSON.stringify({ end: "final", cells: { [cell]: JSON.stringify(projected) }, readings: [] }));
