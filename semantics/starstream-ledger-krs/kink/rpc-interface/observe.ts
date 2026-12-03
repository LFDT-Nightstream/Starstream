import assert from "node:assert/strict";
import { isDeepStrictEqual } from "node:util";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { componentMethods, derivedInterface, unsupportedParameter, type Instances, type PolicyResult } from "./component-methods";
import { checkedMethods, generated, selectors, sha256, target, type Capture, type NativeObservation } from "./native-fixtures";

type Selector = typeof selectors[number];

async function artifacts(selector: Selector) {
  const stem = join(generated, selector);
  const capture = Bun.file(`${stem}.native.json`);
  assert.ok(await capture.exists(), "Run kink/rpc-interface/build-native.ts with the prepared target archive first");
  const [raw, source, component] = await Promise.all([
    capture.json() as Promise<Capture>,
    Bun.file(join(checkedMethods, `${selector}.star`)).bytes(),
    Bun.file(`${stem}.component.wasm`).bytes(),
  ]);
  assert.equal(raw.selector, selector);
  assert.equal(raw.target, target);
  assert.equal(sha256(source), raw.source_sha256);
  assert.equal(sha256(component), raw.component_sha256);
  return { raw, component, componentPath: `${stem}.component.wasm` };
}

if (Bun.argv.includes("--generate")) {
  for (const selector of selectors) {
    const { component } = await artifacts(selector);
    const cases = join(import.meta.dir, "cases");
    await Bun.write(join(cases, `${selector}.json`), JSON.stringify(componentMethods(component), null, 2) + "\n");
    const program = `[inputs]
PGM = "Interfaces"
INSTANCES = { "$data-file" = "${selector}.json" }

[provenance]
found_by = "pinned compiler component decoding"
reason = "Exact ${selector} guest source at ${target}"
`;
    await Bun.write(join(cases, `${selector}.toml`), program);
  }
} else {
  const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as { protocol: string; inputs: { instances: Instances } };
  assert.equal(protocol, "kink-implementation/6");
  const candidate = await Promise.all(selectors.map(artifacts));
  const found = candidate.find(({ component }) =>
    isDeepStrictEqual(componentMethods(component), inputs.instances));
  assert.ok(found, "The given inventory must equal an independently decoded component input");

  const directory = await mkdtemp(join(tmpdir(), "starstream-ledger-rpc-policy."));
  let policy: PolicyResult;
  try {
    const encoded = join(directory, "rpc.wasm");
    const native = Bun.spawnSync([join(generated, "observe-policy"), found.componentPath, encoded]);
    assert.equal(native.exitCode, 0, native.stderr.toString());
    const observed = JSON.parse(native.stdout.toString()) as NativeObservation;
    assert.equal(observed.outcome, found.raw.outcome);
    if (observed.outcome === "derived" && found.raw.outcome === "derived") {
      assert.equal(observed.wit, found.raw.wit);
      const bytes = await Bun.file(encoded).bytes();
      assert.equal(bytes.length, found.raw.encoded_length);
      policy = derivedInterface(observed.instance, bytes);
    } else {
      assert.ok(observed.outcome === "rejected" && found.raw.outcome === "rejected");
      assert.equal(observed.native_error, found.raw.native_error);
      policy = unsupportedParameter(observed.native_error);
    }
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
  console.log(JSON.stringify({ end: "final", cells: { rpc: policy }, readings: [] }));
}
