import { deepStrictEqual, strictEqual } from "node:assert";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { checkedFile, fixture, moduleId } from "../prepare";

const nativePin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const sourceHash = "5dea3d180de472cf601a3404580c4fd0d9593045b6210239aad7b39f473d5c4c";
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; module_id: string; checked: unknown };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.module_id, moduleId);
const bytes = Buffer.from(inputs.source.$hex, "hex");
deepStrictEqual(bytes, Buffer.from(await Bun.file(fixture).arrayBuffer()));
strictEqual(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), sourceHash);
deepStrictEqual(inputs.checked, await Bun.file(checkedFile).json());

const probe = Bun.env.STARSTREAM_NATIVE_EXPORT_COLLISION_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-export-collision-probe");
const result = Bun.spawnSync([probe, fixture]);
if (!result.success) throw new Error(result.stderr.toString());
const answer = JSON.parse(result.stdout.toString()) as {
  source: string;
  core_exports: { index: number; name: string }[];
  component_error?: string;
  has_source?: boolean;
  label_count?: number;
};
strictEqual(answer.source, "accepted");
strictEqual(answer.has_source, false);
strictEqual(answer.label_count, 0);
const conflict = answer.component_error?.match(/export name `([^`]+)` conflicts with previous name `([^`]+)`/);
if (!conflict || conflict[1] !== conflict[2]) throw new Error("Missing pinned duplicate component export rejection");
const spelling = conflict[1];
const matching = answer.core_exports.filter(({ name }) => name === spelling);
strictEqual(matching.length, 2);
strictEqual(new Set(matching.map(({ index }) => index)).size, 2);

if (Bun.argv[2] === "--evidence") {
  console.log(JSON.stringify({ native_revision: nativePin, source_sha256: sourceHash, ...answer }));
} else if (Bun.argv[2] === "--snapshot") {
  console.log(JSON.stringify({
    end: "rejected",
    message: `${answer.component_error} (source labels: ${answer.label_count})`,
    readings: [],
  }));
} else {
  console.log(JSON.stringify({
    end: "final",
    cells: { outcome: "rejected", collision_spellings: [spelling] },
    readings: [],
  }));
}
