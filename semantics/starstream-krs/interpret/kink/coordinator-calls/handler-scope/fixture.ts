import { join, resolve } from "node:path";
export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../../..");
export const repository = resolve(packageDirectory, "../..");
export const entry = "effect_main.star";
export const action = { CallExport: { name: "effect_main", arguments: [] } };
export const definitions = await import(join(packageDirectory, "interpret/kink/coordinator-calls/fixtures.ts"));
export const sources: Map<string, Buffer> = definitions.readFixtures();
export const digest: string = definitions.fixtureDigest(sources);
