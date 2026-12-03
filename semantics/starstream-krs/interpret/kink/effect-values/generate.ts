import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { readFixtures } from "./fixtures";

const cases = join(import.meta.dir, "cases");
await mkdir(cases, { recursive: true });
await Promise.all(readFixtures().map(({ id, source }) => Bun.write(join(cases, `${id}.star`), source)));
