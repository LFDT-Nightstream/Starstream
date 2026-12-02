import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { readFixtures } from "./fixtures";

const directory = join(import.meta.dir, "fixtures");
const generated = join(import.meta.dir, "generated");
await Promise.all([mkdir(directory, { recursive: true }), mkdir(generated, { recursive: true })]);
const sources = readFixtures();
await Promise.all([...sources].map(([file, bytes]) => Bun.write(join(directory, file), bytes)));
