import { mkdir } from "node:fs/promises";
import { basename, dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { packageDirectory } from "../../krs-run";
import { loadModuleGraph } from "../../syntax/module-graph";
import { checkedProgram, elaborateGraph } from "../../typecheck/run";
import { cardanoFixture, executionFixtures, moduleFixture, resourceFixtures, upstreamBlockheightFixture } from "./fixtures";

type Fixture = {
  fixture: string;
  actions: unknown;
  replies?: unknown;
  witBindings?: unknown;
  outcome: string;
  observations: readonly string[];
};

async function writeCase(casesDirectory: string, fixture: Fixture, pgm: unknown, bytes: Buffer) {
  const { actions, outcome, observations, replies } = fixture;
  const name = basename(fixture.fixture, ".star");
  const readings = observations.length
    ? observations.map((reading) => `  ListItem(${JSON.stringify(reading)})`).join("\n")
    : "  .List";
  const pattern = `[[pattern]]
id = ${JSON.stringify(name)}
programs = [${JSON.stringify(`generated/cases/${name}.toml`)}]
pattern = '''
<outcome> ${JSON.stringify(outcome)} </outcome>
<observations>
${readings}
</observations>
'''
`;
  const typedFile = `${name}.typed.json`;
  const actionsFile = `${name}.actions.json`;
  const repliesFile = `${name}.replies.json`;
  if (replies !== undefined) {
    await Bun.write(join(casesDirectory, repliesFile), JSON.stringify(replies, null, 2) + "\n");
  }
  const hostInput = replies === undefined ? "" : `HOST_REPLIES = { "$data-file" = ${JSON.stringify(repliesFile)} }\n`;
  await Promise.all([
    Bun.write(join(casesDirectory, typedFile), JSON.stringify(pgm, null, 2) + "\n"),
    Bun.write(join(casesDirectory, actionsFile), JSON.stringify(actions, null, 2) + "\n"),
    Bun.write(join(casesDirectory, `${name}.toml`), `[inputs]
PGM = { "$data-file" = ${JSON.stringify(typedFile)} }
ACTIONS = { "$data-file" = ${JSON.stringify(actionsFile)} }
SOURCE = { "$hex" = ${JSON.stringify(bytes.toString("hex"))} }
${hostInput}
[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "observations"]

[expect.cells]
outcome = ${JSON.stringify(outcome)}
observations = ${JSON.stringify(observations)}
`),
  ]);
  return pattern;
}

const directory = fileURLToPath(new URL("./generated/", import.meta.url));
const cases = join(directory, "cases");
await mkdir(cases, { recursive: true });
const comparable: Fixture[] = [
  ...executionFixtures.filter((fixture) => !fixture.nativeDefect), ...resourceFixtures,
  cardanoFixture, upstreamBlockheightFixture,
];
const patterns = [];
for (const fixture of comparable) {
  const source = join(packageDirectory, fixture.fixture);
  patterns.push(await writeCase(cases, fixture, checkedProgram(source, fixture.witBindings),
    Buffer.from(await Bun.file(source).arrayBuffer())));
}
await Bun.write(join(directory, "EXPECTATIONS.toml"), patterns.join("\n"));

const graphDirectory = fileURLToPath(new URL("./graph/generated/", import.meta.url));
const graphCases = join(graphDirectory, "cases");
await mkdir(graphCases, { recursive: true });
const graphEntry = join(packageDirectory, moduleFixture.fixture);
const graph = loadModuleGraph(graphEntry);
const bundle = {
  entry: graph.Modules.entries[0],
  files: await Promise.all(graph.Modules.modules.map(async ({ Module: { id } }) =>
    [id, await Bun.file(join(dirname(graphEntry), id)).text()])),
};
const graphPattern = await writeCase(graphCases, moduleFixture, elaborateGraph(graph),
  Buffer.from(JSON.stringify(bundle)));
await Bun.write(join(graphDirectory, "EXPECTATIONS.toml"), graphPattern);
