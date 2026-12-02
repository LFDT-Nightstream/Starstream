export const entry = "main.star";
export const fixtureRoot = new URL("../fixtures/", import.meta.url);
const names = [entry, "north.star", "south.star"];

export async function sourceBundle() {
  const files = await Promise.all(names.map(async (name) =>
    [name, await Bun.file(new URL(name, fixtureRoot)).text()] as const));
  return { entry, files };
}
