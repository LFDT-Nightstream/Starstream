export async function sourceBundle() {
  const main = await Bun.file(new URL("../fixtures/aliased.star", import.meta.url)).text();
  const helper = await Bun.file(new URL("../fixtures/a.star", import.meta.url)).text();
  return { entry: "main.star", files: [["main.star", main], ["a.star", helper]] as const };
}
