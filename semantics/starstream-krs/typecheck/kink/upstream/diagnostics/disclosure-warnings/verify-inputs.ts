const originalCorpus = Bun.TOML.parse(await Bun.file(new URL("../../FLOW.toml", import.meta.url)).text()) as {
  program: { id: string; text: string }[];
};
for (const selector of [
  "warning_and_error_are_both_returned",
  "disclose_public_value_warns",
  "nested_storage_disclose_warns_once",
]) {
  const id = `typecheck::tests::${selector}`;
  const exact = originalCorpus.program.find((program) => program.id === id)?.text;
  const source = await Bun.file(new URL(`fixtures/${selector}.star`, import.meta.url)).text();
  if (exact !== source) throw new Error(`Disclosure-warning fixture differs from ${id}`);
}
