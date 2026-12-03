for (const id of ["assignment-unknown-name", "handler-outer-read"]) {
  const current = Bun.file(new URL(`fixtures/${id}.star`, import.meta.url));
  const original = Bun.file(new URL(`../../../../diagnostics-kink/cases/codegen/${id}.star`, import.meta.url));
  if (!Buffer.from(await current.arrayBuffer()).equals(Buffer.from(await original.arrayBuffer()))) {
    throw new Error(`Fixture differs from the checked-in code-generation case ${id}`);
  }
}
