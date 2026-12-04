export type Range = [number, number];
export type Spelling = { spelling: string; range: Range };
export type Owner = Spelling & { kind: string };
export type Origin = Spelling & { owner: Owner };
export type TypeOrigins = { identifiers: Origin[]; tuples: Origin[] };

export function inSourceOrder(items: Origin[]) {
  return items.sort((a, b) => a.range[0] - b.range[0] || a.range[1] - b.range[1]);
}
