export type Range = [number, number];
export type Identifier = { spelling: string; range: Range };
export type Role = "match-arm" | "let-binding";
export type Form = "tuple-constructor" | "record-constructor" | "qualified-name";
export type PatternOrigin = { owner: Identifier; role: Role; form: Form; parts: Identifier[] };

export function sourceOrder(origins: PatternOrigin[]) {
  return origins.sort((left, right) => left.parts[0]!.range[0] - right.parts[0]!.range[0]);
}
