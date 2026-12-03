export const cases = [
  { id: "option-some", entry: "option.star", arguments: [], result: 7 },
  { id: "user-enum-full", entry: "user-enum.star", arguments: [0], result: 42 },
  { id: "user-enum-cleared", entry: "user-enum.star", arguments: [1], result: 0 },
] as const;

export const target = "read";
