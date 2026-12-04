// k-rust reads each nested $data-file document at the current typed input position.
// Split the recursive MatchArms spine without entering tagged value metadata.
const armsPerDocument = 36;

type ArmLink = { arm: unknown; rest: unknown };

function nextArm(value: unknown): ArmLink | undefined {
  if (typeof value !== "object" || value === null || !("More" in value)) return undefined;
  const link = value.More;
  if (typeof link !== "object" || link === null || !("arm" in link) || !("rest" in link)) return undefined;
  return link;
}

export function stringifyGraphInput(input: unknown, writeFragment: (document: string) => string): string {
  function include(value: unknown) {
    return { "$data-file": writeFragment(JSON.stringify(value, matchArms)) };
  }

  function splitArms(arms: unknown): unknown {
    const prefix: ArmLink[] = [];
    let tail = arms;
    while (prefix.length < armsPerDocument) {
      const link = nextArm(tail);
      if (!link) return arms;
      prefix.push(link);
      tail = link.rest;
    }
    if (!nextArm(tail)) return arms;

    let rest: unknown = include(splitArms(tail));
    for (const link of prefix.reverse()) {
      rest = { More: { arm: link.arm, rest } };
    }
    return rest;
  }

  function matchArms(key: string, value: unknown): unknown {
    if (key !== "Match" || typeof value !== "object" || value === null || !("arms" in value) || !("value" in value)) {
      return value;
    }
    const arms = splitArms(value.arms);
    return arms === value.arms ? value : { ...value, arms: include(arms) };
  }

  return JSON.stringify(input, matchArms);
}
