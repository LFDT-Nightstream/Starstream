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
    return { "$data-file": writeFragment(JSON.stringify(value, encode)) };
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

  function encode(key: string, value: unknown): unknown {
    if (typeof value !== "object" || value === null) return value;
    if ("At" in value && typeof value.At === "object" && value.At !== null &&
      "module" in value.At && "start" in value.At && "end" in value.At) {
      const { At: origin } = value;
      const range = [origin.module, origin.start, origin.end];
      // A singleton call argument can be decoded through either source sort at this position.
      // Preserve the parser's constructor identity when passing the annotation back to KRS.
      if ("expression" in origin) {
        return { $ctor: { "starstream_syntax::origin::LocatedSourceExpression::At": [origin.expression, ...range] } };
      }
      if ("name" in origin) {
        return { $ctor: { "starstream_syntax::origin::LocatedSourceIdentifier::At": [origin.name, ...range] } };
      }
    }
    if (key !== "Match" || !("arms" in value) || !("value" in value)) {
      return value;
    }
    const arms = splitArms(value.arms);
    return arms === value.arms ? value : { ...value, arms: include(arms) };
  }

  return JSON.stringify(input, encode);
}
