import { original } from "../../../../typecheck/kink/name-resolution/utxo-erasure/source";

const upstreamName = "utxo_upcast_to_root_utxo";
export const originalEntry = `${upstreamName}.star`;
export const wrapperEntry = "upcast-guest-control.star";
export const wrapperLabel = "erasure-control";

export async function originalSource(): Promise<string> {
  return (await original(upstreamName)).source;
}

export async function wrappedSource(): Promise<string> {
  const source = await originalSource();
  return source + `\ntest "${wrapperLabel}" { upcasts(); }\n`;
}
