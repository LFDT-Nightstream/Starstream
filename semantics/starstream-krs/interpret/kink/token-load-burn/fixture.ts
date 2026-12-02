import { entry } from "../token-host-mint/fixture";

export { entry, pinnedSource } from "../token-host-mint/fixture";
export const token = { Declared: { module: entry, kind: "Token", name: "MyToken" } };
export const burn = { Declared: { module: entry, kind: "TokenBurn", name: "MyToken::my_burn" } };
export const event = { AbiEvent: { module: entry, abi: "MyTokenEvents", name: "Test" } };
export const id = 12;
export const amount = 42;
