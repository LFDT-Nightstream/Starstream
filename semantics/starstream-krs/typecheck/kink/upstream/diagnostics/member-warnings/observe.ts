import { runWarningObservation } from "../disclosure-warnings/observe";

const owners = new Map<string, string[]>([
  ["utxo-members.star", [
    "utxo-members.star:Counter::public:get",
    "utxo-members.star:Counter::private[2]:read",
    "utxo-members.star:Counter::abi:Inspectable::inspect",
    "utxo-members.star:Counter::abi:Inspectable::repeat",
  ]],
  ["utxo-method-refusal.star", ["utxo-method-refusal.star:Counter::public:get"]],
  ["token-members.star", [
    "token-members.star:Coin::Mint:new",
    "token-members.star:Coin::Burn:destroy",
    "token-members.star:Coin::Helper:helper",
    "token-members.star:Coin::Attach:attach",
    "token-members.star:Coin::Detach:detach",
  ]],
  ["token-callback-refusal.star", [
    "token-callback-refusal.star:Coin::Mint:new",
    "token-callback-refusal.star:Coin::Attach:attach",
  ]],
  ["test-ownership.star", [
    "test-ownership.star:test[1]:repeated",
    "test-ownership.star:test[2]:<anonymous>",
    "test-ownership.star:test[3]:repeated",
    "test-ownership.star:test[4]:<anonymous>",
  ]],
  ["test-refusal-and-recovery.star", [
    "test-refusal-and-recovery.star:test[0]:first",
    "test-refusal-and-recovery.star:test[1]:<anonymous>",
  ]],
  ["test-modules.star", ["dep.star:test[1]:repeat", "test-modules.star:test[1]:repeat"]],
]);

await runWarningObservation(Bun.argv[2] === "--native", (entry, facet, reports) => {
  const expected = owners.get(entry);
  const actual = reports.map(({ module, body }) => `${module}:${body}`);
  if (!expected || JSON.stringify(actual) !== JSON.stringify(expected)) {
    throw new Error(`Unexpected warning owners in ${facet} for ${entry}: ${JSON.stringify(actual)}`);
  }
});
