import { deepStrictEqual } from "node:assert";
import { runWarningObservation } from "../../../disclosure-warnings/observe";

const constructor = "Counter::constructor:new";
const warningOwners = new Map<string, string[]>([
  ["public-product.star", [constructor, constructor]],
  ["disclosed-product-source.star", [constructor]],
  ["mutable-public-product.star", [constructor]],
  ["mutable-private-write.star", [constructor]],
  ["nested-public-product.star", [constructor]],
  ["public-shadow.star", [constructor]],
  ["public-scalar-operators.star", ["Inspect::public:update"]],
  ["disclosed-scalar-operand.star", ["Inspect::constructor:make"]],
]);

await runWarningObservation(Bun.argv[2] === "native", (entry, _facet, warnings) => {
  deepStrictEqual(warnings, (warningOwners.get(entry) ?? []).map(body => ({ module: entry, body })));
});
