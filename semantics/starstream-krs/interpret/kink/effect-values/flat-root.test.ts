import { expect, test } from "bun:test";
import { flatRoot, flatten } from "./flat-root";

test("wide effect roots include the high limb of an otherwise unused argument", () => {
  const original = [4294967298, 7, 9].map((value) => flatten("U64", value));
  const altered = [4294967298, 7, 4294967305].map((value) => flatten("U64", value));

  // Native trace roots from the exact wide source and from changing only c's high limb.
  expect(flatRoot(original)).toEqual({
    $hex: "5b5b353706b11d833ee2508e6bf57ac81ecf855ad6ae569ea6b7d9ac9d5a4108",
  });
  expect(flatRoot(altered)).toEqual({
    $hex: "f7d052ee3d995b0c5fc13257abdc1d0522fb271fa1e403b0a71a4ccdcbf44295",
  });
  expect(flatRoot(original)).not.toEqual(flatRoot(altered));
});
