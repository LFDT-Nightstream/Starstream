import { expect, test } from "bun:test";
import { classify, parseRunnerJson, stringifyKrsCell, triageFiles } from "./triage-upstream";

const cell = (text: string) => stringifyKrsCell(parseRunnerJson(text))!;
const wt = { kind: "final", results: cell("[9007199254740993]"), elapsedMs: 0 } as const;
const krs = { kind: "finished", results: cell("[9007199254740992]"), status: null, elapsedMs: 0 } as const;

test("adjacent wide integers differ across runner protocols", () => {
  expect(classify("a", wt, krs).bucket).toBe("disagree-results");
  for (const text of ['["9007199254740993"]', '[{"$int":"9007199254740993"}]']) {
    expect(classify("a", wt, { ...krs, results: cell(text) }).bucket).toBe("agree-final");
  }
});

test("a missing observation or unavailable runner cannot establish agreement", async () => {
  expect(classify("a", wt, { ...krs, results: null }).bucket).toBe("krs-error");
  expect(classify("a", wt, { kind: "unavailable", reason: "missing" }).bucket).toBe("krs-error");
  expect(classify("a", wt, { kind: "timeout", elapsedMs: 1 }).bucket).toBe("krs-timeout");
  const report = await triageFiles({ files: [import.meta.path], krsOnly: true, krsBin: "/nonexistent/krs" });
  expect(report.disagreements).toHaveLength(1);
});
