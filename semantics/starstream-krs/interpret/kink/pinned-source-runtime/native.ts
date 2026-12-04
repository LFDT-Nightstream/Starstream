import { runPinned } from "../graph/native";

process.exitCode = await runPinned("--source-run", "STARSTREAM_PINNED_SOURCE_RUNTIME_ORACLE");
