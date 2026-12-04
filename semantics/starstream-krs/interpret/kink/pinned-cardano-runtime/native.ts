import { runPinned } from "../graph/native";

process.exitCode = await runPinned("--cardano-run", "STARSTREAM_PINNED_CARDANO_RUNTIME_ORACLE");
