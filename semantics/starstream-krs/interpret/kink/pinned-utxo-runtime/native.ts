import { runPinned } from "../graph/native";

process.exitCode = await runPinned("--source-run", "STARSTREAM_PINNED_UTXO_RUNTIME_ORACLE");
