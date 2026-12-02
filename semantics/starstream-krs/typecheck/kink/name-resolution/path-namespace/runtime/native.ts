import { observeNativeExport } from "../../runtime/native";
import { sourceBundle } from "./source";

await observeNativeExport(await sourceBundle());
