import { join } from "node:path";

export const handoffs = join(import.meta.dir, "../../../integration/kink/handoffs");
export const workspace = join(handoffs, "fixtures");
