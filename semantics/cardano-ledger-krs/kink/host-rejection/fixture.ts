import { join } from "node:path";

export const source = join(import.meta.dir, "../context.star");
export const artifact = join(import.meta.dir, "generated/context.typed.json");

const context = { CallExport: { name: "context", arguments: [] } };
const height = { CallExport: { name: "height_value", arguments: [] } };
const heightReply = { Result: { id: 0, value: 17 } };

function exhausted(operation: string) {
  const message = `no fixture response for ${operation}`;
  return { Failed: { id: 1, reason: message } };
}

export const cases = {
  "current-slot-rejected": {
    invocations: [context],
    replies: [heightReply, exhausted("current-slot")],
    reason: "The ordered context fixture supplies the block height and rejects the subsequent slot read.",
  },
  "later-height-rejected": {
    invocations: [height, context],
    replies: [heightReply, exhausted("block-height")],
    reason: "A later invocation encounters an exhausted response queue on its first host request.",
  },
  "slot-reply-wrong-type": {
    invocations: [context],
    replies: [heightReply, { Result: { id: 1, value: true } }],
    reason: "The embedding answers an i64 slot request with a boolean after correctly answering the height request.",
  },
};
