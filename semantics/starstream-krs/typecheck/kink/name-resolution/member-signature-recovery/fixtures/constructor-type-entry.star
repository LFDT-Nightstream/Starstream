contract;
import { Counter as Handle, before, after } from "./helper.star";
fn identity(value: Handle) -> Handle { value }
script fn run() -> i64 { before() + after() + unresolved }
