
import { blockHeight } from starstream:std/cardano;
script fn height() -> i64 { runtime blockHeight(1) }
