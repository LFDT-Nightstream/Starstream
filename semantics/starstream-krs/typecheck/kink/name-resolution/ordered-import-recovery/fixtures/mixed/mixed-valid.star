import { PublicKey as Key } from starstream:std/ledger;
import { Point } from "./provider.star";
struct Pair { key: Key, point: Point }
