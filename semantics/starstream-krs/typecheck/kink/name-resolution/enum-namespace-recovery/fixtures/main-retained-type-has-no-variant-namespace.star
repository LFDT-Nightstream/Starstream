contract;

import { Shade as Kept, later } from "./shade.star";

script fn run() -> i64 { let value = Kept::Light; later() }
