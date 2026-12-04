contract;

import Kept from "./values.star";
import { Shade as Kept, later } from "./shade.star";

script fn run(value: Kept) -> i64 { Kept::ping(); later(); missing() }
