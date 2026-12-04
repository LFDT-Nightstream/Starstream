contract;

import { Shade as Kept, later } from "./shade.star";
import Kept from "./values.star";

script fn run(value: Kept) -> i64 { Kept::ping(); later(); missing() }
