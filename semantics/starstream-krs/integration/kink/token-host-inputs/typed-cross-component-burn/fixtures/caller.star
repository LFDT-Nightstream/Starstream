contract;

import { MyToken } from "./token.star";

script fn burn_loaded(token: MyToken) -> u64 {
    token.my_burn()
}
