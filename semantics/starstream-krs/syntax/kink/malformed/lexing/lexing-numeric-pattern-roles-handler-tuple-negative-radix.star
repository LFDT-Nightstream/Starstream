abi Effects { effect Ask(value: (u8, u8)); }
fn inspect() { try { raise Ask((10, 1)); } with Ask((-0x000a, 0b0001)) {} }