export type Quantity = number | { $int: string };
export type Bytes = { $hex: string };
export type Account = { Balance: { nonce: Quantity; balance: Quantity } };
export type Accounts = [Bytes, Account][];

export type WireQuantity = Quantity | string;
export type AccountWire = [Bytes, { Balance: { nonce: WireQuantity; balance: WireQuantity } }][] | Record<string, never>;

export function exactQuantity(value: WireQuantity): Quantity {
  if (typeof value !== "string") return value;
  const integer = BigInt(value);
  return integer <= BigInt(Number.MAX_SAFE_INTEGER) ? Number(integer) : { $int: value };
}

export function accountsFromWire(state: AccountWire): Accounts {
  if (!Array.isArray(state)) {
    if (Object.keys(state).length !== 0) throw new Error("Expected a typed account map");
    return [];
  }
  return state.map(([key, { Balance }]) => [key, {
    Balance: { nonce: exactQuantity(Balance.nonce), balance: exactQuantity(Balance.balance) },
  }]);
}

export const fixtureAdmin = { $hex: "2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12" };

export function publicationInputs(accounts: Accounts, publisher: Bytes) {
  return { PUBLISHER: publisher, ACCOUNTS: { $map: accounts } };
}

export function submissionAccounts(accounts: Accounts) {
  return { ACCOUNT_NONCES: { $map: accounts.map(([key, { Balance }]) => [key, Balance.nonce]) } };
}
