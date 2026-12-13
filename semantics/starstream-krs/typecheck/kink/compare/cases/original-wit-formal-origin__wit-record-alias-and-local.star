import { PublicKey as LedgerKey } from starstream:std/ledger;

struct InternalKey {
    dummy: u64,
}

script fn pair(host: LedgerKey, local: InternalKey) { }
