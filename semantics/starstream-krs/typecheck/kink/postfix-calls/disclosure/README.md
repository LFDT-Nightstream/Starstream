# Checked postfix selection on disclosure

An explicit disclosure preserves the receiver's type.
The checker resolves record fields, nested projections and a public UTXO method after `disclose(...)`.
The two refused inputs exercise a field missing from a record and a field selection on an integer.
The [source comparison](../../../../syntax/kink/postfix-calls/disclosure/README.md) also checks suffix association for computed callees at the parser boundary.
