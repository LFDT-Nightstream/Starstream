# Tuple constructors inside a projected record field

The outer `Wrap` arm matches a `Holder` record. Its `tag` field selects `Payload::Pair`, whose tuple contains an `Option` tag test and a Boolean test.
The checked arm retains both the tuple's runtime projection and its child patterns for coverage.
Removing the default arm reports E0027. Repeating the specific row reports E0028, and adding an extra nested `Some` argument reports E0024.

The paired guest runs the exact same shape in the source interpreter and frozen Wasmtime. It emits `41` on success, then `-1` for a Boolean miss and `-1` for a tag miss. [Guest corpus](../../../../../interpret/kink/enum-payload-record-matches/record-tuple/FLOW.toml)

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker and use this leaf for a locked KINK comparison. [Native receipt](NATIVE-RECEIPT.json)
