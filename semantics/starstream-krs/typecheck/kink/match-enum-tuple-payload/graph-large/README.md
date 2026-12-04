# Checked graph coverage of all u8 literals

The ordinary graph loader parses the exact 256-value fixture in [known-boundaries](../known-boundaries/README.md).
The checked graph adapter splits long MatchArms tails into nested typed case files using k-rust's supported `$data-file` encoding.
Source bytes, module identity, arm order and the AST remain unchanged.

The required peer compares the KRS graph's module-attributed diagnostic with the independent frozen Starstream module checker.
The [standalone checker](../standalone-large/README.md) covers the same fixture through its separate entry point.

The joined locked comparison `816f084f-40bc-411d-b4dc-144bf926c607` held on the one exact graph input.
Its report SHA-256 is `8866140e7a71fb2167b21ba978a7f543725e6f47354dc878581faaf73f7c70d1`.

From `semantics/starstream-krs`, set `KRS` to the pinned executable and `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker.

```sh
"$KRS" kink compare --package starstream-diagnostic-input --definition main \
  --corpus typecheck/kink/match-enum-tuple-payload/graph-large --locked
```
