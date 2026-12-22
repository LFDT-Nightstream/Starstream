# Error Codes

This section documents all Starstream compiler error codes. Each error code links to a detailed explanation with examples and suggestions for how to fix the issue.

Looking for non-fatal diagnostics? See [Warning Codes](../warnings/README.md).

## Type Errors

| Code | Description |
|------|-------------|
| [E0001](./E0001.md) | Unknown variable |
| [E0002](./E0002.md) | Variable redeclaration |
| [E0003](./E0003.md) | Assignment type mismatch |
| [E0004](./E0004.md) | Assignment to immutable variable |
| [E0005](./E0005.md) | Unary operator type mismatch |
| [E0006](./E0006.md) | Binary operator type mismatch |
| [E0007](./E0007.md) | Condition is not a boolean |
| [E0008](./E0008.md) | General type mismatch |
| [E0009](./E0009.md) | Return type mismatch |
| [E0010](./E0010.md) | Missing return statement |
| [E0011](./E0011.md) | Unknown type annotation |
| [E0012](./E0012.md) | Type already defined |
| [E0013](./E0013.md) | Function already defined |
| [E0014](./E0014.md) | Duplicate struct field |
| [E0015](./E0015.md) | Duplicate enum variant |
| [E0016](./E0016.md) | Unknown struct |
| [E0017](./E0017.md) | Unknown enum |
| [E0018](./E0018.md) | Unknown struct field |
| [E0019](./E0019.md) | Duplicate field in struct literal |
| [E0020](./E0020.md) | Missing struct field |
| [E0021](./E0021.md) | Field access on non-struct |
| [E0022](./E0022.md) | Unknown field access |
| [E0023](./E0023.md) | Unknown enum variant |
| [E0024](./E0024.md) | Enum payload mismatch |
| [E0025](./E0025.md) | Pattern enum mismatch |
| [E0027](./E0027.md) | Non-exhaustive match |
| [E0028](./E0028.md) | Unreachable pattern |
| [E0029](./E0029.md) | Not a function |
| [E0030](./E0030.md) | Wrong number of arguments |
| [E0031](./E0031.md) | Argument type mismatch |
| [E0045](./E0045.md) | Explicit disclosure required for public binding |
| [E0057](./E0057.md) | Refutable pattern in `let` binding |
| [E0058](./E0058.md) | `let ... else` fallback does not diverge |
| [E0061](./E0061.md) | `resume` outside a `utxo` |
| [E0062](./E0062.md) | `if` without `else` cannot produce a value |
| [E0063](./E0063.md) | Namespace already defined |
| [E0065](./E0065.md) | Event carries a handle |
| [E0066](./E0066.md) | Duplicate storage field |
| [E0067](./E0067.md) | ABI parameter visibility mismatch |
| [E0068](./E0068.md) | Duplicate parameter name |
| [E0069](./E0069.md) | Enclosing variable accessed in effect handler |
| [E0070](./E0070.md) | Handle stored in storage or across `yield` |
| [E0071](./E0071.md) | `mint fn` takes its own token type |
| [E0072](./E0072.md) | Borrowed holder used by value |
| [E0073](./E0073.md) | Token hook attaches or detaches a token |
