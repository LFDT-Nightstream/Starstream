import { join } from "node:path";
import { readToml } from "../../../../../kink-evidence";

const reasons = {
  assignment_to_public_local_from_private_error: "public-binding-requires-disclosure",
  condition_not_bool_error: "condition-not-bool",
  duplicate_enum_variant_error: "duplicate-enum-variant",
  duplicate_function_error: "function-already-defined",
  duplicate_struct_field_error: "duplicate-struct-field",
  duplicate_struct_literal_field_error: "duplicate-record-initializer",
  field_access_not_struct_error: "field-access-requires-record",
  field_access_unknown_field_error: "field-access-unknown-field",
  integer_literal_overflowing_i128_pattern_error: "literal-out-of-range",
  match_bool_literal_non_exhaustive: "non-exhaustive-match",
  match_int_literal_needs_wildcard: "non-exhaustive-match",
  match_int_literal_out_of_range_error: "literal-out-of-range",
  match_unit_then_wildcard_unreachable_error: "unreachable-pattern",
  missing_return_error: "missing-return",
  negate_literal_inferred_unsigned_from_annotation_error: "unsigned-negation",
  negate_literal_inferred_unsigned_from_return_error: "unsigned-negation",
  negate_unsigned_error: "unsigned-negation",
  public_local_requires_public_initializer_error: "public-binding-requires-disclosure",
  redeclaration_error: "duplicate-local",
  reports_immutable_error: "immutable-assignment",
  reports_let_annotation_error: "assignment-mismatch",
  reports_let_annotation_error_through_variable: "assignment-mismatch",
  reports_type_error: "binary-operand-mismatch",
  resume_in_test_error: "resume-outside-method",
  resume_in_token_error: "resume-outside-method",
  resume_outside_utxo_error: "resume-outside-method",
  runtime_requires_runtime_error: "runtime-not-required",
  storage_assignment_without_disclose_error: "explicit-disclosure-required",
  struct_literal_field_type_mismatch_error: "record-field-type",
  struct_literal_missing_field_error: "missing-record-field",
  token_duplicate_impl_error: "token-duplicate-impl",
  token_mint_return_type_error: "mint-explicit-result",
  token_missing_impl_error: "token-missing-impl",
  token_missing_mint_error: "token-missing-mint",
  type_already_defined_error: "type-already-defined",
  unknown_struct_error: "unknown-record-constructor",
  unknown_struct_field_error: "unknown-record-field",
  unknown_type_annotation_error: "unknown-parameter-type",
  unknown_variable_error: "unbound-name",
  utxo_public_method_argument_type_error: "call-argument-type",
  utxo_public_method_conflicts_with_abi_error: "utxo-public-method-name-conflict",
  utxo_public_method_conflicts_with_main_error: "utxo-public-method-name-conflict",
  utxo_public_method_conflicts_with_private_error: "utxo-public-method-name-conflict",
  utxo_public_method_conflicts_with_public_error: "utxo-public-method-name-conflict",
  utxo_public_method_resume_return_type_error: "return-mismatch",
  utxo_public_method_return_type_error: "return-mismatch",
  utxo_public_method_yield_error: "yield-outside-constructor",
};

const accepted = ["utxo_public_methods_are_contract_specific"];
const nativeModule = "typecheck::tests";
type OriginalProgram = { id: string; text: string };
type Migration = {
  mapping: {
    corpus: string;
    native_source: string;
    native_module?: string;
    cases: { test: string; expected?: string; codes?: string[] }[];
  }[];
};

export async function fixtures() {
  const [upstream, migration, distinctAbiScopes] = await Promise.all([
    readToml<{ program: OriginalProgram[] }>(join(import.meta.dir, "../../FLOW.toml")),
    readToml<Migration>(join(import.meta.dir, "../../../../../docs/kink-upstream-migration.toml")),
    Bun.file(join(import.meta.dir, "cases/distinct-abi-method-scopes.star")).text(),
  ]);
  const rows = migration.mapping.filter((row) => row.corpus === "typecheck/kink/upstream" &&
    row.native_source === "starstream-compiler/src/typecheck/tests.rs" && row.native_module === nativeModule);
  if (rows.length !== 1) throw new Error("Expected one pinned upstream typechecker mapping");

  const selected: [string, string | undefined][] = [
    ...Object.entries(reasons), ...accepted.map((test): [string, undefined] => [test, undefined]),
  ];
  const pinned = selected.map(([test, reason]) => {
    const id = `${nativeModule}::${test}`;
    const programs = upstream.program.filter((program) => program.id === id);
    const records = rows[0].cases.filter((record) => record.test === test);
    const record = records[0];
    if (programs.length !== 1 || records.length !== 1) throw new Error(`Missing exact source for ${id}`);
    const source = programs[0].text;
    if (reason === undefined) {
      if (record.expected !== "accepted") throw new Error(`Expected pinned acceptance for ${id}`);
      return { id, test, source };
    }
    if (record.expected !== "type-rejected" || record.codes?.length !== 1) {
      throw new Error(`Missing pinned native diagnostic family for ${id}`);
    }
    return { id, test, source, rejection: { code: record.codes[0], reason } };
  });

  return [...pinned, {
    id: "control/distinct-abi-method-scopes",
    test: "distinct-abi-method-scopes",
    source: distinctAbiScopes,
  }];
}
