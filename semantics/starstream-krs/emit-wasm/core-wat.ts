// Render the Core Wasm syntax terms produced by the scalar lowering facet.

type Nat = { $token: { sort: "NatLit"; text: string } };
type IntLiteral = Nat | { $token: { sort: "SignedIntLit"; text: string } };
type WasmName = string | { $token: string };
type ScalarType = "I32" | "I64";
type ScalarTypes = ScalarType | { Cons: { head: ScalarType; tail: ScalarTypes } };

type AnonymousTypes = { Anon: { tys: ScalarTypes } };
type Results = { Result: { tys: ScalarTypes } };
type Signature = AnonymousTypes | Results | { Both: { params: AnonymousTypes; results: Results } };

const simpleInstructions = {
  I64Add: "i64.add",
  I64And: "i64.and",
  I64Or: "i64.or",
  I64Xor: "i64.xor",
  I64Shl: "i64.shl",
  I64ShrS: "i64.shr_s",
  I64GeU: "i64.ge_u",
  I64LtS: "i64.lt_s",
  Unreachable: "unreachable",
  Nop: "nop",
  Drop: "drop",
  Return: "return",
} as const;

type FoldedBranch = "Empty" | { Body: { body: Instructions } };
type FoldedIfTail = { ThenElse: { then_branch: FoldedBranch; else_branch: FoldedBranch } };
type Instruction =
  | keyof typeof simpleInstructions
  | { I32Const: { value: IntLiteral } }
  | { I64Const: { value: IntLiteral } }
  | { LocalGet: { local: Nat } }
  | { LocalSet: { local: Nat } }
  | { LocalTee: { local: Nat } }
  | { Call: { func: Nat } }
  | { "FoldedSyntax::If": { tail: FoldedIfTail } }
  | { IfPrefix: { prefix: Results; tail: FoldedIfTail } }
  | { "MvpBlockInstr::If": { tail: { "IfTailSyntax::Body": { body: Instructions; end: "End" } } } };
type Sequence = { head: Instruction; tail: Instructions };
type Instructions = Instruction | { Cons: Sequence } | { "InstrsSeq::Cons": Sequence };
type FunctionBody = Instructions | { LocalsBody: { locals: AnonymousTypes; body: Instructions } };
type FunctionContent = FunctionBody | { TypedBody: { ty: Signature; body: FunctionBody } };
type FunctionInner = FunctionContent | { ExportsSpec: { exports: { Export: { name: WasmName } }; spec: FunctionContent } };
type Field = { Func: { inner: FunctionInner } };
type Fields = Field | { Cons: { head: Field; tail: Fields } };
export type CoreWasmModule = { Text: { fields: Fields } };

function types(values: ScalarTypes): string {
  if (typeof values === "string") return values.toLowerCase();
  return `${types(values.Cons.head)} ${types(values.Cons.tail)}`;
}

function signature(ty: Signature): string {
  if ("Both" in ty) {
    return `(param ${types(ty.Both.params.Anon.tys)}) ${signature(ty.Both.results)}`;
  }
  if ("Anon" in ty) return `(param ${types(ty.Anon.tys)})`;
  return `(result ${types(ty.Result.tys)})`;
}

function instruction(term: Instruction): string {
  if (typeof term === "string") {
    const opcode = simpleInstructions[term];
    if (!opcode) throw new Error(`Unsupported instruction ${term}`);
    return opcode;
  }
  if ("I32Const" in term) return `i32.const ${term.I32Const.value.$token.text}`;
  if ("I64Const" in term) return `i64.const ${term.I64Const.value.$token.text}`;
  if ("LocalGet" in term) return `local.get ${term.LocalGet.local.$token.text}`;
  if ("LocalSet" in term) return `local.set ${term.LocalSet.local.$token.text}`;
  if ("LocalTee" in term) return `local.tee ${term.LocalTee.local.$token.text}`;
  if ("Call" in term) return `call ${term.Call.func.$token.text}`;
  if ("FoldedSyntax::If" in term) return `(if ${foldedBranches(term["FoldedSyntax::If"].tail)})`;
  if ("IfPrefix" in term) {
    const { prefix, tail } = term.IfPrefix;
    return `(if ${signature(prefix)} ${foldedBranches(tail)})`;
  }
  const { body, end } = term["MvpBlockInstr::If"].tail["IfTailSyntax::Body"];
  if (end !== "End") throw new Error("Unsupported Core Wasm if terminator");
  return `if ${instructions(body)} end`;
}

function foldedBranches({ ThenElse: { then_branch, else_branch } }: FoldedIfTail): string {
  const consequent = then_branch === "Empty" ? "(then)" : `(then ${instructions(then_branch.Body.body)})`;
  const alternative = else_branch === "Empty" ? "(else)" : `(else ${instructions(else_branch.Body.body)})`;
  return `${consequent} ${alternative}`;
}

function sequence({ head, tail }: Sequence): string {
  return `${instruction(head)} ${instructions(tail)}`;
}

function instructions(terms: Instructions): string {
  if (typeof terms === "object") {
    if ("Cons" in terms) return sequence(terms.Cons);
    if ("InstrsSeq::Cons" in terms) return sequence(terms["InstrsSeq::Cons"]);
  }
  return instruction(terms);
}

function functionBody(body: FunctionBody): string {
  if (typeof body === "object" && "LocalsBody" in body) {
    return `(local ${types(body.LocalsBody.locals.Anon.tys)}) ${instructions(body.LocalsBody.body)}`;
  }
  return instructions(body);
}

function functionContent(content: FunctionContent): string {
  if (typeof content === "object" && "TypedBody" in content) {
    const { ty, body } = content.TypedBody;
    return `${signature(ty)} ${functionBody(body)}`;
  }
  return functionBody(content);
}

function field({ Func: { inner } }: Field): string {
  if (typeof inner === "object" && "ExportsSpec" in inner) {
    const { exports: { Export: { name } }, spec } = inner.ExportsSpec;
    const quotedName = typeof name === "string" ? name : name.$token;
    return `(func (export ${quotedName}) ${functionContent(spec)})`;
  }
  return `(func ${functionContent(inner)})`;
}

function fields(terms: Fields): string {
  if ("Cons" in terms) return `${field(terms.Cons.head)}\n  ${fields(terms.Cons.tail)}`;
  return field(terms);
}

export function renderCoreWat(module: CoreWasmModule): string {
  return `(module\n  ${fields(module.Text.fields)}\n)\n`;
}
