import Lean

/-!
# TypeScript declarations from Lean types

The API's types are defined once, in Lean; the frontend's are generated from them, so that a field
renamed here is a type error there rather than an `undefined` at run time. `ts_declarations% [T,
…]` elaborates to a string with one TypeScript declaration per listed type, which `polity gen-ts`
writes to `frontend/src/api/types.gen.ts` and the tests compare with that file.

The mapping follows the JSON that `deriving ToJson` produces:

* a structure becomes an `interface`, with its fields' doc comments; an `Option` field is
  written as `null` when `none`, so it becomes `T | null`;
* an inductive whose constructors take no arguments is serialised as the constructor's name, so it
  becomes a union of string literals;
* `String` is `string`; `Nat`, `Int` and `Float` are `number`; `Bool` is `boolean`; `Array` and
  `List` are arrays; a pair is a tuple;
* a type with a hand-written `ToJson` declares its TypeScript form with an instance of
  `Polity.Ts.Custom`.
-/

namespace Polity.Ts

open Lean Meta Elab Term

/-- The TypeScript type of a Lean type whose JSON is hand-written. -/
class Custom (α : Type) where
  tsType : String

/-- The name a Lean type gets in TypeScript: the last component of its declaration name. -/
def tsName (n : Name) : String :=
  match n with
  | .str _ s => s
  | _ => n.toString

/-- The literal value of `Custom.tsType α`, if there is an instance. -/
def customType? (ty : Expr) : MetaM (Option String) := do
  let u ← getLevel ty
  let cls := mkApp (mkConst ``Custom) ty
  unless u == Level.one do return none
  let some inst ← synthInstance? cls | return none
  let v ← whnf (mkApp2 (mkConst ``Custom.tsType) ty inst)
  match v with
  | .lit (.strVal s) => return some s
  | _ => throwError "Ts.Custom instance for {ty} does not reduce to a string literal"

partial def tsTypeOf (ty : Expr) : MetaM String := do
  let ty ← instantiateMVars ty
  if let some s ← customType? ty then return s
  let fn := ty.getAppFn
  let args := ty.getAppArgs
  match fn.constName?, args with
  | some ``String, _ => return "string"
  | some ``Nat, _ | some ``Int, _ | some ``Float, _ => return "number"
  | some ``UInt8, _ | some ``UInt16, _ | some ``UInt32, _ | some ``UInt64, _ => return "number"
  | some ``Bool, _ => return "boolean"
  | some ``Option, #[a] => return s!"{← tsTypeOf a} | null"
  | some ``Array, #[a] | some ``List, #[a] => return s!"Array<{← tsTypeOf a}>"
  | some ``Prod, #[a, b] => return s!"[{← tsTypeOf a}, {← tsTypeOf b}]"
  | some n, #[] => return tsName n
  | _, _ => throwError "no TypeScript type for {ty}"

/-- A doc comment as JSDoc, indented by `indent`. -/
def jsDoc (doc : Option String) (indent : String) : String :=
  match doc with
  | none => ""
  | some d =>
    let lines := (d.trimAscii.toString.splitOn "\n").map (·.trimAscii.toString)
    match lines with
    | [l] => s!"{indent}/** {l} */\n"
    | ls => s!"{indent}/**\n" ++ String.join (ls.map fun l =>
        if l.isEmpty then s!"{indent} *\n" else s!"{indent} * {l}\n") ++ s!"{indent} */\n"

/-- The TypeScript declaration of one structure or enumeration. -/
def declaration (n : Name) : MetaM String := do
  let env ← getEnv
  let doc := jsDoc (← findDocString? env n) ""
  let info ← getConstInfoInduct n
  unless info.numParams == 0 do throwError "{n} has parameters"
  if isStructure env n then
    let ctor ← getConstInfoCtor info.ctors[0]!
    let fields ← forallTelescope ctor.type fun xs _ => xs.mapM fun x => do
      let decl ← x.fvarId!.getDecl
      let field := decl.userName.toString
      let fieldDoc := jsDoc (← findDocString? env (n ++ decl.userName)) "  "
      return s!"{fieldDoc}  {field}: {← tsTypeOf decl.type};\n"
    return s!"{doc}export interface {tsName n} \{\n{String.join fields.toList}}\n"
  else
    let ctors ← info.ctors.mapM fun c => do
      let ci ← getConstInfoCtor c
      unless ci.numFields == 0 do
        throwError "{c} takes arguments: give {n} a Ts.Custom instance"
      return s!"\"{tsName c}\""
    return s!"{doc}export type {tsName n} = {" | ".intercalate ctors}\n"

syntax (name := tsDeclarations) "ts_declarations% " "[" ident,* "]" : term

@[term_elab tsDeclarations]
def elabTsDeclarations : TermElab := fun stx _ => do
  match stx with
  | `(ts_declarations% [$ids,*]) =>
    let mut out := #[]
    for id in ids.getElems do
      let n ← realizeGlobalConstNoOverloadWithInfo id
      out := out.push (← declaration n)
    return mkStrLit ("\n".intercalate out.toList)
  | _ => throwUnsupportedSyntax

end Polity.Ts
