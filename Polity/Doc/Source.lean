import Lean

/-!
# Where a declaration is defined

`source% name` is the file and line that define `name`, such as `Polity/Models/Pensions.lean:42`,
as a string. The website prints it beside each figure, number and model, so that a reader can go
from a chart to the code that made it.
-/

namespace Polity

open Lean Elab Term

/-- The file and line of a declaration, relative to the package root. -/
def declarationSource (n : Name) : TermElabM String := do
  let env ← getEnv
  let modName := match env.getModuleIdxFor? n with
    | some idx => env.header.moduleNames[idx.toNat]!
    | none => env.mainModule
  let file := modName.components.foldl (init := "") fun acc c =>
    if acc.isEmpty then c.toString else acc ++ "/" ++ c.toString
  let line := match ← findDeclarationRanges? n with
    | some r => s!":{r.range.pos.line}"
    | none => ""
  return s!"{file}.lean{line}"

syntax (name := sourceTerm) "source% " ident : term

@[term_elab sourceTerm]
def elabSource : TermElab := fun stx _ => do
  match stx with
  | `(source% $id) =>
    let n ← realizeGlobalConstNoOverloadWithInfo id
    return mkStrLit (← declarationSource n)
  | _ => throwUnsupportedSyntax

end Polity
