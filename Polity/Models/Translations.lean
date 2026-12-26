import Polity.Models.Catalog

/-!
# The models in other languages

The words of a model's page in each language other than English, keyed by the model's id: its
name, summary, description, formulas, assumptions and references. The parameters of a model of
the model language are translated with the model (`Polity.Lang.Translation`); those of other
models here. A model not in a language's table is shown in English and marked as not yet
translated (`Model.fallback`).
-/

namespace Polity.Models

/-- A model's words in another language. Empty fields keep the English. -/
structure ModelText where
  name : String
  summary : String
  description : Array String := #[]
  formulas : Array String := #[]
  assumptions : Array String := #[]
  /-- The parameters' names, in the order of `Model.parameters`; their values stay. -/
  parameters : Array String := #[]
  references : Array String := #[]

/-- The names of the parameters of a model of the model language in a language, from its
translation. -/
def paramNames (l : Locale) (s : PensionCalc.Scheme) : Array String :=
  let t := s.translations.get? l
  (s.module.entries.foldl (fun acc f => (Lang.closureOf #[f]).foldl
      (fun acc g => g.body.reads acc) acc) (#[], #[])).1.map fun p =>
    ((t.bind (·.param? p.name)).getD p.description)

/-- The models in German. -/
def textsDe : Array (String × ModelText) := #[]

/-- The table of model texts of a language. -/
def texts : Locale → Array (String × ModelText)
  | .en => #[]
  | .de => textsDe

/-- A model in a language: its words there, or the English marked as not yet translated. -/
def localize (l : Locale) (m : Model) : Model :=
  if l == .en then m else
  match (texts l).find? (·.1 == m.id) with
  | none => { m with fallback := some true }
  | some (_, t) =>
    let pick (xs ys : Array String) := if ys.isEmpty then xs else ys
    { m with name := t.name, summary := t.summary, description := pick m.description t.description,
             formulas := pick m.formulas t.formulas, assumptions := pick m.assumptions t.assumptions,
             parameters := if t.parameters.size == m.parameters.size then
                 (t.parameters.zip m.parameters).map fun (n, (_, v)) => (n, v)
               else m.parameters,
             references := pick m.references t.references }

end Polity.Models
