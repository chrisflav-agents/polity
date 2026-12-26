import Polity.Models.Lang.Core
import Polity.I18n

/-!
# A model's words in another language

A model of the language is written in English: the labels and descriptions of its inputs, the
descriptions of its parameters, tables and steps. A `Translation` gives these words in another
language, keyed by the names the model gives them (`Input.name`, `Param.name`, `Table.name`, and
a function's name with a step's name), so that the model itself stays one definition and its
translation one table beside it, like a message catalog.

The generated TypeScript carries every translation next to the English (`i18n: { de: … }`), and
`Fn.calc` writes a step's German description into the trace of a German page. `Translation.missing`
lists what a module has that the translation does not, and `Translation.stale` what the
translation has that the module no longer does; the tests require both to be empty.
-/

namespace Polity.Lang

/-- An input's words in another language. -/
structure InputText where
  label : String
  description : String := ""
  /-- The labels of a choice's options, in the order of `Input.options`. -/
  options : Array String := #[]
  deriving Repr, Inhabited

/-- A model's words in another language. -/
structure Translation where
  /-- By input name. -/
  inputs : Array (String × InputText) := #[]
  /-- The description of each parameter, by name. -/
  params : Array (String × String) := #[]
  /-- The description of each table, by name. -/
  tables : Array (String × String) := #[]
  /-- The description of each step, by function and step name. -/
  steps : Array ((String × String) × String) := #[]
  /-- Short words that recur: units (`years`), the keys of tables (`birth year`) and the labels
  of sources (`Rules in force on 26 December 2026`), from the English. A word not listed is the
  same in both. -/
  terms : Array (String × String) := #[]
  deriving Repr, Inhabited

namespace Translation

def input? (t : Translation) (name : String) : Option InputText :=
  (t.inputs.find? (·.1 == name)).map (·.2)

def param? (t : Translation) (name : String) : Option String :=
  (t.params.find? (·.1 == name)).map (·.2)

def table? (t : Translation) (name : String) : Option String :=
  (t.tables.find? (·.1 == name)).map (·.2)

def step? (t : Translation) (fn name : String) : Option String :=
  (t.steps.find? (·.1 == (fn, name))).map (·.2)

/-- A unit, a key or a label in the language: the translation's term, or the same word. A unit
written with a leading space (` years`) is looked up without it and keeps it. -/
def term (t : Translation) (w : String) : String :=
  let core := w.trimAsciiStart.toString
  let lead := (w.take (w.length - core.length)).toString
  match t.terms.find? (·.1 == core) with
  | some (_, d) => lead ++ d
  | none => w

end Translation

/-- The translations of a model, by language: English has none. -/
abbrev Translations := Array (Locale × Translation)

def Translations.get? (ts : Translations) (l : Locale) : Option Translation :=
  (ts.find? (·.1 == l)).map (·.2)

/-- The steps of the functions, with the function they are in, each once. -/
def stepsOf (fns : Array Fn) : Array (String × StepDecl) :=
  fns.flatMap fun f => f.body.steps.map (f.name, ·)

/-- What the functions and inputs have that the translation does not give: inputs, options,
parameters, tables and steps, by name. -/
def Translation.missing (t : Translation) (inputs : Array Input) (entries : Array Fn) :
    Array String := Id.run do
  let fns := closureOf entries
  let (params, tables) := fns.foldl (fun acc f => f.body.reads acc) (#[], #[])
  let mut out := #[]
  for i in inputs do
    match t.input? i.name with
    | none => out := out.push s!"input {i.name}"
    | some it =>
      if it.options.size != i.options.size then out := out.push s!"options of input {i.name}"
      if !i.description.isEmpty && it.description.isEmpty then
        out := out.push s!"description of input {i.name}"
  for p in params do
    if (t.param? p.name).isNone then out := out.push s!"parameter {p.name}"
  for tb in tables do
    if (t.table? tb.name).isNone then out := out.push s!"table {tb.name}"
  for (f, s) in stepsOf fns do
    if (t.step? f s.name).isNone then out := out.push s!"step {f}.{s.name}"
  return out

/-- What the translation gives that the functions and inputs no longer have. -/
def Translation.stale (t : Translation) (inputs : Array Input) (entries : Array Fn) :
    Array String := Id.run do
  let fns := closureOf entries
  let (params, tables) := fns.foldl (fun acc f => f.body.reads acc) (#[], #[])
  let steps := stepsOf fns
  let mut out := #[]
  for (n, _) in t.inputs do
    unless inputs.any (·.name == n) do out := out.push s!"input {n}"
  for (n, _) in t.params do
    unless params.any (·.name == n) do out := out.push s!"parameter {n}"
  for (n, _) in t.tables do
    unless tables.any (·.name == n) do out := out.push s!"table {n}"
  for ((f, n), _) in t.steps do
    unless steps.any (fun (g, s) => g == f && s.name == n) do out := out.push s!"step {f}.{n}"
  return out

end Polity.Lang
