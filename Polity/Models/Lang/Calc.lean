import Polity.Figure
import Polity.Models.Lang.Pretty
import Polity.Models.Lang.Translation

/-!
# Functions of the model language as `Calc` computations

`Fn.calc` evaluates a function of the language inside a `Calc`, so that a number of the analysis
text carries the trace of its evaluation: each `step` the evaluation passed becomes a trace step
with its value and formula, and each parameter and table it read is cited with its source.
-/

namespace Polity.Lang

open Polity

/-- A step's value as text in a language: four decimals below 10, two from there. -/
def stepValueText (v : Float) (unit : String) (l : Locale := .en) : String :=
  let d := if v.abs < 10 then 4 else 2
  let u := if unit.isEmpty then "" else if unit == "%" then unitIn l "%" else s!" {unit}"
  formatNumberIn l v d ++ u

/-- Evaluate `f` on the inputs and arguments, recording its steps, parameters and tables, in the
words of the computation's language from the model's translations. -/
def Fn.calc (f : Fn) (inputs : Inputs) (args : Array Value := #[]) (tr : Translations := #[]) :
    Calc Value := do
  let l ← Calc.locale
  let t := tr.get? l
  let words (en : String) (get : Translation → Option String) : LText :=
    if l == .en then en else { en, de := ((t.bind get).getD "") }
  let term (w : String) : String := (t.map (·.term w)).getD w
  let (v, r) := f.eval inputs args
  let decls := (closureOf #[f]).flatMap fun g => g.body.steps.map (g.name, ·)
  -- A function called twice records its steps twice: keep the first.
  let steps := r.steps.foldl (init := #[]) fun acc s =>
    if acc.any (fun (t : StepValue) => t.fn == s.fn && t.name == s.name) then acc else acc.push s
  for s in steps do
    let formula := (decls.find? fun (g, d) => g == s.fn && d.name == s.name).map
      fun (_, d) => s!"{s.name} = {d.expr.formula}"
    let d := words s.description (·.step? s.fn s.name)
    let value := stepValueText s.value (term s.unit) l
    Calc.step { en := s!"{d.en} ({s.fn}): {value}",
                de := if d.de.isEmpty then "" else s!"{d.de} ({s.fn}): {value}" } formula
  for p in r.params do
    let d ← Calc.text (words p.description (·.param? p.name))
    let shown := if isYear p.unit p.value then formatYear p.value else formatNumberIn l p.value 4
    Calc.cite { label := s!"{d} ({p.name} = {shown}{unitIn l (term p.unit)}): \
      {term p.source.label}", url := p.source.url }
  for tb in r.tables do
    let d ← Calc.text (words tb.description (·.table? tb.name))
    Calc.cite { label := s!"{d}: {term tb.source.label}", url := tb.source.url }
  return v

/-- The number `f` gives on the inputs and arguments, with its trace. -/
def Fn.calcNum (f : Fn) (inputs : Inputs) (args : Array Value := #[]) (tr : Translations := #[]) :
    Calc Float :=
  (·.toFloat) <$> f.calc inputs args tr

/-- Parse a decimal number as written in a CSV file: `0.0123`, `-4`, `1.5e-05`. -/
def parseDecimal (s : String) : Option Float := do
  let s := s.trimAscii.toString
  let (neg, s) := if s.startsWith "-" then (true, (s.drop 1).toString) else (false, s)
  let (mant, exp) := match s.splitOn "e" with
    | [m, e] => (m, e)
    | _ => match s.splitOn "E" with
      | [m, e] => (m, e)
      | _ => (s, "0")
  let (whole, frac) := match mant.splitOn "." with
    | [w, f] => (w, f)
    | _ => (mant, "")
  let digits ← (whole ++ frac).toNat?
  let e : Int ← (if exp.startsWith "+" then (exp.drop 1).toString else exp).toInt?
  let e := e - frac.length
  let v := if e ≥ 0 then Float.ofScientific digits false e.toNat
    else Float.ofScientific digits true (-e).toNat
  return if neg then -v else v

end Polity.Lang
