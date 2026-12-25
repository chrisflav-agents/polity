import Polity.Data.Series
import Polity.Models.Stats

/-!
# Health spending and outcomes

Comparing health systems needs one year per country in which both its spending and its outcome are
known, and a yardstick for "good for the money". The yardstick here is a least-squares line of the
outcome against the logarithm of spending across countries: each country's residual is how much
better or worse its outcome is than its spending alone predicts. The logarithm because each extra
euro buys less health than the one before, which the data show as a curve flattening out.
-/

namespace Polity.Health

/-- The latest year with an observation in both series, at most `upTo`, with both values. -/
def latestCommon (a b : Series) (upTo : Nat := 3000) : Option (Nat × Float × Float) :=
  a.observations.reverse.findSome? fun o => do
    let y := o.period.year
    guard (y ≤ upTo)
    return (y, ← a.annualValue? y, ← b.annualValue? y)

/-- A country's spending and outcome in one year. -/
structure Point where
  country : String
  year : Nat
  spending : Float
  outcome : Float
  deriving Repr, Inhabited

/-- The least-squares line of the outcome against the logarithm of spending. -/
def fit? (points : Array Point) : Option Stats.LinearFit :=
  Stats.ols? (points.map fun p => (Float.log p.spending, p.outcome))

/-- How far a country's outcome lies from what its spending predicts: positive is above the line. -/
def residual (f : Stats.LinearFit) (p : Point) : Float :=
  p.outcome - f.predict (Float.log p.spending)

/-- The median of some numbers. -/
def median? (xs : Array Float) : Option Float :=
  let s := xs.qsort (· < ·)
  if s.isEmpty then none
  else if s.size % 2 == 1 then s[s.size / 2]?
  else some ((s[s.size / 2 - 1]! + s[s.size / 2]!) / 2)

/-- The countries that spend less than the median and whose outcome is better than the median:
`lowerIsBetter` says which way the outcome points. -/
def highPerformers (points : Array Point) (lowerIsBetter : Bool) : Array Point := Id.run do
  let some ms := median? (points.map (·.spending)) | return #[]
  let some mo := median? (points.map (·.outcome)) | return #[]
  return points.filter fun p =>
    p.spending < ms && (if lowerIsBetter then p.outcome < mo else p.outcome > mo)

/-- Health spending per person as a share of the average annual wage, in percent. Both are in the
national currency of the same year, so no exchange rate or purchasing power parity enters: the
share says what part of a year's average wage a country spends on each inhabitant's care. -/
def wageShare (spending wage : Float) : Float := spending / wage * 100

/-- The rank of a country when the values are sorted from the highest: 1 is the highest. -/
def rank? (values : Array (String × Float)) (country : String) : Option Nat := do
  let (_, v) ← values.find? (·.1 == country)
  return (values.filter (·.2 > v)).size + 1

/-- One item of a breakdown: the sum of its parts, `none` unless the country reports every part. A
partial sum would understate the item and pull its median down, so an item reported only in part
is left out like one not reported at all, and its spending counts as not split. -/
def itemValue? (parts : Array (Option Float)) : Option Float :=
  if parts.isEmpty || parts.any Option.isNone then none
  else some (parts.foldl (· + ·.getD 0) 0)

/-- A total split into items, each the sum of its parts (`itemValue?`), and what the reported
items leave of the total, never below zero: spending the country does not split this way. -/
def breakdown (total : Float) (items : Array (Array (Option Float))) :
    Array (Option Float) × Float :=
  let vals := items.map itemValue?
  (vals, max 0 (total - vals.foldl (· + ·.getD 0) 0))

end Polity.Health
