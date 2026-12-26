import Lean.Data.Json

/-!
# Periods of observation

Statistical offices publish at different frequencies: most of what this project uses is annual,
Eurostat's minimum wages are half-yearly, price indices exist monthly. A `Period` is one such
interval. It serialises as the string the offices use themselves (`2015`, `2015-S1`, `2015-Q3`,
`2015-07`), and every period has a position on a continuous time axis (`Period.midpoint`), which is
what the analyses regress on, so that series of different frequencies can be compared.
-/

namespace Polity

open Lean

/-- How often a series is observed. -/
inductive Frequency where
  | annual
  | semiannual
  | quarterly
  | monthly
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- A period of observation. Sub-annual indices are 1-based. -/
inductive Period where
  | annual (y : Nat)
  | half (y : Nat) (h : Nat)
  | quarter (y : Nat) (q : Nat)
  | month (y : Nat) (m : Nat)
  deriving Repr, BEq, DecidableEq, Inhabited, Hashable

namespace Period

/-- The calendar year the period lies in. -/
def year : Period → Nat
  | .annual y | .half y _ | .quarter y _ | .month y _ => y

def frequency : Period → Frequency
  | .annual _ => .annual
  | .half .. => .semiannual
  | .quarter .. => .quarterly
  | .month .. => .monthly

/-- Length in months. -/
def months : Period → Nat
  | .annual _ => 12
  | .half .. => 6
  | .quarter .. => 3
  | .month .. => 1

/-- The first month of the period, counted from 0 within its year. -/
def startMonth : Period → Nat
  | .annual _ => 0
  | .half _ h => (h - 1) * 6
  | .quarter _ q => (q - 1) * 3
  | .month _ m => m - 1

/-- The middle of the period in fractional years: `2015` is `2015.5`, `2015-Q1` is `2015.125`. -/
def midpoint (p : Period) : Float :=
  p.year.toFloat + (p.startMonth.toFloat + p.months.toFloat / 2) / 12

/-- The end of the period in fractional years: `2015` ends at `2016.0`, `2015-Q1` at `2015.25`. -/
def endpoint (p : Period) : Float :=
  p.year.toFloat + (p.startMonth + p.months).toFloat / 12

/-- The same period one year earlier, the comparison base of a change on the previous year. -/
def previousYear : Period → Period
  | .annual y => .annual (y - 1)
  | .half y h => .half (y - 1) h
  | .quarter y q => .quarter (y - 1) q
  | .month y m => .month (y - 1) m

/-- Chronological order; at equal start the longer period comes first. -/
def compare (a b : Period) : Ordering :=
  (Ord.compare a.year b.year).then <|
    (Ord.compare a.startMonth b.startMonth).then (Ord.compare b.months a.months)

instance : Ord Period := ⟨Period.compare⟩

instance : LT Period := ⟨fun a b => Period.compare a b = .lt⟩

instance (a b : Period) : Decidable (a < b) :=
  inferInstanceAs (Decidable (Period.compare a b = .lt))

private def pad2 (n : Nat) : String :=
  if n < 10 then s!"0{n}" else toString n

protected def toString : Period → String
  | .annual y => toString y
  | .half y h => s!"{y}-S{h}"
  | .quarter y q => s!"{y}-Q{q}"
  | .month y m => s!"{y}-{pad2 m}"

instance : ToString Period := ⟨Period.toString⟩

/-- Parse `2015`, `2015-S1`, `2015-Q3`, `2015-07`, and the World Bank's `2015Q3` and `2015M07`. -/
def parse? (s : String) : Option Period := do
  let s := s.trimAscii.toString
  let chars := s.toList
  guard (chars.length ≥ 4)
  let y ← (String.ofList (chars.take 4)).toNat?
  let rest := String.ofList ((chars.drop 4).dropWhile (· == '-'))
  if rest.isEmpty then return .annual y
  let tag := rest.front
  let num := if tag.isDigit then rest.toNat? else (rest.drop 1).toString.toNat?
  let n ← num
  match tag with
  | 'S' | 'H' => guard (1 ≤ n ∧ n ≤ 2); return .half y n
  | 'Q' => guard (1 ≤ n ∧ n ≤ 4); return .quarter y n
  | 'M' => guard (1 ≤ n ∧ n ≤ 12); return .month y n
  | _ => guard (tag.isDigit ∧ 1 ≤ n ∧ n ≤ 12); return .month y n

instance : ToJson Period := ⟨fun p => Json.str p.toString⟩

instance : FromJson Period where
  fromJson? j := do
    let s ← j.getStr?
    match parse? s with
    | some p => return p
    | none => throw s!"not a period: {s}"

end Period

/-- A point in time given as an ISO 8601 date `YYYY-MM-DD`, in fractional years. Only the year is
required; a missing month or day counts as the first. -/
def fractionalYearOfDate? (date : String) : Option Float := do
  match date.splitOn "-" with
  | [y] => return (← y.toNat?).toFloat
  | [y, m] => return (← y.toNat?).toFloat + ((← m.toNat?).toFloat - 1) / 12
  | [y, m, d] =>
    return (← y.toNat?).toFloat + ((← m.toNat?).toFloat - 1) / 12 +
      ((← d.toNat?).toFloat - 1) / 365
  | _ => none

end Polity
