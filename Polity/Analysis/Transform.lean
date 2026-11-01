import Polity.Model.Series
import Polity.Model.Indicator

/-!
# Transforms

A series as published is rarely the comparison one wants: a wage in euros of 1995 and one of 2024
say little about living standards until both are in the prices of one year, a total says little
until divided by the population. A `Transform` turns one series into another and says what the
unit has become. Transforms compose left to right (`real,index:2015`).

The deflator is the consumer price index and the divisor the population, both themselves series
of the same country (`Env`); a transform that needs one the store does not have fails with a
message instead of returning the series unchanged.
-/

namespace Polity

open Lean

inductive Transform where
  /-- Change on the same period a year earlier, in percent. -/
  | pctChange
  /-- Change on the same period a year earlier, in the series' unit. -/
  | change
  /-- Rebased so that the mean of the base year is 100. -/
  | index (base : Nat)
  /-- In the prices of the base year (default: the deflator's latest year). -/
  | real (base : Option Nat)
  /-- Divided by the population. -/
  | perCapita
  deriving Repr, BEq, Inhabited

namespace Transform

protected def toString : Transform → String
  | .pctChange => "pct"
  | .change => "diff"
  | .index b => s!"index:{b}"
  | .real none => "real"
  | .real (some b) => s!"real:{b}"
  | .perCapita => "percapita"

instance : ToString Transform := ⟨Transform.toString⟩

def parse? (s : String) : Except String Transform :=
  match s.trimAscii.toString.splitOn ":" with
  | ["pct"] => .ok .pctChange
  | ["diff"] => .ok .change
  | ["percapita"] => .ok .perCapita
  | ["real"] => .ok (.real none)
  | ["real", b] => match b.toNat? with
    | some y => .ok (.real (some y))
    | none => .error s!"bad base year in {s}"
  | ["index", b] => match b.toNat? with
    | some y => .ok (.index y)
    | none => .error s!"bad base year in {s}"
  | _ => .error s!"unknown transform '{s}' (pct, diff, index:<year>, real[:<year>], percapita)"

/-- Parse a comma-separated chain; the empty string is no transform. -/
def parseChain? (s : String) : Except String (List Transform) :=
  ((s.splitOn ",").filter (·.trimAscii.toString != "")).mapM parse?

end Transform

/-- The series a transform may need besides its input. -/
structure Transform.Env where
  /-- The consumer price index, the deflator of `real`. -/
  deflator : Option Series := none
  population : Option Series := none

/-- Values with the unit they are in. -/
structure Transformed where
  unit : String
  observations : Array Observation
  /-- Whether the values are still in current prices. -/
  nominal : Bool
  /-- What kind of quantity the values are: a change of a level is a rate of change. -/
  measure : Measure
  /-- Whether the values still lie between 0 and 100 (`Indicator.bounded`). -/
  bounded : Bool

private def yoy (obs : Array Observation) (f : Float → Float → Float) : Array Observation :=
  obs.filterMap fun o =>
    match obs.find? (·.period == o.period.previousYear) with
    | some prev => some { o with value := f o.value prev.value }
    | none => none

/-- The annual value of the auxiliary series for `year`. -/
private def annual (s : Series) (year : Nat) : Option Float := s.annualValue? year

def Transform.apply (env : Transform.Env) (x : Transformed) : Transform → Except String Transformed
  | .pctChange =>
    .ok { x with unit := "% on previous year", measure := .growth, bounded := false,
                 observations := yoy x.observations fun v p => (v / p - 1) * 100 }
  | .change =>
    .ok { x with unit := s!"{x.unit} on previous year", measure := .balance, bounded := false,
                 observations := yoy x.observations (· - ·) }
  | .index base => do
    let vs := x.observations.filter (·.period.year == base) |>.map (·.value)
    if vs.isEmpty then throw s!"no observation in the base year {base}"
    let b := vs.foldl (· + ·) 0 / vs.size.toFloat
    if b == 0 then throw s!"the base year {base} has the value 0"
    let observations := x.observations.map fun o => { o with value := o.value / b * 100 }
    return { x with unit := s!"index, {base} = 100", observations, measure := .index,
                    bounded := false }
  | .real base => do
    unless x.nominal do throw "the series is not in current prices"
    let some cpi := env.deflator | throw "no consumer price index to deflate with"
    let some last := cpi.observations.back? | throw "the consumer price index is empty"
    let baseYear := base.getD last.period.year
    let some b := annual cpi baseYear | throw s!"no consumer price index for {baseYear}"
    let obs := x.observations.filterMap fun o =>
      (annual cpi o.period.year).map fun c => { o with value := o.value * b / c }
    return { x with unit := s!"{x.unit}, prices of {baseYear}", observations := obs,
                    nominal := false }
  | .perCapita => do
    let some pop := env.population | throw "no population series to divide by"
    let obs := x.observations.filterMap fun o =>
      (annual pop o.period.year).bind fun p => if p > 0 then some { o with value := o.value / p }
        else none
    return { x with unit := s!"{x.unit} per person", observations := obs, measure := .level,
                    bounded := false }

/-- Apply a chain of transforms to a series of `indicator`. -/
def applyTransforms (env : Transform.Env) (indicator : Indicator) (s : Series)
    (ts : List Transform) : Except String Transformed :=
  ts.foldlM (Transform.apply env)
    { unit := indicator.unit, observations := s.observations, nominal := indicator.nominal,
      measure := indicator.measure, bounded := indicator.bounded }

end Polity
