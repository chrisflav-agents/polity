import Polity.Data.Period

/-!
# Series

A series is the observations of one indicator for one country, as fetched from one source, with
the provenance needed to cite and refresh it.
-/

namespace Polity

open Lean

structure Observation where
  period : Period
  value : Float
  /-- The provider's status flag (`b` break in series, `p` provisional, `e` estimated, …). -/
  flag : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

/-- A dataset a series is computed from, besides the one `Provenance` names. -/
structure SourceLink where
  /-- The provider's own title of the dataset. -/
  label : String
  /-- The URL the observations were fetched from. -/
  url : String
  /-- When the provider last updated the dataset, as the provider reports it. -/
  updated : Option String := none
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- Where a series came from. -/
structure Provenance where
  provider : String
  dataset : String
  /-- The provider's own title of the dataset. -/
  label : String
  /-- The URL the observations were fetched from. -/
  url : String
  /-- When the provider last updated the dataset, as the provider reports it. -/
  updated : Option String := none
  /-- When the series was fetched (ISO 8601, UTC). -/
  retrievedAt : String
  /-- For a series that is one dataset less another: the dataset subtracted. `label`, `url` and
  `updated` are those of the first. -/
  less : Option SourceLink := none
  deriving Repr, Inhabited, ToJson, FromJson

structure Series where
  country : String
  indicator : String
  frequency : Frequency
  provenance : Provenance
  /-- In chronological order, one per period. -/
  observations : Array Observation
  deriving Repr, Inhabited, ToJson, FromJson

namespace Series

/-- The observation for a period. -/
def find? (s : Series) (p : Period) : Option Observation :=
  s.observations.find? (·.period == p)

/-- The mean of the observations in a calendar year, the annual value of a sub-annual series. -/
def annualValue? (s : Series) (year : Nat) : Option Float :=
  let vs := s.observations.filter (·.period.year == year) |>.map (·.value)
  if vs.isEmpty then none else some (vs.foldl (· + ·) 0 / vs.size.toFloat)

end Series

/-- Sort observations chronologically, keeping the last of several for the same period. -/
def normaliseObservations (obs : Array Observation) : Array Observation :=
  -- `qsort` is not stable: the position breaks ties, so that the last duplicate stays last.
  let indexed := obs.zipIdx.qsort fun (a, i) (b, j) =>
    a.period < b.period || (a.period == b.period && i < j)
  indexed.foldl (init := #[]) fun acc (o, _) =>
    match acc.back? with
    | some last => if last.period == o.period then acc.pop.push o else acc.push o
    | none => acc.push o

/-- The values of `a` less those of `b`, for the periods in both. A flag of either is kept: a
break in one series is a break in the difference. -/
def subtractObservations (a b : Array Observation) : Array Observation :=
  a.filterMap fun o => (b.find? (·.period == o.period)).map fun p =>
    let flag := match o.flag, p.flag with
      | some f, some g => some (f ++ String.ofList (g.toList.filter (!f.contains ·)))
      | some f, none | none, some f => some f
      | none, none => none
    { period := o.period, value := o.value - p.value, flag }

end Polity
