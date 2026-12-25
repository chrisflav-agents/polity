import Polity.Api.TypeScript
import Polity.Data.Types
import Polity.Models

/-!
# API types

The shapes the API answers with, beyond the model's own, and the TypeScript declarations of all of
them.
-/

namespace Polity.Api

open Lean Polity

/-- What exists: every country, indicator and family of indicators. -/
structure CatalogResponse where
  countries : Array Country
  indicators : Array Indicator
  families : Array Family
  deriving Repr, ToJson, FromJson

/-- Everything about one country, untransformed: the overview's data in one request. -/
structure CountryOverview where
  country : Country
  series : Array Series
  reforms : Array Reform
  deriving Repr, ToJson, FromJson

/-- A series after a chain of transforms. -/
structure SeriesView where
  country : String
  indicator : String
  /-- Unit of the observations after the transforms. -/
  unit : String
  /-- The transform chain as in the query, empty for the series as published. -/
  transforms : String
  /-- Whether the values are still in current prices. -/
  nominal : Bool
  frequency : Frequency
  provenance : Provenance
  observations : Array Observation
  deriving Repr, ToJson, FromJson

/-- One indicator in two years: how things changed. -/
structure YearComparison where
  indicator : String
  /-- The year actually compared from: the one asked for, or the nearest with data. -/
  fromYear : Option Nat := none
  fromValue : Option Float := none
  toYear : Option Nat := none
  toValue : Option Float := none
  /-- `toValue - fromValue`, in the indicator's unit. -/
  change : Option Float := none
  /-- Relative change in percent, for levels and indices; rates change in points (`change`). -/
  pctChange : Option Float := none
  /-- Relative change after deflating both values to the prices of `toYear`, for nominal
  indicators. -/
  realPctChange : Option Float := none
  deriving Repr, ToJson, FromJson

/-- A reform with its evaluation against each indicator it names that has data. -/
structure ReformDetail where
  reform : Reform
  evaluations : Array Evaluation
  /-- The evaluations of the reform's comparisons of a targeted group with another, by id. -/
  comparisons : Array Evaluation
  /-- Indicators the reform names that have no series for the country. -/
  missing : Array String
  deriving Repr, ToJson, FromJson

/-- The crises of a country, counted by the rule of their domain, and how often they came. -/
structure CrisisOverview where
  criteria : Array CrisisCriterion
  /-- Every crisis counted, by the year it began. -/
  episodes : Array CrisisEpisode
  /-- The domains in crisis in each year from the first counted to `throughYear`. -/
  years : Array CrisisYear
  decades : Array CrisisDecade
  /-- The first year economic crises can be found in: from when both series have data. -/
  economyFrom : Option Nat := none
  /-- The last year counted. -/
  throughYear : Nat
  deriving Repr, ToJson, FromJson

/-- The body of every error response. -/
structure ApiError where
  error : String
  deriving Repr, ToJson, FromJson

instance : Ts.Custom Period := ⟨"string"⟩
instance : Ts.Custom Lean.Json := ⟨"unknown"⟩

end Polity.Api
