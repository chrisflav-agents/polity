import Lean.Data.Json

/-!
# Indicators

An indicator is a quantity that can be observed for any country — unemployment rate, life
expectancy, government debt. It says what it measures and in which unit, how to read its
direction, and where to get it: a list of sources tried in order, so that a country one provider
does not cover can be served by the next.
-/

namespace Polity

open Lean

/-- The area of state and society an indicator belongs to. -/
inductive Category where
  | economy
  | prices
  | labour
  | income
  | publicFinance
  | demography
  | health
  | housing
  | environment
  | education
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- Which direction of change is an improvement, for colouring changes. -/
inductive Polarity where
  | higherIsBetter
  | lowerIsBetter
  | neutral
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- What kind of quantity an indicator is, which decides how a change of it is expressed. -/
inductive Measure where
  /-- An amount: a change is relative, in percent. -/
  | level
  /-- A share or ratio already in percent or points: a change is in points. -/
  | share
  /-- A rate of change itself (growth, inflation): a change is in points. -/
  | growth
  /-- An index number: a change is relative, in percent. -/
  | index
  /-- A balance that can take either sign (net migration): a change is in its unit. -/
  | balance
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- Whether changes of the measure are best given relative to the starting value. -/
def Measure.relativeChange : Measure → Bool
  | .level | .index => true
  | .share | .growth | .balance => false

/-- A statistical provider with an adapter in `Polity.Ingest`. -/
inductive Provider where
  | worldBank
  | eurostat
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- One fixed dimension of a multi-dimensional dataset. -/
structure Filter where
  key : String
  value : String
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- Where to fetch an indicator. -/
structure SourceSpec where
  provider : Provider
  /-- The World Bank indicator code, or the Eurostat dataset code. -/
  dataset : String
  /-- Dimensions to fix so that one series remains (Eurostat); the country is added on fetch. -/
  filters : Array Filter := #[]
  deriving Repr, Inhabited, ToJson, FromJson

structure Indicator where
  /-- Stable identifier, used in URLs and file names (`unemployment-rate`). -/
  id : String
  name : String
  description : String
  category : Category
  /-- Unit of the values as published (`%`, `EUR`, `years`). -/
  unit : String
  measure : Measure := .level
  /-- Decimals to display. -/
  decimals : Nat := 1
  polarity : Polarity := .neutral
  /-- Whether the values are in current prices and can be deflated (`Transform.real`). -/
  nominal : Bool := false
  /-- Sources, tried in order until one has data for the country. -/
  sources : Array SourceSpec
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
