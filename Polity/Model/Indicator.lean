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

/-- The shape of the trend an evaluation extends past a reform. -/
inductive TrendModel where
  /-- A straight line: the same change in the unit every year. -/
  | linear
  /-- Constant growth: the same change in percent every year, a straight line through the
  logarithm. Needs positive values. -/
  | exponential
  /-- No trend: the series fluctuates around the mean of the years before. -/
  | level
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

namespace TrendModel

def all : Array TrendModel := #[.linear, .exponential, .level]

protected def toString : TrendModel → String
  | .linear => "linear"
  | .exponential => "exponential"
  | .level => "level"

instance : ToString TrendModel := ⟨TrendModel.toString⟩

def parse? (s : String) : Option TrendModel := all.find? (·.toString == s)

end TrendModel

/-- The trend that suits a kind of quantity: amounts and prices grow by a percentage, shares move
by points, and rates of change and balances have no trend to extend. -/
def Measure.defaultTrend : Measure → TrendModel
  | .level | .index => .exponential
  | .share => .linear
  | .growth | .balance => .level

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
  /-- Whether the values are a part of a whole in percent, so that a trend cannot leave
  0 to 100. -/
  bounded : Bool := false
  /-- The trend model of an evaluation where `measure.defaultTrend` does not suit. -/
  trend : Option TrendModel := none
  /-- Sources, tried in order until one has data for the country. -/
  sources : Array SourceSpec
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
