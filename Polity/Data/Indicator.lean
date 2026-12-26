import Lean.Data.Json
import Polity.I18n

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
  | socialProtection
  | politics
  | safety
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
  /-- The OECD's SDMX API (`sdmx.oecd.org`). -/
  | oecd
  /-- Our World in Data's chart downloads, for datasets it republishes (V-Dem, UNODC, PISA). -/
  | owid
  /-- Reporters Without Borders' World Press Freedom Index. -/
  | rsf
  /-- DAWUM's collection of German election polls. -/
  | dawum
  /-- A `year,value` CSV in the repository, extracted from a publication without an API (a
  spreadsheet, a report). `dataset` is its path, with `{country}` for the country code; filters
  `publisher`, `label` and `url` name the publication it was taken from. -/
  | file
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- One fixed dimension of a multi-dimensional dataset. -/
structure Filter where
  key : String
  value : String
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- Where to fetch an indicator. -/
structure SourceSpec where
  provider : Provider
  /-- The World Bank indicator code, the Eurostat dataset code, or the OECD agency and dataflow
  (`OECD.ELS.JAI,DSD_TAXBEN_IA@DF_IA`). -/
  dataset : String
  /-- Dimensions to fix so that one series remains; the country is added on fetch. For the OECD
  they are the dimensions after the country in the order of the series key, and only the values
  are used. -/
  filters : Array Filter := #[]
  /-- Observations before this year are dropped: values in a currency before the euro, a survey
  that is not comparable. -/
  fromYear : Option Nat := none
  /-- Every value is multiplied by this: `1 / 12` turns an annual amount into a monthly one. -/
  scale : Float := 1
  /-- A dataset of the same provider, read with the same filters, whose values are subtracted
  period by period: Eurostat's immigration `migr_imm8` less its emigration `migr_emi2` is net
  migration. Only periods in both are kept. -/
  minus : Option String := none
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
  /-- Whether every source contributes observations, for a survey published as one dataset per
  wave; otherwise the first source that covers the country is used. An earlier source wins
  where two have the same period. -/
  merge : Bool := false
  /-- The `Family` the indicator belongs to. -/
  family : Option String := none
  /-- The part of the population the indicator describes within its family (`90th percentile`). -/
  group : Option String := none
  /-- Sources, tried in order until one has data for the country. -/
  sources : Array SourceSpec
  /-- Set in a language other than English when the name and description are the English ones,
  not yet translated (`Polity.Catalog.localize`); absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson Indicator :=
  ⟨fun i => Json.withoutNulls ["fallback"] (instToJsonIndicator.toJson i)⟩

/-- Indicators that are the same quantity for different parts of the population: the percentiles
of income, a rate by income quintile. Read together they show a distribution and how it moved. -/
structure Family where
  id : String
  name : String
  description : String
  /-- The indicators, from the bottom of the distribution to the top. -/
  members : Array String
  /-- The indicator for the whole population, if the family has one besides its members. -/
  total : Option String := none
  /-- The member that stands for the family where there is room for one (the median), if one
  can. -/
  headline : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
