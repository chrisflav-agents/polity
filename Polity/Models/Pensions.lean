import Polity.Data.Series
import Polity.Data.Country
import Polity.Data.Pension

/-!
# Comparing pension systems

Countries spend very different shares of GDP on pensions mostly because they have different
numbers of old people. Dividing the spending by the old-age dependency ratio of the same year gives
the spending per person of 65 and over, in percent of GDP per person of working age: a figure free
of demography, currency and price levels. Set against what the old get, their income relative to
everyone else's, it says how much public money a country spends for a given standard of living in
old age.

What a contribution buys depends on the return it earns. A pay-as-you-go scheme earns the growth of
the wage bill (Samuelson, Aaron): it is computed here as the average real growth of the
compensation of employees over twenty years. A funded scheme earns the capital market's return. A
stylised working life (`LifeCycle`) turns either into the contribution rate a given pension needs.
-/

namespace Polity.Pensions

open Lean Polity

/-- The stylised working life of the comparison: contributions every year of work, a pension of a
fixed share of the final wage every year of retirement, indexed to wages. -/
structure LifeCycle where
  workingYears : Nat := 45
  retiredYears : Nat := 20
  /-- Real growth of wages per year, in percent. -/
  wageGrowth : Float := 1
  /-- The pension in percent of the final wage. -/
  replacement : Float := 48
  deriving Repr, Inhabited, ToJson, FromJson

namespace LifeCycle

/-- The alternative the analysis sets beside the default: five more years of retirement. An
assumed case to show how much the result depends on the parameters, not a forecast. -/
def longerRetirement : LifeCycle := { retiredYears := 25 }

private def pow (x : Float) (n : Nat) : Float := Float.pow x n.toFloat

/-- The value at retirement of contributing the whole wage every working year, in final wages,
compounded at the real return `r` (percent). -/
def contributed (l : LifeCycle) (r : Float) : Float :=
  let g := 1 + l.wageGrowth / 100
  let n := l.workingYears
  let first := (List.range n).foldl (fun acc k => acc + pow g k * pow (1 + r / 100) (n - 1 - k)) 0
  first / pow g (n - 1)

/-- The value at retirement of a pension of the whole final wage, discounted at `r`. -/
def paidOut (l : LifeCycle) (r : Float) : Float :=
  let g := 1 + l.wageGrowth / 100
  (List.range l.retiredYears).foldl (fun acc j => acc + pow g (j + 1) / pow (1 + r / 100) j) 0

/-- The contribution rate, in percent of the wage, that pays for the pension at the return `r`. -/
def contributionRate (l : LifeCycle) (r : Float) : Float :=
  l.replacement * l.paidOut r / l.contributed r

/-- The pension paid per unit contributed at the return `r`, both summed in real terms without
discounting: what a contributor gets back for each euro paid in. -/
def pensionPerUnit (l : LifeCycle) (r : Float) : Float :=
  let g := 1 + l.wageGrowth / 100
  let wages := (List.range l.workingYears).foldl (fun acc k => acc + pow g k) 0
  let pensions := (List.range l.retiredYears).foldl
    (fun acc j => acc + pow g (l.workingYears - 1 + j + 1)) 0
  l.replacement * pensions / (l.contributionRate r * wages)

end LifeCycle

/-- One point of the contribution rate a pension needs, by real return. -/
structure CurvePoint where
  realReturn : Float
  contributionRate : Float
  pensionPerUnit : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- The curve from 0% to 6% real return, in half-percent steps. -/
def curve (l : LifeCycle) : Array CurvePoint :=
  (List.range 13).toArray.map fun i =>
    let r := i.toFloat / 2
    { realReturn := r, contributionRate := l.contributionRate r,
      pensionPerUnit := l.pensionPerUnit r }

/-- A return with what it means over the working life. -/
structure ReturnView where
  entry : RealReturn
  /-- The contribution rate the `LifeCycle` pension needs at this return. -/
  contributionRate : Float
  pensionPerUnit : Float
  deriving Repr, Inhabited, ToJson, FromJson

def ReturnView.of (l : LifeCycle) (r : RealReturn) : ReturnView :=
  { entry := r, contributionRate := l.contributionRate r.value,
    pensionPerUnit := l.pensionPerUnit r.value }

/-- The observations of a series in a year. -/
def valueIn (s : Series) (year : Nat) : Option Float := s.annualValue? year

/-- The value nearest to `year`, at most `slack` years away; the later one on a tie. -/
def valueNear (s : Series) (year slack : Nat) : Option (Nat × Float) := Id.run do
  for d in List.range (slack + 1) do
    if let some v := s.annualValue? (year + d) then return some (year + d, v)
    if d > 0 && d ≤ year then
      if let some v := s.annualValue? (year - d) then return some (year - d, v)
  return none

/-- The latest year with an observation, and its annual value. -/
def latest (s : Series) : Option (Nat × Float) := do
  let o ← s.observations.back?
  return (o.period.year, ← s.annualValue? o.period.year)

/-- `num` in percent of `den`, in the latest year both have. -/
def latestRatio (num den : Series) : Option (Nat × Float) :=
  num.observations.reverse.findSome? fun o => do
    let y := o.period.year
    let n ← num.annualValue? y
    let d ← den.annualValue? y
    if d > 0 then some (y, n / d * 100) else none

/-- The average real growth of a nominal series from the level of `first` to that of `last`, in
percent a year. -/
def realGrowthBetween (nominal cpi : Series) (first last : Nat) : Option Float := do
  guard (last > first)
  let v0 ← nominal.annualValue? first
  let v1 ← nominal.annualValue? last
  let p0 ← cpi.annualValue? first
  let p1 ← cpi.annualValue? last
  guard (v0 > 0 && p0 > 0 && p1 > 0)
  let factor := (v1 / p1) / (v0 / p0)
  return (Float.pow factor (1 / (last - first).toFloat) - 1) * 100

/-- The average real growth of a nominal series over `years` up to the last year both it and the
price index have, and no later than `endYear` if given, in percent a year. The result is the year
of the first level, the year of the last and the growth: over 2004–2024 it is the growth of the
twenty years 2005 to 2024. -/
def realGrowth (nominal cpi : Series) (years : Nat := 20) (endYear : Option Nat := none) :
    Option (Nat × Nat × Float) := do
  let common := nominal.observations.filterMap fun o =>
    let y := o.period.year
    if (cpi.annualValue? y).isSome && endYear.all (y ≤ ·) then some y else none
  let last ← common.back?
  guard (years > 0 && last ≥ years)
  let first := last - years
  return (first, last, ← realGrowthBetween nominal cpi first last)

/-- The indicators the comparison reads. -/
def publicSpendingId : String := "public-pension-spending"
def privateSpendingId : String := "private-pension-spending"
def dependencyId : String := "old-age-dependency"
def relativeIncomeId : String := "old-age-relative-income"
def medianIncomeId : String := "median-income-oecd"
def medianIncomeOldId : String := "median-income-66"
def povertyId : String := "old-age-poverty"
def replacementId : String := "pension-replacement-rate"
def replacementVoluntaryId : String := "pension-replacement-rate-voluntary"
def assetsId : String := "pension-assets"
def wageBillId : String := "compensation-of-employees"
def cpiId : String := "cpi"
def gdpId : String := "gdp-current"
def gniId : String := "gni-current"
/-- The average wage per full-time job: it splits the growth of total wages into wages and jobs. -/
def averageWageId : String := "average-wage"
/-- The sources of the income of the old, in the order they are stacked. -/
def incomeSourceIds : Array String :=
  #["old-age-income-public", "old-age-income-occupational", "old-age-income-capital",
    "old-age-income-work"]

def indicatorIds : Array String :=
  #[publicSpendingId, privateSpendingId, dependencyId, relativeIncomeId, medianIncomeOldId,
    medianIncomeId, povertyId,
    replacementId, replacementVoluntaryId, assetsId, wageBillId, gdpId, gniId] ++ incomeSourceIds

/-- A value with the year it is of. -/
structure Dated where
  year : Nat
  value : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- The shares of the income of the old by source, all of one year. -/
structure IncomeShares where
  year : Nat
  /-- In the order of `incomeSourceIds`, in percent of gross income. -/
  shares : Array Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- One country's pension system, normalised. -/
structure CountryPensions where
  country : String
  name : String
  /-- Public pension spending in % of GDP, in the latest year published: the year the costs are
  normalised in. -/
  publicSpending : Option Dated := none
  /-- Private old-age benefits in % of GDP, in the year of the public spending or near it. -/
  privateSpending : Option Dated := none
  /-- People 65+ per 100 aged 15–64, in the year of the public spending. -/
  dependency : Option Float := none
  /-- GDP over gross national income, in the year of the public spending: it turns a share of GDP
  into a share of GNI. Above 1 where profits or commuters' wages leave the country. -/
  gdpToGni : Option Float := none
  /-- Public pension spending per person 65+, in % of GNI per person aged 15–64. -/
  publicCost : Option Float := none
  /-- Public and private spending per person 65+, in % of GNI per person aged 15–64. -/
  totalCost : Option Float := none
  /-- Disposable income of people 66+ in % of the whole population's. -/
  relativeIncome : Option Dated := none
  /-- The median disposable income of people over 65 in % of the median of the whole population:
  where the middle of the old stands, unmoved by the richest. -/
  medianIncome : Option Dated := none
  /-- Share of people 66+ below half the median income. -/
  poverty : Option Dated := none
  replacement : Option Float := none
  replacementVoluntary : Option Float := none
  /-- Pension assets in % of GDP. -/
  assets : Option Dated := none
  /-- Shares of the gross income of people 66+, in the latest year that has all of them. -/
  incomeSources : Option IncomeShares := none
  /-- Mandatory contribution rate at average earnings. -/
  contribution : Option ContributionRate := none
  /-- Public cost for each point of relative income, times 100: what the state spends for a given
  standard of living in old age. -/
  costPerIncomePoint : Option Float := none
  /-- The real growth of the wage bill over twenty years: the return of a pay-as-you-go scheme. -/
  wageBillReturn : Option RealReturn := none
  deriving Repr, Inhabited, ToJson, FromJson

/-- The median of each figure over the countries that have it. -/
structure Medians where
  publicCost : Option Float
  totalCost : Option Float
  relativeIncome : Option Float
  medianIncome : Option Float
  poverty : Option Float
  replacement : Option Float
  assets : Option Float
  contribution : Option Float
  costPerIncomePoint : Option Float
  wageBillReturn : Option Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- A year of a statutory scheme's accounts, with the state's share of the spending. -/
structure AccountsView where
  accounts : PensionAccounts
  /-- State funds in percent of the expenditure. -/
  stateShare : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- Where an indicator of the comparison comes from. -/
structure IndicatorSource where
  indicator : String
  provenance : Provenance
  deriving Repr, Inhabited, ToJson, FromJson

/-- The pension systems of all countries, read from one country's point of view. -/
structure PensionComparison where
  /-- The country the comparison is read for. -/
  country : String
  lifeCycle : LifeCycle
  countries : Array CountryPensions
  medians : Medians
  /-- Returns from publications and of the wage bills, with the contribution rate each needs. -/
  returns : Array ReturnView
  taxFinancing : Array TaxFinancing
  /-- The accounts of the country's statutory scheme, if recorded. -/
  accounts : Array AccountsView
  curve : Array CurvePoint
  /-- The countries no other country beats on both public cost and the income of the old,
  cheapest first. -/
  publicFrontier : Array String
  /-- The same, with private pension spending counted in the cost. -/
  totalFrontier : Array String
  /-- The frontiers against the median income of the old instead of the average. -/
  publicMedianFrontier : Array String
  totalMedianFrontier : Array String
  sources : Array IndicatorSource
  deriving Repr, Inhabited, ToJson, FromJson

def median (xs : Array Float) : Option Float :=
  let s := xs.qsort (· < ·)
  if s.isEmpty then none
  else if s.size % 2 == 1 then s[s.size / 2]?
  else some ((s[s.size / 2 - 1]! + s[s.size / 2]!) / 2)

/-- The points that no other point dominates: none costs as little or less with an outcome as good
or better, one of the two strictly. Each point is `(id, cost, outcome)`; the result is ordered by
cost, so along it the outcome rises. -/
def frontier (points : Array (String × Float × Float)) : Array String :=
  let dominates (a b : String × Float × Float) : Bool :=
    a.2.1 ≤ b.2.1 && a.2.2 ≥ b.2.2 && (a.2.1 < b.2.1 || a.2.2 > b.2.2)
  let kept := points.filter fun p => !points.any (dominates · p)
  (kept.qsort fun a b => a.2.1 < b.2.1 || (a.2.1 == b.2.1 && a.1 < b.1)).map (·.1)

/-- The frontier of cost against an outcome, each read from a country's figures. -/
def costFrontier (rows : Array CountryPensions) (cost outcome : CountryPensions → Option Float) :
    Array String :=
  frontier <| rows.filterMap fun r => do
    return (r.country, ← cost r, ← outcome r)

/-- The figures of one country. `find` looks up a series by indicator. -/
def countryPensions (c : Country) (find : String → Option Series)
    (rates : Array ContributionRate) (wageBillEnd : Option Nat := none) : CountryPensions :=
    Id.run do
  let dated (id : String) : Option Dated :=
    (find id >>= latest).map fun (year, value) => { year, value }
  let latestValue (id : String) : Option Float := (dated id).map (·.value)
  let pub := dated publicSpendingId
  let near (id : String) : Option Dated := do
    let p ← pub
    let (year, value) ← valueNear (← find id) p.year 2
    return { year, value }
  let priv := near privateSpendingId
  let dep := (near dependencyId).map (·.value)
  -- GDP and GNI of one and the same year, so that prices and the currency cancel.
  let gdpToGni := do
    let p ← pub
    let (year, gdp) ← valueNear (← find gdpId) p.year 2
    let (_, gni) ← valueNear (← find gniId) year 0
    if gni > 0 then some (gdp / gni) else none
  -- Spending in % of GDP, per old person, in % of GNI per person of working age.
  let perOld (spending : Float) : Option Float := do
    let d ← dep
    let r ← gdpToGni
    if d > 0 then some (spending * r / d * 100) else none
  let publicCost := pub.bind (perOld ·.value)
  let totalCost := do perOld ((← pub).value + (← priv).value)
  let income := dated relativeIncomeId
  let medianIncome := do
    let (year, value) ← latestRatio (← find medianIncomeOldId) (← find medianIncomeId)
    return { year, value }
  let costPerIncomePoint := do
    let i ← income
    if i.value > 0 then some ((← publicCost) / i.value * 100) else none
  let wageBillReturn := do
    let comp ← find wageBillId
    let (first, last, value) ← realGrowth comp (← find cpiId) 20 wageBillEnd
    return { id := s!"{c.code.toLower}-wage-bill", country := c.code,
             scheme := "Growth of total wages", financing := .payAsYouGo, value,
             period := s!"{first + 1}–{last}",
             note := some "All wages paid in the country, with employers' contributions, after \
               consumer price inflation.",
             source := { label := comp.provenance.label, url := comp.provenance.url } }
  -- All four sources of one year: a source missing in that year is not counted as nothing.
  let incomeSources := do
    let series ← incomeSourceIds.mapM find
    let years := series[0]!.observations.reverse.map (·.period.year)
    years.findSome? fun y => do
      return { year := y, shares := ← series.mapM (·.annualValue? y) }
  return { country := c.code, name := c.name, publicSpending := pub, privateSpending := priv,
           dependency := dep, gdpToGni, publicCost, totalCost, relativeIncome := income,
           medianIncome,
           poverty := dated povertyId, replacement := latestValue replacementId,
           replacementVoluntary := latestValue replacementVoluntaryId,
           assets := dated assetsId,
           incomeSources,
           contribution := rates.find? (·.country == c.code), costPerIncomePoint,
           wageBillReturn }

def medians (rows : Array CountryPensions) : Medians :=
  let m (f : CountryPensions → Option Float) := median (rows.filterMap f)
  { publicCost := m (·.publicCost), totalCost := m (·.totalCost),
    relativeIncome := m (·.relativeIncome.map (·.value)),
    medianIncome := m (·.medianIncome.map (·.value)), poverty := m (·.poverty.map (·.value)),
    replacement := m (·.replacement), assets := m (·.assets.map (·.value)),
    contribution := m (·.contribution.map (·.effective)),
    costPerIncomePoint := m (·.costPerIncomePoint),
    wageBillReturn := m (·.wageBillReturn.map (·.value)) }

/-- The comparison read for `focus`, over `countries`. `find` looks up a country's series. -/
def compare (focus : String) (countries : Array Country)
    (find : String → String → Option Series) (rates : Array ContributionRate)
    (returns : Array RealReturn) (taxes : Array TaxFinancing)
    (accounts : Array PensionAccounts) (l : LifeCycle := {}) (wageBillEnd : Option Nat := none) :
    PensionComparison :=
  let rows := countries.map fun c => countryPensions c (find c.code) rates wageBillEnd
  let wageBills := rows.filterMap (·.wageBillReturn)
  let mean (r : CountryPensions) := r.relativeIncome.map (·.value)
  let middle (r : CountryPensions) := r.medianIncome.map (·.value)
  let sources := indicatorIds.filterMap fun id =>
    let s := (find focus id).orElse fun _ => countries.findSome? fun c => find c.code id
    s.map fun s => { indicator := id, provenance := s.provenance }
  { country := focus, lifeCycle := l, countries := rows, medians := medians rows,
    returns := (returns ++ wageBills).map (ReturnView.of l),
    taxFinancing := taxes,
    accounts := (accounts.filter (·.country == focus)).map fun a =>
      { accounts := a,
        stateShare := if a.expenditure > 0 then a.stateFunds / a.expenditure * 100 else 0 },
    curve := curve l,
    publicFrontier := costFrontier rows (·.publicCost) mean,
    totalFrontier := costFrontier rows (·.totalCost) mean,
    publicMedianFrontier := costFrontier rows (·.publicCost) middle,
    totalMedianFrontier := costFrontier rows (·.totalCost) middle, sources }

end Polity.Pensions
