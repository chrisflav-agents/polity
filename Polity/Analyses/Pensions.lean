import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Pensions across countries

The figures of the analysis, then its text. Every figure reads the series it needs through
`Calc`, so that its trace lists exactly those.
-/

namespace Polity.Analyses.Pensions

open Polity Pensions

/-- The country the analysis is written from. -/
def focus : String := "DE"

def focusName : String := ((Catalog.country? focus).map (·.name)).getD focus

/-- The series of the cost of pensions per old person. -/
def costIds : Array String := #[publicSpendingId, privateSpendingId, dependencyId, gdpId, gniId]

/-- The pension comparison, reading only the indicators given. -/
def comparison (ids : Array String) : Calc PensionComparison := do
  let find ← Calc.finder (Catalog.countries.map (·.code)) ids
  return Pensions.compare focus Catalog.countries find Catalog.contributionRates
    Catalog.realReturns Catalog.taxFinancing Catalog.pensionAccounts

/-- Record how the cost per old person is made. -/
def costSteps (withPrivate : Bool) : Calc Unit := do
  let what := if withPrivate then "State and private pension spending" else "State pension spending"
  Calc.uses Models.costPerOldPerson
    s!"{what}, in % of GDP, divided by the old-age dependency ratio of the same year (or up to \
      two years away) and multiplied by GDP over national income of that year."
    (some "cost = spending × GDP ÷ GNI ÷ (people 65+ ÷ people 15–64) × 100")

/-- The cost of pensions per old person against an outcome, by country, with the frontier. -/
def costOutcome (title : String) (withPrivate : Bool) (outcomeId : Array String)
    (outcome : CountryPensions → Option Dated) (what yUnit : String) : Calc Figure := do
  let p ← comparison (costIds ++ outcomeId)
  costSteps withPrivate
  let cost (r : CountryPensions) := if withPrivate then r.totalCost else r.publicCost
  let rows := p.countries.filter fun r => (cost r).isSome && (outcome r).isSome
  Calc.step s!"Took the latest {what} income of people over 65 relative to everyone's."
  Calc.uses Models.costFrontier
    "Marked the countries no other country beats on both a lower cost and a higher income."
  let frontier := costFrontier rows cost (fun r => (outcome r).map (·.value))
  Calc.uses Models.median "Drew the medians of both measures as dashed lines."
  let median' (f : CountryPensions → Option Float) := median (rows.filterMap f)
  let missing := p.countries.filter fun r => (cost r).isNone || (outcome r).isNone
  unless missing.isEmpty do
    Calc.note s!"Left out for want of data: {", ".intercalate (missing.map (·.name)).toList}."
  return {
    title, kind := .scatter, decimals := 1,
    xUnit := "spending per person 65+, % of national income per person 15–64", yUnit,
    points := rows.map fun r =>
      let o := (outcome r).get!
      { id := r.country, label := r.country, name := r.name, x := (cost r).get!, y := o.value,
        emphasis := r.country == focus,
        detail := #[
          s!"Income of the old: {formatNumber o.value}% of the {what} for all ages ({o.year})",
          s!"State spending {formatOpt (r.publicSpending.map (·.value))}% of GDP \
            ({(r.publicSpending.map (toString ·.year)).getD "–"}); GDP {formatOpt r.gdpToGni 2} × \
            national income; {formatOpt r.dependency 0} people 65+ per 100 aged 15–64"] },
    frontier, xReference := median' cost, yReference := median' fun r => (outcome r).map (·.value) }

def costAverage : Calc Figure :=
  costOutcome "State pensions and the average income of the old" false #[relativeIncomeId]
    (·.relativeIncome) "average" "average income of people 66+, % of the average for all ages"

def costMedian : Calc Figure :=
  costOutcome "State pensions and the median income of the old" false
    #[medianIncomeId, medianIncomeOldId] (·.medianIncome) "median"
    "median income of people over 65, % of the median for all ages"

def costTotalAverage : Calc Figure :=
  costOutcome "State and private pensions and the average income of the old" true
    #[relativeIncomeId] (·.relativeIncome) "average"
    "average income of people 66+, % of the average for all ages"

/-- The cost per old person in the focus country. -/
def focusCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps false
  let r ← Calc.need s!"pension cost for {focus}" (p.countries.find? (·.country == focus))
  return { value := ← Calc.need "pension cost" r.publicCost, decimals := 0, unit := "%" }

def medianCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps false
  Calc.uses Models.median "Took the median over the countries."
  return { value := ← Calc.need "median cost" p.medians.publicCost, decimals := 0, unit := "%" }

def countryCount : Calc Quantity := do
  let p ← comparison costIds
  Calc.step "Counted the countries with a cost per old person."
  return { value := (p.countries.filter (·.publicCost.isSome)).size.toFloat, decimals := 0 }

def focusTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  let r ← Calc.need s!"pension cost for {focus}" (p.countries.find? (·.country == focus))
  return { value := ← Calc.need "total pension cost" r.totalCost, decimals := 0, unit := "%" }

def medianTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.uses Models.median "Took the median over the countries."
  return { value := ← Calc.need "median cost" p.medians.totalCost, decimals := 0, unit := "%" }

def focusIncome : Calc Quantity := do
  let p ← comparison #[relativeIncomeId]
  Calc.step "Took the latest average income of people 66+ relative to everyone's."
  let r ← Calc.need s!"pensions of {focus}" (p.countries.find? (·.country == focus))
  return { value := (← Calc.need "income of the old" r.relativeIncome).value, unit := "%" }

def focusMedianIncome : Calc Quantity := do
  let p ← comparison #[medianIncomeId, medianIncomeOldId]
  Calc.step "Divided the median income of people over 65 by the median of all ages, in the \
    latest year with both." (some "median income 65+ ÷ median income of all ages × 100")
  let r ← Calc.need s!"pensions of {focus}" (p.countries.find? (·.country == focus))
  return { value := (← Calc.need "median income of the old" r.medianIncome).value, unit := "%" }

/-- Where the income of people 66+ comes from, by country. -/
def incomeSources : Calc Figure := do
  let p ← comparison incomeSourceIds
  Calc.step "Took each source's share of the income before tax of people 66+, scaled so that \
    the four add up to 100."
  let names := #["State pensions and benefits", "Workplace pensions", "Savings and \
    property", "Work"]
  let rows := p.countries.filter (·.incomeSources[0]!.isSome)
  let rows := rows.qsort fun a b => a.incomeSources[0]!.getD 0 > b.incomeSources[0]!.getD 0
  return {
    title := "Where the income of the old comes from", kind := .bars, decimals := 0,
    xUnit := "% of income before tax of people 66+", max := some 100,
    segments := names.zipIdx.map fun (name, i) => { name, color := s!"--cat-{i + 1}" },
    rows := rows.map fun r =>
      let vs := r.incomeSources.map (·.getD 0)
      let sum := vs.foldl (· + ·) 0
      let sum := if sum > 0 then sum else 100
      { id := r.country, label := r.name, values := vs.map (· / sum * 100),
        note := some s!"{formatOpt r.incomeSources[0]! 0}% \
          public", emphasis := r.country == focus } }

/-- Pension savings by country. -/
def savings : Calc Figure := do
  let p ← comparison #[assetsId]
  Calc.step "Took the latest pension savings in % of GDP."
  Calc.uses Models.median "Drew the median as a dashed line."
  let rows := p.countries.filter (·.assets.isSome)
  let rows := rows.qsort fun a b => a.assets.get!.value > b.assets.get!.value
  return {
    title := "Pension savings", kind := .bars, decimals := 0, xUnit := "% of GDP",
    xReference := p.medians.assets,
    rows := rows.map fun r =>
      let a := r.assets.get!
      { id := r.country, label := r.name, values := #[a.value],
        note := some s!"{formatNumber a.value 0}% ({a.year})", emphasis := r.country == focus } }

/-- The contribution the model pension needs, by real return. -/
def contributionCurve : Calc Figure := do
  let l : LifeCycle := {}
  Calc.uses Models.lifeCycle
    s!"Computed the contribution rate a pension of {formatNumber l.replacement 0}% of the last \
      wage \
      needs, for {l.workingYears} years of work and {l.retiredYears} of retirement, with wages \
      rising {formatNumber l.wageGrowth}% a year above inflation, at returns from 0% to 6%."
    (some "contribution rate = replacement × P(r) ÷ C(r)")
  return {
    title := "The contribution a pension needs, by the return it earns", kind := .line,
    decimals := 1, xUnit := "return above inflation, % a year", yUnit := "contribution, % of wage",
    lines := #[{ id := "curve", name := "Contribution needed", points := (curve l).map fun c =>
      { t := c.realReturn, v := c.contributionRate,
        period := s!"{formatNumber c.realReturn}%" } }] }

def financingColor : Financing → String
  | .payAsYouGo => "--cat-2"
  | .funded => "--cat-3"
  | .reserveFund => "--cat-4"

def financingName : Financing → String
  | .payAsYouGo => "Paid from current wages"
  | .funded => "Saved and invested"
  | .reserveFund => "State reserve fund"

/-- Past real returns of pension schemes, with the wage-bill return of the focus country. -/
def pastReturns : Calc Figure := do
  let p ← comparison #[wageBillId, cpiId]
  Calc.step "Took the average yearly returns above inflation that the schemes and funds report."
  for r in Catalog.realReturns do Calc.cite r.source
  Calc.uses Models.wageBillReturn
    s!"For {focusName}, computed the growth of total wages above inflation over twenty years."
    (some "((W_last ÷ P_last) ÷ (W_first ÷ P_first))^(1 ÷ 20) − 1")
  Calc.note "Markets can fall: past returns promise nothing."
  let own := p.returns.filter (·.entry.id == s!"{focus.toLower}-wage-bill")
  let curated := p.returns.filter (!·.entry.id.endsWith "-wage-bill")
  let rows := (curated ++ own).qsort (·.entry.value < ·.entry.value)
  return {
    title := "Past returns above inflation", kind := .bars, decimals := 1,
    xUnit := "% a year above inflation",
    segments := #[.payAsYouGo, .funded, .reserveFund].map fun f =>
      { name := financingName f, color := financingColor f },
    rows := rows.map fun r =>
      { id := r.entry.id, label := s!"{r.entry.country}: \
        {r.entry.scheme}", values := #[r.entry.value],
        note := some s!"{formatNumber r.entry.value}% ({r.entry.period})",
        color := some (if r.entry.country == focus then "--series"
          else financingColor r.entry.financing),
        emphasis := r.entry.country == focus } }

/-- The growth of total wages above inflation, by country. -/
def wageBillReturns : Calc Figure := do
  let p ← comparison #[wageBillId, cpiId]
  Calc.uses Models.wageBillReturn
    "Computed the growth of total wages above inflation over twenty years, country by country."
    (some "((W_last ÷ P_last) ÷ (W_first ÷ P_first))^(1 ÷ 20) − 1")
  Calc.uses Models.median "Drew the median as a dashed line."
  let rows := p.countries.filterMap fun r => r.wageBillReturn.map (r, ·)
  let rows := rows.qsort (·.2.value > ·.2.value)
  return {
    title := "What paying from current wages earns", kind := .bars, decimals := 1,
    xUnit := "growth of total wages above inflation, % a \
      year", xReference := p.medians.wageBillReturn,
    rows := rows.map fun (c, r) =>
      { id := c.country, label := c.name, values := #[r.value],
        note := some s!"{formatNumber r.value}% ({r.period})", emphasis := c.country == focus } }

def contributionAtWages : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  Calc.uses Models.wageBillReturn s!"Computed the growth of total wages in {focusName}."
  Calc.uses Models.lifeCycle "Computed the contribution rate the model pension needs at it."
  let r ← Calc.need "wage-bill \
    return" (p.returns.find? (·.entry.id == s!"{focus.toLower}-wage-bill"))
  return { value := r.contributionRate, decimals := 0, unit := "%" }

def focusWageGrowth : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  Calc.uses Models.wageBillReturn s!"Computed the growth of total wages in {focusName}."
  let r ← Calc.need "wage-bill \
    return" (p.returns.find? (·.entry.id == s!"{focus.toLower}-wage-bill"))
  return { value := r.entry.value, unit := "%" }

def contributionAtCpp : Calc Quantity := do
  let p ← comparison #[]
  let r ← Calc.need "the return of Canada's pension fund" (p.returns.find? (·.entry.id == "ca-cpp"))
  Calc.cite r.entry.source
  Calc.uses Models.lifeCycle "Computed the contribution rate the model pension needs at the \
    return of Canada's pension fund."
  return { value := r.contributionRate, decimals := 0, unit := "%" }

/-- How much of state pension schemes general taxes pay. -/
def taxShares : Calc Figure := do
  Calc.step "Took the share of each scheme's spending paid from general taxes, from the schemes' \
    accounts."
  for t in Catalog.taxFinancing do Calc.cite t.source
  Calc.note "The schemes cover different things: the notes say what."
  let rows := Catalog.taxFinancing.qsort (·.share > ·.share)
  let name (c : String) := ((Catalog.country? c).map (·.name)).getD c
  return {
    title := "Paid from taxes", kind := .bars, decimals := 1, xUnit := "% paid from general taxes",
    rows := rows.map fun t =>
      { id := s!"{t.country}-{t.scheme}", label := s!"{name t.country}: {t.scheme}",
        values := #[t.share], note := some s!"{formatNumber t.share}% ({t.year})",
        emphasis := t.country == focus } }

/-- The accounts of the statutory scheme of the focus country. -/
def accounts : Calc Figure := do
  let rows := Catalog.pensionAccounts.filter (·.country == focus)
  Calc.step "Took contributions, state funds and spending from the scheme's accounts, and divided \
    state funds by spending." (some "state share = state funds ÷ spending × 100")
  for a in rows do Calc.cite a.source
  let cell (v : Float) (d : Nat := 1) : Cell := { text := formatNumber v d, value := some v }
  return {
    title := s!"The statutory pension scheme of {focusName}, billions", kind := .table,
    columns := #["Year", "Contributions", "State funds", "Spending", "State share, %"],
    cells := rows.map fun a =>
      #[{ text := toString a.year }, cell a.contributions, cell a.stateFunds, cell a.expenditure,
        cell (if a.expenditure > 0 then a.stateFunds / a.expenditure * 100 else 0)] }

def stateShare : Calc Quantity := do
  let a ← Calc.need "pension accounts" (Catalog.pensionAccounts.filter (·.country == focus)).back?
  Calc.cite a.source
  Calc.step s!"Divided the state funds of {a.year} by the spending of that year."
    (some "state funds ÷ spending × 100")
  return { value := a.stateFunds / a.expenditure * 100, unit := "%" }

/-- Every figure of every country, in one table. -/
def allCountries : Calc Figure := do
  let p ← comparison (costIds ++ #[relativeIncomeId, povertyId, replacementId,
    replacementVoluntaryId, assetsId, wageBillId, cpiId])
  costSteps false
  Calc.uses Models.wageBillReturn "Computed the growth of total wages above inflation."
  Calc.step "Took the mandatory contribution rates of 2024 from the OECD's table."
  for r in Catalog.contributionRates.toList.take 1 do Calc.cite r.source
  Calc.step "Divided the cost per old person by the income of the old: the cost per point of \
    income." (some "cost per point = cost ÷ income of people 66+ × 100")
  let rows := p.countries.qsort fun a b => a.publicCost.getD 1e9 < b.publicCost.getD 1e9
  let cell (v : Option Float) (d : Nat := 1) : Cell := { text := formatOpt v d, value := v }
  let m := p.medians
  return {
    title := "All countries", kind := .table,
    columns := #["Country", "Cost to the state per person 65+", "With private", "Income 66+",
      "Poverty 66+", "Pension, % of last wage", "With voluntary", "Contribution",
      "Savings, % GDP", "Growth of total wages", "Cost per point of income"],
    cells := rows.map (fun r =>
      #[{ text := r.name }, cell r.publicCost, cell r.totalCost,
        cell (r.relativeIncome.map (·.value)), cell (r.poverty.map (·.value)), cell r.replacement,
        cell r.replacementVoluntary, cell (r.contribution.map (·.effective)),
        cell (r.assets.map (·.value)) 0, cell (r.wageBillReturn.map (·.value)),
        cell r.costPerIncomePoint]) ++
      #[#[{ text := "Median" }, cell m.publicCost, cell m.totalCost, cell m.relativeIncome,
        cell m.poverty, cell m.replacement, { text := "–" }, cell m.contribution, cell m.assets 0,
        cell m.wageBillReturn, cell m.costPerIncomePoint]] }

end Polity.Analyses.Pensions

open Polity Polity.Doc Polity.Analyses.Pensions

def Polity.Analyses.Pensions.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Pensions across countries" =>
%%%
slug := "pensions"
date := "2026-12-20"
summary := "What countries spend on pensions for each old person, what the old get for it, and what a contribution earns when it is paid from current wages or saved and invested."
tags := #["pensions", "public finances", "Germany"]
%%%

For each person of 65 and over, the German state spends {value focusCost}[] of the national income per person of working age. The median of the {value countryCount}[] countries is {value medianCost}[]. Counting private pensions too, it is {value focusTotalCost}[] against {value medianTotalCost}[].

Counting per old person takes out the age of the population; measuring against national income takes out differences in wealth and prices. How this is done is set out under {model "cost-per-old-person"}[the cost per old person].

# Cost and outcome

Further left, pensions cost less for each old person. Higher up, the old have more income compared with all ages: income after tax and benefits, adjusted for household size. Dashed lines mark the medians. The solid line is the {model "cost-frontier"}[frontier]: it joins the countries that no other country beats on both cost and income, so along it more income for the old costs more.

In Germany the average income of the old is {value focusIncome}[] of the average for all ages.

:::figure costAverage
State pension spending per person 65+ and the average income of people 66+, by country.
:::

The richest of the old pull up their average income; the median shows where the middle stands. In Germany the median income of the old is {value focusMedianIncome}[] of the median for all ages.

:::figure costMedian
State pension spending per person 65+ and the median income of people over 65, by country.
:::

Where workplace pensions and private savings are large, as in the Netherlands, Denmark or Switzerland, the state's spending tells only part of the story. Counting private pension spending too moves these countries to the right.

:::figure costTotalAverage
State and private pension spending per person 65+ and the average income of people 66+, by country.
:::

# Where the income of the old comes from

Where workplace pensions and savings provide much of the income of the old, the state pays less for the same standard of living: part of each pension is what savings earned.

:::figure incomeSources
Sources of the income before tax of people aged 66 and over, by country.
:::

Money set aside for old age: pension funds, insurance policies, and firms' reserves for the pensions they owe.

:::figure savings
Pension savings as a share of GDP, by country.
:::

# What a contribution earns

A pension paid from current wages, where today's workers pay today's pensioners, earns as much as total wages grow. A pension saved and invested earns what markets pay. The {model "life-cycle"}[model of a working life] turns either return into the share of every wage that a given pension needs.

:::figure contributionCurve
The contribution needed for the model pension, by yearly return above inflation.
:::

At the growth of total wages in Germany, {value focusWageGrowth}[] a year above inflation over the past twenty years, the model pension needs {value contributionAtWages}[] of every wage. At the return of Canada's pension fund it needs {value contributionAtCpp}[].

:::figure pastReturns
Past returns of pension schemes and funds above inflation. Saved and invested schemes and state reserve funds as the funds report them; for Germany, the growth of total wages.
:::

The return of paying from current wages is not fixed: it shrinks as the workforce shrinks.

:::figure wageBillReturns
The growth of total wages above inflation over twenty years, by country.
:::

# Paid from taxes

No state pays pensions from contributions alone. How much general taxes pay differs widely, and the schemes cover different things.

:::figure taxShares
The share of state pension schemes' spending paid from general taxes.
:::

In Germany the federal budget paid {value stateShare}[] of the statutory scheme's spending in the latest year.

:::figure accounts
Contributions, state funds and spending of the German statutory pension scheme.
:::

# All countries

:::figure allCountries
The figures of every country, cheapest first. Cost per point of income divides the cost per old person by the income of people 66+ as a share of everyone's.
:::
