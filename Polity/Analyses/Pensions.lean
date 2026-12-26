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

def countryName (code : String) : String := ((Catalog.country? code).map (·.name)).getD code

def focusName : String := countryName focus

/-- Names in a sentence: `A`, `A and B`, `A, B and C`; `none` for none. -/
def names (xs : Array String) : String :=
  match xs.size with
  | 0 => "none"
  | 1 => xs[0]!
  | n => ", ".intercalate (xs.extract 0 (n - 1)).toList ++ " and " ++ xs[n - 1]!

/-- A span of years: `2021`, or `2019–2024` when they differ. -/
def yearRange (ys : Array Nat) : String :=
  match ys.toList.min?, ys.toList.max? with
  | some a, some b => if a == b then toString a else s!"{a}–{b}"
  | _, _ => "–"

/-- A result that is a text, not a number. -/
def textQuantity (text : String) : Quantity := { value := 0, text }

/-- The series of the cost of pensions per old person. -/
def costIds : Array String := #[publicSpendingId, privateSpendingId, dependencyId, gdpId, gniId]

/-- The pension comparison, reading only the indicators given. The growth of total wages is taken
over the same twenty years as the OECD's fund returns. -/
def comparison (ids : Array String) : Calc PensionComparison := do
  let find ← Calc.finder (Catalog.countries.map (·.code)) ids
  return Pensions.compare focus Catalog.countries find Catalog.contributionRates
    Catalog.realReturns Catalog.taxFinancing Catalog.pensionAccounts
    (wageBillEnd := some Catalog.pmfLastYear)

def focusRow (p : PensionComparison) : Calc CountryPensions :=
  Calc.need s!"pensions of {focus}" (p.countries.find? (·.country == focus))

/-- Record how the cost per old person is made. -/
def costSteps (withPrivate : Bool) : Calc Unit := do
  let what := if withPrivate then "State and private pension spending" else "State pension spending"
  Calc.uses Models.costPerOldPerson
    s!"{what}, in % of GDP, divided by the old-age dependency ratio of the same year (or up to \
      two years away) and multiplied by GDP over national income of that year."
    (some "cost = spending × GDP ÷ GNI ÷ (people 65+ ÷ people 15–64) × 100")

/-- The period of the growth of total wages, in words. -/
def wageBillPeriodText : String := s!"{Catalog.pmfFirstYear}–{Catalog.pmfLastYear}"

/-- Record how the growth of total wages is computed. -/
def wageBillStep (what : String) : Calc Unit :=
  Calc.uses Models.wageBillReturn
    s!"{what}: the growth of total wages above inflation over the twenty years \
      {wageBillPeriodText}, the years the OECD averages the returns of funds over."
    (some s!"((W_{Catalog.pmfLastYear} ÷ P_{Catalog.pmfLastYear}) ÷ \
      (W_{Catalog.pmfLastYear - 20} ÷ P_{Catalog.pmfLastYear - 20}))^(1 ÷ 20) − 1")

/-- The parameters of the working life, in words. -/
def lifeCycleText (l : LifeCycle) : String :=
  s!"a pension of {formatNumber l.replacement 0}% of the last wage, {l.workingYears} years of \
    work, {l.retiredYears} years of retirement and wages rising {formatNumber l.wageGrowth}% a \
    year above inflation, all assumed"

/-- Record the use of the model of a working life, with its parameters and formula. -/
def lifeCycleStep (l : LifeCycle) (what : String) : Calc Unit :=
  Calc.uses Models.lifeCycle
    s!"Computed the contribution rate that {lifeCycleText l} needs {what}."
    (some "contribution rate = replacement × P(r) ÷ C(r), with C and P as on the model's page")

/-- Name the countries a figure leaves out. -/
def missingNote (p : PensionComparison) (has : CountryPensions → Bool) : Calc Unit := do
  let missing := p.countries.filter (!has ·)
  unless missing.isEmpty do
    Calc.note s!"Left out for want of data: {names (missing.map (·.name))}."

/-- What a reader should know about Luxembourg's cost, with the cost as shown. -/
def luxembourgNote (p : PensionComparison) (cost : CountryPensions → Option Float) :
    Calc Unit := do
  if let some c := (p.countries.find? (·.country == "LU")).bind cost then
    Calc.note s!"Luxembourg's cost per old person, {formatNumber c 0}%, overstates what it spends \
      on each old person living there: part of its pensions go to former cross-border workers \
      who live abroad and are not counted among its people 65 and over."

def grossNote : String :=
  "Spending is gross, before the taxes pensioners pay; incomes are after tax. Where pensions are \
  taxed heavily, part of the spending flows back to the state, so the cost looks higher than in \
  countries that tax pensions lightly."

def confoundersNote : String :=
  "The cost and the income of the old also depend on things the figure does not show: when \
  people retire, how much the old still work, the homes they own, and how pensions are taxed. \
  The figure shows how the two go together, not what a policy would change."

/-- The countries whose total wages of the last year of the window are provisional. -/
def provisional (countries : Array String) : Calc (Array String) := do
  let mut out := #[]
  for c in countries do
    if let some s ← Calc.series? c wageBillId then
      if s.observations.any fun o =>
          o.period.year == Catalog.pmfLastYear && o.flag == some "p" then
        out := out.push (countryName c)
  return out

def provisionalNote (countries : Array String) : Calc Unit := do
  let ps ← provisional countries
  unless ps.isEmpty do
    Calc.note s!"The national accounts of {Catalog.pmfLastYear} are provisional for \
      {names ps}, and may be revised."

/-- The cost of pensions per old person against an outcome, by country, with the frontier. -/
def costOutcome (title : String) (withPrivate : Bool) (outcomeId : Array String)
    (outcome : CountryPensions → Option Dated) (what yUnit : String) : Calc Figure := do
  let p ← comparison (costIds ++ outcomeId)
  costSteps withPrivate
  let cost (r : CountryPensions) := if withPrivate then r.totalCost else r.publicCost
  let rows := p.countries.filter fun r => (cost r).isSome && (outcome r).isSome
  Calc.step s!"Took the latest {what} income of the old relative to everyone's."
  Calc.uses Models.costFrontier
    "Marked the countries no other country beats on both a lower cost and a higher income."
  let frontier := costFrontier rows cost (fun r => (outcome r).map (·.value))
  Calc.uses Models.median "Drew the medians of both measures as dashed lines."
  let median' (f : CountryPensions → Option Float) := median (rows.filterMap f)
  missingNote p fun r => (cost r).isSome && (outcome r).isSome
  Calc.note grossNote
  luxembourgNote p cost
  Calc.note confoundersNote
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
  let r ← focusRow p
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

def catalogCount : Calc Quantity := do
  Calc.step "Counted the countries of polity's catalog."
  return { value := Catalog.countries.size.toFloat, decimals := 0 }

def totalCostCount : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step "Counted the countries with a cost per old person that counts private spending."
  return { value := (p.countries.filter (·.totalCost.isSome)).size.toFloat, decimals := 0 }

/-- The years of the latest public spending, over the countries with a cost. -/
def spendingYears : Calc Quantity := do
  let p ← comparison costIds
  Calc.step "Took the year of the latest public pension spending of each country with a cost."
  return textQuantity <| yearRange <| p.countries.filterMap fun r =>
    r.publicCost.bind fun _ => r.publicSpending.map (·.year)

/-- The years of the latest income of the old, over the countries with a cost. -/
def incomeYears : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  Calc.step "Took the year of the latest average income of the old of each country with a cost."
  return textQuantity <| yearRange <| p.countries.filterMap fun r =>
    r.publicCost.bind fun _ => r.relativeIncome.map (·.year)

def wageBillPeriod : Calc Quantity := do
  Calc.step "The twenty years the OECD averages the returns of pension funds over."
  Calc.cite (Catalog.realReturns.find? (·.id == "ca-cpp")).get!.source
  return textQuantity wageBillPeriodText

def focusTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  let r ← focusRow p
  return { value := ← Calc.need "total pension cost" r.totalCost, decimals := 0, unit := "%" }

def medianTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.uses Models.median "Took the median over the countries with private spending."
  return { value := ← Calc.need "median cost" p.medians.totalCost, decimals := 0, unit := "%" }

/-- The countries whose cost rises most when private spending is counted, with the rise. -/
def privateMovers : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step "Took the three countries whose cost per old person rises most when private pension \
    spending is counted." (some "rise = cost with private spending − cost to the state")
  let rows := p.countries.filterMap fun r => do return (r, (← r.totalCost) - (← r.publicCost))
  let top := (rows.qsort (·.2 > ·.2)).extract 0 3
  return textQuantity <| names <| top.map fun (r, d) => s!"{r.name} ({formatNumber d 0} points)"

/-- How much the cost of the focus country rises when private spending is counted. -/
def focusPrivateRise : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step s!"Subtracted the cost to the state in {focusName} from the cost with private \
    spending." (some "rise = cost with private spending − cost to the state")
  let r ← focusRow p
  let t ← Calc.need "total cost" r.totalCost
  let c ← Calc.need "public cost" r.publicCost
  return { value := t - c, decimals := 0, unit := " points" }

def focusIncome : Calc Quantity := do
  let p ← comparison #[relativeIncomeId]
  Calc.step "Took the latest average income of people 66+ relative to everyone's."
  let r ← focusRow p
  return { value := (← Calc.need "income of the old" r.relativeIncome).value, unit := "%" }

def medianIncome : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  Calc.step "Took the latest average income of people 66+ relative to everyone's."
  Calc.uses Models.median "Took the median over the countries."
  return { value := ← Calc.need "median income" p.medians.relativeIncome, unit := "%" }

def focusMedianIncome : Calc Quantity := do
  let p ← comparison #[medianIncomeId, medianIncomeOldId]
  Calc.step "Divided the median income of people over 65 by the median of all ages, in the \
    latest year with both." (some "median income 65+ ÷ median income of all ages × 100")
  let r ← focusRow p
  return { value := (← Calc.need "median income of the old" r.medianIncome).value, unit := "%" }

/-- On how many of the three frontiers of the scatters the focus country lies. -/
def focusFrontiers : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId, medianIncomeId, medianIncomeOldId])
  costSteps false
  costSteps true
  Calc.uses Models.costFrontier s!"Counted the frontiers of the three figures above that \
    {focusName} lies on."
  let fs := #[p.publicFrontier, p.publicMedianFrontier, p.totalFrontier]
  let n := (fs.filter (·.contains focus)).size
  return { value := n.toFloat, decimals := 0, text := if n == 0 then "none" else toString n }

/-- The country of the frontier of state cost and average income with the highest income at no
more than the focus country's cost, with the focus country's row. -/
def frontierPeer : Calc (CountryPensions × CountryPensions) := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  costSteps false
  Calc.uses Models.costFrontier s!"Of the countries on the frontier of state cost and the \
    average income of the old, took the one with the highest income among those whose state \
    spends no more per old person than {focusName}'s."
  let me ← focusRow p
  let c ← Calc.need "cost" me.publicCost
  let income (r : CountryPensions) := (r.relativeIncome.map (·.value)).getD 0
  let peers := p.countries.filter fun r =>
    p.publicFrontier.contains r.country && r.publicCost.any (· ≤ c)
  let best ← Calc.need "a frontier country"
    (peers.foldl (init := none) fun acc r =>
      match acc with
      | some a => if income r > income a then some r else some a
      | none => some r)
  return (me, best)

def frontierPeerName : Calc Quantity := do
  let (_, b) ← frontierPeer
  return textQuantity b.name

def frontierPeerCost : Calc Quantity := do
  let (_, b) ← frontierPeer
  return { value := ← Calc.need "cost" b.publicCost, decimals := 0, unit := "%" }

def frontierPeerIncome : Calc Quantity := do
  let (_, b) ← frontierPeer
  return { value := (← Calc.need "income" b.relativeIncome).value, unit := "%" }

/-- The share of state pensions and benefits in the income of the old, scaled as in the figure. -/
def publicShare (i : IncomeShares) : Float :=
  let sum := i.shares.foldl (· + ·) 0
  if sum > 0 then i.shares[0]! / sum * 100 else 0

/-- The countries where the state provides less of the income of the old than in the median
country, with the focus country's row. -/
def lowState : Calc (Array CountryPensions × CountryPensions) := do
  let p ← comparison (costIds ++ incomeSourceIds ++ #[relativeIncomeId])
  Calc.step "Took the share of state pensions and benefits in the income of people 66+, as in \
    the figure of the sources of income."
  Calc.uses Models.median "Took the countries where the share is below the median."
  let m ← Calc.need "median share" (median (p.countries.filterMap (·.incomeSources.map publicShare)))
  let low := p.countries.filter fun r =>
    r.incomeSources.any (publicShare · < m) && r.relativeIncome.isSome
  return (low, ← focusRow p)

def lowStateCount : Calc Quantity := do
  let (low, _) ← lowState
  return { value := low.size.toFloat, decimals := 0 }

def lowStateBelow : Calc Quantity := do
  let (low, me) ← lowState
  Calc.step s!"Counted those where the average income of the old, relative to everyone's, is \
    below {focusName}'s."
  let mine := (me.relativeIncome.map (·.value)).getD 0
  let n := (low.filter fun r => r.relativeIncome.any (·.value < mine)).size
  return { value := n.toFloat, decimals := 0 }

def lowStateWithTotal : Calc Quantity := do
  let (low, _) ← lowState
  costSteps true
  Calc.step "Counted those with a cost that counts private spending."
  return { value := (low.filter (·.totalCost.isSome)).size.toFloat, decimals := 0 }

def lowStateCostlier : Calc Quantity := do
  let (low, me) ← lowState
  costSteps true
  Calc.step s!"Counted those that spend more per old person than {focusName}, private spending \
    counted."
  let mine ← Calc.need "total cost" me.totalCost
  return { value := (low.filter (·.totalCost.any (· > mine))).size.toFloat, decimals := 0 }

/-- Where the income of people 66+ comes from, by country. -/
def incomeSources : Calc Figure := do
  let p ← comparison (incomeSourceIds ++ #[assetsId])
  Calc.step "Took each source's share of the income before tax of people 66+, all four of the \
    latest year that has all of them, scaled so that the four add up to 100."
    (some "share shown = share ÷ sum of the four shares × 100")
  let names' := #["State pensions and benefits", "Workplace pensions", "Savings and \
    property", "Work"]
  let rows := p.countries.filterMap fun r => r.incomeSources.map (r, ·)
  let rows := rows.qsort fun a b => publicShare a.2 > publicShare b.2
  let assets := p.medians.assets.getD 0
  let noWorkplace := rows.filter fun (r, i) =>
    i.shares[1]! == 0 && r.assets.any (·.value > assets)
  Calc.step "Took the countries that show no income from workplace pensions but whose pension \
    savings are above the median."
  unless noWorkplace.isEmpty do
    Calc.note s!"The OECD's sources sort workplace pensions differently by country: mandatory \
      occupational pensions may be counted as public transfers, and occupational pensions as \
      income from capital. {names (noWorkplace.map (·.1.name))} show no income from workplace \
      pensions, though their pension savings are above the median: a share of 0 does not mean \
      there are none."
  missingNote p (·.incomeSources.isSome)
  return {
    title := "Where the income of the old comes from", kind := .bars, decimals := 0,
    xUnit := "% of income before tax of people 66+", max := some 100,
    segments := names'.zipIdx.map fun (name, i) => { name, color := s!"--cat-{i + 1}" },
    rows := rows.map fun (r, i) =>
      let sum := i.shares.foldl (· + ·) 0
      let sum := if sum > 0 then sum else 100
      { id := r.country, label := r.name, values := i.shares.map (· / sum * 100),
        note := some s!"{formatNumber (publicShare i) 0}% public ({i.year})",
        emphasis := r.country == focus } }

/-- The OECD's assets of Germany by vehicle: autonomous pension funds alone. -/
def germanAssetsByVehicle : Link :=
  { label := "OECD, Assets earmarked for retirement, Germany, by vehicle type",
    url := "https://sdmx.oecd.org/public/rest/data/OECD.DAF.CM,DSD_FP@DF_PA/\
      DEU.A..PT_B1GQ...?format=csvfilewithlabels" }

/-- Pension savings by country. -/
def savings : Calc Figure := do
  let p ← comparison #[assetsId]
  Calc.step "Took the latest pension savings in % of GDP."
  Calc.uses Models.median "Drew the median as a dashed line."
  Calc.note "What the OECD counts differs by country. For Germany it counts autonomous pension \
    funds alone (Pensionskassen and Pensionsfonds): firms' book reserves for the pensions they \
    owe (Direktzusagen) and pension insurance contracts are not in the figure, so Germany's \
    savings are larger than shown."
  Calc.cite germanAssetsByVehicle
  missingNote p (·.assets.isSome)
  let rows := p.countries.filter (·.assets.isSome)
  let rows := rows.qsort fun a b => a.assets.get!.value > b.assets.get!.value
  return {
    title := "Pension savings", kind := .bars, decimals := 0, xUnit := "% of GDP",
    xReference := p.medians.assets,
    rows := rows.map fun r =>
      let a := r.assets.get!
      { id := r.country, label := r.name, values := #[a.value],
        note := some s!"{formatNumber a.value 0}% ({a.year})", emphasis := r.country == focus } }

/-- The contribution the model pension needs, by real return, with the alternative. -/
def contributionCurve : Calc Figure := do
  let l : LifeCycle := {}
  let alt := LifeCycle.longerRetirement
  lifeCycleStep l "at returns from 0% to 6% above inflation"
  lifeCycleStep alt "at the same returns, as an alternative"
  let line (id name : String) (l : LifeCycle) : Line :=
    { id, name, points := (curve l).map fun c =>
        { t := c.realReturn, v := c.contributionRate,
          period := s!"{formatNumber c.realReturn}%" } }
  return {
    title := "The contribution a pension needs, by the return it earns", kind := .line,
    decimals := 1, xUnit := "return above inflation, % a year", yUnit := "contribution, % of wage",
    lines := #[line "curve" s!"{l.retiredYears} years of retirement" l,
      { line "longer" s!"{alt.retiredYears} years of retirement" alt with
        color := some "--cat-2" }] }

def financingColor : Financing → String
  | .payAsYouGo => "--cat-2"
  | .funded => "--cat-3"
  | .reserveFund => "--cat-4"

def financingName : Financing → String
  | .payAsYouGo => "Paid from current wages"
  | .funded => "Saved and invested"
  | .reserveFund => "State reserve fund"

def focusWageBillId : String := s!"{focus.toLower}-wage-bill"

/-- Past real returns of pension schemes, with the wage-bill return of the focus country. -/
def pastReturns : Calc Figure := do
  let p ← comparison #[wageBillId, cpiId]
  Calc.step "Took the average yearly returns above inflation of every private pension provider \
    and public reserve fund of the catalog's countries that the OECD reports over twenty years, \
    and of two pay-as-you-go schemes as their returns are measured."
  for r in Catalog.realReturns do Calc.cite r.source
  wageBillStep s!"For {focusName}, computed the growth of total wages"
  Calc.note "The returns of funds are market returns: they carry the risk of losses, and past \
    returns promise nothing. The growth of total wages is not a market return."
  let pmfPeriod := wageBillPeriodText
  let others := Catalog.realReturns.filter (·.period != pmfPeriod)
  Calc.note s!"Periods differ. The OECD's averages and the growth of total wages are of \
    {pmfPeriod}; {"; ".intercalate (others.map fun r =>
      s!"{countryName r.country}, {r.scheme}: {r.period}").toList}."
  provisionalNote #[focus]
  let own := p.returns.filter (·.entry.id == focusWageBillId)
  let curated := p.returns.filter (!·.entry.id.endsWith "-wage-bill")
  let rows := (curated ++ own).qsort (·.entry.value < ·.entry.value)
  return {
    title := "Past returns above inflation", kind := .bars, decimals := 1,
    xUnit := "% a year above inflation",
    segments := #[.payAsYouGo, .funded, .reserveFund].map fun f =>
      { name := financingName f, color := financingColor f },
    rows := rows.map fun r =>
      { id := r.entry.id, label := s!"{countryName r.entry.country}: \
        {r.entry.scheme}", values := #[r.entry.value],
        note := some s!"{formatNumber r.entry.value}% ({r.entry.period})",
        color := some (if r.entry.id == focusWageBillId then "--series"
          else financingColor r.entry.financing),
        emphasis := r.entry.id == focusWageBillId } }

/-- The growth of total wages of a country, split into the growth of the average wage per
full-time job and the rest: `(first, last, total, average wage, jobs)`. -/
def wageSplit (c : String) : Calc (Option (Nat × Nat × Float × Float × Float)) := do
  let some comp ← Calc.series? c wageBillId | return none
  let some cpi ← Calc.series? c cpiId | return none
  let some (first, last, total) := realGrowth comp cpi 20 (some Catalog.pmfLastYear)
    | return none
  let some w ← Calc.series? c averageWageId | return none
  let some wage := realGrowthBetween w cpi first last | return none
  return some (first, last, total, wage, ((1 + total / 100) / (1 + wage / 100) - 1) * 100)

def wageSplitStep : Calc Unit :=
  Calc.step "Split the growth of total wages into the growth of the average wage per full-time \
    job, over the same years and after the same inflation, and the rest: the growth of \
    full-time-equivalent employment. The average wage leaves out employers' contributions, so the rest \
    also holds changes in them."
    (some "jobs = (1 + growth of total wages) ÷ (1 + growth of the average wage) − 1")

/-- The growth of total wages above inflation, by country. -/
def wageBillReturns : Calc Figure := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep "Computed, country by country"
  wageSplitStep
  Calc.uses Models.median "Drew the median as a dashed line."
  missingNote p (·.wageBillReturn.isSome)
  let rows := p.countries.filterMap fun r => r.wageBillReturn.map (r, ·)
  let rows := rows.qsort (·.2.value > ·.2.value)
  provisionalNote (rows.map (·.1.country))
  let mut out := #[]
  for (c, r) in rows do
    let split ← wageSplit c.country
    let tail := match split with
      | some (_, _, _, wage, jobs) =>
        s!"; average wage {formatNumber wage}%, full-time jobs {formatNumber jobs}%"
      | none => ""
    out := out.push
      { id := c.country, label := c.name, values := #[r.value],
        note := some s!"{formatNumber r.value}% ({r.period}){tail}",
        emphasis := c.country == focus : BarRow }
  return {
    title := "What paying from current wages earns", kind := .bars, decimals := 1,
    xUnit := "growth of total wages above inflation, % a \
      year", xReference := p.medians.wageBillReturn, rows := out }

/-- The countries with the fastest growth of total wages, with how their wages and jobs grew. -/
def fastestWageBills : Calc (Array (String × Float × Float × Float)) := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep "Computed, country by country"
  wageSplitStep
  Calc.step "Took the three countries where total wages grew fastest."
  let rows := (p.countries.filterMap fun r => r.wageBillReturn.map (r, ·)).qsort
    (·.2.value > ·.2.value)
  let mut out := #[]
  for (c, _) in rows.extract 0 3 do
    if let some (_, _, total, wage, jobs) ← wageSplit c.country then
      out := out.push (c.name, total, wage, jobs)
  return out

def fastestNames : Calc Quantity := do
  return textQuantity <| names <| (← fastestWageBills).map (·.1)

def fastestTotals : Calc Quantity := do
  return textQuantity <| names <| (← fastestWageBills).map fun (_, t, _, _) =>
    s!"{formatNumber t}%"

def fastestWages : Calc Quantity := do
  return textQuantity <| names <| (← fastestWageBills).map fun (_, _, w, _) =>
    s!"{formatNumber w}%"

def fastestJobs : Calc Quantity := do
  return textQuantity <| names <| (← fastestWageBills).map fun (_, _, _, j) =>
    s!"{formatNumber j}%"

/-- The split of the focus country's growth of total wages. -/
def focusSplit : Calc (Float × Float) := do
  wageBillStep s!"Computed the growth of total wages in {focusName}"
  wageSplitStep
  let some (_, _, _, wage, jobs) ← wageSplit focus | throw s!"no split of total wages for {focus}"
  return (wage, jobs)

def focusAverageWageGrowth : Calc Quantity := do
  return { value := (← focusSplit).1, unit := "%" }

def focusJobsGrowth : Calc Quantity := do
  return { value := (← focusSplit).2, unit := "%" }

def wageBillCount : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep "Computed, country by country"
  Calc.step "Counted the countries with a growth of total wages."
  return { value := (p.countries.filter (·.wageBillReturn.isSome)).size.toFloat, decimals := 0 }

/-- A return of the comparison by id. -/
def returnOf (p : PensionComparison) (id : String) : Calc RealReturn := do
  let r ← Calc.need s!"the return {id}" (p.returns.find? (·.entry.id == id))
  return r.entry

def focusWageGrowth : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep s!"Computed the growth of total wages in {focusName}"
  return { value := (← returnOf p focusWageBillId).value, unit := "%" }

/-- The contribution rate the model pension needs at a return of the comparison. -/
def contributionAt (id : String) (l : LifeCycle := {}) : Calc Quantity := do
  let wageBill := id.endsWith "-wage-bill"
  let p ← comparison (if wageBill then #[wageBillId, cpiId] else #[])
  let r ← returnOf p id
  if wageBill then wageBillStep s!"Computed the growth of total wages in {focusName}"
  else Calc.cite r.source
  lifeCycleStep l s!"at the return of {countryName r.country}: {r.scheme}, \
    {formatNumber r.value 2}% a year above inflation"
  return { value := l.contributionRate r.value, decimals := 0, unit := "%" }

def contributionAtWages : Calc Quantity := contributionAt focusWageBillId
def contributionAtCpp : Calc Quantity := contributionAt "ca-cpp"
def contributionAtFocusFunded : Calc Quantity := contributionAt s!"{focus.toLower}-providers"
def contributionAtWagesLonger : Calc Quantity :=
  contributionAt focusWageBillId LifeCycle.longerRetirement
def contributionAtCppLonger : Calc Quantity := contributionAt "ca-cpp" LifeCycle.longerRetirement

def cppReturn : Calc Quantity := do
  let p ← comparison #[]
  let r ← returnOf p "ca-cpp"
  Calc.cite r.source
  Calc.step "Took the 20-year average return above inflation of CPP Investments."
  return { value := r.value, unit := "%" }

def focusFundedReturn : Calc Quantity := do
  let p ← comparison #[]
  let r ← returnOf p s!"{focus.toLower}-providers"
  Calc.cite r.source
  Calc.step s!"Took the 20-year average return above inflation of {focusName}'s pension funds \
    and insurers."
  return { value := r.value, unit := "%" }

/-- The returns of the private pension providers, chosen by the rule of the catalog. -/
def fundedReturns : Calc (Array RealReturn) := do
  let p ← comparison #[]
  let rs := (p.returns.filter (·.entry.financing == .funded)).map (·.entry)
  for r in rs do Calc.cite r.source
  Calc.step "Took the 20-year average returns above inflation of the private pension providers \
    of every country of the catalog that the OECD reports."
  return rs

def fundedCount : Calc Quantity := do
  return { value := (← fundedReturns).size.toFloat, decimals := 0 }

def medianFundedValue : Calc Float := do
  let rs ← fundedReturns
  Calc.uses Models.median "Took the median of these returns."
  Calc.need "median return" (median (rs.map (·.value)))

def medianFunded : Calc Quantity := do
  return { value := ← medianFundedValue, unit := "%" }

def contributionAtMedianFunded : Calc Quantity := do
  let r ← medianFundedValue
  let l : LifeCycle := {}
  lifeCycleStep l s!"at the median return, {formatNumber r 2}% a year above inflation"
  return { value := l.contributionRate r, decimals := 0, unit := "%" }

def modelReplacement : Calc Quantity := do
  Calc.step "The pension of the model of a working life, in % of the last wage, assumed."
  return { value := ({} : LifeCycle).replacement, decimals := 0, unit := "%" }

def longerRetiredYears : Calc Quantity := do
  Calc.step "The alternative working life of the model: five more years of retirement, assumed."
  return { value := LifeCycle.longerRetirement.retiredYears.toFloat, decimals := 0,
           unit := " years" }

/-- How much of state pension schemes general taxes pay. -/
def taxShares : Calc Figure := do
  Calc.step "Took the share of each scheme's spending paid from general taxes, from the schemes' \
    accounts."
  for t in Catalog.taxFinancing do Calc.cite t.source
  Calc.note "The schemes cover different things: the notes say what."
  let rows := Catalog.taxFinancing.qsort (·.share > ·.share)
  return {
    title := "Paid from taxes", kind := .bars, decimals := 1, xUnit := "% paid from general taxes",
    rows := rows.map fun t =>
      { id := s!"{t.country}-{t.scheme}", label := s!"{countryName t.country}: {t.scheme}",
        values := #[t.share], note := some s!"{formatNumber t.share}% ({t.year})",
        emphasis := t.country == focus } }

/-- The schemes of the figure that general taxes pay nothing of. -/
def untaxedSchemes : Calc Quantity := do
  Calc.step "Took the schemes general taxes pay nothing of."
  for t in Catalog.taxFinancing do Calc.cite t.source
  let rows := Catalog.taxFinancing.filter (·.share == 0)
  let short (scheme : String) := ((scheme.splitOn " (")[0]!)
  return textQuantity <| names <| rows.map fun t =>
    s!"the {short t.scheme} in {countryName t.country}"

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
  wageBillStep "Computed, country by country"
  Calc.step "Took the mandatory contribution rates of 2024 from the OECD's table: the OECD's \
    effective rate, the public and private rates together at the average wage, after ceilings \
    on the wages contributions are paid on."
  for r in Catalog.contributionRates.toList.take 1 do Calc.cite r.source
  Calc.step "Divided the cost per old person by the income of the old: the cost per point of \
    income." (some "cost per point = cost ÷ income of people 66+ × 100")
  Calc.note grossNote
  luxembourgNote p (·.publicCost)
  let rows := p.countries.qsort fun a b => a.publicCost.getD 1e9 < b.publicCost.getD 1e9
  let cell (v : Option Float) (d : Nat := 1) : Cell := { text := formatOpt v d, value := v }
  let m := p.medians
  return {
    title := "All countries", kind := .table,
    columns := #["Country", "Cost to the state per person 65+", "With private", "Income 66+",
      "Poverty 66+", "Pension, % of last wage", "With voluntary",
      "Mandatory contribution, % of average wage (OECD effective rate)",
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

This analysis asks, from Germany's point of view, what the state spends on pensions for each old person, what the old get for it, and what a contribution earns when it is paid from current wages or saved and invested. It covers the {value countryCount}[] countries with figures, of the {value catalogCount}[] in polity's catalog. Spending is of {value spendingYears}[], the latest year the OECD publishes; the incomes of the old are of {value incomeYears}[]; returns are averages over {value wageBillPeriod}[].

Public pension spending in Germany, divided by the number of people 65 and over, comes to {value focusCost}[] of the national income per person of working age (15 to 64). The median of the countries is {value medianCost}[]. Counting private pensions too, Germany's figure is {value focusTotalCost}[]; the median of the {value totalCostCount}[] countries for which the OECD publishes private spending is {value medianTotalCost}[].

Counting per old person takes out the age of the population: the old-age dependency ratio, the number of people 65 and over per 100 aged 15 to 64, differs widely between countries. National income, the gross national income, is GDP without the income that leaves the country, such as the profits of foreign-owned firms; measuring against it takes out differences in wealth and prices. How this is done is set out under {model "cost-per-old-person"}[the cost per old person]. The cost is a ratio, not money paid to each old person: spending includes survivors' pensions and pensions paid before 65.

# Does spending more buy the old more income?

Further left, pensions cost the state less for each old person. Higher up, the old have more income compared with all ages: income after tax and benefits, adjusted for household size. The OECD measures it for people 66 and over, and the median for people over 65. Dashed lines mark the medians. The solid line is the {model "cost-frontier"}[frontier]: it joins the countries that no other country beats on both cost and income, so along it more income for the old costs more.

In Germany the average income of the old is {value focusIncome}[] of the average for all ages; the median of the countries is {value medianIncome}[]. Germany lies on {value focusFrontiers}[] of the frontiers of the figures below. Of the countries on the frontier of the first, the one with the highest income among those whose state spends no more per old person than Germany's is {value frontierPeerName}[], at a cost of {value frontierPeerCost}[] and an income of the old of {value frontierPeerIncome}[].

:::figure costAverage
State pension spending per person 65+ and the average income of people 66+, by country. Spending is gross, before the taxes pensioners pay; incomes are after tax.
:::

The richest of the old pull up their average income; the median shows where the middle stands. In Germany the median income of the old is {value focusMedianIncome}[] of the median for all ages.

:::figure costMedian
State pension spending per person 65+ and the median income of people over 65, by country.
:::

Where workplace pensions and private savings are large, the state's spending tells only part of the story. Counting private pension spending too moves these countries furthest to the right: {value privateMovers}[]. Germany moves {value focusPrivateRise}[].

:::figure costTotalAverage
State and private pension spending per person 65+ and the average income of people 66+, by country, for the countries with figures of private spending.
:::

None of these figures shows what a policy would change. The cost and the income of the old also depend on when people retire, on how much the old still work, on the homes they own, and on how pensions are taxed: spending is counted before tax, incomes after.

# Where does the income of the old come from?

Of the {value lowStateCount}[] countries where state pensions and benefits are a smaller share of the income of the old than in the median country, {value lowStateBelow}[] give the old a lower average income, relative to everyone's, than Germany does. Counting private pensions, {value lowStateCostlier}[] of the {value lowStateWithTotal}[] of them with figures spend more per old person than Germany. Where workplace pensions and savings provide much of the income of the old, the state spends less, but the old do not always end up with more: compare the figures above.

:::figure incomeSources
Sources of the income before tax of people aged 66 and over, by country, all of one year (in the note).
:::

Money set aside for old age, in pension funds, insurance contracts and, in some countries, firms' book reserves. What the OECD counts differs: for Germany it counts pension funds alone.

:::figure savings
Pension savings as a share of GDP, by country.
:::

# What does a contribution earn?

A pension paid from current wages, where today's workers pay today's pensioners, earns as much as total wages grow. A pension saved and invested earns what markets pay. The {model "life-cycle"}[model of a working life] turns either return into the share of every wage that a given pension needs. Its working life, retirement, wage growth and pension are assumed, not measured; the figure shows the rates also for {value longerRetiredYears}[] of retirement. The pension of {value modelReplacement}[] of the last wage is assumed. Germany's legal floor for pensions, the Sicherungsniveau vor Steuern, is a different measure: it compares a standard pension with the average wage of all workers, not with one's own last wage.

:::figure contributionCurve
The contribution needed for the model pension, by yearly return above inflation, for two lengths of retirement.
:::

At the growth of total wages in Germany, {value focusWageGrowth}[] a year above inflation over {value wageBillPeriod}[], the model pension needs {value contributionAtWages}[] of every wage. The median return of the {value fundedCount}[] countries' pension funds and insurers in the figure below, {value medianFunded}[], needs {value contributionAtMedianFunded}[]. Germany's own pension funds and insurers earned {value focusFundedReturn}[] and would need {value contributionAtFocusFunded}[]. At the return of Canada's public pension fund, CPP Investments, {value cppReturn}[], it needs {value contributionAtCpp}[]. With {value longerRetiredYears}[] of retirement, the rates at Germany's growth of total wages and at CPP Investments' return are {value contributionAtWagesLonger}[] and {value contributionAtCppLonger}[].

These rates are what each return would buy if it were earned for certain, not what a switch from one system to the other would cost. The comparison leaves out what makes funding dearer than it looks. Market returns carry risk: a twenty-year average hides years of losses, and a cohort that retires after a crash gets less. Moving from paying from current wages to saving makes one generation pay twice, for its parents' pensions and for its own. And funds charge fees, and turning savings into a pension for life costs more again. Paying from current wages carries risks of its own: fewer workers, or slower wage growth, lower its return.

:::figure pastReturns
Saved and invested schemes and state reserve funds as the funds report them; two pay-as-you-go schemes as their returns are measured; for Germany also the growth of total wages, highlighted. Periods differ: see the notes.
:::

The return of paying from current wages depends on how many work and on what they earn: a shrinking workforce lowers it unless wages grow faster. In Germany total wages grew {value focusWageGrowth}[] a year: the average wage per full-time-equivalent employee by {value focusAverageWageGrowth}[] and full-time-equivalent employment, the rest, which also takes in changes in employers' contributions, by {value focusJobsGrowth}[]. Where total wages grew fastest, in {value fastestNames}[] ({value fastestTotals}[] a year), average wages rose {value fastestWages}[] a year above inflation and full-time-equivalent employment changed by {value fastestJobs}[]. The figure shows the {value wageBillCount}[] countries with national accounts from Eurostat.

:::figure wageBillReturns
The growth of total wages above inflation over twenty years, by country, with the growth of the average wage and of full-time-equivalent employment in the notes.
:::

# How much do taxes pay?

Most state schemes are paid partly from general taxes; where a scheme is not ({value untaxedSchemes}[]), a separate tax-financed pension sits beside it. How much general taxes pay differs widely, and the schemes cover different things. Taxes do not change the cost per old person above; they change who pays it.

:::figure taxShares
The share of state pension schemes' spending paid from general taxes.
:::

In Germany the federal budget paid {value stateShare}[] of the statutory scheme's spending in the latest year.

:::figure accounts
Contributions, state funds and spending of the German statutory pension scheme.
:::

# What this shows, and what it does not

The German state spends {value focusCost}[] of the national income per person of working age for each person 65 and over; the median country spends {value medianCost}[]. For it, the old in Germany have an average income of {value focusIncome}[] of everyone's, against a median of {value medianIncome}[]. Germany lies on {value focusFrontiers}[] of the frontiers. On the frontier of state cost and average income, {value frontierPeerName}[] spends {value frontierPeerCost}[] per old person, no more than Germany, and its old have {value frontierPeerIncome}[] of everyone's income. Where private pensions do more of the work the state spends less, but the old are not as a rule better off: in {value lowStateBelow}[] of the {value lowStateCount}[] countries where the state provides less of their income than in the median country, the old have a lower income relative to everyone's than in Germany, and counting private spending {value lowStateCostlier}[] of {value lowStateWithTotal}[] spend more per old person than Germany. A contribution paid from current wages earned {value focusWageGrowth}[] a year in Germany over {value wageBillPeriod}[]; Germany's own pension funds and insurers earned {value focusFundedReturn}[], and the median of the {value fundedCount}[] countries' private pension funds and insurers in the figure {value medianFunded}[]. In the model of a working life these returns need {value contributionAtWages}[], {value contributionAtFocusFunded}[] and {value contributionAtMedianFunded}[] of every wage, if they were earned for certain.

What the comparison cannot show is as important:

1. Spending is gross and income net. Countries that tax pensions heavily look costlier than countries that tax them lightly.
2. The cost per old person takes no account of when people retire or of how much the old still work, and the income of the old depends on both.
3. Luxembourg pays pensions to former cross-border workers living abroad, which overstates its cost per old person living there.
4. The OECD sorts the sources of income of the old differently by country; a share of 0 for workplace pensions does not mean there are none.
5. The returns of funds are past averages that carry market risk, before the cost of turning savings into a pension for life; and a switch to saving makes one generation pay twice.
6. The parameters of the working life are assumed; with a longer retirement every rate is higher.
7. The growth of total wages is of the past twenty years, in which full-time-equivalent employment in Germany changed by {value focusJobsGrowth}[] a year. It need not continue as the workforce shrinks.
8. A scatter and its frontier show how cost and income go together, not what a policy would change. Taxes that pay part of the state's pensions, and the guarantees they fund, change who pays, not the cost.

# All countries

Every figure of the analysis, country by country, so that a reader can look up any country.

:::figure allCountries
The figures of every country, lowest cost per old person first. Cost per point of income divides the cost per old person by the income of people 66+ as a share of everyone's. The contribution is the OECD's effective rate: the public and private mandatory rates together at the average wage, after ceilings.
:::
