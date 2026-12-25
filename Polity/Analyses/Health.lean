import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Health systems in Europe

The figures of the analysis, then its text. Every country of the catalog that Eurostat covers is
compared; the high performers are found by `Models.highPerformers`, not chosen.
-/

namespace Polity.Analyses.Health

open Polity Polity.Health

def focus : String := "DE"

def countries : Array String :=
  (Catalog.countries.filter (·.eurostatCode.isSome)).map (·.code)

def nameOf (c : String) : String := ((Catalog.country? c).map (·.name)).getD c

def spendingId : String := "health-spending-pps"
def treatableId : String := "treatable-mortality"
def lifeId : String := "life-expectancy"

/-- Each country's spending per person and an outcome, in the latest year with both. -/
def points (outcomeId : String) : Calc (Array Point) := do
  let mut pts := #[]
  for c in countries do
    let s ← Calc.series? c spendingId
    let o ← Calc.series? c outcomeId
    if let (some s, some o) := (s, o) then
      if let some (year, spending, outcome) := latestCommon s o then
        pts := pts.push { country := c, year, spending, outcome }
  let outcome := ((Catalog.indicator? outcomeId).map (·.name)).getD outcomeId
  Calc.step s!"Took each country's health spending per person, in purchasing power standards, \
    and its {outcome.toLower}, in the latest year with both."
  let years := pts.map (·.year)
  let lo := years.foldl min (years[0]?.getD 0)
  let hi := years.foldl max 0
  if lo != hi then Calc.note s!"The years differ between countries, from {lo} to {hi}: each \
    country is shown in its latest year."
  return pts

/-- The regression line of the outcome on the logarithm of spending, as points to draw. -/
def fitLine (f : Stats.LinearFit) (pts : Array Point) : Line :=
  let xs := pts.map (·.spending)
  let lo := xs.foldl min (xs[0]?.getD 1)
  let hi := xs.foldl max 0
  { id := "fit", name := "Least-squares line", kind := .trend,
    points := (List.range 21).toArray.map fun i =>
      let x := lo + (hi - lo) * i.toFloat / 20
      { t := x, v := f.predict (Float.log x), period := formatNumber x 0 } }

/-- The statistics of a fit, to print with its figure. -/
def fitStats (f : Stats.LinearFit) (unit : String) : Array Stat :=
  #[{ label := "Change when spending doubles", value := f.slope * Float.log 2, decimals := 1,
      unit := s!" {unit}" },
    { label := "R², share of the spread explained", value := f.r2, decimals := 2 },
    { label := "p-value of the slope", value := f.slopePValue, decimals := 3 },
    { label := "Countries", value := f.n.toFloat, decimals := 0 }]

/-- Spending against an outcome, with the frontier, the medians and the regression line. -/
def costOutcome (title outcomeId : String) (lowerIsBetter : Bool) : Calc Figure := do
  let pts ← points outcomeId
  let f ← Calc.need "a regression line" (fit? pts)
  let ind ← Calc.need outcomeId (Catalog.indicator? outcomeId)
  Calc.uses Models.healthRegression
    s!"Fitted {ind.name.toLower} against the logarithm of spending by least squares."
    (some "outcome = a + b · ln(spending) + residual")
  Calc.uses Models.costFrontier
    s!"Marked the countries no other country beats on both lower spending and \
      {if lowerIsBetter then "lower" else "higher"} {ind.name.toLower}."
  Calc.uses Models.median "Drew the medians of both measures as dashed lines."
  let sign := if lowerIsBetter then -1.0 else 1.0
  let frontier := Pensions.frontier (pts.map fun p => (p.country, p.spending, sign * p.outcome))
  let unit := ind.unit
  return {
    title, kind := .scatter, decimals := ind.decimals,
    xUnit := "health spending per person, PPS", yUnit := s!"{ind.name.toLower}, {unit}",
    points := pts.map fun p =>
      { id := p.country, label := p.country, name := nameOf p.country, x := p.spending,
        y := p.outcome, emphasis := p.country == focus,
        detail := #[s!"Spending {formatNumber p.spending 0} PPS per person ({p.year})",
          s!"{ind.name}: {formatNumber p.outcome ind.decimals} {unit}",
          s!"Against the line: {formatNumber (residual f p) 1}"] },
    frontier, lines := #[fitLine f pts],
    xReference := median? (pts.map (·.spending)), yReference := median? (pts.map (·.outcome)),
    stats := fitStats f unit }

def costMortality : Calc Figure :=
  costOutcome "Spending and treatable mortality" treatableId true

def costLife : Calc Figure :=
  costOutcome "Spending and life expectancy" lifeId false

/-- How far each country's treatable mortality lies from what its spending predicts. -/
def residuals : Calc Figure := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression "Took each country's treatable mortality less the value of the \
    least-squares line at its spending." (some "residual = mortality − (a + b · ln(spending))")
  let perf := (highPerformers pts true).map (·.country)
  let rows := (pts.map fun p => (p, residual f p)).qsort (·.2 < ·.2)
  return {
    title := "Treatable mortality against what spending predicts", kind := .bars, decimals := 1,
    xUnit := "deaths per 100,000 more (+) or fewer (−) than the line",
    rows := rows.map fun (p, r) =>
      { id := p.country, label := nameOf p.country, values := #[r],
        note := some (formatNumber r 1), emphasis := p.country == focus,
        color := some (if p.country == focus then "--series"
          else if perf.contains p.country then "--cat-3" else "--marker") } }

/-- The high performers on treatable mortality. -/
def performers : Calc (Array Point) := do
  let pts ← points treatableId
  Calc.uses Models.highPerformers "Kept the countries that spend less than the median and have \
    lower treatable mortality than the median."
    (some "spending < median ∧ mortality < median")
  let perf := highPerformers pts true
  if perf.isEmpty then throw "no high performers"
  return perf.qsort (·.outcome < ·.outcome)

def performerNames : Calc Quantity := do
  let ps ← performers
  let names := ps.map (nameOf ·.country)
  let text := match names.toList.reverse with
    | [] => ""
    | [a] => a
    | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last
  return { value := ps.size.toFloat, text }

def performerCount : Calc Quantity := do
  let ps ← performers
  return { value := ps.size.toFloat, decimals := 0 }

def focusPoint (outcomeId : String) : Calc Point := do
  let pts ← points outcomeId
  Calc.need s!"figures for {focus}" (pts.find? (·.country == focus))

def focusSpending : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.spending, decimals := 0, unit := " PPS" }

def medianSpending : Calc Quantity := do
  let pts ← points treatableId
  Calc.uses Models.median "Took the median over the countries."
  let m ← Calc.need "median" (median? (pts.map (·.spending)))
  return { value := m, decimals := 0, unit := " PPS" }

def focusTreatable : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.outcome, decimals := 0 }

def medianTreatable : Calc Quantity := do
  let pts ← points treatableId
  Calc.uses Models.median "Took the median over the countries."
  return { value := ← Calc.need "median" (median? (pts.map (·.outcome))), decimals := 0 }

def focusResidual : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  Calc.uses Models.healthRegression "Took the treatable mortality of Germany less the value of \
    the line at its spending." (some "residual = mortality − (a + b · ln(spending))")
  return { value := residual f p, decimals := 0 }

def slopeDoubling : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression "Took the slope of the line times ln 2: the change in \
    treatable mortality when spending doubles." (some "b · ln 2")
  return { value := (f.slope * Float.log 2).abs, decimals := 0 }

def rSquared : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression "Took R² of the line."
  return { value := f.r2 * 100, decimals := 0, unit := "%" }

/-- The functions of health spending, with the series of each. -/
def functions : Array (String × String × String) := #[
  ("health-inpatient-pps", "Inpatient care", "--cat-1"),
  ("health-day-care-pps", "Day care", "--seq-1"),
  ("health-outpatient-pps", "Outpatient care", "--cat-2"),
  ("health-home-care-pps", "Home care", "--seq-2"),
  ("health-long-term-care-pps", "Long-term care", "--cat-3"),
  ("health-ancillary-pps", "Ancillary services", "--seq-3"),
  ("health-pharmaceuticals-pps", "Medicines", "--cat-4"),
  ("health-appliances-pps", "Appliances", "--seq-4"),
  ("health-prevention-pps", "Prevention", "--cat-5"),
  ("health-administration-pps", "Administration", "--cat-6")]

def providers : Array (String × String × String) := #[
  ("health-hospitals-pps", "Hospitals", "--cat-1"),
  ("health-residential-pps", "Nursing homes", "--cat-3"),
  ("health-ambulatory-pps", "Practices and ambulatory care", "--cat-2"),
  ("health-retail-pps", "Pharmacies and retailers", "--cat-4"),
  ("health-insurers-pps", "Insurers and administration", "--cat-6")]

/-- A country's spending split by the parts given, in the latest year of its total, with the
rest as "other": `none` if the total is missing. -/
def split (c : String) (parts : Array (String × String × String)) :
    Calc (Option (Nat × Float × Array Float)) := do
  let some total ← Calc.series? c spendingId | return none
  let some last := total.observations.back? | return none
  let y := last.period.year
  let vals ← parts.mapM fun (id, _, _) => do
    return ((← Calc.series? c id).bind (·.annualValue? y)).getD 0
  let rest := last.value - vals.foldl (· + ·) 0
  return some (y, last.value, vals.push (max rest 0))

/-- Spending per person by the parts given, stacked, for every country. -/
def stacked (title : String) (parts : Array (String × String × String)) (what : String) :
    Calc Figure := do
  let rows ← countries.filterMapM fun c => do
    return (← split c parts).map fun s => (c, s)
  Calc.step s!"Split each country's health spending per person by {what}, in the latest year of \
    its total; what the parts leave is shown as other."
    (some "other = total − Σ parts")
  Calc.note "Countries draw the lines between the parts differently: where a part is zero, its \
    spending is counted in another."
  let rows := rows.qsort (·.2.2.1 > ·.2.2.1)
  let hasOther := rows.any fun (_, (_, _, vals)) => (vals.back?.getD 0) ≥ 1
  let rows := if hasOther then rows else rows.map fun (c, (y, t, vals)) => (c, (y, t, vals.pop))
  let segments := parts.map fun (_, n, col) => ({ name := n, color := col } : Segment)
  return {
    title, kind := .bars, decimals := 0, xUnit := "PPS per person",
    segments := if hasOther then segments.push { name := "Other", color := "--marker" }
      else segments,
    rows := rows.map fun (c, (y, total, vals)) =>
      { id := c, label := nameOf c, values := vals, emphasis := c == focus,
        note := some s!"{formatNumber total 0} ({y})" } }

def byFunction : Calc Figure := stacked "What the money pays for" functions "function"

def byProvider : Calc Figure := stacked "Who receives the money" providers "provider"

/-- The mean of the high performers' values of each part, and Germany's. -/
def comparison (parts : Array (String × String × String)) :
    Calc (Array (String × Float × Float × Float)) := do
  let perf ← performers
  let some (_, deTotal, de) ← split focus parts | throw s!"no spending of {focus}"
  let others ← perf.filterMapM fun p => split p.country parts
  if others.isEmpty then throw "no spending of the high performers"
  let mean (i : Nat) := others.foldl (· + ·.2.2[i]!) 0 / others.size.toFloat
  let meanTotal := others.foldl (· + ·.2.1) 0 / others.size.toFloat
  Calc.step "Took the mean spending per person of the high performers on each part, and \
    Germany's less that mean." (some "gap = Germany − mean of the high performers")
  let names := (parts.map (·.2.1)).push "Other"
  return (names.zipIdx.map fun (n, i) => (n, de[i]!, mean i, de[i]! - mean i)).push
    ("All", deTotal, meanTotal, deTotal - meanTotal)

/-- Where Germany spends more than the high performers, part by part. -/
def gapChart (title : String) (parts : Array (String × String × String)) : Calc Figure := do
  let rows ← comparison parts
  let parts' := rows.filter fun (n, de, m, _) => n != "All" && (n != "Other" || de + m ≥ 1)
  return {
    title, kind := .bars, decimals := 0,
    xUnit := "PPS per person, Germany less the mean of the high performers",
    rows := (parts'.qsort (·.2.2.2 > ·.2.2.2)).map fun (n, de, m, gap) =>
      { id := n, label := n, values := #[gap],
        note := some s!"{formatNumber gap 0} ({formatNumber de 0} against {formatNumber m 0})",
        color := some (if gap > 0 then "--bad" else "--good") } }

def functionGap : Calc Figure :=
  gapChart "Where Germany spends more than the high performers" functions

def providerGap : Calc Figure :=
  gapChart "Which providers receive more in Germany" providers

/-- Germany's gap on one part, in PPS per person. -/
def gapOf (name : String) : Calc Quantity := do
  let rows ← comparison functions
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  return { value := gap, decimals := 0, unit := " PPS" }

def totalGap : Calc Quantity := gapOf "All"
def inpatientGap : Calc Quantity := gapOf "Inpatient care"
def medicinesGap : Calc Quantity := gapOf "Medicines"
def administrationGap : Calc Quantity := gapOf "Administration"
def longTermGap : Calc Quantity := gapOf "Long-term care"
def outpatientGap : Calc Quantity := gapOf "Outpatient care"

/-- The share of the gap a part accounts for. -/
def gapShare (name : String) : Calc Quantity := do
  let rows ← comparison functions
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  let (_, _, _, total) ← Calc.need "All" (rows.find? (·.1 == "All"))
  Calc.step s!"Divided the gap on {name.toLower} by the whole gap." (some "share = gap ÷ total gap \
    × 100")
  return { value := gap / total * 100, decimals := 0, unit := "%" }

def inpatientShare : Calc Quantity := gapShare "Inpatient care"
def medicinesShare : Calc Quantity := gapShare "Medicines"

/-- The latest value of a series, if any. -/
def latest (c id : String) : Calc (Option (Nat × Float)) := do
  let some s ← Calc.series? c id | return none
  return s.observations.back?.map fun o => (o.period.year, o.value)

/-- Germany, the high performers and the median of all, side by side. -/
def sideBySide : Calc Figure := do
  let perf ← performers
  let ids := #[spendingId, "health-out-of-pocket", "physicians", "nurses", "hospital-beds",
    "hospital-stay", treatableId, "preventable-mortality", lifeId, "life-expectancy-65",
    "healthy-life-years-65", "unmet-medical-needs", "unmet-medical-needs-poorest"]
  let cols := #[focus] ++ perf.map (·.country)
  Calc.step "Took the latest value of each series for Germany and each high performer, and the \
    median over all countries compared."
  Calc.uses Models.median "Took the median over all countries compared."
  let rows ← ids.filterMapM fun id => do
    let some ind := Catalog.indicator? id | return none
    let vals ← cols.mapM fun c => latest c id
    let all ← countries.filterMapM fun c => do return (← latest c id).map (·.2)
    let cell : Option (Nat × Float) → Cell
      | some (y, v) => { text := s!"{formatNumber v ind.decimals} ({y})", value := some v }
      | none => { text := "–" }
    return some (#[{ text := s!"{ind.name} ({ind.unit})" }] ++ vals.map cell ++
      #[{ text := formatOpt (median? all) ind.decimals, value := median? all }])
  return { title := "Germany and the high performers", kind := .table,
           columns := #[""] ++ cols.map nameOf ++ #["Median"], cells := rows }

/-- One series over time for Germany and the high performers. -/
def overTime (title id : String) (since : Nat := 2000) : Calc Figure := do
  let perf ← performers
  let cs := #[focus] ++ perf.map (·.country)
  let lines ← cs.zipIdx.filterMapM fun (c, i) => do
    return (← Calc.series? c id).map fun s =>
      Line.ofSeries s (nameOf c) (id := c) (since := since)
        (color := some (if c == focus then "--series" else s!"--cat-{i + 1}"))
  Calc.step "Drew the series as published for Germany and the high performers."
  let ind := Catalog.indicator? id
  return { title, kind := .line, decimals := (ind.map (·.decimals)).getD 1,
           yUnit := (ind.map (·.unit)).getD "", lines }

def mortalityOverTime : Calc Figure :=
  overTime "Treatable mortality since 2011" treatableId

def spendingOverTime : Calc Figure :=
  overTime "Health spending per person" spendingId

def bedsOverTime : Calc Figure :=
  overTime "Hospital beds" "hospital-beds"

/-- One series for every country, as bars. -/
def ranking (title id : String) : Calc Figure := do
  let perf := (← performers).map (·.country)
  let vals ← countries.filterMapM fun c => do
    return (← latest c id).map (c, ·)
  let ind ← Calc.need id (Catalog.indicator? id)
  Calc.step "Took the latest value of each country."
  Calc.uses Models.median "Drew the median as a dashed line."
  let newest := vals.foldl (fun a (_, (y, _)) => max a y) 0
  let stale := vals.filter (·.2.1 + 3 < newest)
  unless stale.isEmpty do
    Calc.note s!"Left out, as more than three years older than the newest figure: \
      {", ".intercalate (stale.map fun (c, (y, _)) => s!"{nameOf c} ({y})").toList}."
  let vals := (vals.filter (·.2.1 + 3 ≥ newest)).qsort (·.2.2 > ·.2.2)
  return {
    title, kind := .bars, decimals := ind.decimals, xUnit := ind.unit,
    xReference := median? (vals.map (·.2.2)),
    rows := vals.map fun (c, (y, v)) =>
      { id := c, label := nameOf c, values := #[v], emphasis := c == focus,
        note := some s!"{formatNumber v ind.decimals} ({y})",
        color := some (if c == focus then "--series" else if perf.contains c then "--cat-3"
          else "--marker") } }

def beds : Calc Figure := ranking "Hospital beds per 100,000 people" "hospital-beds"

def stay : Calc Figure := ranking "Average stay in hospital" "hospital-stay"

def outOfPocket : Calc Figure := ranking "Paid by households directly" "health-out-of-pocket"

def unmet : Calc Figure := ranking "Unmet need for medical care" "unmet-medical-needs"

def focusBeds : Calc Quantity := do
  let (_, v) ← Calc.need "hospital beds" (← latest focus "hospital-beds")
  return { value := v, decimals := 0 }

def performerBeds : Calc Quantity := do
  let perf ← performers
  let vs ← perf.filterMapM fun p => do return (← latest p.country "hospital-beds").map (·.2)
  Calc.step "Took the mean of the high performers." (some "Σ beds ÷ countries")
  if vs.isEmpty then throw "no beds of the high performers"
  return { value := vs.foldl (· + ·) 0 / vs.size.toFloat, decimals := 0 }

/-- The year in which Germany is compared on spending and treatable mortality. -/
def focusYear : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.year.toFloat, text := toString p.year }

/-- Germany's gap to the high performers on one provider, in PPS per person. -/
def providerGapOf (name : String) : Calc Quantity := do
  let rows ← comparison providers
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  return { value := gap, decimals := 0, unit := " PPS" }

def hospitalGap : Calc Quantity := providerGapOf "Hospitals"
def ambulatoryGap : Calc Quantity := providerGapOf "Practices and ambulatory care"
def residentialGap : Calc Quantity := providerGapOf "Nursing homes"

def longTermShare : Calc Quantity := gapShare "Long-term care"

/-- Germany's spending per person on one function, and the mean of the high performers. -/
def partOf (name : String) (germany : Bool) : Calc Quantity := do
  let rows ← comparison functions
  let (_, de, m, _) ← Calc.need name (rows.find? (·.1 == name))
  return { value := if germany then de else m, decimals := 0, unit := " PPS" }

def focusAdministration : Calc Quantity := partOf "Administration" true
def performerAdministration : Calc Quantity := partOf "Administration" false

/-- The latest value of a series for Germany. -/
def focusLatest (id : String) (decimals : Nat := 1) (unit := "") : Calc Quantity := do
  let (_, v) ← Calc.need id (← latest focus id)
  return { value := v, decimals, unit }

/-- The mean over the high performers of the latest value of a series. -/
def performerMean (id : String) (decimals : Nat := 1) (unit := "") : Calc Quantity := do
  let perf ← performers
  let vs ← perf.filterMapM fun p => do return (← latest p.country id).map (·.2)
  Calc.step "Took the mean of the high performers." (some "Σ values ÷ countries")
  if vs.isEmpty then throw s!"no {id} of the high performers"
  return { value := vs.foldl (· + ·) 0 / vs.size.toFloat, decimals, unit }

def focusOutOfPocket : Calc Quantity := focusLatest "health-out-of-pocket" 0 "%"
def performerOutOfPocket : Calc Quantity := performerMean "health-out-of-pocket" 0 "%"
def focusUnmet : Calc Quantity := focusLatest "unmet-medical-needs" 1 "%"
def performerUnmet : Calc Quantity := performerMean "unmet-medical-needs" 1 "%"
def focusNurses : Calc Quantity := focusLatest "nurses" 0
def performerNurses : Calc Quantity := performerMean "nurses" 0
def focusPreventable : Calc Quantity := focusLatest "preventable-mortality" 0
def performerPreventable : Calc Quantity := performerMean "preventable-mortality" 0
def focusStay : Calc Quantity := focusLatest "hospital-stay" 1 " days"
def performerStay : Calc Quantity := performerMean "hospital-stay" 1 " days"

end Polity.Analyses.Health

open Polity Polity.Doc Polity.Analyses.Health

def Polity.Analyses.Health.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Health systems in Europe" =>
%%%
slug := "health"
date := "2026-12-25"
summary := "What Europe's health systems cost and what they achieve, where Germany's money goes, and what the countries that do well for less do differently."
tags := #["health", "Germany", "Europe"]
%%%

In {value focusYear}[], the latest year with both figures, Germany spent {value focusSpending}[] per person on health, counted in purchasing power standards (PPS) so that a unit buys about the same in every country. The median of the European countries compared was {value medianSpending}[]; only Switzerland spent more. For the money, Germans died of treatable causes at a rate of {value focusTreatable}[] per 100,000 before the age of 75; the median was {value medianTreatable}[].

Treatable mortality counts deaths that timely and effective care could have avoided: from appendicitis, from cancers found early enough, from heart attacks treated in time. It is the outcome closest to what a health system does, and Eurostat counts it the same way in every country.

# Cost and outcome

:::figure costMortality
Each dot is a country. The dashed curve is the {model "health-regression"}[least-squares line] of mortality against the logarithm of spending; the dashed straight lines are the medians. The step line joins the countries no other country beats on both spending and mortality.
:::

Across countries, spending accounts for {value rSquared}[] of the spread in treatable mortality, and doubling it goes with {value slopeDoubling}[] fewer deaths per 100,000. Much of that is wealth: rich countries spend more and their people live healthier lives. Germany lies {value focusResidual}[] deaths per 100,000 above the line: of all the countries, only Latvia and Lithuania lie further above it.

:::figure costLife
The same for life expectancy at birth, which depends on far more than care: on smoking, diet, drink and income.
:::

:::figure residuals
Treatable mortality less what the line predicts for each country's spending. Germany is in blue, the high performers in green.
:::

# The high performers

The {model "high-performers"}[high performers] are the countries that spend less than the median and have lower treatable mortality than the median. The rule finds {value performerCount}[]: {value performerNames}[]. Each spends little more than half of what Germany spends, and loses fewer people to treatable causes.

:::figure sideBySide
The latest value of each series, with its year, and the median of all countries compared. Unmet need counts people who needed a medical examination but did not get one because it cost too much, was too far, or the wait was too long.
:::

:::figure mortalityOverTime
Treatable mortality has fallen in all four countries since 2011, least in Germany, where it has not fallen since 2019.
:::

:::figure spendingOverTime
Spending per person in purchasing power standards.
:::

# Where Germany's money goes

:::figure byFunction
Spending per person by what it pays for, in each country's latest year.
:::

Germany spends {value totalGap}[] more per person than the mean of the high performers. The largest part of the difference, {value longTermGap}[] or {value longTermShare}[], is long-term care: nursing for the old and the chronically ill. That part must be read with care. Eurostat warns that countries record it differently, and in Spain and Italy much of such care is given by families, unpaid and uncounted.

Inpatient care, the treatment of patients who stay in hospital overnight, accounts for {value inpatientGap}[], or {value inpatientShare}[] of the difference. Medicines bought outside hospital account for {value medicinesGap}[], or {value medicinesShare}[]. Administration costs Germany {value focusAdministration}[] per person against {value performerAdministration}[]: Germany's money passes through some hundred health insurers, Spain's, Italy's and Slovenia's mostly through one national system.

:::figure functionGap
Germany's spending per person on each function less the mean of the high performers.
:::

Split by who receives the money, the difference looks different. Germany's hospitals receive only {value hospitalGap}[] more per person than those of the high performers, though Germany spends much more on inpatient care: in Spain and Italy hospitals also run much of the outpatient care that in Germany doctors in their own practices provide. Those practices, with the services that nurse people at home, receive {value ambulatoryGap}[] more; nursing homes {value residentialGap}[] more.

:::figure byProvider
The same money split by who receives it.
:::

:::figure providerGap
Germany's spending per person at each kind of provider less the mean of the high performers.
:::

# Hospitals

Germany has {value focusBeds}[] hospital beds per 100,000 people, more than any other country compared; the high performers have {value performerBeds}[] on average. A German patient stays {value focusStay}[] on average, against {value performerStay}[]. Germany also employs {value focusNurses}[] nurses per 100,000 people against {value performerNurses}[], but spread over many more beds and patients.

:::figure beds
Beds in hospitals per 100,000 people. The dashed line is the median.
:::

:::figure stay
The average length of a stay in hospital for curative care.
:::

:::figure bedsOverTime
Germany has cut beds since 2000, as the others have, but it started high and is still there.
:::

# Who pays, and who goes without

What Germany gets for its money is easy access. Only {value focusUnmet}[] of Germans went without an examination they needed, against {value performerUnmet}[] in the high performers, and households pay {value focusOutOfPocket}[] of the cost themselves, against {value performerOutOfPocket}[]. Part of what the high performers save, their patients pay at the counter or in waiting.

:::figure outOfPocket
The share of health spending households pay themselves, at the point of care.
:::

:::figure unmet
People of 16 and over who needed an examination but did not get one.
:::

# What this shows, and what it does not

Germany pays more for health than any country compared but Switzerland, and its people die of treatable causes more often than in Spain, Italy and Slovenia, which spend little more than half as much. Of the difference in money, the largest parts are long-term care, which is counted unevenly, and care in hospital, where Germany keeps more beds and keeps patients longer than any of them. Medicines and administration add a smaller part each. In return Germans wait less and pay less at the point of care.

The comparison does not show that cutting hospitals would save lives. Treatable mortality depends on more than care: on how early people seek it, and on the health they bring. Preventable mortality, the deaths that prevention and public health could have avoided, is {value focusPreventable}[] per 100,000 in Germany against {value performerPreventable}[] in the high performers. That gap points to how people live, not only to how they are treated. What the comparison does show is that the countries that do better spend less, and spend it differently.
