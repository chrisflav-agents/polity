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

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) (empty : String := "none") : String :=
  match names.toList.reverse with
  | [] => empty
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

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

def nacId : String := "health-spending-nac"
def wageId : String := "average-wage"

/-- How spending is counted: in purchasing power standards, or as a share of the average wage. -/
inductive Lens where
  | pps
  | wages
  deriving BEq, Inhabited

/-- Points with spending counted as a share of the average wage in the same year. -/
def toWages (pts : Array Point) : Calc (Array Point) := do
  let mut out := #[]
  let mut missing := #[]
  for p in pts do
    let nac := (← Calc.series? p.country nacId).bind (·.annualValue? p.year)
    let wage := (← Calc.series? p.country wageId).bind (·.annualValue? p.year)
    match nac, wage with
    | some s, some w => out := out.push { p with spending := wageShare s w }
    | _, _ => missing := missing.push p.country
  Calc.uses Models.spendingInWages "Divided each country's health spending per person by its \
    average annual wage per full-time employee, both in national currency, in the same year."
    (some "spending in wages = health spending per person ÷ average annual wage × 100")
  unless missing.isEmpty do
    Calc.note s!"Left out for want of a wage or of spending in national currency in that year: \
      {", ".intercalate (missing.map nameOf).toList}."
  return out

/-- The points of `points`, with spending counted as a share of the average wage. -/
def wagePoints (outcomeId : String) : Calc (Array Point) := do
  toWages (← points outcomeId)

def lensPoints : Lens → String → Calc (Array Point)
  | .pps, id => points id
  | .wages, id => wagePoints id

def Lens.unit : Lens → String
  | .pps => "health spending per person, PPS"
  | .wages => "health spending per person, % of the average annual wage"

def Lens.decimals : Lens → Nat
  | .pps => 0
  | .wages => 1

def Lens.describe (lens : Lens) (v : Float) : String := match lens with
  | .pps => s!"{formatNumber v 0} PPS per person"
  | .wages => s!"{formatNumber v 1}% of the average wage per person"

/-- The regression line of the outcome on the logarithm of spending, as points to draw. -/
def fitLine (f : Stats.LinearFit) (pts : Array Point) (decimals : Nat := 0) : Line :=
  let xs := pts.map (·.spending)
  let lo := xs.foldl min (xs[0]?.getD 1)
  let hi := xs.foldl max 0
  { id := "fit", name := "Least-squares line", kind := .trend,
    points := (List.range 21).toArray.map fun i =>
      let x := lo + (hi - lo) * i.toFloat / 20
      { t := x, v := f.predict (Float.log x), period := formatNumber x decimals } }

/-- The statistics of a fit, to print with its figure. -/
def fitStats (f : Stats.LinearFit) (unit : String) : Array Stat :=
  #[{ label := "Change when spending doubles", value := f.slope * Float.log 2, decimals := 1,
      unit := s!" {unit}" },
    { label := "R², share of the spread explained", value := f.r2, decimals := 2 },
    { label := "p-value of the slope", value := f.slopePValue, decimals := 3 },
    { label := "Countries", value := f.n.toFloat, decimals := 0 }]

/-- Spending against an outcome, with the frontier, the medians and the regression line. -/
def costOutcome (title outcomeId : String) (lowerIsBetter : Bool) (lens : Lens := .pps) :
    Calc Figure := do
  let pts ← lensPoints lens outcomeId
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
    xUnit := lens.unit, yUnit := s!"{ind.name.toLower}, {unit}",
    points := pts.map fun p =>
      { id := p.country, label := p.country, name := nameOf p.country, x := p.spending,
        y := p.outcome, emphasis := p.country == focus,
        detail := #[s!"Spending {lens.describe p.spending} ({p.year})",
          s!"{ind.name}: {formatNumber p.outcome ind.decimals} {unit}",
          s!"Against the line: {formatNumber (residual f p) 1}"] },
    frontier, lines := #[fitLine f pts lens.decimals],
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
  return { value := ps.size.toFloat, text := andList (ps.map (nameOf ·.country)) "" }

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

/-! ## Two lenses: purchasing power and wages -/

def costMortalityWages : Calc Figure :=
  costOutcome "Spending in wages and treatable mortality" treatableId true .wages

/-- "1st", "2nd", "3rd", "4th". -/
def ordinal (n : Nat) : String :=
  let suffix := if n % 100 ∈ [11, 12, 13] then "th"
    else match n % 10 with | 1 => "st" | 2 => "nd" | 3 => "rd" | _ => "th"
  s!"{n}{suffix}"

/-- Each country's spending in both lenses, with its rank in each (1 spends most), for the
countries both cover. -/
def lensRanks : Calc (Array (String × Float × Nat × Float × Nat)) := do
  let pps ← points treatableId
  let wages ← toWages pps
  let pps := pps.filter fun p => wages.any (·.country == p.country)
  let a := pps.map fun p => (p.country, p.spending)
  let b := wages.map fun p => (p.country, p.spending)
  Calc.step "Ranked the countries by spending in each lens, from the highest; a country moves \
    up when it spends more in wages than in purchasing power, against the others."
    (some "move = rank in PPS − rank in wages")
  return wages.filterMap fun p => do
    let (_, x) ← a.find? (·.1 == p.country)
    return (p.country, x, ← rank? a p.country, p.spending, ← rank? b p.country)

/-- Both lenses side by side, by spending in wages. -/
def lensTable : Calc Figure := do
  let rows ← lensRanks
  let rows := rows.qsort (·.2.2.2.1 > ·.2.2.2.1)
  let move (r₁ r₂ : Nat) : String :=
    if r₁ == r₂ then "–" else if r₁ > r₂ then s!"up {r₁ - r₂}" else s!"down {r₂ - r₁}"
  return {
    title := "Two ways of counting spending", kind := .table,
    columns := #["", "PPS per person", "Rank", "% of the average wage", "Rank", "Moves"],
    cells := rows.map fun (c, x, r₁, w, r₂) =>
      #[{ text := nameOf c }, { text := formatNumber x 0, value := some x },
        { text := toString r₁, value := some r₁.toFloat },
        { text := formatNumber w 1, value := some w },
        { text := toString r₂, value := some r₂.toFloat },
        { text := move r₁ r₂, value := some (r₁.toFloat - r₂.toFloat) }] }

/-- Germany's rank in a lens, as "2nd of 24". -/
def focusRank (wages : Bool) : Calc Quantity := do
  let rows ← lensRanks
  let (_, _, r₁, _, r₂) ← Calc.need focus (rows.find? (·.1 == focus))
  let r := if wages then r₂ else r₁
  return { value := r.toFloat, text := s!"{ordinal r} of {rows.size}" }

def focusRankPps : Calc Quantity := focusRank false
def focusRankWages : Calc Quantity := focusRank true

/-- The countries that move furthest, up (`up`) or down, between the lenses: the `n` that move
most, and every country that moves as far as the last of them, so that a tie never decides who is
named. Equal moves are listed by name. -/
def moversOf (up : Bool) (n : Nat := 3) : Calc (Array (String × Nat)) := do
  let rows ← lensRanks
  let moves := rows.filterMap fun (c, _, r₁, _, r₂) =>
    if up then (if r₁ > r₂ then some (c, r₁ - r₂) else none)
    else if r₂ > r₁ then some (c, r₂ - r₁) else none
  let sorted := moves.qsort fun a b => a.2 > b.2 || (a.2 == b.2 && nameOf a.1 < nameOf b.1)
  let some (_, last) := sorted[n - 1]? <|> sorted.back? | return #[]
  Calc.step s!"Took the {n} countries that move furthest {if up then "up" else "down"}, and \
    every country tied with the last of them."
  return sorted.filter (·.2 ≥ last)

def movers (up : Bool) (n : Nat := 3) : Calc Quantity := do
  let top ← moversOf up n
  let names := top.map fun (c, m) => s!"{nameOf c} ({m} places)"
  return { value := top.size.toFloat, text := andList names }

def moversUp : Calc Quantity := movers true
def moversDown : Calc Quantity := movers false

/-- Luxembourg's average wage counts commuters from across the border, so its place in wages says
less than others'. The sentence follows whether it is among the countries that move furthest down. -/
def commuterNote : Calc Quantity := do
  let down ← moversOf false
  let rows ← lensRanks
  let some (_, _, r₁, _, r₂) := rows.find? (·.1 == "LU")
    | return { value := 0, text := "" }
  let text := if down.any (·.1 == "LU") then
      "Luxembourg's average wage is also paid to the many who commute from across the border, \
      and its residents' health spending is set against it."
    else
      let move := if r₁ == r₂ then "keeps its place" else if r₁ > r₂ then s!"moves up {r₁ - r₂}"
        else s!"moves down {r₂ - r₁}"
      s!"Luxembourg {move}, though its average wage is also paid to the many who commute from \
        across the border and its residents' health spending is set against it."
  return { value := if r₂ > r₁ then (r₂ - r₁).toFloat else 0, text }

def focusWageShare : Calc Quantity := do
  let pts ← wagePoints treatableId
  let p ← Calc.need focus (pts.find? (·.country == focus))
  return { value := p.spending, decimals := 1, unit := "%" }

def medianWageShare : Calc Quantity := do
  let pts ← wagePoints treatableId
  Calc.uses Models.median "Took the median over the countries."
  return { value := ← Calc.need "median" (median? (pts.map (·.spending))), decimals := 1,
           unit := "%" }

/-- Germany's distance from the line, with spending counted in wages. -/
def focusResidualWages : Calc Quantity := do
  let pts ← wagePoints treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  Calc.uses Models.healthRegression "Took the treatable mortality of Germany less the value of \
    the line at its spending in wages." (some "residual = mortality − (a + b · ln(spending))")
  return { value := residual f p, decimals := 0 }

def rSquaredWages : Calc Quantity := do
  let pts ← wagePoints treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression "Took R² of the line, with spending counted in wages."
  return { value := f.r2 * 100, decimals := 0, unit := "%" }

/-- The high performers with spending counted in wages. -/
def performerNamesWages : Calc Quantity := do
  let pts ← wagePoints treatableId
  Calc.uses Models.highPerformers "Kept the countries that spend less of the average wage than \
    the median and have lower treatable mortality than the median."
    (some "spending < median ∧ mortality < median")
  let ps := (highPerformers pts true).qsort (·.outcome < ·.outcome)
  return { value := ps.size.toFloat, text := andList (ps.map (nameOf ·.country)) }

/-- How the high performers change between the lenses: who stays, who joins and who drops out. -/
def performersChange : Calc Quantity := do
  let pps := (← performers).map (·.country)
  let wages := ((highPerformers (← wagePoints treatableId) true).qsort
    (·.outcome < ·.outcome)).map (·.country)
  Calc.step "Compared the high performers in purchasing power with those in wages."
  let stay := pps.filter wages.contains
  let join := wages.filter (!pps.contains ·)
  let leave := pps.filter (!wages.contains ·)
  let names (cs : Array String) := andList (cs.map nameOf)
  let parts := #[if stay.isEmpty then none else some s!"{names stay} stay",
    if join.isEmpty then none else some s!"{names join} join them, because their high wages make their spending look small",
    if leave.isEmpty then none else some s!"{names leave} drop out"]
  let text := "; ".intercalate (parts.filterMap id).toList
  let text := if text.isEmpty then "None stay" else text
  return { value := join.size.toFloat, text }

/-! ## What ambulatory care costs -/

/-- The items of spending on care outside hospital by function: a name, the series summed, and a
colour. -/
def ambulatoryFunctions : Array (String × Array String × String) := #[
  ("General practice", #["health-general-outpatient-pps"], "--cat-1"),
  ("Specialists", #["health-specialised-outpatient-pps"], "--cat-2"),
  ("Dentists", #["health-dental-pps"], "--seq-2"),
  ("Other practitioners and rehabilitation",
    #["health-other-outpatient-pps", "health-outpatient-rehabilitation-pps"], "--cat-5"),
  ("Care at home", #["health-home-care-pps"], "--seq-5"),
  ("Laboratory and imaging", #["health-laboratory-pps", "health-imaging-pps"], "--cat-3"),
  ("Patient transport", #["health-transport-pps"], "--seq-3"),
  ("Prescribed medicines", #["health-prescribed-medicines-pps"], "--cat-4"),
  ("Other medicines and consumables",
    #["health-otc-medicines-pps", "health-medical-nondurables-pps"], "--seq-4"),
  ("Appliances", #["health-appliances-pps"], "--cat-6")]

/-- What care outside hospital adds up to, by function: outpatient care, care at home, ancillary
services and medical goods. The first sets the year. -/
def ambulatoryFunctionTotal : Array String := #["health-outpatient-pps", "health-home-care-pps",
  "health-ancillary-pps", "health-pharmaceuticals-pps", "health-appliances-pps"]

/-- The providers of care outside hospital. -/
def ambulatoryProviders : Array (String × Array String × String) := #[
  ("Medical practices", #["health-medical-practices-pps"], "--cat-2"),
  ("Dental practices", #["health-dental-practices-pps"], "--seq-2"),
  ("Other practitioners", #["health-other-practitioners-pps"], "--cat-5"),
  ("Ambulatory centres", #["health-ambulatory-centres-pps"], "--cat-1"),
  ("Home care services", #["health-home-care-providers-pps"], "--seq-5"),
  ("Laboratories, imaging and transport", #["health-ancillary-providers-pps"], "--cat-3"),
  ("Pharmacies", #["health-pharmacies-pps"], "--cat-4"),
  ("Other retailers of medical goods",
    #["health-appliance-retailers-pps", "health-other-retailers-pps"], "--cat-6")]

/-- What the providers of care outside hospital receive: ambulatory providers, providers of
ancillary services and retailers of medical goods. The first sets the year. -/
def ambulatoryProviderTotal : Array String :=
  #["health-ambulatory-pps", "health-ancillary-providers-pps", "health-retail-pps"]

/-- A country's spending outside hospital split into the items, in the latest year of the first
series of the total: the year, the total, each item (`none` where the country does not report
it, or not all of its parts) and the rest. The parts of the total the country does not report in
that year are returned too: the total leaves them out. -/
def ambulatorySplit (c : String) (items : Array (String × Array String × String))
    (totalIds : Array String) :
    Calc (Option (Nat × Float × Array (Option Float) × Float × Array String)) := do
  let some id₀ := totalIds[0]? | return none
  let some first ← Calc.series? c id₀ | return none
  let some last := first.observations.back? | return none
  let y := last.period.year
  let value (id : String) : Calc (Option Float) := do
    return (← Calc.series? c id).bind (·.annualValue? y)
  let totalParts ← totalIds.mapM fun id => do return (id, ← value id)
  let total := totalParts.foldl (· + ·.2.getD 0) 0
  let missing := totalParts.filterMap fun (id, v) => if v.isNone then some id else none
  let parts ← items.mapM fun (_, ids, _) => ids.mapM value
  let (vals, rest) := breakdown total parts
  return some (y, total, vals, rest, missing)

/-- The name of an indicator, in lower case. -/
def indicatorName (id : String) : String :=
  ((Catalog.indicator? id).map (·.name.toLower)).getD id

/-- Every country's split. -/
def ambulatorySplits (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc (Array (String × Nat × Float × Array (Option Float) × Float)) := do
  let rows ← countries.filterMapM fun c => do
    return (← ambulatorySplit c items totalIds).map fun s => (c, s)
  Calc.step s!"Added up each country's spending per person on care outside hospital by {what}, \
    in the latest year, and split it into the items; what the items leave is spending the \
    country does not split this way." (some "not split = total − Σ items")
  Calc.note "Countries do not all split their spending as finely: an item a country does not \
    report, or reports only in part, is counted in what is not split, and left out of the median \
    of that item."
  for (c, y, _, _, _, missing) in rows do
    unless missing.isEmpty do
      Calc.note s!"{nameOf c} reports no {andList (missing.map indicatorName)} for {y}: its \
        total leaves {if missing.size == 1 then "it" else "them"} out."
  return rows.map fun (c, y, total, vals, rest, _) => (c, y, total, vals, rest)

/-- The countries with a share not split, each with the items it does not report in full and its
year, as a sentence for a caption. -/
def unsplitNote (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc Quantity := do
  let rows ← ambulatorySplits items totalIds what
  let rows := rows.filterMap fun (c, y, _, vals, _) =>
    let gaps := (items.zip vals).filterMap fun ((n, _, _), v) =>
      if v.isNone then some n.toLower else none
    if gaps.isEmpty then none else some (c, y, gaps)
  let rows := rows.qsort fun a b => nameOf a.1 < nameOf b.1
  Calc.step "Listed the countries that do not report every item in full."
  let parts := rows.map fun (c, y, gaps) =>
    if gaps.size == items.size then s!"{nameOf c} reports none of the items ({y})"
    else s!"{nameOf c} ({y}): {andList gaps}"
  let text := if parts.isEmpty then "Every country reports every item."
    else s!"Not reported in full, and so shown as not split: {"; ".intercalate parts.toList}."
  return { value := rows.size.toFloat, text }

def unsplitFunctions : Calc Quantity :=
  unsplitNote ambulatoryFunctions ambulatoryFunctionTotal "function"

def unsplitProviders : Calc Quantity :=
  unsplitNote ambulatoryProviders ambulatoryProviderTotal "provider"

/-- Spending outside hospital by item, stacked, for every country. -/
def ambulatoryStacked (title : String) (items : Array (String × Array String × String))
    (totalIds : Array String) (what : String) : Calc Figure := do
  let rows ← ambulatorySplits items totalIds what
  let rows := rows.qsort (·.2.2.1 > ·.2.2.1)
  return {
    title, kind := .bars, decimals := 0, xUnit := "PPS per person",
    segments := (items.map fun (n, _, col) => ({ name := n, color := col } : Segment)).push
      { name := "Not split", color := "--marker" },
    rows := rows.map fun (c, y, total, vals, rest) =>
      { id := c, label := nameOf c, values := (vals.map (·.getD 0)).push rest,
        emphasis := c == focus, note := some s!"{formatNumber total 0} ({y})" } }

def ambulatoryByFunction : Calc Figure :=
  ambulatoryStacked "What care outside hospital pays for" ambulatoryFunctions
    ambulatoryFunctionTotal "function"

def ambulatoryByProvider : Calc Figure :=
  ambulatoryStacked "Who outside hospital receives the money" ambulatoryProviders
    ambulatoryProviderTotal "provider"

/-- One item compared across the countries that report it. -/
structure ItemRow where
  name : String
  focus : Option Float
  median : Float
  /-- Germany's rank among the countries that report the item, 1 the highest. -/
  rank : Option Nat
  count : Nat
  top : String
  topValue : Float
  deriving Inhabited

/-- Germany against the median on each item, and on the whole. -/
def itemRows (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc (Array ItemRow) := do
  let rows ← ambulatorySplits items totalIds what
  Calc.uses Models.median "Took the median of each item over the countries that report it."
  let row (name : String) (vals : Array (String × Float)) : Option ItemRow := do
    let m ← median? (vals.map (·.2))
    let top ← vals.foldl (fun (a : Option (String × Float)) v =>
      if a.all (·.2 < v.2) then some v else a) none
    return { name, focus := (vals.find? (·.1 == focus)).map (·.2), median := m,
             rank := rank? vals focus, count := vals.size, top := top.1, topValue := top.2 }
  let perItem := items.zipIdx.filterMap fun ((n, _, _), i) =>
    row n (rows.filterMap fun (c, _, _, vals, _) => (vals[i]?.join).map (c, ·))
  let all := row "All care outside hospital" (rows.map fun (c, _, t, _, _) => (c, t))
  return perItem ++ all.toArray

/-- Germany, the median and the highest on each item. -/
def itemTable (title : String) (items : Array (String × Array String × String))
    (totalIds : Array String) (what : String) : Calc Figure := do
  let rows ← itemRows items totalIds what
  let num (v : Float) : Cell := { text := formatNumber v 0, value := some v }
  return {
    title, kind := .table,
    columns := #["", "Germany", "Median", "Germany's rank", "Highest"],
    cells := rows.map fun r =>
      #[{ text := r.name }, (r.focus.map num).getD { text := "–" }, num r.median,
        { text := (r.rank.map fun k => s!"{k} of {r.count}").getD s!"– of {r.count}",
          value := r.rank.map (·.toFloat) },
        { text := s!"{nameOf r.top}, {formatNumber r.topValue 0}", value := some r.topValue }] }

def ambulatoryTable : Calc Figure :=
  itemTable "Care outside hospital, item by item" ambulatoryFunctions ambulatoryFunctionTotal
    "function"

def ambulatoryProviderTable : Calc Figure :=
  itemTable "Providers outside hospital, one by one" ambulatoryProviders ambulatoryProviderTotal
    "provider"

/-- Where Germany spends more than the median, item by item. -/
def outsideHospitalGap : Calc Figure := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let rows := rows.filterMap fun r => r.focus.map fun v => (r, v - r.median)
  let rows := (rows.filter (·.1.name != "All care outside hospital")).qsort (·.2 > ·.2)
  Calc.step "Took Germany's spending on each item less the median." (some "gap = Germany − median")
  return {
    title := "Where Germany spends more than the median outside hospital", kind := .bars,
    decimals := 0, xUnit := "PPS per person, Germany less the median",
    rows := rows.map fun (r, gap) =>
      { id := r.name, label := r.name, values := #[gap],
        note := some s!"{formatNumber gap 0} ({formatNumber (r.focus.getD 0) 0} against \
          {formatNumber r.median 0})",
        color := some (if gap > 0 then "--bad" else "--good") } }

/-- The items on which Germany spends more than the median, the largest gap first, as prose:
"prescribed medicines, then appliances, dentists and transport". -/
def gapItems : Calc Quantity := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let gaps := (rows.filter (·.name != "All care outside hospital")).filterMap fun r =>
    r.focus.bind fun v => if v > r.median then some (r.name.toLower, v - r.median) else none
  let gaps := gaps.qsort (·.2 > ·.2)
  Calc.step "Took the items on which Germany spends more than the median, the largest first."
    (some "gap = Germany − median > 0")
  let text := match gaps.toList with
    | [] => "none of the items"
    | [(a, _)] => a
    | (a, _) :: rest => s!"{a}, then to {andList (rest.toArray.map (·.1))}"
  return { value := gaps.size.toFloat, text }

/-- One item's row. -/
def itemRow (name : String) (provider : Bool := false) : Calc ItemRow := do
  let rows ← if provider then itemRows ambulatoryProviders ambulatoryProviderTotal "provider"
    else itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  Calc.need name (rows.find? (·.name == name))

/-- Germany's spending on an item, or the median. -/
def itemValue (name : String) (germany : Bool) (provider : Bool := false) : Calc Quantity := do
  let r ← itemRow name provider
  let v ← if germany then Calc.need s!"{name} in {focus}" r.focus else pure r.median
  return { value := v, decimals := 0, unit := " PPS" }

/-- Germany's rank on an item, as "2nd of 22". -/
def itemRank (name : String) (provider : Bool := false) : Calc Quantity := do
  let r ← itemRow name provider
  let k ← Calc.need s!"{name} in {focus}" r.rank
  return { value := k.toFloat, text := s!"{ordinal k} of {r.count}" }

def focusOutsideHospital : Calc Quantity := itemValue "All care outside hospital" true
def focusProviderTotal : Calc Quantity :=
  itemValue "All care outside hospital" true (provider := true)
def medianProviderTotal : Calc Quantity :=
  itemValue "All care outside hospital" false (provider := true)
def rankProviderTotal : Calc Quantity := itemRank "All care outside hospital" (provider := true)
def medianOutsideHospital : Calc Quantity := itemValue "All care outside hospital" false
def rankOutsideHospital : Calc Quantity := itemRank "All care outside hospital"

/-- The share of Germany's health spending that goes to care outside hospital. -/
def outsideHospitalShare : Calc Quantity := do
  let r ← itemRow "All care outside hospital"
  let v ← Calc.need focus r.focus
  let (_, total) ← Calc.need "health spending" (← latest focus spendingId)
  Calc.step "Divided Germany's spending on care outside hospital by its health spending."
    (some "share = outside hospital ÷ all health spending × 100")
  return { value := v / total * 100, decimals := 0, unit := "%" }

/-- Germany's largest items, as names with their amounts. -/
def largestItems (n : Nat := 3) : Calc Quantity := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let rows := (rows.filter (·.name != "All care outside hospital")).filterMap fun r =>
    r.focus.map (r.name, ·)
  let top := (rows.qsort (·.2 > ·.2)).extract 0 n
  Calc.step s!"Took Germany's {n} largest items."
  let names := top.map fun (name, v) => s!"{name.toLower} ({formatNumber v 0} PPS)"
  return { value := top.size.toFloat, text := andList names }

def gpFocus : Calc Quantity := itemValue "General practice" true
def gpMedian : Calc Quantity := itemValue "General practice" false
def specialistsFocus : Calc Quantity := itemValue "Specialists" true
def specialistsMedian : Calc Quantity := itemValue "Specialists" false
def dentistsFocus : Calc Quantity := itemValue "Dentists" true
def dentistsMedian : Calc Quantity := itemValue "Dentists" false
def dentistsRank : Calc Quantity := itemRank "Dentists"
def prescribedFocus : Calc Quantity := itemValue "Prescribed medicines" true
def prescribedMedian : Calc Quantity := itemValue "Prescribed medicines" false
def prescribedRank : Calc Quantity := itemRank "Prescribed medicines"
def labFocus : Calc Quantity := itemValue "Laboratory and imaging" true
def labMedian : Calc Quantity := itemValue "Laboratory and imaging" false
def transportFocus : Calc Quantity := itemValue "Patient transport" true
def transportMedian : Calc Quantity := itemValue "Patient transport" false
def appliancesFocus : Calc Quantity := itemValue "Appliances" true
def appliancesMedian : Calc Quantity := itemValue "Appliances" false
def homeCareFocus : Calc Quantity := itemValue "Care at home" true
def homeCareMedian : Calc Quantity := itemValue "Care at home" false
def practicesFocus : Calc Quantity := itemValue "Medical practices" true (provider := true)
def practicesMedian : Calc Quantity := itemValue "Medical practices" false (provider := true)
def pharmaciesFocus : Calc Quantity := itemValue "Pharmacies" true (provider := true)
def pharmaciesMedian : Calc Quantity := itemValue "Pharmacies" false (provider := true)
def otherFocus : Calc Quantity := itemValue "Other practitioners and rehabilitation" true
def otherMedian : Calc Quantity := itemValue "Other practitioners and rehabilitation" false
def centresFocus : Calc Quantity := itemValue "Ambulatory centres" true (provider := true)
def centresMedian : Calc Quantity := itemValue "Ambulatory centres" false (provider := true)
def homeServicesFocus : Calc Quantity := itemValue "Home care services" true (provider := true)
def homeServicesMedian : Calc Quantity := itemValue "Home care services" false (provider := true)


end Polity.Analyses.Health

open Polity Polity.Doc Polity.Analyses.Health

def Polity.Analyses.Health.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Health systems in Europe" =>
%%%
slug := "health"
date := "2026-12-25"
summary := "What Europe's health systems cost, in purchasing power and in wages, and what they achieve; where Germany's money goes, in hospital and outside it, and what the countries that do well for less do differently."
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

# Counted in wages

Purchasing power standards correct spending for the general price level: a PPS buys about the same basket of goods and services in every country. They answer the question how much of what people could otherwise buy goes into health, and they stay the main measure here. But care is mostly the work of people, and wages differ between countries more than the prices of goods do. Where wages are low against prices, a PPS spent on care pays for more hours of doctors and nurses than where wages are high. Economists call this Baumol's cost disease: services whose productivity grows slowly cost more where wages are high.

A second lens therefore counts {model "spending-in-wages"}[spending in wages]: health spending per person as a share of the average annual wage per full-time employee, both in national currency and in the same year, so that no exchange rate or parity enters. Germany spent {value focusWageShare}[] of an average wage on each inhabitant's health; the median was {value medianWageShare}[].

:::figure costMortalityWages
The same as the first figure, with spending counted as a share of the average annual wage per full-time employee.
:::

Ranked by spending per person from the highest, Germany is {value focusRankPps}[] in purchasing power and {value focusRankWages}[] in wages. Its place hardly changes, and it still lies {value focusResidualWages}[] deaths per 100,000 above the line. Other countries move far. A country moves up where wages are low against its general prices and down where they are high: furthest up move {value moversUp}[], furthest down {value moversDown}[]. {value commuterNote}[]

Spending in wages explains less of the spread in treatable mortality, {value rSquaredWages}[] instead of {value rSquared}[]: much of what spending in PPS has in common with mortality is wealth, and dividing by the wage takes part of the wealth out. By the same rule as before, the high performers in wages are {value performerNamesWages}[]. {value performersChange}[].

:::figure lensTable
Each country's spending per person in both lenses, in the same year, and its rank in each from the highest. A country moves up when its money buys more work than goods, against the others.
:::

Which lens is right depends on the question. To ask how much of its means a country gives up for health, what else its people could have bought, PPS is the right one, or the share of GDP. To ask whether a country gets less care for its money than others, the wage lens comes closer, because most of what the money buys is work. Neither captures three things. Medicines and medical devices are bought on world markets at prices that do not follow local wages; for them PPS, or even exchange rates, are the better yardstick. The mix of skills differs: what a doctor earns against the average wage varies between countries, and one country leaves to nurses what another does with doctors. And only part of health spending pays wages, a part that differs between countries, so the true correction lies somewhere between the two lenses. Purchasing power parities for health alone would settle it, but for the care that governments and insurers pay for they are mostly derived from what the staff are paid, and Eurostat does not publish them for health spending as a whole. The wage lens is the stand-in that a reader can check.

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

# What care outside hospital costs

Care outside hospital is what doctors, dentists and other practitioners do in their practices, what laboratories and ambulances do, and the medicines and appliances bought at pharmacies and shops. It cost Germany {value focusOutsideHospital}[] per person, {value outsideHospitalShare}[] of all its health spending and {value rankOutsideHospital}[] from the highest; the median of the countries compared was {value medianOutsideHospital}[]. Germany's largest items are {value largestItems}[].

:::figure ambulatoryByFunction
Spending per person on care outside hospital by function, in each country's latest year: outpatient care, care at home, ancillary services and medical goods. Nursing at home is left out: it is long-term care, counted above. {value unsplitFunctions}[]
:::

Where Germany spends more than the median, it is less on doctors than on what surrounds them. Prescribed medicines cost {value prescribedFocus}[] per person against a median of {value prescribedMedian}[], the most of the countries that report them ({value prescribedRank}[]). Dentists cost {value dentistsFocus}[] against {value dentistsMedian}[], again the most of the countries that report them ({value dentistsRank}[]). Physiotherapists, psychotherapists and other practitioners with outpatient rehabilitation cost {value otherFocus}[] against {value otherMedian}[]; hearing aids, glasses, wheelchairs and other appliances {value appliancesFocus}[] against {value appliancesMedian}[]; ambulances and other patient transport {value transportFocus}[] against {value transportMedian}[]; laboratories and imaging {value labFocus}[] against {value labMedian}[]. The care of doctors itself costs less than the median, as far as countries classify it alike: general practice {value gpFocus}[] against {value gpMedian}[], specialists {value specialistsFocus}[] against {value specialistsMedian}[].

:::figure outsideHospitalGap
Germany's spending per person on each item less the median of the countries that report it.
:::

:::figure ambulatoryTable
Each item for Germany, its median and Germany's rank among the countries that report it, and the country that spends most on it.
:::

The largest item is the one the wage lens says least about. Medicine prices do not follow local wages: they are set by the maker and by each country's negotiations, and they differ a lot between countries; German list prices are among the highest. In Germany a new medicine is sold for its first months at the price its maker asks, before the price negotiated with the health insurers applies.

Split by who receives the money, the picture of the doctors turns round. Germany's medical practices receive {value practicesFocus}[] per person against a median of {value practicesMedian}[], because in Germany specialists treat outpatients in practices of their own, where in most other countries they work in the outpatient departments of hospitals or in ambulatory centres. Germany's ambulatory centres receive {value centresFocus}[] per person, against a median of {value centresMedian}[]. Pharmacies receive {value pharmaciesFocus}[] against {value pharmaciesMedian}[]. Services that nurse people at home receive {value homeServicesFocus}[] against {value homeServicesMedian}[], mostly for nursing people who depend on help, which the split by function counts as long-term care.

Counted by provider, care outside hospital costs Germany {value focusProviderTotal}[] per person against a median of {value medianProviderTotal}[]: {value rankProviderTotal}[] from the highest, against {value rankOutsideHospital}[] by function. The two totals count different things. By provider, the money of the home care services includes their nursing of people who depend on help, which the split by function leaves out as long-term care; and the outpatient care that hospitals give is counted with the hospitals, not here. Germany nurses many people at home and leaves outpatient care to practices rather than hospitals, so both differences raise its place.

:::figure ambulatoryByProvider
The same care split by who receives the money: practices, ambulatory centres, home care services, providers of ancillary services and retailers. The outpatient departments of hospitals are counted with the hospitals, above. {value unsplitProviders}[]
:::

:::figure ambulatoryProviderTable
Each provider for Germany, its median and Germany's rank, and the country whose providers of the kind receive most.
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

Germany pays more for health than any country compared but Switzerland, and its people die of treatable causes more often than in Spain, Italy and Slovenia, which spend little more than half as much. Of the difference in money, the largest parts are long-term care, which is counted unevenly, and care in hospital, where Germany keeps more beds and keeps patients longer than any of them. Medicines and administration add a smaller part each. In return Germans wait less and pay less at the point of care. Counted in wages rather than in purchasing power, the picture keeps its shape: Germany still spends among the most and still lies above the line. Outside hospital, what Germany spends beyond the median goes above all to {value gapItems}[], not to the care of doctors.

The comparison does not show that cutting hospitals would save lives. Treatable mortality depends on more than care: on how early people seek it, and on the health they bring. Preventable mortality, the deaths that prevention and public health could have avoided, is {value focusPreventable}[] per 100,000 in Germany against {value performerPreventable}[] in the high performers. That gap points to how people live, not only to how they are treated. What the comparison does show is that the countries that do better spend less, and spend it differently.
