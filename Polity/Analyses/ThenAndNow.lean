import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers
import Polity.Analyses.Society

/-!
# Then and now

Germany in two years, on every indicator with data, side by side.
-/

namespace Polity.Analyses.ThenAndNow

open Polity

def focus : String := "DE"

def fromYear : Nat := 1995

def toYear : Nat := 2024

/-- The years a cyclical indicator is averaged over, up to and including each of the two years. -/
def meanYears : Nat := 5

/-- The fewest years with data a mean of `meanYears` needs. -/
def meanMinYears : Nat := 3

/-- No relative change is shown from a starting value below this, in the indicator's unit: a
percentage of almost nothing says little. -/
def smallStart : Float := 10

def categoryName : Category → String
  | .economy => "Economy"
  | .prices => "Prices"
  | .labour => "Work"
  | .income => "Income and poverty"
  | .socialProtection => "Social protection"
  | .publicFinance => "Public finances"
  | .demography => "Population"
  | .health => "Health"
  | .housing => "Housing"
  | .environment => "Environment"
  | .education => "Education and access"
  | .politics => "Democracy and politics"
  | .safety => "Crime and safety"

def categoryOrder : Array Category := #[.economy, .income, .socialProtection, .labour, .prices,
  .housing, .publicFinance, .demography, .health, .education, .politics, .safety, .environment]

/-- The codes of the health accounts' split by function (`icha11_hc`) that the *Health* table
keeps: the total and the main functions. The split by provider (`icha11_hp`) and the items
within a function count the same money again, and are broken down in the analysis *Health*. -/
def mainFunctions : Array String := #["TOT_HC", "HC11_21", "HC12_22", "HC13_23", "HC14_24", "HC3",
  "HC4", "HC51", "HC52", "HC6", "HC7"]

/-- Health spending from other sources that is an item within a function: what public insurance
pays for psychotherapy and for remedies. -/
def healthItems : Array String := #["psychotherapy-public", "remedies-public"]

/-- Indicators that describe only a part of the country, and are left out. -/
def partOfCountry : Array String := #["youth-confidence"]

def inPps (i : Indicator) : Bool := i.unit.startsWith "PPS"

/-- Whether an indicator is a provider or an item within a function of health spending, in
whatever unit: by the dimension its source reads, not by its unit. -/
def healthDetail (i : Indicator) : Bool :=
  healthItems.contains i.id || i.sources.any fun s => s.filters.any fun f =>
    f.key == "icha11_hp" || (f.key == "icha11_hc" && !mainFunctions.contains f.value)

/-- The indicators of a category that the table considers. -/
def indicatorsOf (cat : Category) : Array Indicator :=
  Catalog.indicators.filter fun i =>
    i.category == cat && !healthDetail i && !partOfCountry.contains i.id

/-- Indicators whose value in one year depends on where the business cycle stood: rates of
change, balances of answers and flows, and the government's budget balance. -/
def cyclical (i : Indicator) : Bool :=
  i.measure == .growth || i.measure == .balance || i.id == "government-balance"

/-- Flows of people, averaged as the cyclical indicators are, but for a reason of their own: they
swing from year to year with wars and refugee movements more than with the business cycle. -/
def flows : Array String := #["net-migration"]

/-- Indicators whose change reads best in their own unit (years, rates per population), although
they are amounts. -/
def inUnit (i : Indicator) : Bool :=
  i.unit == "years" || i.unit == "days" || i.unit.startsWith "per " ||
    i.unit.startsWith "births per"

/-- Whether a change of the indicator is shown in percent. -/
def relative (i : Indicator) : Bool := i.measure.relativeChange && !inUnit i

/-- Written after a change in the unit: ` pp` for percentages. -/
def pointSuffix (i : Indicator) : String :=
  if i.unit.startsWith "%" then " pp"
  else if i.unit == "years" || i.unit == "days" || i.unit == "persons" then " " ++ i.unit
  else ""

/-- The unit written after a change in the unit, with its space: ` pp`, ` years`,
` per 100,000`. -/
def unitSuffix (i : Indicator) : String :=
  let p := pointSuffix i
  if !p.isEmpty then p
  else if i.unit.startsWith "index" || i.unit.endsWith "points" then " points"
  else " " ++ i.unit

def roundTo (x : Float) (d : Nat) : Float :=
  let k := Float.pow 10 d.toFloat
  (x * k).round / k

/-- A number with its sign: `+4.2`, `−1.0`, `0.0`. -/
def signed (x : Float) (d : Nat) : String :=
  (if roundTo x d > 0 then "+" else "") ++ formatNumber x d

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) : String :=
  match names.toList.reverse with
  | [] => "none"
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

def yearList (ys : Array Nat) : String := ", ".intercalate (ys.toList.map toString)

/-- The mean of a series over the `meanYears` years up to `year`, with the first and last year
with data, if at least `meanMinYears` of them have data. -/
def meanUpTo (s : Series) (year : Nat) : Option (Float × Nat × Nat) := Id.run do
  let ys := (List.range meanYears).reverse.filterMap fun d =>
    if d ≤ year then (s.annualValue? (year - d)).map ((year - d), ·) else none
  if ys.length < meanMinYears then return none
  let some (first, _) := ys.head? | return none
  let some (last, _) := ys.getLast? | return none
  return some (ys.foldl (· + ·.2) 0 / ys.length.toFloat, first, last)

/-- The years after `lo` up to `hi` in which the series is flagged with a break (`b`), by its provider or
by the breaks the catalog records (`Catalog.seriesBreaks`). A recorded break that falls in a gap of
the series flags the first observation after it, and is given by its own year. -/
def breaksBetween (s : Series) (lo hi : Nat) : Array Nat :=
  let obs := s.observations
  obs.zipIdx.foldl (init := #[]) fun acc (o, i) =>
    if !(lo < o.period.year && o.period.year ≤ hi && o.flag.any (·.contains 'b')) then acc else
    let prev := if i == 0 then none else obs[i - 1]?.map (·.period)
    let recorded := Catalog.seriesBreaks.find? fun b =>
      b.country == s.country && b.indicator == s.indicator && !(o.period < b.period) &&
        prev.all (· < b.period)
    let y := (recorded.map (·.period.year)).getD o.period.year
    if acc.contains y then acc else acc.push y

/-- Why a change is not shown although both values are there. -/
inductive Withheld where
  | break
  | pps
  | small
  deriving BEq, Repr, Inhabited

/-- One indicator in the two years. -/
structure Row where
  indicator : Indicator
  /-- The first and last year each value stands for: one year, or the years of a mean. -/
  fromYears : Option (Nat × Nat) := none
  fromValue : Option Float := none
  toYears : Option (Nat × Nat) := none
  toValue : Option Float := none
  /-- The years with a break in the series between the two values. -/
  breaks : Array Nat := #[]
  /-- The change shown: in percent if `relative`, otherwise in the unit, from the rounded values. -/
  change : Option Float := none
  /-- The change in percent after inflation, for amounts in current prices. -/
  real : Option Float := none
  withheld : Option Withheld := none
  /-- The first and last year of the series. -/
  span : Nat × Nat := (0, 0)

/-- The row of an indicator from its series and its comparison by `Api.compare`. -/
def Row.of (i : Indicator) (s : Series) (c : Api.YearComparison) : Row :=
  let single (y : Option Nat) := y.map fun y => (y, y)
  let (fy, fv, ty, tv) :=
    if cyclical i then
      let a := meanUpTo s fromYear
      let b := meanUpTo s toYear
      (a.map (·.2), a.map (·.1), b.map (·.2), b.map (·.1))
    else (single c.fromYear, c.fromValue, single c.toYear, c.toValue)
  let breaks := match fy, ty with
    | some (f, _), some (_, t) => breaksBetween s f t
    | _, _ => #[]
  let d := i.decimals
  let (change, withheld) : Option Float × Option Withheld := match fv, tv with
    | some a, some b =>
      if !breaks.isEmpty then (none, some .break)
      else if inPps i then (none, some .pps)
      else if relative i then
        if (roundTo a d).abs < smallStart then (none, some .small) else (c.pctChange, none)
      else (some (roundTo b d - roundTo a d), none)
    | _, _ => (none, none)
  let first := (s.observations[0]?.map (·.period.year)).getD 0
  let last := (s.observations.back?.map (·.period.year)).getD 0
  { indicator := i, fromYears := fy, fromValue := fv, toYears := ty, toValue := tv, breaks,
    change, real := if change.isSome && relative i then c.realPctChange else none, withheld,
    span := (first, last) }

/-- Every indicator of a category with a series for the focus country, in the two years. -/
def rowsOf (cat : Category) : Calc (Array Row) := do
  let inds := indicatorsOf cat
  let store ← Calc.storeOf #[focus] ((inds.map (·.id)).push Catalog.deflatorId)
  let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
  Calc.step s!"Took each indicator in {fromYear} and {toYear}, or the nearest year within \
    {Api.compareSlack}; for growth rates, balances and the budget balance the mean of the \
    {meanYears} years up to each. The change is in percent for amounts and indices, and in the \
    unit for shares, rates, years and rates per population, from the rounded values."
    (some "change in the unit = round(b) − round(a); change in percent = (b ÷ a − 1) × 100")
  Calc.uses Models.realPrices "Deflated the change of amounts in current prices by consumer \
    prices." (some "change after inflation = (b ÷ (a × CPI(to) ÷ CPI(from)) − 1) × 100")
  let compared := Api.compare store country fromYear toYear
  return inds.filterMap fun i => do
    let s ← store.find? focus i.id
    let c ← compared.find? (·.indicator == i.id)
    return Row.of i s c

def yearText (asked : Nat) : Option (Nat × Nat) → String
  | some (f, l) => if f != l then s!" (mean {f}–{l})" else if l != asked then s!" ({l})" else ""
  | none => ""

def valueCell (v : Option Float) (years : Option (Nat × Nat)) (asked d : Nat) : Cell :=
  match v with
  | some x => { text := formatNumber x d ++ yearText asked years, value := some x }
  | none => { text := "no data" }

def changeCell (r : Row) : Cell :=
  let i := r.indicator
  match r.change, r.withheld with
  | some x, _ =>
    if relative i then { text := signed x 1 ++ "%", value := some x }
    else { text := signed x i.decimals ++ pointSuffix i, value := some x }
  | none, some .break => { text := s!"break ({yearList r.breaks})" }
  | _, _ => { text := "–" }

/-- The year an event of the catalog began. -/
def eventYear (r : Reform) : Option Nat := (r.date.take 4).toString.toNat?

/-- A title in the middle of a sentence: `Energy price shock` becomes `energy price shock`, while
`COVID-19 pandemic` stays. -/
def inSentence (title : String) : String :=
  match title.toList with
  | c :: d :: rest => if d.isLower then String.ofList (c.toLower :: d :: rest) else title
  | _ => title

/-- The crises of the economy and the pandemics of the catalog that began in the `meanYears`
years up to `y`, without those that follow from another of them, as prose. -/
def shocksBefore (y : Nat) : Calc Quantity := do
  let lo := y + 1 - meanYears
  let inWindow := (Catalog.reformsOf focus).filter fun r =>
    (eventYear r).any (fun t => lo ≤ t && t ≤ y) &&
      r.crisis.any fun c => c.domain == .economy || c.domain == .pandemic
  let ids := inWindow.map (·.id)
  let kept := inWindow.filter fun r => !(r.crisis.bind (·.linkedTo)).any ids.contains
  Calc.step s!"Listed the economic crises and pandemics of the catalog that began from {lo} to \
    {y}, without those that follow from another of them."
  let names := kept.map fun r =>
    s!"the {inSentence r.title}{((eventYear r).map fun t => s!" of {t}").getD ""}"
  return { value := kept.size.toFloat, decimals := 0,
           text := if kept.isEmpty then "no crisis of the catalog" else andList names }

/-- The years of the `meanYears` up to `y` in which GDP fell, as a clause. -/
def fallsBefore (y : Nat) : Calc Quantity := do
  let s ← Calc.series focus Catalog.gdpGrowthId
  let ys := ((List.range meanYears).map (y + 1 - meanYears + ·)).filter fun t =>
    (s.annualValue? t).any (· < 0)
  Calc.step s!"Listed the years from {y + 1 - meanYears} to {y} in which GDP growth was below zero."
  return { value := ys.length.toFloat, decimals := 0,
           text := if ys.isEmpty then "GDP grew in each of them"
             else s!"GDP fell in {andList (ys.toArray.map toString)}" }

/-- The notes of a table: which rows show no change and why, and which indicators are absent. -/
def notesOf (cat : Category) (all : Array Row) : Calc Unit := do
  let name (r : Row) := r.indicator.name
  let broken := all.filter (·.withheld == some .break)
  unless broken.isEmpty do
    Calc.note s!"No change is shown where the provider flags a break in the series, or the catalog \
      records one, between the two \
      years, as part of the change would be one of method: \
      {"; ".intercalate (broken.toList.map fun r => s!"{name r} ({yearList r.breaks})")}."
    if cat == .income then
      Calc.cite { label := "Eurostat: European Community Household Panel (ECHP), 1994–2001",
                  url := "https://ec.europa.eu/eurostat/web/microdata/european-community-household-panel" }
      Calc.cite { label := "Destatis, WISTA 6/2019: Die Neuregelung des Mikrozensus ab 2020",
                  url := "https://www.destatis.de/DE/Methoden/WISTA-Wirtschaft-und-Statistik/2019/06/neuregelung-mikrozensus-062019.html" }
      Calc.note "The income and poverty figures of the 1990s come from the European Community \
        Household Panel (ECHP), those from 2005 from EU-SILC, a different survey; from 2020 \
        Germany's EU-SILC is part of the Mikrozensus."
  if all.any fun r => inPps r.indicator && r.fromValue.isSome && r.toValue.isSome then
    Calc.note "Spending in PPS is shown for its level; its change over time is given in euros \
      after inflation in the row Health spending per person, national currency."
  let small := all.filter (·.withheld == some .small)
  unless small.isEmpty do
    Calc.note s!"No change in percent is shown from a starting value below \
      {formatNumber smallStart 0}: {andList (small.map name)}."
  let means := all.filter fun r => cyclical r.indicator && (r.fromValue.isSome || r.toValue.isSome)
  let cycle := means.filter (!flows.contains ·.indicator.id)
  unless cycle.isEmpty do
    let shocks ← shocksBefore toYear
    let fell ← fallsBefore toYear
    Calc.note s!"{andList (cycle.map name)}: the mean of the {meanYears} years up to each year \
      (of at least {meanMinYears} with data), as a single year depends on where the business \
      cycle stood. The years {toYear + 1 - meanYears}–{toYear} include {shocks.text}, and \
      {fell.text}: their means average over these shocks rather than take out the cycle."
  let flowRows := means.filter (flows.contains ·.indicator.id)
  unless flowRows.isEmpty do
    Calc.note s!"{andList (flowRows.map name)}: the mean of the {meanYears} years up to each year \
      (of at least {meanMinYears} with data), as flows of people swing from year to year with \
      wars and refugee movements."
  let fromOnly := all.filter fun r => r.fromValue.isSome && r.toValue.isNone
  unless fromOnly.isEmpty do
    Calc.note s!"No value for {toYear}: \
      {"; ".intercalate (fromOnly.toList.map fun r => s!"{name r} (to {r.span.2})")}."
  let toOnly := all.filter fun r => r.fromValue.isNone && r.toValue.isSome
  unless toOnly.isEmpty do
    Calc.note s!"No value for {fromYear}, as the series begins later or too late for a mean: \
      {"; ".intercalate (toOnly.toList.map fun r =>
        if r.span.1 ≤ fromYear then s!"{name r} (from {r.span.1}, too few years for a mean)"
        else s!"{name r} (from {r.span.1})")}."
  let neither := all.filter fun r => r.fromValue.isNone && r.toValue.isNone
  unless neither.isEmpty do
    Calc.note s!"Left out for want of a value near either year: \
      {"; ".intercalate (neither.toList.map fun r => s!"{name r} ({r.span.1}–{r.span.2})")}."
  let stored := all.map (·.indicator.id)
  let absent := (indicatorsOf cat).filter fun i => !stored.contains i.id
  unless absent.isEmpty do
    let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
    Calc.note s!"No series for {country.name}: {andList (absent.map (·.name))}."
  if cat == .health then
    Calc.note "Health spending by provider, and the items within each function, count the same \
      money as the split by function and are left out here, whatever their unit, as are the \
      amounts public insurance pays for psychotherapy and remedies; the analysis Health breaks \
      them down."
  for id in partOfCountry do
    if let some i := Catalog.indicator? id then
      if i.category == cat then
        let last := (← Calc.series? focus id).bind (·.observations.back?)
        Calc.note s!"Left out: {i.name}, which covers West Germany only\
          {(last.map fun o => s!" and ends in {o.period.year}").getD ""}."

/-- Every indicator of a category in the two years. -/
def table (cat : Category) : Calc Figure := do
  let all ← rowsOf cat
  let rows := all.filter fun r => r.fromValue.isSome || r.toValue.isSome
  if rows.isEmpty then throw s!"no indicator of {categoryName cat}"
  notesOf cat all
  return {
    title := categoryName cat, kind := .table,
    columns := #["Indicator", "Unit", toString fromYear, toString toYear, "Change (% or points)",
      "After inflation"],
    cells := rows.map fun r =>
      let i := r.indicator
      #[{ text := i.name }, { text := i.unit },
        valueCell r.fromValue r.fromYears fromYear i.decimals,
        valueCell r.toValue r.toYears toYear i.decimals, changeCell r,
        { text := (r.real.map fun x => signed x 1 ++ "%").getD "–", value := r.real }] }

/-- The kinds of change a row can show. -/
inductive ChangeKind where
  /-- In percent, after inflation where there is one. -/
  | percent
  /-- In percentage points. -/
  | points
  /-- In the indicator's own unit: years, per 100,000, per 100 of working age. -/
  | unit
  deriving BEq, Repr, Inhabited

def Row.kind (r : Row) : ChangeKind :=
  if relative r.indicator then .percent
  else if r.indicator.unit.startsWith "%" then .points
  else .unit

/-- The size by which changes of a kind are ranked: the change in percent after inflation where
there is one; the change in points; a change in the unit relative to the starting value, as
units differ. A balance of answers is not ranked in the unit: it is above or below zero, and
relative to a start near zero any change would be large. -/
def Row.rankKey (r : Row) : Float :=
  match r.kind with
  | .percent => r.real.getD (r.change.getD 0)
  | .points => r.change.getD 0
  | .unit =>
    let a := (r.fromValue.map (roundTo · r.indicator.decimals)).getD 0
    if a == 0 || r.indicator.measure == .balance then 0 else r.change.getD 0 / a

/-- Whether an indicator is an index of prices, whose change in percent is before inflation. -/
def priceIndex (i : Indicator) : Bool :=
  i.measure == .index && (i.category == .prices || i.category == .housing) &&
    i.id != Catalog.deflatorId

/-- The change of a row as written in a sentence: `+18.6% after inflation`, `+232.2% before
inflation` for an index of prices, `−4.8 pp`, `+4.4 years`. -/
def Row.changeText (r : Row) : String :=
  let x := r.change.getD 0
  match r.kind with
  | .percent =>
    let what := if r.real.isSome then " after inflation"
      else if priceIndex r.indicator then " before inflation" else ""
    s!"{signed r.rankKey 1}%{what}"
  | _ => signed x r.indicator.decimals ++ unitSuffix r.indicator

/-- The row with the largest change of a kind, by `Row.rankKey`. -/
def largestOf (rows : Array Row) (k : ChangeKind) : Option Row :=
  (rows.filter fun r => r.change.isSome && r.kind == k && r.rankKey != 0).foldl (init := none)
    fun acc r =>
    match acc with
    | some b => if r.rankKey.abs > b.rankKey.abs then some r else acc
    | none => some r

def rankStep : Calc Unit :=
  Calc.step "Picked the largest change in percent (after inflation where there is one), the \
    largest in percentage points, and the largest in the unit relative to its starting value \
    (not for balances of answers), by size." (some "size in the unit = |round(b) − round(a)| ÷ |round(a)|")

/-- The largest changes of a category, as a sentence: the largest in percent (after inflation
where there is one), in percentage points, and in the unit. -/
def highlight (cat : Category) : Calc Quantity := do
  let all ← rowsOf cat
  let rows := all.filter fun r => r.fromValue.isSome || r.toValue.isSome
  let shown := rows.filter (·.change.isSome)
  rankStep
  let part (k : ChangeKind) (label : String) := (largestOf shown k).map fun r =>
    s!"{label} {r.indicator.name} ({r.changeText})"
  let parts := #[part .percent "in percent in", part .points "in percentage points in",
    part .unit "in the unit in"].filterMap id
  let count := s!"{shown.size} of the {rows.size} rows {if shown.size == 1 then "shows" else "show"} \
    a change."
  let text :=
    if shown.isEmpty then s!"No row of this table shows a change: the notes below it say why."
    else if shown.size == 1 then
      match shown[0]? with
      | some r => s!"{count} It is in {r.indicator.name} ({r.changeText})."
      | none => count
    else if parts.isEmpty then count
    else s!"{count} The largest change is {andList parts}."
  return { value := shown.size.toFloat, decimals := 0, text }

def economy : Calc Figure := table .economy
def income : Calc Figure := table .income
def socialProtection : Calc Figure := table .socialProtection
def labour : Calc Figure := table .labour
def prices : Calc Figure := table .prices
def housing : Calc Figure := table .housing
def publicFinance : Calc Figure := table .publicFinance
def demography : Calc Figure := table .demography
def health : Calc Figure := table .health
def education : Calc Figure := table .education
def politics : Calc Figure := table .politics
def safety : Calc Figure := table .safety
def environment : Calc Figure := table .environment

def economyChanges : Calc Quantity := highlight .economy
def incomeChanges : Calc Quantity := highlight .income
def socialProtectionChanges : Calc Quantity := highlight .socialProtection
def labourChanges : Calc Quantity := highlight .labour
def pricesChanges : Calc Quantity := highlight .prices
def housingChanges : Calc Quantity := highlight .housing
def publicFinanceChanges : Calc Quantity := highlight .publicFinance
def demographyChanges : Calc Quantity := highlight .demography
def healthChanges : Calc Quantity := highlight .health
def educationChanges : Calc Quantity := highlight .education
def politicsChanges : Calc Quantity := highlight .politics
def safetyChanges : Calc Quantity := highlight .safety
def environmentChanges : Calc Quantity := highlight .environment

/-! ## Numbers in the text -/

def year (y : Nat) : Quantity := { value := y.toFloat, decimals := 0, text := toString y }

def countryName : Calc Quantity := do
  let c ← Calc.need s!"country {focus}" (Catalog.country? focus)
  return { value := 0, text := c.name }

def fromYearValue : Calc Quantity := return year fromYear
def toYearValue : Calc Quantity := return year toYear
def nextYearValue : Calc Quantity := return year (toYear + 1)

def slackValue : Calc Quantity :=
  return { value := Api.compareSlack.toFloat, decimals := 0, unit := " years" }

def meanYearsValue : Calc Quantity :=
  return { value := meanYears.toFloat, decimals := 0, unit := " years" }

/-- The series of the focus country for every indicator of the catalog. -/
def focusSeries : Calc (Array Series) := do
  let store ← Calc.storeOf #[focus] (Catalog.indicators.map (·.id))
  return Catalog.indicators.filterMap fun i => store.find? focus i.id

def seriesCount : Calc Quantity := do
  let ss ← focusSeries
  let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
  Calc.step s!"Counted the indicators of the catalog with a series for {country.name}."
  return { value := ss.size.toFloat, decimals := 0 }

def catalogCount : Calc Quantity := do
  Calc.step "Counted the indicators of the catalog."
  return { value := Catalog.indicators.size.toFloat, decimals := 0 }

def absentCount : Calc Quantity := do
  let ss ← focusSeries
  return { value := (Catalog.indicators.size - ss.size).toFloat, decimals := 0 }

/-- How many of the German series from Eurostat begin in `fromYear`, and whether more begin then
than in any other year, as a sentence. -/
def eurostatStart : Calc Quantity := do
  let ss := (← focusSeries).filter (·.provenance.provider == "Eurostat")
  let firsts := ss.filterMap fun s => s.observations[0]?.map (·.period.year)
  let countOf (y : Nat) := (firsts.filter (· == y)).size
  let k := countOf fromYear
  let others := firsts.filter (· != fromYear)
  let most := others.all fun y => countOf y < k
  Calc.step s!"Counted the German series from Eurostat by their first year."
  let text := s!"{k} of the {ss.size} German series from Eurostat begin in {fromYear}, " ++
    (if most then "more than in any other year"
     else "though not more than in every other year")
  return { value := k.toFloat, decimals := 0, text }

/-- How many German series have a value in a year. -/
def coverageIn (y : Nat) : Calc Quantity := do
  let ss ← focusSeries
  Calc.step s!"Counted the German series with a value in {y}."
  return { value := (ss.filter fun s => (s.annualValue? y).isSome).size.toFloat, decimals := 0 }

def toYearCoverage : Calc Quantity := coverageIn toYear
def nextYearCoverage : Calc Quantity := coverageIn (toYear + 1)

/-- The rows of all tables. -/
def allRows : Calc (Array Row) := do
  let mut out := #[]
  for cat in categoryOrder do
    out := out ++ (← rowsOf cat)
  return out

def brokenCount : Calc Quantity := do
  let rows ← allRows
  Calc.step "Counted the rows without a change for a break in the series."
  return { value := (rows.filter (·.withheld == some .break)).size.toFloat, decimals := 0 }

def incomeBrokenCount : Calc Quantity := do
  let rows ← rowsOf .income
  Calc.step "Counted the rows of income and poverty without a change for a break in the series."
  return { value := (rows.filter (·.withheld == some .break)).size.toFloat, decimals := 0 }

def changeCount : Calc Quantity := do
  let rows ← allRows
  Calc.step "Counted the rows with a change."
  return { value := (rows.filter (·.change.isSome)).size.toFloat, decimals := 0 }

/-- The largest change of each kind over all tables, as a sentence: the same rule as each
table's sentence, applied to every row. -/
def mainChanges : Calc Quantity := do
  let rows ← allRows
  rankStep
  let part (k : ChangeKind) (label : String) := (largestOf rows k).map fun r =>
    s!"{label} {r.indicator.name} ({r.changeText})"
  let parts := #[part .percent "in percent is in", part .points "in percentage points in",
    part .unit "in the unit, relative to where it started, in"].filterMap id
  let text := if parts.isEmpty then "No row of the tables shows a change."
    else s!"Over all tables, the largest change {andList parts}."
  return { value := parts.size.toFloat, decimals := 0, text }

/-- Whether a row's change went the way the catalog calls better (`some true`), worse
(`some false`), or neither: no change, or an indicator without a better direction. -/
def Row.better? (r : Row) : Option Bool :=
  if r.change.isNone then none
  else match r.kind with
    | .percent => Society.improved r.indicator.polarity r.rankKey 1
    | _ => Society.improved r.indicator.polarity (r.change.getD 0) r.indicator.decimals

/-- Groups of indicators that measure nearly the same thing, so that their rows overlap: each still
counts once in `betterCount`, which names the groups. -/
def overlapGroups : Array (String × Array String) := #[
  ("rows of GDP and national income",
    #["gdp-current", "gdp-per-capita", "gdp-per-capita-ppp", "gni-current"]),
  ("unemployment rates", #["unemployment-rate", "unemployment-rate-long",
    "unemployment-rate-lfs", "youth-unemployment-rate", "youth-unemployment-long"]),
  ("employment rates", #["employment-rate", "employment-rate-lfs"]),
  ("average wages", #["average-wage", "real-average-wage"]),
  ("ratios of the earnings deciles", #["earnings-p90-p10", "earnings-p50-p10", "earnings-p90-p50"]),
  ("shares of low pay", #["low-pay-incidence", "low-wage-share"]),
  ("indices of democracy", #["electoral-democracy", "liberal-democracy"])]

/-- The groups of `overlapGroups` with at least two of `rows`, as "4 rows of GDP and national
income". -/
def overlapsAmong (rows : Array Row) : Array String :=
  overlapGroups.filterMap fun (label, ids) =>
    let n := (rows.filter (ids.contains ·.indicator.id)).size
    if n ≥ 2 then some s!"{n} {label}" else none

/-- How many changes went the better way and how many the worse, as a sentence that names the
rows measuring nearly the same thing. -/
def betterCount : Calc Quantity := do
  let rows ← allRows
  let judgedRows := rows.filter (·.better?.isSome)
  let judged := judgedRows.filterMap (·.better?)
  let better := (judged.filter id).size
  Calc.step "Counted the changes of indicators for which the catalog names a better direction \
    (higher or lower), by the direction they went: after inflation where there is one. Each row \
    counts once."
  let overlaps := overlapsAmong judgedRows
  let caveat := if overlaps.isEmpty then "" else
    s!". Each row counts once, though some measure nearly the same thing ({andList overlaps}), \
      so the tally is not a weighting"
  let text := s!"Of the {judged.size} changes in indicators where the catalog calls higher or \
    lower better, {better} went the better way and {judged.size - better} the worse{caveat}"
  return { value := better.toFloat, decimals := 0, text }

def growthTo : Calc Quantity := do
  let s ← Calc.series focus Catalog.gdpGrowthId
  let v ← Calc.need s!"GDP growth in {toYear}" (s.annualValue? toYear)
  return { value := v, decimals := 1, unit := "%" }

def rowCount : Calc Quantity := do
  let rows ← allRows
  return { value := (rows.filter fun r => r.fromValue.isSome || r.toValue.isSome).size.toFloat,
           decimals := 0 }

end Polity.Analyses.ThenAndNow

open Polity Polity.Doc Polity.Analyses.ThenAndNow

def Polity.Analyses.ThenAndNow.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Then and now" =>
%%%
slug := "then-and-now"
date := "2026-12-26"
summary := "Germany a few years after reunification and today, side by side, on every indicator with data: amounts in euros also after inflation, and no change shown across a break in a series."
tags := #["overview", "Germany"]
%%%

How has {value countryName}[] changed between {value fromYearValue}[], a few years after reunification, and {value toYearValue}[], on every indicator polity tracks? The tables below set the two years side by side for one country. They cover the {value seriesCount}[] of the catalog's {value catalogCount}[] indicators that have a series for {value countryName}[]; the others are named under each table. {value fromYearValue}[] is the start of many series for unified Germany: {value eurostatStart}[]. {value toYearValue}[] is the latest year with broad coverage: {value toYearCoverage}[] of the German series have a value for it, only {value nextYearCoverage}[] for {value nextYearValue}[]. Where a year has no figure, a table uses the nearest year within {value slackValue}[] and shows which.

# How to read the tables

A change is given in percent for amounts and index numbers, such as income or prices, and in percentage points (pp) for shares and rates, such as the unemployment rate: a change in points is the difference of the two rates, while a change in percent would be that difference relative to the first rate. Life expectancy, rates per population and other quantities whose natural change is in their own unit change in that unit. Growth rates, balances of answers (the share of firms or households expecting better times less the share expecting worse) and the budget balance move with the business cycle, and net migration swings with wars and refugee movements, so for them each year stands for the mean of the {value meanYearsValue}[] up to it.

The column *After inflation* is given for amounts in current euros or national currency: it is the change {model "real-prices"}[after deflating by consumer prices] of the two years. Amounts in constant prices are already real, and amounts in purchasing power standards (PPS) are shown without it: a PPS is a unit that buys the same basket of goods in every country of a year, made for comparing countries, not years. Where the provider flags a break in a series between the two years, such as a new survey, or the catalog records one, the table shows no change. Each series can be followed year by year in the {series "DE" "cpi"}[data].

# Economy

{value economyChanges}[]

:::figure economy
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Income and poverty

{value incomeChanges}[]

:::figure income
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Social protection

{value socialProtectionChanges}[]

:::figure socialProtection
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Work

{value labourChanges}[]

:::figure labour
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Prices

{value pricesChanges}[]

:::figure prices
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Housing

{value housingChanges}[]

:::figure housing
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Public finances

{value publicFinanceChanges}[]

:::figure publicFinance
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Population

{value demographyChanges}[]

:::figure demography
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Health

{value healthChanges}[] Spending by provider and the finer items are broken down in {analysis "health"}[Health systems in Europe].

:::figure health
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Education and access

{value educationChanges}[]

:::figure education
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Democracy and politics

{value politicsChanges}[]

:::figure politics
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Crime and safety

{value safetyChanges}[]

:::figure safety
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Environment

{value environmentChanges}[]

:::figure environment
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# What this shows, and what it does not

The main changes are chosen here by one rule, the one each table's sentence follows: the largest change in percent (after inflation where there is one), in percentage points, and in the unit relative to where it started. {value mainChanges}[] {value betterCount}[].

The tables show how much each indicator moved between the two years, and which way: {value changeCount}[] of the {value rowCount}[] rows have a change. They describe change, not its causes: a table cannot tell what was the work of policy, of the economy, of an ageing population or of the world outside.

Some of what they cannot show is a matter of method. In {value brokenCount}[] rows the provider flags a break in the series between the two years, or the catalog records one, and no change is shown. {value incomeBrokenCount}[] of them are in income and poverty, where the early figures come from a different survey, the ECHP, than the later ones from EU-SILC, which Germany later made part of the Mikrozensus. The rates of the labour force survey break in 2005, when the Mikrozensus became a survey spread over the year, and the registered count of the unemployed in the same year, when it took in the recipients of Arbeitslosengeld II; education levels have breaks of their own. The notes under each table give the years. Where a series has a break that its provider does not flag, the change shown is partly one of method too. A single year depends on where the business cycle stood, and the means over {value meanYearsValue}[] for the most cyclical indicators only soften that: the economy grew by {value growthTo}[] in {value toYearValue}[]. *After inflation* deflates by the consumer price index, which follows the basket of an average household and may not match what a given household buys. And {value absentCount}[] indicators of the catalog have no German series and are absent, as is every year in between: two years say nothing of the path between them.
