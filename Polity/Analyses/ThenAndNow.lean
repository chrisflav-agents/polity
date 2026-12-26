import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers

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

/-- Health spending in PPS that the *Health* table keeps: the total and its split by function.
The split by provider and the items within a function count the same money again, and are
broken down in the analysis *Health*. -/
def healthKept : Array String := #["health-spending-pps", "health-inpatient-pps",
  "health-day-care-pps", "health-outpatient-pps", "health-home-care-pps",
  "health-long-term-care-pps", "health-ancillary-pps", "health-pharmaceuticals-pps",
  "health-appliances-pps", "health-prevention-pps", "health-administration-pps"]

/-- Indicators that describe only a part of the country, and are left out. -/
def partOfCountry : Array String := #["youth-confidence"]

def inPps (i : Indicator) : Bool := i.unit.startsWith "PPS"

def healthDetail (i : Indicator) : Bool := inPps i && !healthKept.contains i.id

/-- The indicators of a category that the table considers. -/
def indicatorsOf (cat : Category) : Array Indicator :=
  Catalog.indicators.filter fun i =>
    i.category == cat && !healthDetail i && !partOfCountry.contains i.id

/-- Indicators whose value in one year depends on where the business cycle stood: rates of
change, balances of answers and flows, and the government's budget balance. -/
def cyclical (i : Indicator) : Bool :=
  i.measure == .growth || i.measure == .balance || i.id == "government-balance"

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

/-- The years after `lo` up to `hi` in which the provider flags a break in the series (`b`). -/
def breaksBetween (s : Series) (lo hi : Nat) : Array Nat :=
  s.observations.foldl (init := #[]) fun acc o =>
    let y := o.period.year
    if lo < y && y ≤ hi && o.flag.any (·.contains 'b') && !acc.contains y then acc.push y
    else acc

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

/-- The notes of a table: which rows show no change and why, and which indicators are absent. -/
def notesOf (cat : Category) (all : Array Row) : Calc Unit := do
  let name (r : Row) := r.indicator.name
  let broken := all.filter (·.withheld == some .break)
  unless broken.isEmpty do
    Calc.note s!"No change is shown where the provider flags a break in the series between the \
      two years, as part of the change would be one of method: \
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
  unless means.isEmpty do
    Calc.note s!"{andList (means.map name)}: the mean of the {meanYears} years up to each year \
      (of at least {meanMinYears} with data), as a single year depends on where the business \
      cycle stood."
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
    Calc.note s!"No series for Germany: {andList (absent.map (·.name))}."
  if cat == .health then
    Calc.note "Health spending by provider, and the items within each function, count the same \
      money as the split by function and are left out here; the analysis Health breaks them down."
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

/-- The largest changes of a category, as a sentence: the largest in percent (after inflation
where there is one) and the largest in percentage points. -/
def highlight (cat : Category) : Calc Quantity := do
  let all ← rowsOf cat
  let rows := all.filter fun r => r.fromValue.isSome || r.toValue.isSome
  let shown := rows.filter (·.change.isSome)
  Calc.step "Picked the largest change in percent, after inflation where there is one, and the \
    largest change in percentage points, by size."
  let largest (rs : Array Row) (key : Row → Float) : Option Row :=
    rs.foldl (init := none) fun acc r => match acc with
      | some b => if (key r).abs > (key b).abs then some r else acc
      | none => some r
  let relKey (r : Row) := r.real.getD (r.change.getD 0)
  let pctPart := (largest (shown.filter (relative ·.indicator)) relKey).map fun r =>
    s!"in {r.indicator.name} \
      ({signed (relKey r) 1}%{if r.real.isSome then " after inflation" else ""})"
  let pts := shown.filter fun r => !relative r.indicator && r.indicator.unit.startsWith "%"
  let ptPart := (largest pts (·.change.getD 0)).map fun r =>
    s!"in {r.indicator.name} ({signed (r.change.getD 0) r.indicator.decimals} pp)"
  let count := s!"{shown.size} of the {rows.size} rows {if shown.size == 1 then "shows" else "show"} \
    a change."
  let text := match pctPart, ptPart with
    | some a, some b =>
      s!"{count} The largest change in percent is {a}, the largest in percentage points {b}."
    | some a, none => s!"{count} The largest change in percent is {a}."
    | none, some b => s!"{count} The largest change in percentage points is {b}."
    | none, none =>
      if shown.isEmpty then
        s!"No row of this table shows a change: the notes below it say why."
      else count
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
  Calc.step "Counted the indicators of the catalog with a series for Germany."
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

How has {value countryName}[] changed between {value fromYearValue}[], a few years after reunification, and {value toYearValue}[], on every indicator polity tracks? The tables below set the two years side by side for one country. They cover the {value seriesCount}[] of the catalog's {value catalogCount}[] indicators that have a series for Germany; the others are named under each table. {value fromYearValue}[] is the start of many series for unified Germany: {value eurostatStart}[]. {value toYearValue}[] is the latest year with broad coverage: {value toYearCoverage}[] of the German series have a value for it, only {value nextYearCoverage}[] for {value nextYearValue}[]. Where a year has no figure, a table uses the nearest year within {value slackValue}[] and shows which.

# How to read the tables

A change is given in percent for amounts and index numbers, such as income or prices, and in percentage points (pp) for shares and rates, such as the unemployment rate: a change in points is the difference of the two rates, while a change in percent would be that difference relative to the first rate. Life expectancy, rates per population and other quantities whose natural change is in their own unit change in that unit. Growth rates, balances of answers (the share of firms or households expecting better times less the share expecting worse) and the budget balance move with the business cycle, so for them each year stands for the mean of the {value meanYearsValue}[] up to it.

The column *After inflation* is given for amounts in current euros or national currency: it is the change {model "real-prices"}[after deflating by consumer prices] of the two years. Amounts in constant prices are already real, and amounts in purchasing power standards (PPS) are shown without it: a PPS is a unit that buys the same basket of goods in every country of a year, made for comparing countries, not years. Where the provider flags a break in a series between the two years, such as a new survey, the table shows no change. Each series can be followed year by year in the {series "DE" "cpi"}[data].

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

The tables show how much each indicator moved between the two years, and which way: {value changeCount}[] of the {value rowCount}[] rows have a change. They describe change, not its causes: a table cannot tell what was the work of policy, of the economy, of an ageing population or of the world outside.

Some of what they cannot show is a matter of method. In {value brokenCount}[] rows the provider flags a break in the series between the two years, and no change is shown. {value incomeBrokenCount}[] of them are in income and poverty, where the early figures come from a different survey, the ECHP, than the later ones from EU-SILC, which Germany later made part of the Mikrozensus; employment rates and education levels have breaks of their own. The notes under each table give the years. Where a series has a break that its provider does not flag, the change shown is partly one of method too. A single year depends on where the business cycle stood, and the means over {value meanYearsValue}[] for the most cyclical indicators only soften that: the economy grew by {value growthTo}[] in {value toYearValue}[]. *After inflation* deflates by the consumer price index, which follows the basket of an average household and may not match what a given household buys. And {value absentCount}[] indicators of the catalog have no German series and are absent, as is every year in between: two years say nothing of the path between them.
