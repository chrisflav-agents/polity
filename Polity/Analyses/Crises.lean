import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers

/-!
# Crises since 1950

The figures of the analysis, then its text.
-/

namespace Polity.Analyses.Crises

open Lean Polity

def focus : String := "DE"

/-- The crises of the focus country, with the two series economic crises are found in. -/
def overview : Calc Api.CrisisOverview := do
  let store ← Calc.storeOf #[focus] #[Catalog.gdpGrowthId, Catalog.inflationId]
  let some country := Catalog.country? focus | throw s!"no country {focus}"
  Calc.uses Models.economicCrisis
    s!"Found the economic crises: runs of years in which real GDP fell or consumer prices rose \
      by {formatNumber Catalog.inflationThreshold 0}% or more."
    (some s!"crisis year ⇔ GDP growth < 0 ∨ inflation ≥ \
      {formatNumber Catalog.inflationThreshold 0}%")
  Calc.uses Models.crisisRules
    "Took the catalogued events that meet the rule of their domain, and counted every crisis in \
    the decade it began in."
  for k in Catalog.crisisCriteria do
    for l in k.sources do Calc.cite l
  return Api.crises store country none

def domainName : CrisisDomain → String
  | .war => "War and military threat"
  | .economy => "Economic crisis"
  | .pandemic => "Pandemic"
  | .disaster => "Disaster"
  | .terror => "Terrorism"
  | .refugees => "Refugee movement"

def decadeLabel (d : CrisisDecade) : String :=
  if d.throughYear < d.decade + 9 then s!"{d.decade}–{(toString d.throughYear).drop 2}"
  else s!"{d.decade}s"

def yearsOf (d : CrisisDecade) : Nat := d.throughYear - d.decade + 1

def rate (d : CrisisDecade) : Float := d.total.toFloat / (yearsOf d).toFloat

/-- Crises by the decade they began in. -/
def decades : Calc Figure := do
  let c ← overview
  if let some y := c.economyFrom then
    Calc.note s!"Economic crises are counted from {y}, the first year with both series; the \
      decades before undercount them."
  let num (n : Nat) : Cell := { text := toString n, value := some n.toFloat }
  return {
    title := "How often crises came", kind := .custom, component := "decades",
    payload := toJson c.decades,
    columns := #["Decade"] ++ CrisisDomain.all.map domainName ++
      #["All", "Per year", "Years in crisis", "Most domains at once"],
    cells := c.decades.map fun d =>
      #[{ text := decadeLabel d }] ++
        CrisisDomain.all.map (fun dom =>
          num ((d.counts.find? (·.domain == dom)).map (·.count) |>.getD 0)) ++
        #[num d.total, { text := formatNumber (rate d) 2, value := some (rate d) },
          { text := s!"{d.yearsInCrisis} of {yearsOf d}", value := some d.yearsInCrisis.toFloat },
          num d.mostConcurrent] }

/-- Every crisis over the years it lasted. -/
def timeline : Calc Figure := do
  let c ← overview
  let start := (c.years[0]?.map (·.year)).getD Catalog.crisisFrom
  return {
    title := "When they came and how they \
      overlapped", kind := .custom, component := "crisisTimeline",
    payload := Json.mkObj [("episodes", toJson c.episodes), ("years", toJson c.years),
      ("country", toJson focus), ("from", toJson start), ("to", toJson c.throughYear)],
    columns := #["Crisis", "Domain", "From", "To", "Why it counts"],
    cells := c.episodes.map fun e =>
      #[{ text := e.title }, { text := domainName e.domain },
        { text := toString e.firstYear, value := some e.firstYear.toFloat },
        { text := toString e.lastYear, value := some e.lastYear.toFloat }, { text := e.basis }] }

/-- The decades counted fully in every domain. -/
def complete : Calc (Array CrisisDecade) := do
  let c ← overview
  let ds := c.decades.filter (·.incomplete.isEmpty)
  if ds.isEmpty then throw "no decade is counted fully"
  Calc.step "Took the decades in which every domain is counted from the start."
  return ds

def meanRate : Calc Quantity := do
  let ds ← complete
  Calc.step "Divided all their crises by all their years." (some "Σ crises ÷ Σ years")
  let total := ds.foldl (· + ·.total) 0
  let years := ds.foldl (· + yearsOf ·) 0
  return { value := total.toFloat / years.toFloat, decimals := 2 }

def best (pick : CrisisDecade → CrisisDecade → Bool) (what : String) : Calc CrisisDecade := do
  let ds ← complete
  Calc.step s!"Picked the decade with the {what} crises a year." (some "crises ÷ years of the \
    decade")
  return ds.foldl (init := ds[0]!) fun a b => if pick b a then b else a

def mostDecade : Calc Quantity := do
  let d ← best (rate · > rate ·) "most"
  return { value := d.decade.toFloat, text := s!"the {decadeLabel d}" }

def mostRate : Calc Quantity := do
  let d ← best (rate · > rate ·) "most"
  return { value := rate d, decimals := 2 }

def fewestDecade : Calc Quantity := do
  let d ← best (rate · < rate ·) "fewest"
  return { value := d.decade.toFloat, text := s!"the {decadeLabel d}" }

def fewestRate : Calc Quantity := do
  let d ← best (rate · < rate ·) "fewest"
  return { value := rate d, decimals := 2 }

def overlapDecade : Calc Quantity := do
  let ds ← complete
  Calc.step "Picked the decade with the most domains in crisis in the same year."
  let d := ds.foldl (init := ds[0]!) fun a b => if b.mostConcurrent > a.mostConcurrent then b else a
  return { value := d.mostConcurrent.toFloat, decimals := 0,
           text := s!"{d.mostConcurrent}, in the {decadeLabel d}" }

/-- A chart of series as published, with the economic crises shaded. -/
def around (title : String) (series : Array (String × String)) (decimals : Nat := 1) :
    Calc Figure := do
  let c ← overview
  let start := (c.years[0]?.map (·.year)).getD Catalog.crisisFrom
  let fig ← Calc.seriesFigure title focus series decimals start
  Calc.step "Shaded the economic crises behind the lines."
  return { fig with spans := (c.episodes.filter (·.domain == .economy)).map fun e =>
    { id := e.id, title := e.title, «from» := e.firstYear.toFloat, to := e.lastYear.toFloat + 1 } }

def outputPrices : Calc Figure :=
  around "Output and prices" #[("gdp-growth", "GDP growth"), ("inflation", "Inflation")]

def unemployment : Calc Figure :=
  around "Unemployment" #[("unemployment-rate-long", "Registered unemployment"),
    ("youth-unemployment-long", "Youth unemployment (15–24)")]

def military : Calc Figure :=
  around "Military expenditure" #[("military-expenditure", "Military expenditure")]

def youthConfidence : Calc Figure :=
  around "How the young see the future" #[("youth-confidence", "15–24, West"),
    ("youth-confidence-12-25", "12–25, Germany")] 0

def youthSuicide : Calc Figure :=
  around "Suicides among the young" #[("youth-suicide-rate", "Suicide rate, 15–24")]

/-- The rule of each domain, with the crises it counted. -/
def criteria : Calc Figure := do
  let c ← overview
  Calc.step "Listed the rule of each domain and the crises that meet it."
  return {
    title := "What counts as a crisis", kind := .table,
    columns := #["Domain", "Rule", "Not counted", "Counted"],
    cells := c.criteria.map fun k =>
      let eps := c.episodes.filter (·.domain == k.domain)
      let span (e : CrisisEpisode) :=
        if e.lastYear > e.firstYear then s!"{e.firstYear}–{e.lastYear}" else toString e.firstYear
      #[{ text := k.name }, { text := k.rule }, { text := k.excludes },
        { text := ", ".intercalate (eps.map fun e => s!"{e.title} ({span e})").toList }] }

end Polity.Analyses.Crises

open Polity Polity.Doc Polity.Analyses.Crises

def Polity.Analyses.Crises.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Crises since 1950" =>
%%%
slug := "crises"
date := "2026-12-22"
summary := "Whether a generation lives through more crises than another depends on what counts as one. Every crisis here meets a written rule, and economic crises are found in the data."
tags := #["crises", "history", "Germany"]
%%%

Whether a generation lives through more crises than another depends on what counts as one. Here every domain has a {model "crisis-rules"}[rule with a threshold and a source], and an event counts only if it meets its rule. Economic crises are not chosen at all but {model "economic-crisis"}[found in the series of output and prices].

# How often crises came

Over the decades counted fully in every domain, Germany saw {value meanRate}[] crises a year. The most came in {value mostDecade}[], with {value mostRate}[] a year; the fewest in {value fewestDecade}[], with {value fewestRate}[]. The most domains in crisis at once: {value overlapDecade}[].

:::figure decades
Crises by the decade they began in, stacked by domain. A decade not yet over counts fewer years: compare crises a year.
:::

# When they came and how they overlapped

:::figure timeline
Every crisis over the years it lasted, and below how many domains were in crisis in each year.
:::

# Around the crises

The economic crises are shaded in every chart.

:::figure outputPrices
The two series economic crises are found in. Before 1960 (growth: 1961) from the long series of Destatis for West Germany.
:::

:::figure unemployment
Registered unemployment (Bundesagentur für Arbeit) and the unemployment of 15- to 24-year-olds in the labour force survey (OECD), both for West Germany until 1990.
:::

:::figure military
What the state spent on its armed forces as a share of GDP: high in the Cold War, low after it, rising again since 2022.
:::

:::figure youthConfidence
The share of young people who see the future of society with confidence, in the waves of the Shell youth study: 15- to 24-year-olds in West Germany until 2010, and 12- to 25-year-olds in all of Germany since 2006. The two series ask different groups and are not one line.
:::

:::figure youthSuicide
Suicides of people aged 15 to 24 per 100,000 of that age (WHO), West Germany until 1990: a hard measure of distress, unlike diagnoses, which depend on how often people seek help.
:::

# What counts as a crisis

The rules count events, not how threatening they felt or how present they were in the news. Crises are counted in the decade they began in.

:::figure criteria
The rule of each domain, what it leaves out, and the crises it counts.
:::
