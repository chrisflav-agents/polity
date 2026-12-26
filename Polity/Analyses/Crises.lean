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

/-- The label of a decade in a table or chart: `1990s`, or its years if not all are counted
(`1951–59`, `2020–25`). -/
def decadeLabel (d : CrisisDecade) : String :=
  if d.fromYear > d.decade || d.throughYear < d.decade + 9 then
    s!"{d.fromYear}–{(toString d.throughYear).drop 2}"
  else s!"{d.decade}s"

/-- The name of a decade in a sentence: `the 1990s`, or its years (`2020–2025`). -/
def decadeName (d : CrisisDecade) : String :=
  if d.fromYear > d.decade || d.throughYear < d.decade + 9 then
    s!"{d.fromYear}–{d.throughYear}"
  else s!"the {d.decade}s"

/-- Names joined as in a sentence: `a`, `a and b`, `a, b and c`. -/
def joinNames (xs : Array String) : String :=
  match xs.back? with
  | none => ""
  | some l => if xs.size == 1 then l else s!"{", ".intercalate xs.pop.toList} and {l}"

def yearsOf (d : CrisisDecade) : Nat := d.throughYear + 1 - d.fromYear

def isPart (d : CrisisDecade) : Bool := yearsOf d < 10

def rate (d : CrisisDecade) : Float := d.total.toFloat / (yearsOf d).toFloat

def distinctRate (d : CrisisDecade) : Float := d.distinct.toFloat / (yearsOf d).toFloat

/-- A year as text, so that it is not written as a number with a thousands separator. -/
def yearQ (y : Nat) : Quantity := { value := y.toFloat, decimals := 0, text := toString y }

def count (n : Nat) : Quantity := { value := n.toFloat, decimals := 0 }

/-- Crises by the decade they began in. -/
def decades : Calc Figure := do
  let c ← overview
  if let (some y, some d) := (c.economyFrom, c.decades[0]?) then
    let before := c.episodes.filter (·.firstYear < d.fromYear)
    Calc.note s!"The {d.decade}s are counted from {y}, the first year with both economic series, \
      in every domain; {before.size} crises of other domains began before."
  if let some d := c.decades.back? then
    if isPart d then
      Calc.note s!"The {d.decade}s are counted to {d.throughYear}, {yearsOf d} years."
  let num (n : Nat) : Cell := { text := toString n, value := some n.toFloat }
  let per (v : Float) : Cell := { text := formatNumber v 2, value := some v }
  return {
    title := "How often crises came", kind := .custom, component := "decades",
    payload := toJson c.decades,
    columns := #["Decade", "Years"] ++ CrisisDomain.all.map domainName ++
      #["All", "Per year", "Once per event", "Once per event, per year", "Years in crisis",
        "Most domains at once"],
    cells := c.decades.map fun d =>
      #[{ text := decadeLabel d }, num (yearsOf d)] ++
        CrisisDomain.all.map (fun dom =>
          num ((d.counts.find? (·.domain == dom)).map (·.count) |>.getD 0)) ++
        #[num d.total, per (rate d), num d.distinct, per (distinctRate d),
          { text := s!"{d.yearsInCrisis} of {yearsOf d}", value := some d.yearsInCrisis.toFloat },
          num d.mostConcurrent] }

/-- Every crisis over the years it lasted. -/
def timeline : Calc Figure := do
  let c ← overview
  let start := (c.years[0]?.map (·.year)).getD Catalog.crisisFrom
  let title (id : String) := (c.episodes.find? (·.id == id)).map (·.title) |>.getD id
  return {
    title := "When they came and how they \
      overlapped", kind := .custom, component := "crisisTimeline",
    payload := Json.mkObj [("episodes", toJson c.episodes), ("years", toJson c.years),
      ("country", toJson focus), ("from", toJson start), ("to", toJson c.throughYear)],
    columns := #["Crisis", "Domain", "From", "To", "Why it counts", "Follows from"],
    cells := c.episodes.map fun e =>
      #[{ text := e.title }, { text := domainName e.domain },
        { text := toString e.firstYear, value := some e.firstYear.toFloat },
        { text := toString e.lastYear, value := some e.lastYear.toFloat }, { text := e.basis },
        { text := (e.linkedTo.map title).getD "" }] }

/-- Every decade, each counted from the first year in which every domain is counted. -/
def counted : Calc (Array CrisisDecade) := do
  let c ← overview
  let ds := c.decades.filter (yearsOf · > 0)
  if ds.isEmpty then throw "no decade is counted"
  Calc.step "Took every decade, each from the first year in which every domain is counted: the \
    first decade from the first year with both economic series."
  return ds

/-- The first and the last year counted. -/
def span : Calc Quantity := do
  let ds ← counted
  let a := ds[0]!.fromYear
  let b := ds.back!.throughYear
  Calc.step "Took the first and the last year counted."
  return { value := (b + 1 - a).toFloat, decimals := 0, text := s!"{a} to {b}" }

def meanOf (ds : Array CrisisDecade) (n : CrisisDecade → Nat) : Float :=
  (ds.foldl (· + n ·) 0).toFloat / (ds.foldl (· + yearsOf ·) 0).toFloat

def meanRate : Calc Quantity := do
  let ds ← counted
  Calc.step "Divided all their crises by all their years." (some "Σ crises ÷ Σ years")
  return { value := meanOf ds (·.total), decimals := 2 }

def distinctMeanRate : Calc Quantity := do
  let ds ← counted
  Calc.step "Divided all their crises, counted once per event, by all their years."
    (some "Σ crises once per event ÷ Σ years")
  return { value := meanOf ds (·.distinct), decimals := 2 }

/-- The decades with the most (or fewest) of `n` a year, all of them if several tie. The rates
are compared as fractions, so that ties are exact. -/
def extremes (ds : Array CrisisDecade) (n : CrisisDecade → Nat) (most : Bool) :
    Array CrisisDecade :=
  let better (a b : CrisisDecade) :=
    if most then n a * yearsOf b > n b * yearsOf a else n a * yearsOf b < n b * yearsOf a
  let same (a b : CrisisDecade) := n a * yearsOf b == n b * yearsOf a
  match ds.foldl (init := (none : Option CrisisDecade)) fun m d =>
      match m with
      | none => some d
      | some m => if better d m then some d else some m with
  | none => #[]
  | some b => ds.filter (same · b)

def best (n : CrisisDecade → Nat) (most : Bool) (what : String) : Calc (Array CrisisDecade) := do
  let ds ← counted
  Calc.step s!"Picked the decade with the {if most then "most" else "fewest"} {what} a year, or \
    all of them if several tie." (some "crises ÷ years of the decade")
  return extremes ds n most

def namesQ (ds : Array CrisisDecade) : Quantity :=
  { value := (ds[0]?.map (·.decade.toFloat)).getD 0,
    text := joinNames (ds.map decadeName) }

def rateQ (ds : Array CrisisDecade) (n : CrisisDecade → Nat) : Quantity :=
  { value := (ds[0]?.map fun d => (n d).toFloat / (yearsOf d).toFloat).getD 0, decimals := 2 }

def mostDecade : Calc Quantity := return namesQ (← best (·.total) true "crises")
def mostRate : Calc Quantity := return rateQ (← best (·.total) true "crises") (·.total)
def fewestDecade : Calc Quantity := return namesQ (← best (·.total) false "crises")
def fewestRate : Calc Quantity := return rateQ (← best (·.total) false "crises") (·.total)

/-- The decade not yet over, if the last one is. -/
def partDecade : Calc CrisisDecade := do
  let ds ← counted
  let some d := ds.back? | throw "no decade"
  Calc.step "Took the last decade counted."
  return d

def partName : Calc Quantity := do
  let d ← partDecade
  return { value := d.decade.toFloat, text := decadeName d }

def partYears : Calc Quantity := return count (yearsOf (← partDecade))
def partTotal : Calc Quantity := return count (← partDecade).total
def partDistinct : Calc Quantity := return count (← partDecade).distinct

/-- The first decade, counted from a later year. -/
def firstCounted : Calc Quantity := do
  let ds ← counted
  Calc.step "Took the first year counted in the first decade."
  return yearQ ds[0]!.fromYear

def firstRate : Calc Quantity := do
  let ds ← counted
  return rateQ #[ds[0]!] (·.total)

/-- How many crises are left out by counting each event once. -/
def linkedCount : Calc Quantity := do
  let ds ← counted
  Calc.step "Counted the crises that follow from another crisis counted, in another domain."
  return count (ds.foldl (· + ·.total) 0 - ds.foldl (· + ·.distinct) 0)

def distinctMost : Calc Quantity := return namesQ (← best (·.distinct) true "crises once per event")
def distinctMostRate : Calc Quantity :=
  return rateQ (← best (·.distinct) true "crises once per event") (·.distinct)

/-- The decades next to the most, once per event. -/
def distinctNext : Calc (Array CrisisDecade) := do
  let top ← best (·.distinct) true "crises once per event"
  let ds ← counted
  Calc.step "Picked, among the other decades, the one with the most crises once per event a year."
  return extremes (ds.filter fun d => !top.any (·.decade == d.decade)) (·.distinct) true

def distinctNextName : Calc Quantity := return namesQ (← distinctNext)
def distinctNextRate : Calc Quantity := return rateQ (← distinctNext) (·.distinct)

/-- The decades in crisis in the largest share of their years. -/
def shareMost : Calc (Array CrisisDecade) := do
  let ds ← counted
  Calc.step "Picked the decades with the largest share of years in which some crisis was going \
    on." (some "years in crisis ÷ years of the decade")
  return extremes ds (·.yearsInCrisis) true

def shareMostNames : Calc Quantity := return namesQ (← shareMost)
def shareMostValue : Calc Quantity := do
  let ds ← shareMost
  return { value := (ds[0]?.map fun d => 100 * d.yearsInCrisis.toFloat / (yearsOf d).toFloat).getD 0,
           decimals := 0, unit := "%" }

/-- The share of a decade's years that a count of crises at random falls in. -/
def chanceCoverage : Float := 0.9

def coverageQ : Calc Quantity := do
  Calc.uses Models.crisesAtRandom "Took the range that a count at random falls in with this \
    probability."
  return { value := 100 * chanceCoverage, decimals := 0, unit := "%" }

def rangeText (r : Nat × Nat) : String := s!"{r.1} to {r.2}"

/-- The range of crises a span of years would bring if they came at random at a mean rate. -/
def chance (mean : Calc Quantity) (years : Calc Nat) : Calc (Nat × Nat) := do
  let m ← mean
  let y ← years
  Calc.uses Models.crisesAtRandom s!"Took the range a Poisson count with mean \
    {formatNumber m.value 2} × {y} years falls in with a probability of \
    {formatNumber (100 * chanceCoverage) 0}%."
    (some "λ = rate × years; P(k) = e^(−λ) λ^k ÷ k!")
  return Crises.poissonRange (m.value * y.toFloat) chanceCoverage

def chanceTen : Calc Quantity := do
  let r ← chance meanRate (pure 10)
  return { value := r.2.toFloat, text := rangeText r }

def chancePart : Calc Quantity := do
  let r ← chance meanRate (return yearsOf (← partDecade))
  return { value := r.2.toFloat, text := rangeText r }

def chancePartDistinct : Calc Quantity := do
  let r ← chance distinctMeanRate (return yearsOf (← partDecade))
  return { value := r.2.toFloat, text := rangeText r }

def against (n : Nat) (r : Nat × Nat) : String :=
  if n > r.2 then "above" else if n < r.1 then "below" else "within"

/-- The full decades outside the range of a count at random, by name. -/
def fullAgainstChance : Calc Quantity := do
  let ds ← counted
  let r ← chance meanRate (pure 10)
  Calc.step "Picked the full decades whose count lies outside the range."
  let out := (ds.filter (!isPart ·)).filter fun d => d.total < r.1 || d.total > r.2
  return { value := out.size.toFloat, decimals := 0,
           text := if out.isEmpty then "none lie"
             else s!"{joinNames (out.map decadeName)} {if out.size == 1 then "lies" else "lie"}" }

def partAgainstChance : Calc Quantity := do
  let d ← partDecade
  let r ← chance meanRate (return yearsOf d)
  Calc.step "Compared the count of the decade with the range."
  return { value := d.total.toFloat, text := against d.total r }

def partDistinctAgainstChance : Calc Quantity := do
  let d ← partDecade
  let r ← chance distinctMeanRate (return yearsOf d)
  Calc.step "Compared the count once per event of the decade with the range."
  return { value := d.distinct.toFloat, text := against d.distinct r }

def decadeCount : Calc Quantity := return count (← counted).size

/-- The chance that, if crises came at random at the average rate, the busiest of the decades
counted would bring as many crises a year as the busiest did. -/
def busiest : Calc Float := do
  let ds ← counted
  let m ← meanRate
  let some d := (← best (·.total) true "crises")[0]? | throw "no decade"
  -- The text tests the part decade as the busiest one.
  if d.decade != (← partDecade).decade then throw "the busiest decade is not the last one"
  Calc.uses Models.crisesAtRandom s!"Took the chance that, at {formatNumber m.value 2} crises a \
    year, the busiest of the {ds.size} decades would bring {d.total} crises in {yearsOf d} years \
    or more a year." (some "P(busiest ≥ r) = 1 − Π_i P(X_i < r × years_i)")
  return Crises.busiestChance m.value (ds.map yearsOf) d.total (yearsOf d)

def busiestChanceQ : Calc Quantity := return { value := 100 * (← busiest), decimals := 0, unit := "%" }

/-- Whether the busiest decade is unusual for chance alone: whether chance brings its rate less
often than the share left outside the range. -/
def busiestVerdict : Calc Quantity := do
  let p ← busiest
  Calc.step s!"Compared the chance with {formatNumber (100 * (1 - chanceCoverage)) 0}%."
  return { value := p, text := if p < 1 - chanceCoverage then "unusual for chance alone"
    else "within what chance alone would bring" }

/-- The years with the most domains in crisis at once. -/
def overlap : Calc (Nat × Array Nat) := do
  let c ← overview
  let ds ← counted
  let a := ds[0]!.fromYear
  let ys := c.years.filter (·.year ≥ a)
  let most := ys.foldl (fun m y => max m y.domains.size) 0
  Calc.step "Picked the years with the most domains in crisis at once."
  return (most, (ys.filter (·.domains.size == most)).map (·.year))

def overlapMost : Calc Quantity := return count (← overlap).1
def overlapYears : Calc Quantity := do
  let (_, ys) ← overlap
  return { value := (ys[0]?.getD 0).toFloat, text := joinNames (ys.map toString) }

/-- The economic crises the series show with another inflation threshold. -/
def economicAt (threshold : Float) : Calc Quantity := do
  let growth ← Calc.series focus Catalog.gdpGrowthId
  let inflation ← Calc.series focus Catalog.inflationId
  Calc.uses Models.economicCrisis s!"Found the economic crises with an inflation threshold of \
    {formatNumber threshold 0}%." (some s!"crisis year ⇔ GDP growth < 0 ∨ inflation ≥ \
    {formatNumber threshold 0}%")
  let eps := Crises.economic (some growth) (some inflation) threshold (Catalog.reformsOf focus)
  return count (eps.filter (·.firstYear ≥ Catalog.crisisFrom)).size

/-- The thresholds the economic count is checked against. -/
def thresholdLow : Float := Catalog.inflationThreshold - 1
def thresholdHigh : Float := Catalog.inflationThreshold + 1
def thresholdHigher : Float := Catalog.inflationThreshold + 3

def thresholdQ (t : Float) : Calc Quantity := do
  Calc.step "An inflation threshold to compare with."
  return { value := t, decimals := 0, unit := "%" }

def threshold : Calc Quantity := thresholdQ Catalog.inflationThreshold
def thresholdLowQ : Calc Quantity := thresholdQ thresholdLow
def thresholdHighQ : Calc Quantity := thresholdQ thresholdHigh
def thresholdHigherQ : Calc Quantity := thresholdQ thresholdHigher
def economicCount : Calc Quantity := economicAt Catalog.inflationThreshold
def economicLow : Calc Quantity := economicAt thresholdLow
def economicHigh : Calc Quantity := economicAt thresholdHigh
def economicHigher : Calc Quantity := economicAt thresholdHigher

/-- Whether the economic count is the same at the lower, the chosen and the higher threshold. -/
def economicSame : Calc Quantity := do
  let a ← economicLow
  let b ← economicCount
  let c ← economicHigh
  Calc.step "Compared the counts at the three thresholds."
  let same := a.value == b.value && b.value == c.value
  return { value := if same then 1 else 0,
           text := if same then "is the same" else "changes" }

/-- The year the movement from the GDR and of ethnic Germans came to a head. -/
def gdrYear : Nat := 1989

def gdrDecadeOf : Calc CrisisDecade := do
  let ds ← counted
  let some d := ds.find? (fun d => d.fromYear ≤ gdrYear && gdrYear ≤ d.throughYear)
    | throw s!"no decade with {gdrYear}"
  return d

def gdrDecade : Calc Quantity := do
  let d ← gdrDecadeOf
  return { value := d.decade.toFloat, text := decadeName d }

/-- The decade of 1989 and 1990 with one refugee crisis more. -/
def withGdr : Calc Quantity := do
  let d ← gdrDecadeOf
  Calc.step "Added one crisis, the movement from the GDR and of ethnic Germans from Eastern \
    Europe in 1989 and 1990, to its decade." (some "(crises + 1) ÷ years")
  return { value := (d.total + 1).toFloat / (yearsOf d).toFloat, decimals := 2 }

/-- The year Germany was reunified: the series of West Germany run to it. -/
def westUntil : Calc Quantity := do
  Calc.step "Germany was reunified on 3 October 1990; the series of West Germany run through \
    that year, those of Germany from 1991."
  return yearQ 1990

/-- A series' value and year at its first, last, highest or lowest observation. -/
def pick (id : String) (how : String) (since : Nat := 0) (before : Option Nat := none) :
    Calc (Float × Nat) := do
  let s ← Calc.series focus id
  let obs := s.observations.filter fun o =>
    o.period.year ≥ since && before.all (o.period.year < ·)
  let some o0 := obs[0]? | throw s!"no observations of {id}"
  let o := match how with
    | "last" => obs.back!
    | "max" => obs.foldl (init := o0) fun (a b : Observation) => if b.value > a.value then b else a
    | "min" => obs.foldl (init := o0) fun (a b : Observation) => if b.value < a.value then b else a
    | _ => o0
  Calc.step s!"Took the {match how with
      | "last" => "latest" | "max" => "highest" | "min" => "lowest" | _ => "first"} \
    observation{if since > 0 then s!" from {since}" else ""}\
    {match before with | some y => s!" before {y}" | none => ""}."
  return (o.value, o.period.year)

def valueOf (id how : String) (decimals : Nat := 1) (unit := "") (since : Nat := 0) :
    Calc Quantity := do
  let (v, _) ← pick id how since
  return { value := v, decimals, unit }

def yearOf (id how : String) (since : Nat := 0) : Calc Quantity := do
  let (_, y) ← pick id how since
  return yearQ y

/-- The first year of the latest run of years in which military expenditure rose by at least a
tenth of a point of GDP. -/
def militaryRise : Calc Quantity := do
  let s ← Calc.series focus "military-expenditure"
  let obs := s.observations
  Calc.step "Went back from the latest year as long as the share had risen by at least 0.1 \
    points of GDP over the year before." (some "share(t) − share(t−1) ≥ 0.1")
  let mut i := obs.size - 1
  while i > 0 && obs[i]!.value - obs[i - 1]!.value ≥ 0.1 do i := i - 1
  if i + 1 ≥ obs.size then throw "military expenditure did not rise in the latest year"
  return yearQ obs[i + 1]!.period.year

def suicidePeak : Calc Quantity := valueOf "youth-suicide-rate" "max"
def suicidePeakYear : Calc Quantity := yearOf "youth-suicide-rate" "max"
def suicideLast : Calc Quantity := valueOf "youth-suicide-rate" "last"
def suicideLastYear : Calc Quantity := yearOf "youth-suicide-rate" "last"
def confidenceFirst : Calc Quantity := valueOf "youth-confidence-12-25" "first" 0 "%"
def confidenceFirstYear : Calc Quantity := yearOf "youth-confidence-12-25" "first"
def confidenceLast : Calc Quantity := valueOf "youth-confidence-12-25" "last" 0 "%"
def confidenceLastYear : Calc Quantity := yearOf "youth-confidence-12-25" "last"
def westFirstYear : Calc Quantity := yearOf "youth-confidence" "first"
def westLastYear : Calc Quantity := yearOf "youth-confidence" "last"
def westLow : Calc Quantity := valueOf "youth-confidence" "min" 0 "%"
def westHigh : Calc Quantity := valueOf "youth-confidence" "max" 0 "%"
def unemploymentPeak : Calc Quantity := valueOf "unemployment-rate-long" "max" 1 "%"
def unemploymentPeakYear : Calc Quantity := yearOf "unemployment-rate-long" "max"
def unemploymentLast : Calc Quantity := valueOf "unemployment-rate-long" "last" 1 "%"

/-- Where the highest registered unemployment falls in the year of a recorded break of the series,
what changed then and the highest before it, as a sentence. -/
def unemploymentPeakBreak : Calc Quantity := do
  let id := "unemployment-rate-long"
  let (_, y) ← pick id "max"
  let some b := Catalog.seriesBreak? focus id (.annual y) |
    return { value := 0, text := "The catalog records no break of the series in that year." }
  Calc.cite b.source
  let (v, y') ← pick id "max" (before := some y)
  return { value := v, decimals := 1, unit := "%",
           text := s!"That peak falls in the year of a break in the series: {b.reason}. Before \
             {y}, registered unemployment was highest in {y'}, at {formatNumber v 1}%." }

def unemploymentLastYear : Calc Quantity := yearOf "unemployment-rate-long" "last"
def militaryFirst : Calc Quantity := valueOf "military-expenditure" "first" 1 "%"
def militaryFirstYear : Calc Quantity := yearOf "military-expenditure" "first"
def militaryLow : Calc Quantity := valueOf "military-expenditure" "min" 1 "%"
def militaryLowYear : Calc Quantity := yearOf "military-expenditure" "min"
def militaryLast : Calc Quantity := valueOf "military-expenditure" "last" 1 "%"
def inflationPeak : Calc Quantity := valueOf "inflation" "max" 1 "%"
def inflationPeakYear : Calc Quantity := yearOf "inflation" "max"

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
summary := "Did Germans live through more crises in some decades than in others, and are there more now? Every crisis here meets a written rule, economic crises are found in the data, and the counts are checked against counting each event once and against chance."
tags := #["crises", "history", "Germany"]
%%%

Did Germans live through more crises in some decades than in others, and are there more now? The answer depends on what counts as a crisis. Here every domain has a {model "crisis-rules"}[rule with a threshold and a source], and an event counts only if it meets its rule. Economic crises are not chosen at all but {model "economic-crisis"}[found in the series of output and prices]. The unit is the calendar decade, not the generation: someone born at the start of a decade lived through its row and the rows after it, and a generation's crises are those of the decades it lived in.

The analysis covers one country, Germany (West Germany until {value westUntil}[]), and counts crises from {value span}[]. Each crisis is counted in the decade it began in.

# What counts as a crisis

The rules count events, not how threatening they felt or how present they were in the news; their thresholds are in the table. A war is counted by its battle deaths as the Uppsala Conflict Data Program (UCDP/PRIO) records them: deaths in fighting, of soldiers and of civilians caught in it, not the deaths from hunger or disease that follow. A military threat is counted by DEFCON, the readiness of the American forces, on a scale that runs from peacetime down to war. A nuclear accident is counted by the international scale of the IAEA, a disaster in Germany by its deaths. People admitted under temporary protection are those the EU lets in without an asylum procedure, as it did for those fleeing Ukraine.

:::figure criteria
The rule of each domain, what it leaves out, and the crises it counts. The rules were written knowing the events: where a clause was written for a single event, the rule's exclusions say so.
:::

# How often crises came

From {value span}[], Germany saw {value meanRate}[] crises a year. The most came in {value mostDecade}[], with {value mostRate}[] a year; the fewest in {value fewestDecade}[], with {value fewestRate}[]. {value partName}[] is a decade not yet over, of {value partYears}[] years, and the first decade is counted from {value firstCounted}[], the first year with both economic series, so that every domain is counted in the same years; it had {value firstRate}[] crises a year.

:::figure decades
Crises by the decade they began in, stacked by domain. A decade counted over fewer than ten years is marked with its years: compare crises a year.
:::

# When they came and how they overlapped

The most domains in crisis in one year were {value overlapMost}[], in {value overlapYears}[].

:::figure timeline
Every crisis over the years it lasted, and below how many domains were in crisis in each year. A crisis lasts from the first to the last year that meets its rule, the years between included.
:::

# How much the ranking holds

The counts weigh every crisis the same, and they count one event in several domains: a war that drives out refugees is a war and a refugee movement. In all, {value linkedCount}[] crises follow from another crisis counted, in another domain. Counted once per event, Germany saw {value distinctMeanRate}[] crises a year; the most came in {value distinctMost}[], with {value distinctMostRate}[] a year, and the next most in {value distinctNextName}[], with {value distinctNextRate}[]. Measured by the share of years in which some crisis was going on, the decades with the most were {value shareMostNames}[], with {value shareMostValue}[] of their years.

Decades also differ by chance. If crises came independently at the average rate, a full decade would bring {value chanceTen}[] of them with a probability of {value coverageQ}[] ({model "crises-at-random"}[crises at random]), and the {value partYears}[] years of {value partName}[] would bring {value chancePart}[]. Of the full decades, {value fullAgainstChance}[] outside that range. The {value partTotal}[] crises of {value partName}[] lie {value partAgainstChance}[] it. Counted once per event, its {value partDistinct}[] crises lie {value partDistinctAgainstChance}[] the range for that count, {value chancePartDistinct}[]. But {value partName}[] is looked at because it is the busiest of {value decadeCount}[] decades, and of so many one is likely to fall outside its range: the fairer check is how often the busiest of {value decadeCount}[] decades would reach {value mostRate}[] crises a year by chance alone. It would in {value busiestChanceQ}[] of cases, which is {value busiestVerdict}[].

The rule for economic crises sets a threshold of {value threshold}[] inflation. It finds {value economicCount}[] economic crises; a threshold of {value thresholdLowQ}[] or {value thresholdHighQ}[] would find {value economicLow}[] and {value economicHigh}[], and one of {value thresholdHigherQ}[] {value economicHigher}[].

# Around the crises

The economic crises are shaded in every chart. The series do not count crises; they show how the years around them went.

:::figure outputPrices
The two series economic crises are found in, for West Germany until {value westUntil}[]. The early years, before the World Bank's series begin, are from the long series of Destatis.
:::

Inflation was highest in {value inflationPeakYear}[], at {value inflationPeak}[].

:::figure unemployment
Registered unemployment (Bundesagentur für Arbeit) and the unemployment of 15- to 24-year-olds in the labour force survey (OECD), both for West Germany until {value westUntil}[].
:::

Registered unemployment was highest in {value unemploymentPeakYear}[], at {value unemploymentPeak}[], and {value unemploymentLast}[] in {value unemploymentLastYear}[]. {value unemploymentPeakBreak}[]

:::figure military
What the state spent on its armed forces as a share of GDP, for West Germany until {value westUntil}[]: high in the Cold War, low after it, and rising again since {value militaryRise}[]. Part of the fall after {value westUntil}[] is the larger GDP of reunified Germany.
:::

Military expenditure was {value militaryFirst}[] of GDP in {value militaryFirstYear}[], {value militaryLow}[] at its lowest in {value militaryLowYear}[], and {value militaryLast}[] in the latest year.

:::figure youthConfidence
The share of young people who see the future of society with confidence, in the waves of the Shell youth study: 15- to 24-year-olds in West Germany from {value westFirstYear}[] to {value westLastYear}[], and 12- to 25-year-olds in all of Germany from {value confidenceFirstYear}[]. The two series ask different groups and are not one line.
:::

:::figure youthSuicide
Suicides of people aged 15 to 24 per 100,000 of that age (WHO), West Germany until {value westUntil}[], to {value suicideLastYear}[]. A measure that does not depend on how often people seek help, though it changes with how causes of death are coded and with access to means.
:::

Two of the series bear on distress among the young. Suicides among the young were highest in {value suicidePeakYear}[], at {value suicidePeak}[] per 100,000, and {value suicideLast}[] in {value suicideLastYear}[]. Among 12- to 25-year-olds, the share confident about the future of society was {value confidenceFirst}[] in {value confidenceFirstYear}[] and {value confidenceLast}[] in {value confidenceLastYear}[]; among the young of the West it lay between {value westLow}[] and {value westHigh}[]. Neither series shows how the crises were felt, and neither is caused by them alone.

# What this shows, and what it does not

Did Germans live through more crises in some decades than in others, and are there more now? By the count of crises a year, {value mostDecade}[] had the most and {value fewestDecade}[] the fewest, and the {value partTotal}[] crises of {value partName}[] lie {value partAgainstChance}[] the range that chance alone would bring at the average rate. As the busiest of {value decadeCount}[] decades, a rate as high as theirs would come by chance in {value busiestChanceQ}[] of cases. That count also rests on {value partYears}[] years, and part of it is one event counted in several domains. Once per event its {value partDistinct}[] crises lie {value partDistinctAgainstChance}[] the range, and {value distinctMost}[] lead {value distinctNextName}[] by {value distinctMostRate}[] to {value distinctNextRate}[] crises a year. By the share of years in which some crisis was going on, {value shareMostNames}[] lead. So the recent years have been full of crises, and by the full count they are {value busiestVerdict}[]; counted once per event, or by the years in crisis, their margins are those just quoted, and by chance alone a full decade would bring anywhere from {value chanceTen}[] crises.

What the counts do not show:

* How large a crisis was. A single attack counts as much as a war of many years or a long inflation; weighting crises by deaths, years or cost would rank the decades differently.
* Crises that follow from one another. A war, the refugees it drives out and the price shock it brings are three crises in the full count; the count once per event is a check, not the answer, and its links are a judgement recorded with each crisis.
* How the rules were chosen. They were written knowing the events, and a clause can be written for a single event, as the one on NATO and the Warsaw Pact was for the Berlin crisis. Other reasonable rules would move single crises: counting the movement from the GDR and of ethnic Germans when the Wall fell as a refugee crisis would lift {value gdrDecade}[] to {value withGdr}[] crises a year.
* The threshold for inflation. The economic count {value economicSame}[] from {value thresholdLowQ}[] to {value thresholdHighQ}[] ({value economicLow}[], {value economicCount}[] and {value economicHigh}[] crises), but a threshold is a choice.
* The country. Until {value westUntil}[] the series and the counts are those of West Germany; after it, of a larger country. Nothing here compares Germany with other countries.
* How the crises were felt. The series around the crises show unemployment, spending on defence, the confidence and the suicides of the young; none of them measures how the crises themselves were felt.
