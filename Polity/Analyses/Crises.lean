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

/-- The words of the crises in German: the titles and reasons of `Catalog.DE.crisesDe`, and the
names and reasons of the economic crises. -/
def episodeWordsDe : Crises.EpisodeWords where
  title r := ((Catalog.DE.crisesDe.find? (·.1 == r.id)).map (·.2.1)).getD r.title
  basis r c := match Catalog.DE.crisesDe.find? (·.1 == r.id) with
    | some (_, _, b) => if b.isEmpty then c.basis else b
    | none => c.basis
  recession := "Rezession"
  inflation := "Inflation"
  recessionAndInflation := "Rezession und Inflation"
  titleSeparator := " und "
  later t y := s!"{t} {y}"
  gdpFell g := s!"BIP {formatNumberIn .de g 1} %"
  pricesRose i := s!"Inflation {formatNumberIn .de i 1} %"

/-- The words of the crises in a language. -/
def episodeWordsIn : Locale → Crises.EpisodeWords
  | .en => {}
  | .de => episodeWordsDe

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : Option String :=
  some (if l == Locale.de then de else en)

/-- The crises of the focus country, with the two series economic crises are found in. -/
def overview : Calc Api.CrisisOverview := do
  let l ← Calc.locale
  let store ← Calc.storeOf #[focus] #[Catalog.gdpGrowthId, Catalog.inflationId]
  let some country := Catalog.country? focus | throw s!"no country {focus}"
  let t := formatNumberIn l Catalog.inflationThreshold 0
  Calc.uses Models.economicCrisis
    (tr s!"Found the economic crises: runs of years in which real GDP fell or consumer prices rose \
      by {formatNumber Catalog.inflationThreshold 0}% or more."
      s!"Die Wirtschaftskrisen ermittelt: Folgen von Jahren, in denen das reale BIP sank oder die \
      Verbraucherpreise um {t} % oder mehr stiegen.")
    (formulaIn l s!"crisis year ⇔ GDP growth < 0 ∨ inflation ≥ \
      {formatNumber Catalog.inflationThreshold 0}%"
      s!"Krisenjahr ⇔ BIP-Wachstum < 0 ∨ Inflation ≥ {t} %")
  Calc.uses Models.crisisRules
    (tr "Took the catalogued events that meet the rule of their domain, and counted every crisis in \
    the decade it began in."
      "Die erfassten Ereignisse genommen, die die Regel ihres Bereichs erfüllen, und jede Krise in \
      dem Jahrzehnt gezählt, in dem sie begann.")
  let criteria := Catalog.crisisCriteriaIn l
  for k in criteria do
    for s in k.sources do Calc.cite s
  return Api.crises store country none (episodeWordsIn l) criteria

def domainName : CrisisDomain → String
  | .war => "War and military threat"
  | .economy => "Economic crisis"
  | .pandemic => "Pandemic"
  | .disaster => "Disaster"
  | .terror => "Terrorism"
  | .refugees => "Refugee movement"

/-- The name of a domain in the language. -/
def domainNameIn (l : Locale) (d : CrisisDomain) : String :=
  match l with
  | .en => domainName d
  | .de => ((Catalog.crisisCriteriaDe.find? (·.domain == d)).map (·.name)).getD (domainName d)

/-- The label of a decade in a table or chart: `1990s` (`1990er`), or its years if not all are
counted (`1951–59`, `2020–25`). -/
def decadeLabel (d : CrisisDecade) (l : Locale := .en) : String :=
  if d.fromYear > d.decade || d.throughYear < d.decade + 9 then
    s!"{d.fromYear}–{(toString d.throughYear).drop 2}"
  else match l with
    | .en => s!"{d.decade}s"
    | .de => s!"{d.decade}er"

/-- The name of a decade in a sentence: `the 1990s`, or its years (`2020–2025`). German names
it in the plural, as the nominative or accusative takes it (`die 1990er Jahre`,
`die Jahre 2020–2025`), and the German text puts it only there. -/
def decadeName (d : CrisisDecade) (l : Locale := .en) : String :=
  if d.fromYear > d.decade || d.throughYear < d.decade + 9 then
    match l with
    | .en => s!"{d.fromYear}–{d.throughYear}"
    | .de => s!"die Jahre {d.fromYear}–{d.throughYear}"
  else match l with
    | .en => s!"the {d.decade}s"
    | .de => s!"die {d.decade}er Jahre"

/-- Names joined as in a sentence: `a`, `a and b`, `a, b and c`. -/
def joinNames (xs : Array String) (l : Locale := .en) : String :=
  match l with
  | .de => wordListIn .de xs
  | .en =>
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
  let l ← Calc.locale
  let c ← overview
  if let (some y, some d) := (c.economyFrom, c.decades[0]?) then
    let before := c.episodes.filter (·.firstYear < d.fromYear)
    Calc.note (tr s!"The {d.decade}s are counted from {y}, the first year with both economic series, \
      in every domain; {before.size} crises of other domains began before."
      s!"Die {d.decade}er Jahre werden in allen Bereichen ab {y} gezählt, dem ersten Jahr mit \
      beiden Wirtschaftsreihen; {before.size} Krisen anderer Bereiche begannen davor.")
  if let some d := c.decades.back? then
    if isPart d then
      Calc.note (tr s!"The {d.decade}s are counted to {d.throughYear}, {yearsOf d} years."
        s!"Die {d.decade}er Jahre werden bis {d.throughYear} gezählt, {yearsOf d} Jahre.")
  let num (n : Nat) : Cell := { text := toString n, value := some n.toFloat }
  let per (v : Float) : Cell := { text := formatNumberIn l v 2, value := some v }
  let w (en de : String) := (tr en de).get l
  return {
    title := w "How often crises came" "Wie oft Krisen kamen", kind := .custom,
    component := "decades", payload := toJson c.decades,
    columns := #[w "Decade" "Jahrzehnt", w "Years" "Jahre"] ++
      CrisisDomain.all.map (domainNameIn l) ++
      #[w "All" "Alle", w "Per year" "Je Jahr", w "Once per event" "Einmal je Ereignis",
        w "Once per event, per year" "Einmal je Ereignis, je Jahr",
        w "Years in crisis" "Jahre in der Krise",
        w "Most domains at once" "Höchstzahl gleichzeitiger Bereiche"],
    cells := c.decades.map fun d =>
      #[{ text := decadeLabel d l }, num (yearsOf d)] ++
        CrisisDomain.all.map (fun dom =>
          num ((d.counts.find? (·.domain == dom)).map (·.count) |>.getD 0)) ++
        #[num d.total, per (rate d), num d.distinct, per (distinctRate d),
          { text := w s!"{d.yearsInCrisis} of {yearsOf d}" s!"{d.yearsInCrisis} von {yearsOf d}",
            value := some d.yearsInCrisis.toFloat },
          num d.mostConcurrent] }

/-- Every crisis over the years it lasted. -/
def timeline : Calc Figure := do
  let l ← Calc.locale
  let c ← overview
  let start := (c.years[0]?.map (·.year)).getD Catalog.crisisFrom
  let title (id : String) := (c.episodes.find? (·.id == id)).map (·.title) |>.getD id
  let w (en de : String) := (tr en de).get l
  return {
    title := w "When they came and how they \
      overlapped" "Wann sie kamen und wie sie sich überlagerten", kind := .custom,
    component := "crisisTimeline",
    payload := Json.mkObj [("episodes", toJson c.episodes), ("years", toJson c.years),
      ("country", toJson focus), ("from", toJson start), ("to", toJson c.throughYear)],
    columns := #[w "Crisis" "Krise", w "Domain" "Bereich", w "From" "Von", w "To" "Bis",
      w "Why it counts" "Warum sie zählt", w "Follows from" "Folgt aus"],
    cells := c.episodes.map fun e =>
      #[{ text := e.title }, { text := domainNameIn l e.domain },
        { text := toString e.firstYear, value := some e.firstYear.toFloat },
        { text := toString e.lastYear, value := some e.lastYear.toFloat }, { text := e.basis },
        { text := (e.linkedTo.map title).getD "" }] }

/-- Every decade, each counted from the first year in which every domain is counted. -/
def counted : Calc (Array CrisisDecade) := do
  let c ← overview
  let ds := c.decades.filter (yearsOf · > 0)
  if ds.isEmpty then throw "no decade is counted"
  Calc.step (tr "Took every decade, each from the first year in which every domain is counted: the \
    first decade from the first year with both economic series."
    "Jedes Jahrzehnt genommen, jedes ab dem ersten Jahr, in dem alle Bereiche gezählt werden: das \
    erste Jahrzehnt ab dem ersten Jahr mit beiden Wirtschaftsreihen.")
  return ds

/-- The first and the last year counted. -/
def span : Calc Quantity := do
  let ds ← counted
  let a := ds[0]!.fromYear
  let b := ds.back!.throughYear
  Calc.step (tr "Took the first and the last year counted."
    "Das erste und das letzte gezählte Jahr genommen.")
  return { value := (b + 1 - a).toFloat, decimals := 0,
           text := (tr s!"{a} to {b}" s!"{a} bis {b}").get (← Calc.locale) }

def meanOf (ds : Array CrisisDecade) (n : CrisisDecade → Nat) : Float :=
  (ds.foldl (· + n ·) 0).toFloat / (ds.foldl (· + yearsOf ·) 0).toFloat

def meanRate : Calc Quantity := do
  let ds ← counted
  Calc.step (tr "Divided all their crises by all their years."
      "Alle ihre Krisen durch alle ihre Jahre geteilt.")
    (formulaIn (← Calc.locale) "Σ crises ÷ Σ years" "Σ Krisen ÷ Σ Jahre")
  return { value := meanOf ds (·.total), decimals := 2 }

def distinctMeanRate : Calc Quantity := do
  let ds ← counted
  Calc.step (tr "Divided all their crises, counted once per event, by all their years."
      "Alle ihre Krisen, einmal je Ereignis gezählt, durch alle ihre Jahre geteilt.")
    (formulaIn (← Calc.locale) "Σ crises once per event ÷ Σ years"
      "Σ Krisen einmal je Ereignis ÷ Σ Jahre")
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

/-- What is counted, in the steps that pick decades. -/
def crisesWhat : LText := tr "crises" "Krisen"
def distinctWhat : LText := tr "crises once per event" "einmal je Ereignis gezählten Krisen"

def best (n : CrisisDecade → Nat) (most : Bool) (what : LText) : Calc (Array CrisisDecade) := do
  let ds ← counted
  Calc.step (tr s!"Picked the decade with the {if most then "most" else "fewest"} {what.en} a year, \
    or all of them if several tie."
      s!"Das Jahrzehnt mit den {if most then "meisten" else "wenigsten"} {what.de} im Jahr \
      ausgewählt, oder alle, wenn mehrere gleichauf liegen.")
    (formulaIn (← Calc.locale) "crises ÷ years of the decade" "Krisen ÷ Jahre des Jahrzehnts")
  return extremes ds n most

def namesQ (ds : Array CrisisDecade) (l : Locale) : Quantity :=
  { value := (ds[0]?.map (·.decade.toFloat)).getD 0,
    text := joinNames (ds.map (decadeName · l)) l }

def rateQ (ds : Array CrisisDecade) (n : CrisisDecade → Nat) : Quantity :=
  { value := (ds[0]?.map fun d => (n d).toFloat / (yearsOf d).toFloat).getD 0, decimals := 2 }

def mostDecade : Calc Quantity := return namesQ (← best (·.total) true crisesWhat) (← Calc.locale)
def mostRate : Calc Quantity := return rateQ (← best (·.total) true crisesWhat) (·.total)
def fewestDecade : Calc Quantity :=
  return namesQ (← best (·.total) false crisesWhat) (← Calc.locale)
def fewestRate : Calc Quantity := return rateQ (← best (·.total) false crisesWhat) (·.total)

/-- The decade not yet over, if the last one is. -/
def partDecade : Calc CrisisDecade := do
  let ds ← counted
  let some d := ds.back? | throw "no decade"
  Calc.step (tr "Took the last decade counted." "Das letzte gezählte Jahrzehnt genommen.")
  return d

def partName : Calc Quantity := do
  let d ← partDecade
  return { value := d.decade.toFloat, text := decadeName d (← Calc.locale) }

def partYears : Calc Quantity := return count (yearsOf (← partDecade))
def partTotal : Calc Quantity := return count (← partDecade).total
def partDistinct : Calc Quantity := return count (← partDecade).distinct

/-- The first decade, counted from a later year. -/
def firstCounted : Calc Quantity := do
  let ds ← counted
  Calc.step (tr "Took the first year counted in the first decade."
    "Das erste gezählte Jahr des ersten Jahrzehnts genommen.")
  return yearQ ds[0]!.fromYear

def firstRate : Calc Quantity := do
  let ds ← counted
  return rateQ #[ds[0]!] (·.total)

/-- How many crises are left out by counting each event once. -/
def linkedCount : Calc Quantity := do
  let ds ← counted
  Calc.step (tr "Counted the crises that follow from another crisis counted, in another domain."
    "Die Krisen gezählt, die aus einer anderen gezählten Krise in einem anderen Bereich folgen.")
  return count (ds.foldl (· + ·.total) 0 - ds.foldl (· + ·.distinct) 0)

def distinctMost : Calc Quantity :=
  return namesQ (← best (·.distinct) true distinctWhat) (← Calc.locale)
def distinctMostRate : Calc Quantity :=
  return rateQ (← best (·.distinct) true distinctWhat) (·.distinct)

/-- The decades next to the most, once per event. -/
def distinctNext : Calc (Array CrisisDecade) := do
  let top ← best (·.distinct) true distinctWhat
  let ds ← counted
  Calc.step (tr "Picked, among the other decades, the one with the most crises once per event a year."
    "Unter den übrigen Jahrzehnten das mit den meisten einmal je Ereignis gezählten Krisen im \
    Jahr ausgewählt.")
  return extremes (ds.filter fun d => !top.any (·.decade == d.decade)) (·.distinct) true

def distinctNextName : Calc Quantity := return namesQ (← distinctNext) (← Calc.locale)
def distinctNextRate : Calc Quantity := return rateQ (← distinctNext) (·.distinct)

/-- The decades in crisis in the largest share of their years. -/
def shareMost : Calc (Array CrisisDecade) := do
  let ds ← counted
  Calc.step (tr "Picked the decades with the largest share of years in which some crisis was going \
    on." "Die Jahrzehnte mit dem größten Anteil an Jahren ausgewählt, in denen irgendeine Krise \
    andauerte.")
    (formulaIn (← Calc.locale) "years in crisis ÷ years of the decade"
      "Jahre in der Krise ÷ Jahre des Jahrzehnts")
  return extremes ds (·.yearsInCrisis) true

def shareMostNames : Calc Quantity := return namesQ (← shareMost) (← Calc.locale)
def shareMostValue : Calc Quantity := do
  let ds ← shareMost
  return { value := (ds[0]?.map fun d => 100 * d.yearsInCrisis.toFloat / (yearsOf d).toFloat).getD 0,
           decimals := 0, unit := "%" }

/-- The share of a decade's years that a count of crises at random falls in. -/
def chanceCoverage : Float := 0.9

def coverageQ : Calc Quantity := do
  Calc.uses Models.crisesAtRandom (tr "Took the range that a count at random falls in with this \
    probability." "Die Spanne genommen, in die eine zufällige Anzahl mit dieser \
    Wahrscheinlichkeit fällt.")
  return { value := 100 * chanceCoverage, decimals := 0, unit := "%" }

/-- A range of counts: `2 to 10`; in German, for "zwischen …", `2 und 10`. -/
def rangeText (r : Nat × Nat) (l : Locale := .en) : String :=
  match l with
  | .en => s!"{r.1} to {r.2}"
  | .de => s!"{r.1} und {r.2}"

/-- The range of crises a span of years would bring if they came at random at a mean rate. -/
def chance (mean : Calc Quantity) (years : Calc Nat) : Calc (Nat × Nat) := do
  let m ← mean
  let y ← years
  let l ← Calc.locale
  Calc.uses Models.crisesAtRandom (tr s!"Took the range a Poisson count with mean \
    {formatNumber m.value 2} × {y} years falls in with a probability of \
    {formatNumber (100 * chanceCoverage) 0}%."
      s!"Die Spanne genommen, in die eine Poisson-verteilte Anzahl mit dem Mittelwert \
      {formatNumberIn .de m.value 2} × {y} Jahre mit einer Wahrscheinlichkeit von \
      {formatNumberIn .de (100 * chanceCoverage) 0} % fällt.")
    (formulaIn l "λ = rate × years; P(k) = e^(−λ) λ^k ÷ k!"
      "λ = Rate × Jahre; P(k) = e^(−λ) λ^k ÷ k!")
  return Crises.poissonRange (m.value * y.toFloat) chanceCoverage

def chanceTen : Calc Quantity := do
  let r ← chance meanRate (pure 10)
  return { value := r.2.toFloat, text := rangeText r (← Calc.locale) }

def chancePart : Calc Quantity := do
  let r ← chance meanRate (return yearsOf (← partDecade))
  return { value := r.2.toFloat, text := rangeText r (← Calc.locale) }

def chancePartDistinct : Calc Quantity := do
  let r ← chance distinctMeanRate (return yearsOf (← partDecade))
  return { value := r.2.toFloat, text := rangeText r (← Calc.locale) }

/-- Where a count lies against a range: `above`, `below` or `within` it; in German before a
genitive (`oberhalb der Spanne`). -/
def against (n : Nat) (r : Nat × Nat) (l : Locale := .en) : String :=
  match l with
  | .en => if n > r.2 then "above" else if n < r.1 then "below" else "within"
  | .de => if n > r.2 then "oberhalb" else if n < r.1 then "unterhalb" else "innerhalb"

/-- The full decades outside the range of a count at random, by name, with the verb: in German
it comes first (`liegen die 1950er Jahre`), after the place the sentence starts with. -/
def fullAgainstChance : Calc Quantity := do
  let ds ← counted
  let r ← chance meanRate (pure 10)
  let l ← Calc.locale
  Calc.step (tr "Picked the full decades whose count lies outside the range."
    "Die vollen Jahrzehnte ausgewählt, deren Anzahl außerhalb der Spanne liegt.")
  let out := (ds.filter (!isPart ·)).filter fun d => d.total < r.1 || d.total > r.2
  let names := joinNames (out.map (decadeName · l)) l
  return { value := out.size.toFloat, decimals := 0,
           text := match l with
             | .en => if out.isEmpty then "none lie"
               else s!"{names} {if out.size == 1 then "lies" else "lie"}"
             | .de => if out.isEmpty then "liegt keines" else s!"liegen {names}" }

def partAgainstChance : Calc Quantity := do
  let d ← partDecade
  let r ← chance meanRate (return yearsOf d)
  Calc.step (tr "Compared the count of the decade with the range."
    "Die Anzahl des Jahrzehnts mit der Spanne verglichen.")
  return { value := d.total.toFloat, text := against d.total r (← Calc.locale) }

def partDistinctAgainstChance : Calc Quantity := do
  let d ← partDecade
  let r ← chance distinctMeanRate (return yearsOf d)
  Calc.step (tr "Compared the count once per event of the decade with the range."
    "Die Anzahl des Jahrzehnts, einmal je Ereignis gezählt, mit der Spanne verglichen.")
  return { value := d.distinct.toFloat, text := against d.distinct r (← Calc.locale) }

def decadeCount : Calc Quantity := return count (← counted).size

/-- The chance that, if crises came at random at the average rate, the busiest of the decades
counted would bring as many crises a year as the busiest did. -/
def busiest : Calc Float := do
  let ds ← counted
  let m ← meanRate
  let some d := (← best (·.total) true crisesWhat)[0]? | throw "no decade"
  -- The text tests the part decade as the busiest one.
  if d.decade != (← partDecade).decade then throw "the busiest decade is not the last one"
  Calc.uses Models.crisesAtRandom (tr s!"Took the chance that, at {formatNumber m.value 2} crises a \
    year, the busiest of the {ds.size} decades would bring {d.total} crises in {yearsOf d} years \
    or more a year."
      s!"Die Wahrscheinlichkeit genommen, dass bei {formatNumberIn .de m.value 2} Krisen im Jahr \
      das krisenreichste der {ds.size} Jahrzehnte mindestens so viele Krisen im Jahr brächte wie \
      {d.total} Krisen in {yearsOf d} Jahren.")
    (formulaIn (← Calc.locale) "P(busiest ≥ r) = 1 − Π_i P(X_i < r × years_i)"
      "P(krisenreichstes ≥ r) = 1 − Π_i P(X_i < r × Jahre_i)")
  return Crises.busiestChance m.value (ds.map yearsOf) d.total (yearsOf d)

def busiestChanceQ : Calc Quantity := return { value := 100 * (← busiest), decimals := 0, unit := "%" }

/-- Whether the busiest decade is unusual for chance alone: whether chance brings its rate less
often than the share left outside the range. -/
def busiestVerdict : Calc Quantity := do
  let p ← busiest
  Calc.step (tr s!"Compared the chance with {formatNumber (100 * (1 - chanceCoverage)) 0}%."
    s!"Die Wahrscheinlichkeit mit {formatNumberIn .de (100 * (1 - chanceCoverage)) 0} % verglichen.")
  let unusual := p < 1 - chanceCoverage
  return { value := p, text := (if unusual then tr "unusual for chance alone"
      "für den Zufall allein ungewöhnlich"
    else tr "within what chance alone would bring"
      "im Rahmen dessen, was der Zufall allein brächte").get (← Calc.locale) }

/-- The years with the most domains in crisis at once. -/
def overlap : Calc (Nat × Array Nat) := do
  let c ← overview
  let ds ← counted
  let a := ds[0]!.fromYear
  let ys := c.years.filter (·.year ≥ a)
  let most := ys.foldl (fun m y => max m y.domains.size) 0
  Calc.step (tr "Picked the years with the most domains in crisis at once."
    "Die Jahre mit den meisten Bereichen gleichzeitig in der Krise ausgewählt.")
  return (most, (ys.filter (·.domains.size == most)).map (·.year))

def overlapMost : Calc Quantity := return count (← overlap).1

/-- The years with the most domains in crisis at once: `2020, 2022 and 2023`; in German with
the preposition (`im Jahr 2020`, `in den Jahren 2020, 2022 und 2023`). -/
def overlapYears : Calc Quantity := do
  let (_, ys) ← overlap
  let names := ys.map toString
  return { value := (ys[0]?.getD 0).toFloat,
           text := match ← Calc.locale with
             | .en => joinNames names
             | .de => if ys.size == 1 then s!"im Jahr {names[0]!}"
               else s!"in den Jahren {joinNames names .de}" }

/-- The economic crises the series show with another inflation threshold. -/
def economicAt (threshold : Float) : Calc Quantity := do
  let growth ← Calc.series focus Catalog.gdpGrowthId
  let inflation ← Calc.series focus Catalog.inflationId
  let l ← Calc.locale
  let t := formatNumberIn l threshold 0
  Calc.uses Models.economicCrisis (tr s!"Found the economic crises with an inflation threshold of \
    {formatNumber threshold 0}%." s!"Die Wirtschaftskrisen mit einer Inflationsschwelle von {t} % \
    ermittelt.")
    (formulaIn l s!"crisis year ⇔ GDP growth < 0 ∨ inflation ≥ {formatNumber threshold 0}%"
      s!"Krisenjahr ⇔ BIP-Wachstum < 0 ∨ Inflation ≥ {t} %")
  let eps := Crises.economic (some growth) (some inflation) threshold (Catalog.reformsOf focus)
  return count (eps.filter (·.firstYear ≥ Catalog.crisisFrom)).size

/-- The thresholds the economic count is checked against. -/
def thresholdLow : Float := Catalog.inflationThreshold - 1
def thresholdHigh : Float := Catalog.inflationThreshold + 1
def thresholdHigher : Float := Catalog.inflationThreshold + 3

def thresholdQ (t : Float) : Calc Quantity := do
  Calc.step (tr "An inflation threshold to compare with." "Eine Inflationsschwelle zum Vergleich.")
  return { value := t, decimals := 0, unit := "%" }

def threshold : Calc Quantity := thresholdQ Catalog.inflationThreshold
def thresholdLowQ : Calc Quantity := thresholdQ thresholdLow
def thresholdHighQ : Calc Quantity := thresholdQ thresholdHigh
def thresholdHigherQ : Calc Quantity := thresholdQ thresholdHigher
def economicCount : Calc Quantity := economicAt Catalog.inflationThreshold
def economicLow : Calc Quantity := economicAt thresholdLow
def economicHigh : Calc Quantity := economicAt thresholdHigh
def economicHigher : Calc Quantity := economicAt thresholdHigher

/-- Whether the economic count is the same at the lower, the chosen and the higher threshold. The
German text puts the verb first, with its subject (`bleibt die Zahl der Wirtschaftskrisen
gleich`). -/
def economicSame : Calc Quantity := do
  let a ← economicLow
  let b ← economicCount
  let c ← economicHigh
  Calc.step (tr "Compared the counts at the three thresholds."
    "Die Zahlen bei den drei Schwellen verglichen.")
  let same := a.value == b.value && b.value == c.value
  return { value := if same then 1 else 0,
           text := (if same then tr "is the same" "bleibt die Zahl der Wirtschaftskrisen gleich"
             else tr "changes" "ändert sich die Zahl der Wirtschaftskrisen").get (← Calc.locale) }

/-- The year the movement from the GDR and of ethnic Germans came to a head. -/
def gdrYear : Nat := 1989

def gdrDecadeOf : Calc CrisisDecade := do
  let ds ← counted
  let some d := ds.find? (fun d => d.fromYear ≤ gdrYear && gdrYear ≤ d.throughYear)
    | throw s!"no decade with {gdrYear}"
  return d

def gdrDecade : Calc Quantity := do
  let d ← gdrDecadeOf
  return { value := d.decade.toFloat, text := decadeName d (← Calc.locale) }

/-- The decade of 1989 and 1990 with one refugee crisis more. -/
def withGdr : Calc Quantity := do
  let d ← gdrDecadeOf
  Calc.step (tr "Added one crisis, the movement from the GDR and of ethnic Germans from Eastern \
    Europe in 1989 and 1990, to its decade."
      "Seinem Jahrzehnt eine Krise hinzugefügt: die Übersiedlung aus der DDR und die Zuwanderung \
      der Aussiedler aus Osteuropa 1989 und 1990.")
    (formulaIn (← Calc.locale) "(crises + 1) ÷ years" "(Krisen + 1) ÷ Jahre")
  return { value := (d.total + 1).toFloat / (yearsOf d).toFloat, decimals := 2 }

/-- The year Germany was reunified: the series of West Germany run to it. -/
def westUntil : Calc Quantity := do
  Calc.step (tr "Germany was reunified on 3 October 1990; the series of West Germany run through \
    that year, those of Germany from 1991."
    "Deutschland wurde am 3. Oktober 1990 wiedervereinigt; die Reihen Westdeutschlands reichen \
    bis in dieses Jahr, die Deutschlands beginnen 1991.")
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
  Calc.step (tr s!"Took the {match how with
      | "last" => "latest" | "max" => "highest" | "min" => "lowest" | _ => "first"} \
    observation{if since > 0 then s!" from {since}" else ""}\
    {match before with | some y => s!" before {y}" | none => ""}."
    s!"Die {match how with
      | "last" => "letzte" | "max" => "höchste" | "min" => "niedrigste" | _ => "erste"} \
    Beobachtung{if since > 0 then s!" ab {since}" else ""}\
    {match before with | some y => s!" vor {y}" | none => ""} genommen.")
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
  Calc.step (tr "Went back from the latest year as long as the share had risen by at least 0.1 \
    points of GDP over the year before."
      "Vom letzten Jahr so weit zurückgegangen, wie der Anteil gegenüber dem Vorjahr um \
      mindestens 0,1 Prozentpunkte des BIP gestiegen war.")
    (formulaIn (← Calc.locale) "share(t) − share(t−1) ≥ 0.1" "Anteil(t) − Anteil(t−1) ≥ 0,1")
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
  let l ← Calc.locale
  let (_, y) ← pick id "max"
  let some b := Catalog.seriesBreak? focus id (.annual y) |
    return { value := 0, text := (tr "The catalog records no break of the series in that year."
      "Der Katalog verzeichnet in diesem Jahr keinen Bruch der Reihe.").get l }
  Calc.cite (b.sourceIn l)
  let (v, y') ← pick id "max" (before := some y)
  return { value := v, decimals := 1, unit := "%",
           text := ← Calc.text (tr s!"That peak falls in the year of a break in the series: \
             {b.reason}. Before {y}, registered unemployment was highest in {y'}, at \
             {formatNumber v 1}%."
             (if b.reasonDe.isEmpty then "" else s!"Dieser Höchststand fällt in das Jahr eines \
               Bruchs der Reihe, in dem {b.reasonDe}. Vor {y} war die registrierte \
               Arbeitslosigkeit {y'} am höchsten, mit {formatNumberIn .de v 1} %.")) }

def unemploymentLastYear : Calc Quantity := yearOf "unemployment-rate-long" "last"
def militaryFirst : Calc Quantity := valueOf "military-expenditure" "first" 1 "%"
def militaryFirstYear : Calc Quantity := yearOf "military-expenditure" "first"
def militaryLow : Calc Quantity := valueOf "military-expenditure" "min" 1 "%"
def militaryLowYear : Calc Quantity := yearOf "military-expenditure" "min"
def militaryLast : Calc Quantity := valueOf "military-expenditure" "last" 1 "%"
def inflationPeak : Calc Quantity := valueOf "inflation" "max" 1 "%"
def inflationPeakYear : Calc Quantity := yearOf "inflation" "max"

/-- A chart of series as published, with the economic crises shaded. -/
def around (title : LText) (series : Array (String × LText)) (decimals : Nat := 1) :
    Calc Figure := do
  let l ← Calc.locale
  let c ← overview
  let start := (c.years[0]?.map (·.year)).getD Catalog.crisisFrom
  let fig ← Calc.seriesFigure (← Calc.text title) focus (series.map fun (id, n) => (id, n.get l))
    decimals start
  Calc.step (tr "Shaded the economic crises behind the lines."
    "Die Wirtschaftskrisen hinter den Linien schattiert.")
  return { fig with spans := (c.episodes.filter (·.domain == .economy)).map fun e =>
    { id := e.id, title := e.title, «from» := e.firstYear.toFloat, to := e.lastYear.toFloat + 1 } }

def outputPrices : Calc Figure :=
  around (tr "Output and prices" "Produktion und Preise")
    #[("gdp-growth", tr "GDP growth" "BIP-Wachstum"), ("inflation", tr "Inflation" "Inflation")]

def unemployment : Calc Figure :=
  around (tr "Unemployment" "Arbeitslosigkeit")
    #[("unemployment-rate-long", tr "Registered unemployment" "Registrierte Arbeitslosigkeit"),
      ("youth-unemployment-long", tr "Youth unemployment (15–24)"
        "Jugenderwerbslosigkeit (15–24)")]

def military : Calc Figure :=
  around (tr "Military expenditure" "Militärausgaben")
    #[("military-expenditure", tr "Military expenditure" "Militärausgaben")]

def youthConfidence : Calc Figure :=
  around (tr "How the young see the future" "Wie junge Menschen die Zukunft sehen")
    #[("youth-confidence", tr "15–24, West" "15–24, West"),
      ("youth-confidence-12-25", tr "12–25, Germany" "12–25, Deutschland")] 0

def youthSuicide : Calc Figure :=
  around (tr "Suicides among the young" "Suizide junger Menschen")
    #[("youth-suicide-rate", tr "Suicide rate, 15–24" "Suizidrate, 15–24")]

/-- The rule of each domain, with the crises it counted. -/
def criteria : Calc Figure := do
  let l ← Calc.locale
  let c ← overview
  Calc.step (tr "Listed the rule of each domain and the crises that meet it."
    "Die Regel jedes Bereichs und die Krisen aufgelistet, die sie erfüllen.")
  let w (en de : String) := (tr en de).get l
  return {
    title := w "What counts as a crisis" "Was als Krise zählt", kind := .table,
    columns := #[w "Domain" "Bereich", w "Rule" "Regel", w "Not counted" "Nicht gezählt",
      w "Counted" "Gezählt"],
    cells := c.criteria.map fun k =>
      let eps := c.episodes.filter (·.domain == k.domain)
      let span (e : CrisisEpisode) :=
        if e.lastYear > e.firstYear then s!"{e.firstYear}–{e.lastYear}" else toString e.firstYear
      #[{ text := k.name }, { text := k.rule }, { text := k.excludes },
        { text := ", ".intercalate (eps.map fun e => s!"{e.title} ({span e})").toList }] }

end Polity.Analyses.Crises

open Polity Polity.Doc Polity.Analyses.Crises

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.Crises.docDe "Krisen seit 1950" :=
:::::::
%%%
slug := "crises"
date := "2026-12-22"
summary := "Haben die Deutschen in manchen Jahrzehnten mehr Krisen erlebt als in anderen, und gibt es heute mehr? Jede Krise hier erfüllt eine schriftlich festgelegte Regel, Wirtschaftskrisen werden in den Daten gefunden, und die Zahlen werden daran geprüft, wie sie ausfallen, wenn jedes Ereignis nur einmal zählt, und was der Zufall allein brächte."
tags := #["Krisen", "Geschichte", "Deutschland"]
%%%

Haben die Deutschen in manchen Jahrzehnten mehr Krisen erlebt als in anderen, und gibt es heute mehr? Die Antwort hängt davon ab, was als Krise zählt. Hier hat jeder Bereich eine {model "crisis-rules"}[Regel mit einer Schwelle und einer Quelle], und ein Ereignis zählt nur, wenn es seine Regel erfüllt. Wirtschaftskrisen werden gar nicht ausgewählt, sondern {model "economic-crisis"}[in den Reihen von Produktion und Preisen gefunden]. Die Einheit ist das Kalenderjahrzehnt, nicht die Generation: Wer zu Beginn eines Jahrzehnts geboren wurde, hat dessen Zeile und die folgenden erlebt, und die Krisen einer Generation sind die der Jahrzehnte, in denen sie lebte.

Die Analyse betrachtet ein Land, Deutschland (bis {value westUntil}[] Westdeutschland), und zählt Krisen von {value span}[]. Jede Krise wird in dem Jahrzehnt gezählt, in dem sie begann.

# Was als Krise zählt
%%%
anchor := "what-counts-as-a-crisis"
%%%

Die Regeln zählen Ereignisse, nicht, wie bedrohlich sie sich anfühlten oder wie präsent sie in den Nachrichten waren; ihre Schwellen stehen in der Tabelle. Ein Krieg wird nach seinen Kampftoten gezählt, wie das Uppsala Conflict Data Program (UCDP/PRIO) sie erfasst: Tote der Kämpfe, Soldaten wie Zivilisten, die zwischen die Fronten geraten, nicht die Toten durch Hunger oder Krankheit, die folgen. Eine militärische Bedrohung wird nach DEFCON gezählt, der Bereitschaftsstufe der amerikanischen Streitkräfte, auf einer Skala, die vom Frieden bis zum Krieg reicht. Ein Atomunfall wird nach der internationalen Skala der IAEA gezählt, eine Katastrophe in Deutschland nach ihren Toten. Menschen mit vorübergehendem Schutz sind diejenigen, die die EU ohne Asylverfahren aufnimmt, wie sie es für die Flüchtlinge aus der Ukraine tat.

:::figure criteria
Die Regel jedes Bereichs, was sie ausschließt, und die Krisen, die sie zählt. Die Regeln wurden in Kenntnis der Ereignisse geschrieben: Wo eine Klausel für ein einzelnes Ereignis geschrieben wurde, sagen es die Ausschlüsse der Regel.
:::

# Wie oft Krisen kamen
%%%
anchor := "how-often-crises-came"
%%%

Von {value span}[] erlebte Deutschland {value meanRate}[] Krisen im Jahr. Die meisten fielen in {value mostDecade}[], mit {value mostRate}[] im Jahr, die wenigsten in {value fewestDecade}[], mit {value fewestRate}[]. Noch nicht vorüber ist das letzte Jahrzehnt, {value partName}[], mit {value partYears}[] Jahren, und das erste Jahrzehnt wird ab {value firstCounted}[] gezählt, dem ersten Jahr mit beiden Wirtschaftsreihen, damit alle Bereiche in denselben Jahren gezählt werden; es hatte {value firstRate}[] Krisen im Jahr.

:::figure decades
Krisen nach dem Jahrzehnt ihres Beginns, gestapelt nach Bereich. Ein Jahrzehnt, das über weniger als zehn Jahre gezählt wird, ist mit seinen Jahren gekennzeichnet: Vergleichbar sind die Krisen im Jahr.
:::

# Wann sie kamen und wie sie sich überlagerten
%%%
anchor := "when-they-came-and-how-they-overlapped"
%%%

In einem Jahr waren höchstens {value overlapMost}[] Bereiche zugleich in der Krise, {value overlapYears}[].

:::figure timeline
Jede Krise über die Jahre, die sie dauerte, und darunter, wie viele Bereiche in jedem Jahr in der Krise waren. Eine Krise dauert vom ersten bis zum letzten Jahr, das ihre Regel erfüllt, die Jahre dazwischen eingeschlossen.
:::

# Wie belastbar die Rangfolge ist
%%%
anchor := "how-much-the-ranking-holds"
%%%

Die Zahlen gewichten jede Krise gleich, und sie zählen ein Ereignis in mehreren Bereichen: Ein Krieg, der Menschen in die Flucht treibt, ist ein Krieg und eine Fluchtbewegung. Insgesamt folgen {value linkedCount}[] Krisen aus einer anderen gezählten Krise in einem anderen Bereich. Einmal je Ereignis gezählt, erlebte Deutschland {value distinctMeanRate}[] Krisen im Jahr; die meisten fielen in {value distinctMost}[], mit {value distinctMostRate}[] im Jahr, die zweitmeisten in {value distinctNextName}[], mit {value distinctNextRate}[]. Gemessen am Anteil der Jahre, in denen irgendeine Krise andauerte, lagen {value shareMostNames}[] vorn, mit {value shareMostValue}[] ihrer Jahre.

Jahrzehnte unterscheiden sich auch durch Zufall. Kämen Krisen unabhängig voneinander mit der durchschnittlichen Rate, brächte ein volles Jahrzehnt mit einer Wahrscheinlichkeit von {value coverageQ}[] zwischen {value chanceTen}[] davon ({model "crises-at-random"}[Zufällig verteilte Krisen]), und {value partName}[] brächten mit ihren {value partYears}[] Jahren zwischen {value chancePart}[]. Von den vollen Jahrzehnten {value fullAgainstChance}[] außerhalb dieser Spanne. Mit {value partTotal}[] Krisen liegen {value partName}[] {value partAgainstChance}[] dieser Spanne. Einmal je Ereignis gezählt, liegen ihre {value partDistinct}[] Krisen {value partDistinctAgainstChance}[] der Spanne für diese Zählung, zwischen {value chancePartDistinct}[]. Doch {value partName}[] werden betrachtet, weil sie das krisenreichste von {value decadeCount}[] Jahrzehnten sind, und von so vielen fällt wahrscheinlich eines aus seiner Spanne: Die fairere Prüfung ist, wie oft das krisenreichste von {value decadeCount}[] Jahrzehnten allein durch Zufall {value mostRate}[] Krisen im Jahr erreichen würde. Das geschähe in {value busiestChanceQ}[] der Fälle; das ist {value busiestVerdict}[].

Die Regel für Wirtschaftskrisen setzt eine Schwelle von {value threshold}[] Inflation. Sie findet {value economicCount}[] Wirtschaftskrisen; eine Schwelle von {value thresholdLowQ}[] oder {value thresholdHighQ}[] fände {value economicLow}[] und {value economicHigh}[], eine von {value thresholdHigherQ}[] fände {value economicHigher}[].

# Rund um die Krisen
%%%
anchor := "around-the-crises"
%%%

Die Wirtschaftskrisen sind in jedem Diagramm schattiert. Die Reihen zählen keine Krisen; sie zeigen, wie die Jahre um sie herum verliefen.

:::figure outputPrices
Die beiden Reihen, in denen Wirtschaftskrisen gefunden werden, bis {value westUntil}[] für Westdeutschland. Die frühen Jahre, bevor die Reihen der Weltbank beginnen, stammen aus den langen Reihen von Destatis.
:::

Die Inflation war {value inflationPeakYear}[] am höchsten, mit {value inflationPeak}[].

:::figure unemployment
Die registrierte Arbeitslosigkeit (Bundesagentur für Arbeit) und die Erwerbslosigkeit der 15- bis 24-Jährigen in der Arbeitskräfteerhebung (OECD), beide bis {value westUntil}[] für Westdeutschland.
:::

Die registrierte Arbeitslosigkeit war {value unemploymentPeakYear}[] am höchsten, mit {value unemploymentPeak}[], und lag {value unemploymentLastYear}[] bei {value unemploymentLast}[]. {value unemploymentPeakBreak}[]

:::figure military
Was der Staat für seine Streitkräfte ausgab, als Anteil am BIP, bis {value westUntil}[] für Westdeutschland: hoch im Kalten Krieg, niedrig danach und seit {value militaryRise}[] wieder steigend. Ein Teil des Rückgangs nach {value westUntil}[] ist das größere BIP des wiedervereinigten Deutschlands.
:::

Die Militärausgaben lagen {value militaryFirstYear}[] bei {value militaryFirst}[] des BIP, auf ihrem Tiefststand {value militaryLowYear}[] bei {value militaryLow}[] und zuletzt bei {value militaryLast}[].

:::figure youthConfidence
Der Anteil junger Menschen, die die Zukunft der Gesellschaft zuversichtlich sehen, in den Wellen der Shell Jugendstudie: 15- bis 24-Jährige in Westdeutschland von {value westFirstYear}[] bis {value westLastYear}[] und 12- bis 25-Jährige in ganz Deutschland ab {value confidenceFirstYear}[]. Die beiden Reihen befragen verschiedene Gruppen und sind keine durchgehende Linie.
:::

:::figure youthSuicide
Suizide von Menschen im Alter von 15 bis 24 Jahren je 100.000 Menschen dieses Alters (WHO), bis {value westUntil}[] für Westdeutschland, die Reihe reicht bis {value suicideLastYear}[]. Ein Maß, das nicht davon abhängt, wie oft Menschen Hilfe suchen, das sich aber damit ändert, wie Todesursachen kodiert werden und wie leicht Suizidmittel zugänglich sind.
:::

Zwei der Reihen betreffen die seelische Not junger Menschen. Suizide junger Menschen waren {value suicidePeakYear}[] am häufigsten, mit {value suicidePeak}[] je 100.000, und lagen {value suicideLastYear}[] bei {value suicideLast}[]. Unter den 12- bis 25-Jährigen lag der Anteil derer, die zuversichtlich in die Zukunft der Gesellschaft blicken, {value confidenceFirstYear}[] bei {value confidenceFirst}[] und {value confidenceLastYear}[] bei {value confidenceLast}[]; unter den jungen Menschen im Westen lag er zwischen {value westLow}[] und {value westHigh}[]. Keine der beiden Reihen zeigt, wie die Krisen empfunden wurden, und keine wird von ihnen allein verursacht.

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Haben die Deutschen in manchen Jahrzehnten mehr Krisen erlebt als in anderen, und gibt es heute mehr? Nach der Zahl der Krisen im Jahr hatten {value mostDecade}[] die meisten und {value fewestDecade}[] die wenigsten, und mit {value partTotal}[] Krisen liegen {value partName}[] {value partAgainstChance}[] der Spanne, die der Zufall allein bei der durchschnittlichen Rate brächte. Für das krisenreichste von {value decadeCount}[] Jahrzehnten käme eine so hohe Rate wie die ihre in {value busiestChanceQ}[] der Fälle durch Zufall zustande. Diese Zahl beruht zudem auf {value partYears}[] Jahren, und ein Teil davon ist ein Ereignis, das in mehreren Bereichen gezählt wird. Einmal je Ereignis gezählt, liegen ihre {value partDistinct}[] Krisen {value partDistinctAgainstChance}[] der Spanne, und {value distinctMost}[] übertreffen {value distinctNextName}[] mit {value distinctMostRate}[] zu {value distinctNextRate}[] Krisen im Jahr. Nach dem Anteil der Jahre, in denen irgendeine Krise andauerte, liegen {value shareMostNames}[] vorn. Die letzten Jahre waren also voller Krisen, und nach der vollen Zählung sind sie {value busiestVerdict}[]; einmal je Ereignis gezählt oder nach den Jahren in der Krise ist ihr Vorsprung der eben genannte, und allein durch Zufall brächte ein volles Jahrzehnt irgendwo zwischen {value chanceTen}[] Krisen.

Was die Zahlen nicht zeigen:

* Wie groß eine Krise war. Ein einzelner Anschlag zählt so viel wie ein jahrelanger Krieg oder eine lange Inflation; Krisen nach Toten, Jahren oder Kosten zu gewichten, ergäbe eine andere Rangfolge der Jahrzehnte.
* Krisen, die auseinander hervorgehen. Ein Krieg, die Flüchtlinge, die er vertreibt, und der Preisschock, den er auslöst, sind in der vollen Zählung drei Krisen; die Zählung je Ereignis ist eine Prüfung, nicht die Antwort, und ihre Verknüpfungen sind ein Urteil, das bei jeder Krise festgehalten ist.
* Wie die Regeln gewählt wurden. Sie wurden in Kenntnis der Ereignisse geschrieben, und eine Klausel kann für ein einzelnes Ereignis geschrieben sein, wie die zu NATO und Warschauer Pakt für die Berlin-Krise. Andere vertretbare Regeln würden einzelne Krisen verschieben: Zählte man die Übersiedlung aus der DDR und die Zuwanderung der Aussiedler beim Fall der Mauer als Fluchtbewegung, kämen {value gdrDecade}[] auf {value withGdr}[] Krisen im Jahr.
* Die Schwelle für die Inflation. Bei Schwellen von {value thresholdLowQ}[] bis {value thresholdHighQ}[] {value economicSame}[] ({value economicLow}[], {value economicCount}[] und {value economicHigh}[] Krisen), aber eine Schwelle ist eine Wahl.
* Das Land. Bis {value westUntil}[] sind die Reihen und die Zahlen die Westdeutschlands, danach die eines größeren Landes. Nichts hier vergleicht Deutschland mit anderen Ländern.
* Wie die Krisen empfunden wurden. Die Reihen rund um die Krisen zeigen die Arbeitslosigkeit, die Ausgaben für Verteidigung, die Zuversicht und die Suizide junger Menschen; keine von ihnen misst, wie die Krisen selbst empfunden wurden.
:::::::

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
