import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# State and society

The figures of the analysis, then its text.
-/

namespace Polity.Analyses.Society

open Polity

def focus : String := "DE"

/-- The first year of the figure of the business and consumer surveys. -/
def confidenceSince : Nat := 2005

/-- The first year of the figure of democracy scores. -/
def democracySince : Nat := 1900

/-- The year of German unification: until then, V-Dem scores West Germany. -/
def unification : Nat := 1990

def chart (title : String) (series : Array (String × String)) (decimals : Nat := 1)
    (since : Nat := 0) (unit := "") (latest := true) (yUnit : Option String := none)
    (gaps := false) : Calc Figure := do
  let f ← Calc.seriesFigure title focus series decimals since yUnit gaps
  return if latest then f.withLatest unit else f

/-- A year as a quantity in the text. -/
def yearQuantity (y : Nat) : Quantity := { value := y.toFloat, text := toString y }

/-- The runs of missing years between the observations of an annual series, from `since`. -/
def missingRuns (s : Series) (since : Nat := 0) : Array (Nat × Nat) :=
  let years := (s.observations.filter (·.period.year ≥ since)).map (·.period.year)
  (years.zip (years.extract 1 years.size)).filterMap fun (a, b) =>
    if b > a + 1 then some (a + 1, b - 1) else none

def runText : Nat × Nat → String
  | (a, b) => if a == b then toString a else s!"{a}–{b}"

/-- The text of a value with the unit written after it. -/
def withUnit (v : Float) (decimals : Nat) (unit : String) : String :=
  formatNumber v decimals ++ unit

/-- How a series moved between two observations, in words: `rose from 17.2% in 2015 to 34.4% in
2025`. The direction is computed, so that it follows the data. -/
def moveText (a b : Observation) (decimals : Nat) (unit : String) : String :=
  let x := withUnit a.value decimals unit
  let y := withUnit b.value decimals unit
  if x == y then s!"was {y} both in {a.period} and in {b.period}"
  else s!"{if b.value > a.value then "rose" else "fell"} from {x} in {a.period} to {y} in \
    {b.period}"

/-- How a series moved over the ten years to its latest observation, from the same period ten
years before. A break the provider marks in between is noted. -/
def move (id : String) (unit := "") (decimals : Option Nat := none) : Calc Quantity := do
  let s ← Calc.series focus id
  let last ← Calc.need s!"observation of {id}" s.observations.back?
  let start := last.period.yearsBefore 10
  let first ← Calc.need s!"observation of {id} in {start}" (s.find? start)
  let ind := Catalog.indicator? id
  let name := (ind.map (·.name)).getD id
  let d := decimals.getD ((ind.map (·.decimals)).getD 1)
  Calc.step s!"Compared the latest value of {name} with the value of the same period ten years \
    before." (some "change = latest − value ten years before")
  let breaks := s.breaksBetween start last.period
  unless breaks.isEmpty do
    Calc.note s!"{name}: the provider marks a break in the series in {yearList breaks}."
  return { value := last.value - first.value, decimals := d, unit,
           text := moveText first last d unit }

/-- How a series moved from its first observation to its latest. -/
def moveSinceStart (id : String) (unit := "") (decimals : Option Nat := none) :
    Calc Quantity := do
  let s ← Calc.series focus id
  let first ← Calc.need s!"observation of {id}" s.observations[0]?
  let last ← Calc.need s!"observation of {id}" s.observations.back?
  let ind := Catalog.indicator? id
  let d := decimals.getD ((ind.map (·.decimals)).getD 1)
  Calc.step s!"Compared the latest value of {(ind.map (·.name)).getD id} with the first."
    (some "change = latest − first")
  return { value := last.value - first.value, decimals := d, unit,
           text := moveText first last d unit }

/-- The years in which the provider marks a break in any of the series, in the ten years to each
one's latest observation. -/
def tenYearBreaks (ids : Array String) : Calc Quantity := do
  let found ← ids.filterMapM (Calc.series? focus)
  Calc.step "Listed the years flagged as a break in series (flag b) in the ten years to each \
    series' latest observation."
  let years := found.foldl (init := #[]) fun acc s =>
    match s.observations.back? with
    | some o => (s.breaksBetween (o.period.yearsBefore 10) o.period).foldl
        (fun acc y => if acc.contains y then acc else acc.push y) acc
    | none => acc
  if years.isEmpty then throw s!"no breaks in {ids}"
  let years := years.qsort (· < ·)
  return { value := years.size.toFloat, text := yearList years }

/-! ## Business -/

def businesses : Calc Figure := do
  let f ← chart "New businesses and how long they last"
    #[("business-birth-rate", "New businesses, % of active businesses"),
      ("business-survival-3y", "Still active after three years, % of those started"),
      ("business-survival-5y", "Still active after five years, % of those started")]
    (unit := "%") (yUnit := some "%") (gaps := true)
  return f

/-- The years in which Eurostat marks a break in the series of new businesses. -/
def businessBreaks : Calc Quantity := do
  let ids := #["business-birth-rate", "business-survival-3y", "business-births"]
  let found ← ids.filterMapM (Calc.series? focus)
  Calc.step "Listed the years Eurostat flags as a break in series (flag b)."
  let years := (found.flatMap fun s => (s.observations.filter (·.flag.any (·.contains 'b'))).map
    (·.period.year)).foldl (fun acc y => if acc.contains y then acc else acc.push y) #[]
  let years := years.qsort (· < ·)
  if years.isEmpty then throw "no breaks in the series of new businesses"
  return { value := years.size.toFloat, text := yearList years }

/-- The years missing from the three-year survival rate. -/
def survivalGap : Calc Quantity := do
  let s ← Calc.series focus "business-survival-3y"
  Calc.step "Listed the years without an observation between the first and the latest."
  let runs := missingRuns s
  if runs.isEmpty then throw "no gap in the three-year survival rate"
  return { value := runs.size.toFloat, text := wordList (runs.map runText) }

def survival5Last : Calc Quantity := do
  let s ← Calc.series focus "business-survival-5y"
  let o ← Calc.need "five-year survival rate" s.observations.back?
  Calc.step "Took the year of the latest observation."
  return yearQuantity o.period.year

def birthMove : Calc Quantity := move "business-birth-rate" "%"
def birthBreaks : Calc Quantity := tenYearBreaks #["business-birth-rate", "business-survival-3y"]
def survival3Move : Calc Quantity := move "business-survival-3y" "%"
def sentimentMove : Calc Quantity := move "economic-sentiment"

/-- Whether economic sentiment is above or below its long-run average of 100. -/
def sentimentSide : Calc Quantity := do
  let s ← Calc.series focus "economic-sentiment"
  let o ← Calc.need "economic sentiment" s.observations.back?
  Calc.step "Compared the latest value with 100, the long-run average by construction."
  return { value := o.value - 100, text := if o.value < 100 then "below" else "above" }

def businessTable : Calc Figure :=
  Calc.latestTable "Business, at a glance" focus #["business-births", "economic-sentiment"]

def confidence : Calc Figure :=
  chart "How firms and households see the economy" #[("industry-confidence", "Industry"),
    ("services-confidence", "Services"), ("consumer-confidence", "Consumers")]
    (since := confidenceSince)

def confidenceFrom : Calc Quantity := return yearQuantity confidenceSince
def democracyFrom : Calc Quantity := return yearQuantity democracySince

/-! ## Education -/

def pisa : Calc Figure :=
  chart "What 15-year-olds can do: PISA" #[("pisa-maths", "Mathematics"),
    ("pisa-reading", "Reading"), ("pisa-science", "Science")] 0

/-- How often PISA was held, from the rounds in the series of mean scores in mathematics. -/
def pisaRounds : Calc Quantity := do
  let s ← Calc.series focus "pisa-maths"
  Calc.step "Took the years between rounds, the most common of them and the longest."
  let years := s.observations.map (·.period.year)
  let steps := (years.zip (years.extract 1 years.size)).map fun (a, b) => (b - a, a, b)
  let count (k : Nat) := (steps.filter (·.1 == k)).size
  let some first := steps[0]? | throw "fewer than two PISA rounds"
  let usual := steps.foldl (init := first.1) fun m (k, _, _) => if count k > count m then k else m
  let longest := steps.foldl (init := first) fun m x => if x.1 > m.1 then x else m
  let extra := if longest.1 > usual then
      s!"; {longest.2.2} came {longest.1} years after {longest.2.1}"
    else ""
  return { value := usual.toFloat, text := s!"usually every {usual} years{extra}" }

/-- Whether the mean scores reach the latest round of the shares below the basic level. -/
def pisaVintage : Calc Quantity := do
  let means ← Calc.series focus "pisa-maths"
  let low ← Calc.series focus "pisa-low-maths"
  let m ← Calc.need "PISA means" means.observations.back?
  let l ← Calc.need "PISA low achievers" low.observations.back?
  Calc.step "Compared the latest round of the mean scores with that of the shares below the \
    basic level."
  let (a, b) := (m.period.year, l.period.year)
  return { value := a.toFloat,
           text := if a == b then s!"Both the mean scores and the shares below run to {a}."
             else s!"The mean scores run to {a}: PISA {b} is not yet in their source, while the \
               shares below the basic level include it." }

def pisaLow : Calc Figure :=
  chart "Who falls behind" #[("pisa-low-maths", "Mathematics"), ("pisa-low-reading", "Reading"),
    ("pisa-low-science", "Science")] (unit := "%")

def lowMathsMove : Calc Quantity := move "pisa-low-maths" "%"
def pisaLowBreaks : Calc Quantity :=
  tenYearBreaks #["pisa-low-maths", "pisa-low-reading", "pisa-low-science"]
def lowReadingMove : Calc Quantity := move "pisa-low-reading" "%"
def lowScienceMove : Calc Quantity := move "pisa-low-science" "%"
def pisaMathsMove : Calc Quantity := move "pisa-maths" " points" (decimals := some 0)
def tertiaryMove : Calc Quantity := move "tertiary-attainment" "%"
def earlyMove : Calc Quantity := move "early-leavers" "%"
def schoolBreaks : Calc Quantity := tenYearBreaks #["tertiary-attainment", "early-leavers"]

def educationTable : Calc Figure :=
  Calc.latestTable "Education, at a glance" focus
    #["early-leavers", "neet-rate", "tertiary-attainment"]

/-! ## Democracy -/

/-- The years in which the democracy scores are those of West Germany: from the end of the last
gap before unification to unification. -/
def westGermanyYears : Calc Quantity := do
  let s ← Calc.series focus "electoral-democracy"
  let runs := (missingRuns s democracySince).filter (·.2 < unification)
  let some (_, gapEnd) := runs.back? | throw "no gap in the democracy scores before unification"
  Calc.step "Took the years from the end of the last gap before unification to unification, \
    which Our World in Data gives for West Germany (entity OWID_GFR)."
  Calc.note s!"{gapEnd + 1}–{unification}: West Germany."
  return { value := (gapEnd + 1).toFloat, text := s!"{gapEnd + 1} to {unification}" }

/-- The years with no democracy score, from the start of the figure. -/
def democracyGap : Calc Quantity := do
  let s ← Calc.series focus "electoral-democracy"
  Calc.step "Listed the years without a score between the first and the latest shown."
  let runs := missingRuns s democracySince
  if runs.isEmpty then throw "no gap in the democracy scores"
  return { value := runs.size.toFloat, text := wordList (runs.map runText) }

def democracy : Calc Figure := do
  let f ← chart "Democracy" #[("electoral-democracy", "Electoral democracy"),
    ("liberal-democracy", "Liberal democracy")] 2 democracySince (latest := false) (gaps := true)
  let _ ← westGermanyYears
  return f

def electoralMove : Calc Quantity := move "electoral-democracy"
def liberalMove : Calc Quantity := move "liberal-democracy"
def cpiMove : Calc Quantity := move "corruption-perceptions"
def pressMove : Calc Quantity := moveSinceStart "press-freedom"

/-- The first year of RSF's scores under the current method, the first that is stored. -/
def pressFrom : Calc Quantity := do
  let s ← Calc.series focus "press-freedom"
  let o ← Calc.need "press freedom" s.observations[0]?
  Calc.step "Took the year of the first score stored: polity reads RSF's scores from the year \
    its method changed."
  return yearQuantity o.period.year

def press : Calc Figure :=
  chart "Press freedom and the safety of journalists" #[("press-freedom", "Press freedom"),
    ("journalist-safety", "Safety of journalists")]

def democracyTable : Calc Figure :=
  Calc.latestTable "Democracy, at a glance" focus #["corruption-perceptions", "voter-turnout"]

/-! ## Polls -/

def partyColor : String → String
  | "poll-cdu-csu" => "--party-union"
  | "poll-afd" => "--party-afd"
  | "poll-spd" => "--party-spd"
  | "poll-greens" => "--party-greens"
  | "poll-left" => "--party-left"
  | "poll-bsw" => "--party-bsw"
  | "poll-fdp" => "--party-fdp"
  | _ => "--party-others"

/-- The stored series of the polls for the Bundestag, one per party. -/
def pollSeries : Calc (Array Series) := do
  let family ← Calc.need "family of polls" (Catalog.family? "polls-bundestag")
  let found ← family.members.filterMapM fun id => Calc.series? focus id
  if found.isEmpty then throw "no polls"
  return found

/-- The latest month of polls: the latest of any party. -/
def pollMonth (found : Array Series) : Option Period :=
  found.foldl (init := none) fun m s =>
    match m, s.observations.back? with
    | some p, some o => some (if p < o.period then o.period else p)
    | none, some o => some o.period
    | m, none => m

/-- The monthly average of the polls for the Bundestag, by party. -/
def polls : Calc Figure := do
  let found ← pollSeries
  Calc.step "Averaged each party's share over all published polls of a month: each poll counts \
    once, so that institutes that publish more polls weigh more."
  let name (id : String) : String :=
    match (Catalog.indicator? id).bind (·.group) with
    | some "others" | none => "Others"
    | some g => g
  let lines := found.map fun s =>
    Line.ofSeries s (name s.indicator) (color := some (partyColor s.indicator))
  let last := ((pollMonth found).map toString).getD ""
  let latest := lines.filterMap fun l =>
    (l.points.find? (·.period == last)).map fun p =>
      ({ label := l.name, value := p.v, decimals := 1, unit := "%" } : Stat)
  let total := latest.foldl (· + ·.value) 0
  if total > 100.05 then
    Calc.note s!"Some institutes do not list every party separately and count it under Others, \
      while others list it: each party's average is over the polls that list it, so the shares \
      of {last} add up to {formatNumber total 1}%."
  return { title := "Polls for the Bundestag", kind := .line, decimals := 1, yUnit := "% of the \
    vote",
           lines, stats := latest.qsort (·.value > ·.value) }

def lastPoll : Calc Quantity := do
  let p ← Calc.need "polls" (pollMonth (← pollSeries))
  Calc.step "Took the month of the latest average of polls."
  return { value := p.year.toFloat, text := toString p }

def afdMove : Calc Quantity := moveSinceStart "poll-afd" "%"
def unionMove : Calc Quantity := moveSinceStart "poll-cdu-csu" "%"

/-! ## Crime -/

def homicide : Calc Figure := do
  let f ← chart "Homicide" #[("homicide-rate", "Homicide rate")] 2 (latest := false)
  let l := f.lines[0]!
  let stat (p : LinePoint) : Stat := { label := p.period, value := p.v, decimals := 2 }
  return { f with stats := (#[l.points[0]?, l.points.back?].filterMap id).map stat }

def homicideMove : Calc Quantity := move "homicide-rate" (decimals := some 2)
def burglaryMove : Calc Quantity := move "recorded-burglary"
def theftMove : Calc Quantity := move "recorded-theft" (decimals := some 0)
def assaultMove : Calc Quantity := move "recorded-assault"
def sexualMove : Calc Quantity := move "recorded-sexual-violence"

/-- The law that widened the offences against sexual self-determination ("no means no", § 177 of
the criminal code), in the Federal Law Gazette. -/
def sexualReformLaw : Link :=
  { label := "Fünfzigstes Gesetz zur Änderung des Strafgesetzbuches – Verbesserung des Schutzes \
      der sexuellen Selbstbestimmung, 4 November 2016, BGBl. I 2016 p. 2460",
    url := "https://www.bgbl.de/xaver/bgbl/start.xav?startbk=Bundesanzeiger_BGBl&jumpTo=bgbl116s2460.pdf" }

/-- The year the law on sexual offences was widened. -/
def sexualReform : Calc Quantity := do
  Calc.cite sexualReformLaw
  Calc.step "Took the year of the law from the Federal Law Gazette."
  return yearQuantity 2016

def crimeTable : Calc Figure :=
  Calc.latestTable "Offences recorded by the police" focus #["recorded-assault",
    "recorded-sexual-violence", "recorded-robbery", "recorded-burglary", "recorded-theft",
    "recorded-fraud", "recorded-cybercrime"]

/-! ## Limits -/

/-- The Eurostat series of the analysis. -/
def eurostatSeries : Array String :=
  #["business-birth-rate", "business-survival-3y", "business-survival-5y", "business-births",
    "economic-sentiment", "industry-confidence", "services-confidence", "consumer-confidence",
    "pisa-low-maths", "pisa-low-reading", "pisa-low-science", "early-leavers", "neet-rate",
    "tertiary-attainment", "recorded-assault", "recorded-sexual-violence", "recorded-robbery",
    "recorded-burglary", "recorded-theft", "recorded-fraud", "recorded-cybercrime"]

/-- How many of the Eurostat series have a break in their last ten years. -/
def breakCount : Calc Quantity := do
  let found ← eurostatSeries.filterMapM (Calc.series? focus)
  Calc.step "Counted the series with an observation flagged as a break (b) in the ten years to \
    their latest observation."
  let broken := found.filter fun s => match s.observations.back? with
    | some o => !(s.breaksBetween (o.period.yearsBefore 10) o.period).isEmpty
    | none => false
  return { value := broken.size.toFloat,
           text := s!"{broken.size} of the {found.size}" }

/-! ## The answer -/

/-- Whether a change counts as an improvement, by the direction the catalog gives the indicator
(`polarity`): `none` for an indicator with no better direction, or a change that rounds to zero. -/
def improved (p : Polarity) (change : Float) (decimals : Nat) : Option Bool :=
  if (change.abs * (10 : Float) ^ decimals.toFloat).round == 0 then none
  else match p with
    | .neutral => none
    | .higherIsBetter => some (change > 0)
    | .lowerIsBetter => some (change < 0)

def polarityText : Polarity → String
  | .higherIsBetter => "higher is better"
  | .lowerIsBetter => "lower is better"
  | .neutral => "neither direction is better"

/-- The one-sentence answer, from the trends that got better, those that got worse and those
counted neither way. -/
def answerText (better worse neither : Array String) : String :=
  let main := match better.isEmpty, worse.isEmpty with
    | false, false => s!"The trends do not point the same way: {wordList better} got better, \
        while {wordList worse} got worse."
    | false, true => s!"The trends point the same way: {wordList better} got better."
    | true, false => s!"The trends point the same way: {wordList worse} got worse."
    | true, true => "None of the trends counts as better or worse."
  if neither.isEmpty then main
  else main ++ s!" Not counted either way: {wordList neither}."

/-- The trends the closing weighs, by indicator, with their names in the answer and how each
moved. The share of new businesses is left out: its change crosses breaks in the series. -/
def closingTrends : Array (String × String × Calc Quantity) :=
  #[("pisa-low-maths", "the share of 15-year-olds below the basic level in mathematics",
      lowMathsMove),
    ("tertiary-attainment", "the share of young adults with higher education", tertiaryMove),
    ("electoral-democracy", "V-Dem's electoral democracy index", electoralMove),
    ("corruption-perceptions", "the index of perceived corruption, where higher means cleaner",
      cpiMove),
    ("recorded-burglary", "recorded burglaries", burglaryMove),
    ("recorded-assault", "recorded serious assaults", assaultMove),
    ("homicide-rate", "the homicide rate", homicideMove),
    ("poll-afd", "the AfD's share in the polls", afdMove)]

/-- The answer to the question, computed from how the trends moved and which direction the
catalog counts as better for each. -/
def trendAnswer : Calc Quantity := do
  let mut better := #[]
  let mut worse := #[]
  let mut neither := #[]
  for (id, name, q) in closingTrends do
    let ind ← Calc.need s!"indicator {id}" (Catalog.indicator? id)
    let named := s!"{name} ({polarityText ind.polarity})"
    let r ← q
    match improved ind.polarity r.value r.decimals with
    | some true => better := better.push named
    | some false => worse := worse.push named
    | none => neither := neither.push named
  Calc.step "Counted each change as better or worse by the direction the catalog gives the \
    indicator, and set aside those without a better direction."
  return { value := better.size.toFloat, text := answerText better worse neither }

/-- The years in which Eurostat marks a break in the share of new businesses, in the ten years to
its latest observation. -/
def birthRateBreaks : Calc Quantity := tenYearBreaks #["business-birth-rate"]

end Polity.Analyses.Society

open Polity Polity.Doc Polity.Analyses.Society

def Polity.Analyses.Society.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "State and society" =>
%%%
slug := "society"
date := "2026-12-18"
summary := "How Germany has changed over ten years in business formation, schooling, democratic institutions and recorded crime, where voters stand now, and whether the trends point the same way."
tags := #["society", "business", "education", "democracy", "polls", "crime", "Germany"]
%%%

How has Germany changed over the last ten years in how many businesses start, what its pupils can do, how free its elections and its press are, and what crime the police record, and do these trends point the same way? Beside them, the polls show where voters stand now.

Germany only, with no comparison with other countries. Each figure starts at the first year of its series, the business and consumer surveys at {value confidenceFrom}[] and the democracy scores at {value democracyFrom}[]. Each comparison over ten years is with the same year, or the same month, ten years before the latest observation.

# Do as many businesses start as ten years ago?

The share of new businesses among all active ones {value birthMove}[], and the share of businesses still active three years after their start {value survival3Move}[]. Eurostat marks breaks in these two series in {value birthBreaks}[], so neither change can be taken at face value. The European Commission's economic sentiment indicator {value sentimentMove}[], {value sentimentSide}[] its long-run average of 100.

:::figure businesses
Businesses started each year as a share of all active ones, and the share of those started three and five years before that are still active. Eurostat marks breaks in {value businessBreaks}[]. The three-year survival rate is missing for {value survivalGap}[], and its value after the gap is not comparable with earlier years; the five-year rate comes from Eurostat's older business-demography table and ends in {value survival5Last}[].
:::

:::figure businessTable
The number of businesses started, and the European Commission's economic sentiment indicator, compared with the same year, or for the monthly indicator the same month, ten years before. Eurostat marks breaks between the two years compared in the number of businesses started: see the notes.
:::

:::figure confidence
Positive answers minus negative ones in the European Commission's monthly surveys, adjusted for the time of year: above zero, more answers are positive than negative. Each balance has its own long-run average, which need not be zero; the economic sentiment indicator in the table is scaled so that 100 is that average. In Germany the ifo Institute runs the business surveys.
:::

# Do pupils learn less?

The share of 15-year-olds below the basic level in PISA {value lowMathsMove}[] in mathematics, {value lowReadingMove}[] in reading and {value lowScienceMove}[] in science. The mean score in mathematics {value pisaMathsMove}[]. Among young adults, the share with higher education {value tertiaryMove}[], and the share of early leavers from education {value earlyMove}[]. Both come from the labour force survey, in which Eurostat marks breaks in {value schoolBreaks}[].

:::figure pisa
Average scores of 15-year-olds in the OECD's PISA tests (Programme for International Student Assessment), held {value pisaRounds}[]. {value pisaVintage}[]
:::

:::figure pisaLow
Share of 15-year-olds below the basic level in PISA: they cannot use what they have learnt in simple everyday tasks. Within the ten years to the latest round, Eurostat marks a break in at least one subject in {value pisaLowBreaks}[].
:::

:::figure educationTable
Young people who left school early, young people neither in work nor in education or training, and the share of 25- to 34-year-olds with higher education, including master craftsman's and technician's certificates. Eurostat marks breaks in these series between the two years compared, as the notes list.
:::

# Are elections and the press as free as before?

V-Dem (Varieties of Democracy, a project at the University of Gothenburg) asks experts to score each country. Its electoral democracy index {value electoralMove}[], and its liberal democracy index {value liberalMove}[]. Transparency International's index of perceived corruption, where higher means cleaner, {value cpiMove}[]. Reporters Without Borders' score of press freedom, comparable only since its method changed in {value pressFrom}[], {value pressMove}[].

:::figure democracy
V-Dem's scores from 0 to 1, from the judgements of experts on each country. Electoral democracy means free and fair elections, with freedom to organise and to speak; liberal democracy adds civil liberties, the rule of law and limits on the government. From {value westGermanyYears}[], the scores are those of West Germany, which V-Dem scores apart from Germany as a whole. There are no scores for {value democracyGap}[], and the lines are broken there.
:::

:::figure press
Reporters Without Borders' score from 0 to 100, higher is freer, and its score for the safety of journalists: attacks, threats, arrests and how well the state protects them. Comparable from {value pressFrom}[], when the method changed.
:::

:::figure democracyTable
Transparency International's index of perceived corruption, and the turnout at elections to the national parliament.
:::

# How do people mean to vote?

Polls show how people mean to vote at the time, not how they will vote. Polling firms differ in method. The figure shows the monthly average of all published polls, in which institutes that publish more polls weigh more. The figures under the title are the average of the polls in {value lastPoll}[]. Since the first month shown, the AfD's share {value afdMove}[], and that of the CDU/CSU {value unionMove}[].

:::figure polls
Each party's share in published polls for the next Bundestag election, averaged over all polls in a month. Some institutes count a party under Others that other institutes list, so the shares of a month need not add up to 100%: see the notes.
:::

# Is there more crime?

The homicide rate {value homicideMove}[] per 100,000 people. Of the offences the police record, burglaries per 100,000 people {value burglaryMove}[] and thefts {value theftMove}[]. Serious assaults {value assaultMove}[], and sexual violence {value sexualMove}[]; the law on sexual offences was widened in {value sexualReform}[], so that more acts count.

:::figure homicide
Victims of intentional homicide per 100,000 people, from the UN Office on Drugs and Crime: the best measure of violent crime to compare, because a killing is rarely left unrecorded.
:::

Recorded crime depends on what people report and how the police count it, not only on what happens: a campaign or a new law can raise it with no more crime.

:::figure crimeTable
Offences the police recorded per 100,000 people.
:::

# What this shows, and what it does not

{value trendAnswer}[]

In schooling, the share of 15-year-olds below the basic level in mathematics {value lowMathsMove}[], while the share of young adults with higher education {value tertiaryMove}[]. V-Dem's electoral democracy index {value electoralMove}[] and the index of perceived corruption {value cpiMove}[]. Of recorded crime, burglaries {value burglaryMove}[], while serious assaults {value assaultMove}[]; the homicide rate {value homicideMove}[]. In the polls, the AfD's share {value afdMove}[]. The share of new businesses {value birthMove}[], but Eurostat marks breaks in that series in {value birthRateBreaks}[], so the change is left out of the trends.

The figures show what changed, not why, and these limits weigh on them. Breaks: Eurostat marks a break in the last ten years in {value breakCount}[] Eurostat series used here, from new surveys and new sources, so a change across them mixes what happened with how it was counted. Recorded crime follows the law and the willingness to report: recorded sexual violence {value sexualMove}[], and the law was widened in {value sexualReform}[], so more acts count than before. Polls are snapshots of intentions, averaged over institutes that count small parties differently. And Germany is shown alone: whether a change is German or shared by its neighbours cannot be told from these figures.
