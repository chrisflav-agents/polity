import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# State and society

The figures of the analysis, then its text.
-/

namespace Polity.Analyses.Society

open Polity

def focus : String := "DE"

def chart (title : String) (series : Array (String × String)) (decimals : Nat := 1)
    (since : Nat := 0) (unit := "") (latest := true) : Calc Figure := do
  let f ← Calc.seriesFigure title focus series decimals since
  return if latest then f.withLatest unit else f

def businesses : Calc Figure :=
  chart "New businesses and how long they last" #[("business-birth-rate", "New businesses"),
    ("business-survival-3y", "Still active after three years"),
    ("business-survival-5y", "Still active after five years")] (unit := "%")

def businessTable : Calc Figure :=
  Calc.latestTable "Business, at a glance" focus #["business-births", "economic-sentiment"]

def confidence : Calc Figure :=
  chart "How firms and households see the economy" #[("industry-confidence", "Industry"),
    ("services-confidence", "Services"), ("consumer-confidence", "Consumers")] (since := 2005)

def pisa : Calc Figure :=
  chart "What 15-year-olds can do: PISA" #[("pisa-maths", "Mathematics"),
    ("pisa-reading", "Reading"), ("pisa-science", "Science")] 0

def pisaLow : Calc Figure :=
  chart "Who falls behind" #[("pisa-low-maths", "Mathematics"), ("pisa-low-reading", "Reading"),
    ("pisa-low-science", "Science")] (unit := "%")

def educationTable : Calc Figure :=
  Calc.latestTable "Education, at a glance" focus
    #["early-leavers", "neet-rate", "tertiary-attainment"]

def democracy : Calc Figure :=
  chart "Democracy" #[("electoral-democracy", "Electoral democracy"),
    ("liberal-democracy", "Liberal democracy")] 2 1900 (latest := false)

def press : Calc Figure :=
  chart "Press freedom and the safety of journalists" #[("press-freedom", "Press freedom"),
    ("journalist-safety", "Safety of journalists")]

def democracyTable : Calc Figure :=
  Calc.latestTable "Democracy, at a glance" focus #["corruption-perceptions", "voter-turnout"]

def partyColor : String → String
  | "poll-cdu-csu" => "--party-union"
  | "poll-afd" => "--party-afd"
  | "poll-spd" => "--party-spd"
  | "poll-greens" => "--party-greens"
  | "poll-left" => "--party-left"
  | "poll-bsw" => "--party-bsw"
  | "poll-fdp" => "--party-fdp"
  | _ => "--party-others"

/-- The monthly average of the polls for the Bundestag, by party. -/
def polls : Calc Figure := do
  let family ← Calc.need "family of polls" (Catalog.family? "polls-bundestag")
  let found ← family.members.filterMapM fun id => Calc.series? focus id
  if found.isEmpty then throw "no polls"
  Calc.step "Averaged each party's share over all published polls of a month."
  let name (id : String) : String :=
    match (Catalog.indicator? id).bind (·.group) with
    | some "others" | none => "Others"
    | some g => g
  let lines := found.map fun s =>
    Line.ofSeries s (name s.indicator) (color := some (partyColor s.indicator))
  let last := (found[0]!.observations.back?.map (toString ·.period)).getD ""
  let latest := lines.filterMap fun l =>
    (l.points.find? (·.period == last)).map fun p =>
      ({ label := l.name, value := p.v, decimals := 1, unit := "%" } : Stat)
  return { title := "Polls for the Bundestag", kind := .line, decimals := 1, yUnit := "% of the \
    vote",
           lines, stats := latest.qsort (·.value > ·.value) }

def lastPoll : Calc Quantity := do
  let s ← Calc.series focus "poll-cdu-csu"
  let o ← Calc.need "polls" s.observations.back?
  Calc.step "Took the month of the latest average of polls."
  return { value := o.period.year.toFloat, text := toString o.period }

def homicide : Calc Figure := do
  let f ← chart "Homicide" #[("homicide-rate", "Homicide rate")] 2 (latest := false)
  let l := f.lines[0]!
  let stat (p : LinePoint) : Stat := { label := p.period, value := p.v, decimals := 2 }
  return { f with stats := (#[l.points[0]?, l.points.back?].filterMap id).map stat }

def crimeTable : Calc Figure :=
  Calc.latestTable "Offences recorded by the police" focus #["recorded-assault",
    "recorded-sexual-violence", "recorded-robbery", "recorded-burglary", "recorded-theft",
    "recorded-fraud", "recorded-cybercrime"]

end Polity.Analyses.Society

open Polity Polity.Doc Polity.Analyses.Society

def Polity.Analyses.Society.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "State and society" =>
%%%
slug := "society"
date := "2026-12-18"
summary := "How many businesses start and how long they last, what pupils learn, how free elections and the press are, how people mean to vote, and what crime the police record."
tags := #["society", "education", "democracy", "Germany"]
%%%

How many businesses start and how long they last, how firms and households see the economy, what pupils learn, how free elections and the press are, how people mean to vote, and what crime the police record.

# Business

:::figure businesses
Businesses started each year as a share of all active ones, and the share of those started three and five years before that are still active. Eurostat changed its German source in 2021.
:::

:::figure businessTable
The number of businesses started, and the European Commission's economic sentiment indicator.
:::

:::figure confidence
Positive answers minus negative ones in the European Commission's monthly surveys, adjusted for the time of year: above zero, more expect things to get better than worse. In Germany the ifo Institute runs the business surveys.
:::

# Education

:::figure pisa
Average scores of 15-year-olds in the OECD's PISA tests, held every three years. A school year adds roughly 20 points.
:::

:::figure pisaLow
Share of 15-year-olds below the basic level in PISA: they cannot use what they have learnt in simple everyday tasks.
:::

:::figure educationTable
Young people who left school early, young people neither in work nor in education or training, and the share of young adults with a degree.
:::

# Democracy and the press

:::figure democracy
V-Dem's scores from 0 to 1, from the judgements of experts on each country. Electoral democracy means free and fair elections, with freedom to organise and to speak; liberal democracy adds civil liberties, the rule of law and limits on the government. Before 1990, West Germany.
:::

:::figure press
Reporters Without Borders' score from 0 to 100, higher is freer, and its score for the safety of journalists: attacks, threats, arrests and how well the state protects them. Comparable from 2022, when the method changed.
:::

:::figure democracyTable
Transparency International's index of perceived corruption, and the turnout at elections to the national parliament.
:::

# Polls

Polls show how people mean to vote at the time, not how they will vote. Polling firms differ in method, and the monthly average smooths out the lean of any one firm. The figures under the title are the average of the polls in {value lastPoll}[].

:::figure polls
Each party's share in published polls for the next Bundestag election, averaged over all polls in a month.
:::

# Crime

:::figure homicide
Victims of intentional homicide per 100,000 people, from the UN Office on Drugs and Crime: the best measure of violent crime to compare, because the authorities record nearly every killing.
:::

Recorded crime depends on what people report and how the police count it, not only on what happens: a campaign or a new law can raise it with no more crime.

:::figure crimeTable
Offences the police recorded per 100,000 people.
:::
