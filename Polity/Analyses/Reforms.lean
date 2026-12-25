import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers
import Polity.Site

/-!
# Reforms and what followed

Every catalogued reform and event gets a page of its own, made here from the catalog rather than
written by hand: the series it was expected to move, each read against the trend of the years
before (`Models.trendEvaluation`), and what was expected of it. The analysis `doc` lists them.
-/

namespace Polity.Analyses.Reforms

open Lean Polity Doc

def focus : String := "DE"

/-- The years on each side of a reform an evaluation considers. -/
def window : Nat := Api.defaultWindow

def slugOf (r : Reform) : String := s!"reform-{r.id}"

def hrefOf (r : Reform) : String := s!"#/analyses/{slugOf r}"

def trendName : TrendModel → String
  | .linear => "straight-line trend"
  | .exponential => "growth trend"
  | .level => "average"

/-- The name of an indicator or of one of the reform's comparisons. -/
def nameOf (r : Reform) (id : String) : String :=
  match Catalog.indicator? id with
  | some i => i.name
  | none => ((r.comparisons.find? (·.id == id)).map (·.label)).getD id

/-- The evaluation of a reform against one indicator or comparison. -/
def evaluation (r : Reform) (id : String) : Calc Evaluation := do
  let some country := Catalog.country? r.country | throw s!"no country {r.country}"
  let comparison := r.comparisons.find? (·.id == id)
  let ind := Catalog.indicator? id
  let transforms := (ind.map Api.defaultTransforms).getD ""
  let ids := match comparison with
    | some c => #[c.treated, c.control]
    | none => #[id] ++ (if transforms.isEmpty then #[] else #[Catalog.deflatorId])
  let store ← Calc.storeOf #[r.country] ids
  let baselines := (← read).store.baselines.getD (r.country, r.id) #[]
  let store := { store with baselines := store.baselines.insert (r.country, r.id) baselines }
  if let some c := comparison then
    Calc.step s!"Divided {nameOf r c.treated} by {nameOf r c.control}: {c.description}"
  if !transforms.isEmpty then
    Calc.uses Models.realPrices "Converted the series to today's prices."
      (some "real value(t) = value(t) × CPI(latest) ÷ CPI(t)")
  match Api.evaluation store country r id window transforms none with
  | .error reply =>
    throw ((reply.body.getObjValAs? String "error").toOption.getD s!"no evaluation of {id}")
  | .ok e =>
    Calc.uses Models.trendEvaluation
      s!"Fitted a {trendName e.model} to the {(e.pre.map (·.n)).getD 0} observations of the \
        {window} years before the reform and carried it forward with its 95% prediction \
        interval; compared each observation after the reform with it."
      (some "gap(t) = observed(t) − trend(t)")
    if let some frozen := e.frozenAt then
      Calc.note s!"The trend was fixed on {frozen}, before the reform could show in the data, from \
        the data until {(e.dataUntil.map toString).getD "–"}."
    for n in e.notes do Calc.note n
    unless e.overlapping.isEmpty do
      let others := e.overlapping.filterMap fun o => (Catalog.reform? r.country o).map (·.title)
      Calc.note s!"Other reforms of these years aimed at this series: \
        {", ".intercalate others.toList}."
    return e

/-- What the evaluation found, in one or two sentences. -/
def headline (r : Reform) (id : String) : Calc Quantity := do
  let e ← evaluation r id
  let text :=
    if e.preTrend.isNone then "Too few observations before the reform to fit a trend."
    else if e.postCount == 0 then "No observations after the reform yet."
    else
      let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
      let unit := if e.unit.startsWith "%" then " percentage points" else s!" ({e.unit})"
      let gap := e.meanGap.getD 0
      let dir := if gap > 0 then "above" else "below"
      let n := (e.pre.map (·.n)).getD 0
      let reference := if e.model == .level then s!"the average of the {n} observations before it"
        else s!"the {trendName e.model} of the {n} observations before it"
      s!"After the reform, {(nameOf r id).toLower} was on average \
        {formatNumber gap.abs d}{unit} {dir} {reference}. {e.outsideBand} of {e.postCount} \
        observations since then fall outside the range {if e.model == .level then "that \
          average" else "that trend"} \
        makes likely."
  return { value := (e.meanGap.getD 0), text }

/-- The series around a reform, with the trend before it, its 95% range and the reform marked. -/
def evaluationFigure (r : Reform) (id : String) : Calc Figure := do
  let e ← evaluation r id
  let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
  let actual := e.points.map fun p =>
    ({ t := p.t, v := p.actual, period := toString p.period } : LinePoint)
  let trend := (e.points.filterMap fun p => p.trend.map fun v =>
      ({ t := p.t, v, period := toString p.period } : LinePoint)) ++
    e.projection.map fun p => { t := p.t, v := p.trend, period := toString p.t.floor.toUInt64 }
  let band := (e.points.filterMap fun p => do
      return ({ t := p.t, lo := ← p.lower, hi := ← p.upper } : BandPoint)) ++
    e.projection.map fun p => { t := p.t, lo := p.lower, hi := p.upper }
  let others := e.overlapping.filterMap (Catalog.reform? r.country)
  let markers : Array Marker :=
    #[{ id := r.id, t := e.effectiveAt, title := r.title, href := hrefOf r, emphasis := true }] ++
    (if e.fittedBefore < e.effectiveAt then
      #[{ id := "announced", t := e.fittedBefore, title := s!"Announced, {r.announced.getD ""}" }]
    else #[]) ++
    others.map fun o => { id := o.id, t := Crises.yearOf? o.date |>.getD 0 |>.toFloat,
                          title := s!"{o.title}, {(o.date.take 4).toString}", href := hrefOf o }
  let stat (label : String) (v : Option Float) (dec : Nat) (unit := "") : Option Stat :=
    v.map fun value => { label, value, decimals := dec, unit }
  let what := if e.model == .exponential then "Growth" else "Trend"
  let rateUnit := if e.model == .exponential then "%" else ""
  let stats := if e.model == .level then
      #[stat "Gap to the average before" e.meanGap d, stat "Average before" (e.pre.map (·.mean)) d,
        stat "Average after" (e.post.map (·.mean)) d]
    else
      #[stat "Average gap to the trend" e.meanGap d, stat "Gap as a share of the \
        trend" e.meanGapPct 1 "%",
        stat s!"{what} before, per year" (e.preTrend.map (·.perYear)) d rateUnit,
        stat s!"{what} after, per year" (e.postTrend.map (·.perYear)) d rateUnit,
        stat "Fit of the trend before (R²)" (e.preTrend.map (·.fit.r2)) 2]
  return {
    title := nameOf r id, kind := .line, decimals := d, yUnit := e.unit,
    lines := #[{ id := "actual", name := "Observed", points := actual }] ++
      (if trend.isEmpty then #[] else
        #[{ id := "trend", kind := .trend, points := trend,
            name := if e.model == .level then "Average before" else "Trend before the reform" }]),
    band := if band.isEmpty then none else some { name := "95% range", points := band },
    markers,
    xDomain := some ((e.fittedBefore - window.toFloat).floor,
      (e.effectiveAt + window.toFloat).ceil),
    stats := stats.filterMap fun x => x }

def directionWord : Direction → String
  | .up => "▲ Up"
  | .down => "▼ Down"
  | .unclear => "◆ Disputed"

/-- What the data say so far about one expectation. -/
def soFar (x : Expectation) (e : Option Evaluation) : String :=
  match e with
  | none => "No data for this indicator yet."
  | some e =>
    let last := (e.points.back?.map (toString ·.period)).getD "–"
    if e.postCount == 0 then s!"Waiting for data after the reform; the latest is from {last}."
    else
      let outside := s!"{e.outsideBand} of {e.postCount} observations outside the range of the \
        trend"
      match e.meanGap with
      | none => s!"Not clearly off the trend yet ({outside})."
      | some g =>
        if e.outsideBand == 0 then s!"Not clearly off the trend yet ({outside})."
        else
          let moved := if g > 0 then Direction.up else .down
          if x.direction == .unclear then
            s!"Moved {if g > 0 then "up" else "down"} from the trend ({outside})."
          else if x.direction == moved then s!"As expected so far ({outside})."
          else s!"The opposite of what was expected, so far ({outside})."

/-- What was expected of a reform, and what the data say so far. -/
def expectations (r : Reform) : Calc Figure := do
  Calc.step "Listed what was expected of the reform, each written down before the data could \
    show it, and read each against the trend of its series."
  for x in r.expectations do
    if let some l := x.source then Calc.cite l
  let year := (Crises.yearOf? r.date).getD 0
  let rows ← r.expectations.mapM fun x => do
    let e ← tryCatch (some <$> evaluation r x.indicator) fun _ => pure none
    return #[{ text := nameOf r x.indicator },
      { text := directionWord x.direction ++ ((x.size.map (", " ++ ·)).getD "") },
      { text := toString (year + x.horizon), value := some (year + x.horizon).toFloat },
      { text := x.claim ++ ((x.source.map (" — " ++ ·.label)).getD ""),
        href := (x.source.map (·.url)).getD "" },
      ({ text := soFar x e } : Cell)]
  return { title := "What is expected", kind := .table,
           columns := #["Indicator", "Expected", "By", "Who says so", "So far"], cells := rows }

/-- A name for a computation of a reform's page, unique on the site. -/
def nameFor (r : Reform) (what : String) : Name :=
  .str `Polity.Analyses.Reforms s!"{r.id.replace "-" "_"}_{what.replace "-" "_"}"

abbrev Block := Verso.Doc.Block Analysis
abbrev Inline := Verso.Doc.Inline Analysis

def figureBlock (r : Reform) (what : String) (run : Calc Figure) (caption : Array Block := #[]) :
    Block :=
  .other (.figure { name := nameFor r what, source := source% evaluationFigure, run }) caption

def valueInline (r : Reform) (what : String) (run : Calc Quantity) : Inline :=
  .other (.value { name := nameFor r what, source := source% headline, run }) #[]

def part (title : String) (anchor : String) (content : Array Block)
    (sub : Array (Verso.Doc.Part Analysis) := #[]) : Verso.Doc.Part Analysis :=
  { title := #[.text title], titleString := title, metadata := some { anchor },
    content, subParts := sub }

def kindName : ReformKind → String
  | .law => "law"
  | .policy => "policy"
  | .event => "event"

/-- The page of one reform. -/
def page (r : Reform) : Verso.Doc.Part Analysis :=
  let evaluated := r.indicators ++ r.comparisons.map (·.id)
  let readings := evaluated.map fun id =>
    part (nameOf r id) id #[
      .para #[valueInline r s!"{id}_headline" (headline r id)],
      figureBlock r id (evaluationFigure r id)]
  let intro : Array Block := #[
    .para #[.text r.summary],
    .para #[.emph #[.text r.nativeTitle], .text s!" · {kindName r.kind}, in force from \
      {r.date}"]] ++
    (if r.links.isEmpty then #[] else
      #[.ul (r.links.map fun l => ⟨#[.para #[.link #[.text l.label] l.url]]⟩)]) ++
    #[.para #[.text "Each series is read against the ",
      .other (.model "trend-evaluation") #[.text "trend of the years before the reform"],
      .text ". The gap shows what happened, not what caused it."]]
  let expected := if r.expectations.isEmpty then #[] else
    #[part "What is expected" "expected" #[figureBlock r "expectations" (expectations r)
      #[.para #[.text "Each was written down, with who expects it, before the data could show \
        it, and is checked against the trend as new data come in."]]]]
  { title := #[.text r.title], titleString := r.title,
    metadata := some { slug := slugOf r, date := r.date, summary := r.summary,
                       tags := #[kindName r.kind], buildsOn := #["reforms"], listed := false },
    content := intro, subParts := expected ++ readings }

/-- The pages of every reform of the focus country. -/
def pages : Array Site.Entry :=
  (Catalog.reformsOf focus).map fun r => { doc := page r, source := source% page }

/-- The reforms and events on a time line. -/
def rail : Calc Figure := do
  let rs := Catalog.reformsOf focus
  Calc.step "Placed every catalogued reform and event at the date it took effect."
  return { title := "Reforms and events since 1950", kind := .custom, component := "reformRail",
           payload := toJson rs,
           columns := #["Date", "Reform or event", "Kind"],
           cells := rs.map fun r =>
             #[{ text := r.date }, { text := r.title, href := hrefOf r },
               { text := kindName r.kind }] }

/-- Every reform with what its readings found. -/
def table : Calc Figure := do
  let rs := (Catalog.reformsOf focus).filter (·.kind != .event)
  Calc.step "Counted, for each reform, the observations after it outside the 95% range of the \
    trend of each of its series."
  let rows ← rs.mapM fun r => do
    let es ← r.indicators.filterMapM fun id =>
      tryCatch (some <$> evaluation r id) fun _ => pure none
    let off := (es.filter (·.outsideBand > 0)).size
    let read := (es.filter (·.postCount > 0)).size
    let year := (Crises.yearOf? r.date).getD 0
    return #[{ text := (r.date.take 4).toString, value := some year.toFloat },
      { text := r.title, href := hrefOf r }, { text := r.summary },
      { text := s!"{off} of {read}", value := some off.toFloat }]
  return { title := "The reforms", kind := .table,
           columns := #["Year", "Reform", "What it does", "Series off the trend"], cells := rows }

def reformCount : Calc Quantity := do
  Calc.step "Counted the catalogued reforms and events."
  return { value := (Catalog.reformsOf focus).size.toFloat, decimals := 0 }

end Polity.Analyses.Reforms

open Polity Polity.Doc Polity.Analyses.Reforms

def Polity.Analyses.Reforms.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Reforms and what followed" =>
%%%
slug := "reforms"
date := "2026-12-16"
summary := "Laws, policies and events since 1950, each read against the trend of the years before it: what changed after, and what was expected."
tags := #["reforms", "Germany"]
%%%

The catalogue holds {value reformCount}[] reforms and events. Each has a page of its own, where every series it was expected to move is read against the {model "trend-evaluation"}[trend of the years before it]: a line fitted to those years and carried forward with the range in which later observations would likely fall had nothing changed.

A series that leaves that range moved more than its past makes likely. That shows what happened, not what caused it: other reforms and events of the same years move the same series, and each page lists them.

For a reform not yet visible in the data, the trend was fixed when the reform became known, so that the yardstick was set before the result.

# When they came

:::figure rail
Laws and policies above the line, events below. Each leads to its page.
:::

# The reforms

:::figure table
Every reform with the number of its series that left the range of the trend after it, of those with data after it.
:::
