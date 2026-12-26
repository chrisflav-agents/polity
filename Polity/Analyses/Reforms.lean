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

/-- First words of indicator names that keep their capital inside a sentence. -/
def properNouns : Array String := #["Gini"]

/-- A name inside a sentence: its first letter in lower case, unless it begins with an acronym
(`GDP growth`, `CO₂ emissions`) or a proper noun (`Gini index of income`). -/
def inSentence (name : String) : String :=
  let first := (name.splitOn " ").headD ""
  match name.toList with
  | c :: d :: rest =>
    if d.isUpper || properNouns.contains first then name else String.ofList (c.toLower :: d :: rest)
  | _ => name

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) (empty : String := "none") : String :=
  match names.toList.reverse with
  | [] => empty
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

/-- "reform" or "event". -/
def noun (r : Reform) : String := if r.kind == .event then "event" else "reform"

/-- The indicators whose recorded breaks an evaluation of `id` can meet: a comparison's two
groups, or the indicator itself. -/
def seriesIds (r : Reform) (id : String) : Array String :=
  match r.comparisons.find? (·.id == id) with
  | some c => #[c.treated, c.control]
  | none => #[id]

/-- What changed at a break, if the catalog records it. -/
def breakReason? (r : Reform) (id : String) (p : Period) : Option String :=
  (seriesIds r id).findSome? fun i => (Catalog.seriesBreak? r.country i p).map (·.reason)

/-- Periods of breaks, each with what changed if the catalog records it. -/
def breakYears (r : Reform) (e : Evaluation) (ps : Array Period) : String :=
  andList <| ps.map fun p =>
    match breakReason? r e.indicator p with
    | some why => s!"{p} ({why})"
    | none => toString p

/-- Why an evaluation gives no gap, or where a break cuts its reading short, as a sentence. -/
def breakText (r : Reform) (e : Evaluation) : String :=
  if !e.fittedAcross.isEmpty then
    s!"The frozen trend was fitted across a break in the series in \
      {breakYears r e e.fittedAcross}: it cannot be compared with later years, so no gap is given."
  else if let some last := e.readUntil then
    s!"The series breaks in {breakYears r e e.breaks}: only the {e.postCount} \
      {if e.postCount == 1 then "observation" else "observations"} after the {noun r} up to \
      {last} are read."
  else
    s!"The series breaks in {breakYears r e e.breaks}, before any year after the {noun r}: the \
      years before are not comparable with those after, so no gap is given."

/-- The titles of the other catalogued reforms and events in an evaluation's window. -/
def overlappingTitles (r : Reform) (e : Evaluation) : Array String :=
  e.overlapping.filterMap fun o => (Catalog.reform? r.country o).map (·.title)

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
    let relative := ((Catalog.indicator? c.treated).map (·.measure.relativeChange)).getD false
    if relative then Calc.step s!"Divided {nameOf r c.treated} by {nameOf r c.control}: \
      {c.description}"
    else Calc.step s!"Subtracted {inSentence (nameOf r c.control)} from \
      {inSentence (nameOf r c.treated)}: {c.description}"
  if !transforms.isEmpty then
    Calc.uses Models.realPrices "Converted the series to today's prices."
      (some "real value(t) = value(t) × CPI(latest) ÷ CPI(t)")
  match Api.evaluation store country r id window transforms none with
  | .error reply =>
    throw ((reply.body.getObjValAs? String "error").toOption.getD s!"no evaluation of {id}")
  | .ok e =>
    let compared := s!"compared each observation whose period ends after the {noun r} took \
      effect with it."
    match e.preTrend, e.frozenAt, e.dataUntil with
    | some f, some fixedOn, some dataTo =>
      Calc.uses Models.trendEvaluation
        s!"Carried forward the {trendName e.model} fixed on {fixedOn}, fitted to the {f.fit.n} \
          observations up to {dataTo}, with its 95% prediction interval; {compared}"
        (some "gap(t) = observed(t) − trend(t)")
    | some _, _, _ =>
      Calc.uses Models.trendEvaluation
        s!"Fitted a {trendName e.model} to the {(e.pre.map (·.n)).getD 0} observations of the \
          {window} years before the {noun r} whose period had ended by then, and carried it \
          forward with its 95% prediction interval; {compared}"
        (some "gap(t) = observed(t) − trend(t)")
    | none, _, _ =>
      Calc.uses Models.trendEvaluation
        s!"Looked for the observations of the {window} years before the {noun r} whose period \
          had ended by then, to fit a {trendName e.model} to, and found \
          {(e.pre.map (·.n)).getD 0}: too few for a trend."
    for n in e.notes do Calc.note n
    -- A period that holds the date counts as after, even where most of it came before the date:
    -- counted before, it would put part of what the reform brought into the reference.
    if let some p := (e.points.find? (·.post)).map (·.period) then
      let start := p.endpoint - p.months.toFloat / 12
      if start + p.months.toFloat / 24 < e.effectiveAt then
        Calc.note s!"Most of {p} came before the {noun r}, which took effect on {r.date}; {p} \
          still counts as after it, as it ends after it, and the {trendName e.model} rests only \
          on periods that ended before it. Counted before, {p} would put part of what the \
          {noun r} brought into the reference."
    -- A series that ends years before the others of the country says how old it is.
    let lastYear (s : Series) : Nat := (s.observations.back?.map (·.period.year)).getD 0
    let latest := (← read).store.series.fold (init := 0) fun m k s =>
      if k.1 == r.country then max m (lastYear s) else m
    for i in seriesIds r id do
      if let some s := store.find? r.country i then
        if lastYear s + 2 < latest then
          Calc.note s!"The latest observation of {inSentence (nameOf r i)} is from {lastYear s} \
            ({s.provenance.provider}); other series run to {latest}."
    -- The breaks the catalog records, where the reading meets them.
    for i in seriesIds r id do
      for b in Catalog.seriesBreaks do
        if b.country == r.country && b.indicator == i && e.points.any (·.period == b.period) then
          Calc.cite b.source
    let others := overlappingTitles r e
    unless others.isEmpty do
      Calc.note s!"Other catalogued reforms and events of these years that move this series: \
        {", ".intercalate others.toList}."
    return e

/-- What the evaluation found, in one or two sentences. -/
def headline (r : Reform) (id : String) : Calc Quantity := do
  let e ← evaluation r id
  let text :=
    if !e.comparable then breakText r e
    else if e.preTrend.isNone then s!"Too few observations before the {noun r} to fit a trend."
    else if e.postCount == 0 then s!"No observations after the {noun r} yet."
    else
      let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
      let treatedUnit := (r.comparisons.find? (·.id == id)).bind fun c =>
        (Catalog.indicator? c.treated).map (·.unit)
      let unit := match treatedUnit with
        | some u => if u.startsWith "%" || e.unit.startsWith "%" then " percentage points"
          else " points"
        | none => if e.unit.startsWith "%" then " percentage points" else s!" ({e.unit})"
      let gap := e.meanGap.getD 0
      let dir := if gap > 0 then "above" else "below"
      let n := (e.pre.map (·.n)).getD 0
      let reference := if e.model == .level then s!"the average of the {n} observations before it"
        else s!"the {trendName e.model} of the {n} observations before it"
      let cut := if e.readUntil.isSome then s!" {breakText r e}" else ""
      s!"After the {noun r}, {inSentence (nameOf r id)} was on average \
        {formatNumber gap.abs d}{unit} {dir} {reference}. {e.outsideBand} of {e.postCount} \
        observations since then fall outside the range {if e.model == .level then "that \
          average" else "that trend"} \
        makes likely.{cut}"
  return { value := (e.meanGap.getD 0), text }

/-- The series around a reform, with the trend before it, its 95% range and the reform marked. -/
def evaluationFigure (r : Reform) (id : String) : Calc Figure := do
  let e ← evaluation r id
  let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
  -- The reading ends at the first break after the years the trend is fitted to: from it on, the
  -- observations are drawn apart and greyed, and neither the trend nor its range is drawn.
  let cut := if e.fittedAcross.isEmpty then e.breaks[0]? else none
  let readable (t : Float) : Bool := match cut with
    | some b => t < b.midpoint
    | none => true
  -- The trend is drawn only over the years it was fitted to and those it is carried forward to:
  -- the last `n` observations up to the last period fitted.
  let fittedTo := (e.dataUntil.map (·.endpoint)).getD e.fittedBefore
  let upTo := e.points.filter (·.period.endpoint ≤ fittedTo)
  let fittedFrom : Float := match e.preTrend with
    | some f => (upTo[upTo.size - f.fit.n]?.map (·.t)).getD 0
    | none => 0
  let point (p : EvalPoint) : LinePoint := { t := p.t, v := p.actual, period := toString p.period }
  let actual := (e.points.filter (readable ·.t)).map point
  let unread := (e.points.filter (!readable ·.t)).map point
  let trend := (e.points.filterMap fun p => p.trend.map fun v =>
      ({ t := p.t, v, period := toString p.period } : LinePoint)) ++
    e.projection.map fun p => { t := p.t, v := p.trend, period := toString p.t.floor.toUInt64 }
  let trend := trend.filter fun p => fittedFrom ≤ p.t && readable p.t
  let band := (e.points.filterMap fun p => do
      return ({ t := p.t, lo := ← p.lower, hi := ← p.upper } : BandPoint)) ++
    e.projection.map fun p => { t := p.t, lo := p.lower, hi := p.upper }
  let band := band.filter (readable ·.t)
  let breakMarker : Array Marker := match cut with
    | some b => #[{ id := "break", t := b.endpoint - b.months.toFloat / 12,
                    title := s!"Break in the series, {b}: not read from here" }]
    | none => #[]
  let others := e.overlapping.filterMap (Catalog.reform? r.country)
  let markers : Array Marker :=
    #[{ id := r.id, t := e.effectiveAt, title := r.title, href := hrefOf r, emphasis := true }] ++
    (if e.fittedBefore < e.effectiveAt then
      #[{ id := "announced", t := e.fittedBefore, title := s!"Announced, {r.announced.getD ""}" }]
    else #[]) ++
    (others.map fun o => { id := o.id, t := (fractionalYearOfDate? o.date).getD 0,
                           title := s!"{o.title}, {(o.date.take 4).toString}", href := hrefOf o }) ++
    breakMarker
  let stat (label : String) (v : Option Float) (dec : Nat) (unit := "") : Option Stat :=
    v.map fun value => { label, value, decimals := dec, unit }
  -- A gap as a percentage of the trend only means something for amounts, not for shares or rates.
  let relative := ((Catalog.indicator? id).map (·.measure.relativeChange)).getD false
  let what := if e.model == .exponential then "Growth" else "Trend"
  let rateUnit := if e.model == .exponential then "%" else ""
  let stats := if e.model == .level then
      #[stat "Gap to the average before" e.meanGap d, stat "Average before" (e.pre.map (·.mean)) d,
        stat "Average after" (e.post.map (·.mean)) d]
    else
      #[stat "Average gap to the trend" e.meanGap d,
        stat "Gap as a share of the trend" (if relative then e.meanGapPct else none) 1 "%",
        stat s!"{what} before, per year" (e.preTrend.map (·.perYear)) d rateUnit,
        stat s!"{what} after, per year" (e.postTrend.map (·.perYear)) d rateUnit,
        stat "Fit of the trend before (R²)" (e.preTrend.map (·.fit.r2)) 2]
  return {
    title := nameOf r id, kind := .line, decimals := d, yUnit := e.unit,
    lines := #[{ id := "actual", name := "Observed", points := actual }] ++
      (if unread.isEmpty then #[] else
        #[{ id := "unread", name := "Observed after the break, not read", color := some "--muted",
            points := unread }]) ++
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

/-- What the data say so far about one expectation. The direction is that of the observations
outside the range, not of the mean gap; the other catalogued reforms and events of the window are
named with any departure. -/
def soFar (r : Reform) (x : Expectation) (e : Option Evaluation) : String :=
  match e with
  | none => "No data for this indicator yet."
  | some e =>
    let last := (e.points.back?.map (toString ·.period)).getD "–"
    if !e.fittedAcross.isEmpty then
      s!"Not comparable: the frozen trend was fitted across a break in \
        {andList (e.fittedAcross.map toString)}."
    else if !e.comparable then
      s!"Not comparable: the series breaks in {andList (e.breaks.map toString)}, before any year \
        after the {noun r}."
    else if e.preTrend.isNone then "No trend to compare with: too few observations before it."
    else if e.postCount == 0 then s!"Waiting for data after the reform; the latest is from {last}."
    else
      let upTo := (e.readUntil.map fun p => s!", read up to the break after {p}").getD ""
      let outside := s!"{e.outsideBand} of {e.postCount} observations outside the range of the \
        trend{upTo}"
      let off := e.points.filter fun p =>
        p.gap.isSome && match p.lower, p.upper with
          | some l, some u => p.actual < l ∨ p.actual > u
          | _, _ => false
      let ups := (off.filter fun p => p.gap.any (· > 0)).size
      let downs := off.size - ups
      let others := overlappingTitles r e
      let also := if others.isEmpty then "" else
        s!" Other catalogued reforms and events of its window: {andList others}."
      if e.outsideBand == 0 then s!"Not clearly off the trend yet ({outside})."
      else if ups > 0 && downs > 0 then
        s!"Mixed: observations outside the range on both sides of the trend ({outside}).{also}"
      else
        let moved := if ups > 0 then Direction.up else .down
        if x.direction == .unclear then
          s!"Moved {if ups > 0 then "up" else "down"} from the trend ({outside}).{also}"
        else if x.direction == moved then s!"As expected so far ({outside}).{also}"
        else s!"The opposite of what was expected, so far ({outside}).{also}"

/-- What was expected of a reform, and what the data say so far. -/
def expectations (r : Reform) : Calc Figure := do
  Calc.step "Listed what was expected of the reform, each written down before the data could \
    show it, and read each against the trend of its series."
  for x in r.expectations do
    if let some l := x.source then Calc.cite l
    for l in x.moreSources do Calc.cite l
  let year := (Crises.yearOf? r.date).getD 0
  let rows ← r.expectations.mapM fun x => do
    let e ← tryCatch (some <$> evaluation r x.indicator) fun _ => pure none
    return #[{ text := nameOf r x.indicator },
      { text := directionWord x.direction ++ ((x.size.map (", " ++ ·)).getD "") },
      { text := toString (year + x.horizon), value := some (year + x.horizon).toFloat },
      { text := x.claim ++ ((x.source.map (" — " ++ ·.label)).getD ""),
        href := (x.source.map (·.url)).getD "" },
      ({ text := soFar r x e } : Cell)]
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
      .other (.model "trend-evaluation") #[.text s!"trend of the years before the {noun r}"],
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
  let years := rs.filterMap (Crises.yearOf? ·.date)
  let first := years.foldl min (years[0]?.getD 0)
  return { title := s!"Reforms and events since {first}", kind := .custom,
           component := "reformRail",
           payload := toJson rs,
           columns := #["Date", "Reform or event", "Kind"],
           cells := rs.map fun r =>
             #[{ text := r.date }, { text := r.title, href := hrefOf r },
               { text := kindName r.kind }] }

/-- The reforms of the table: those of the focus country that are not events. -/
def tableReforms : Array Reform := (Catalog.reformsOf focus).filter (·.kind != .event)

/-- The evaluations of a reform's indicators that can be computed. -/
def evaluations (r : Reform) : Calc (Array Evaluation) :=
  r.indicators.filterMapM fun id => tryCatch (some <$> evaluation r id) fun _ => pure none

/-- Whether an evaluation can be read: a trend before, observations after, and no break between. -/
def _root_.Polity.Evaluation.readable (e : Evaluation) : Bool :=
  e.comparable && e.preTrend.isSome && e.postCount > 0

/-- Every reform with what its readings found. -/
def table : Calc Figure := do
  Calc.step "Counted, for each reform, its series with at least one observation after it outside \
    the 95% range of the trend, of those with a trend before it, observations after it and no \
    break flagged in between; and listed the other catalogued reforms and events of its window."
  let rows ← tableReforms.mapM fun r => do
    let es ← evaluations r
    let read := es.filter (·.readable)
    let off := (read.filter (·.outsideBand > 0)).size
    let year := (Crises.yearOf? r.date).getD 0
    let count := if !read.isEmpty then s!"{off} of {read.size}"
      else if es.all (·.postCount == 0) then "waiting for data"
      else "none comparable"
    let others := (es.foldl (init := #[]) fun acc e =>
      e.overlapping.foldl (init := acc) fun acc o => if acc.contains o then acc else acc.push o)
    let others := (Catalog.reformsOf focus).filter (others.contains ·.id) |>.map (·.title)
    return #[{ text := (r.date.take 4).toString, value := some year.toFloat },
      { text := r.title, href := hrefOf r }, { text := r.summary },
      { text := count, value := if read.isEmpty then none else some off.toFloat },
      ({ text := "; ".intercalate others.toList } : Cell)]
  return { title := "The reforms", kind := .table,
           columns := #["Year", "Reform", "What it does", "Series off the trend",
             "Other catalogued reforms and events in the window"], cells := rows }

def reformCount : Calc Quantity := do
  Calc.step "Counted the catalogued reforms and events."
  return { value := (Catalog.reformsOf focus).size.toFloat, decimals := 0 }

def windowYears : Calc Quantity := do
  Calc.step "The years on each side of a reform that an evaluation reads."
  return { value := window.toFloat, decimals := 0 }

/-- The readable evaluations of every reform in the table. -/
def readings : Calc (Array (Reform × Array Evaluation)) :=
  tableReforms.mapM fun r => return (r, (← evaluations r).filter (·.readable))

/-- The evaluations among `rs` for which `f` holds. -/
def countOf (rs : Array (Reform × Array Evaluation)) (f : Evaluation → Bool) : Nat :=
  rs.foldl (fun n p => n + (p.2.filter f).size) 0

def readTotal : Calc Quantity := do
  let rs ← readings
  Calc.step "Counted the series of the reforms that have a trend before the reform, observations \
    after it and no break flagged in between."
  return { value := (countOf rs fun _ => true).toFloat, decimals := 0 }

def offTotal : Calc Quantity := do
  let rs ← readings
  Calc.step "Counted those of them with at least one observation after the reform outside the \
    95% range of the trend."
  return { value := (countOf rs (·.outsideBand > 0)).toFloat, decimals := 0 }

def reformsRead : Calc Quantity := do
  let rs ← readings
  Calc.step "Counted the reforms with at least one series read."
  return { value := (rs.filter (!·.2.isEmpty)).size.toFloat, decimals := 0 }

def reformsOff : Calc Quantity := do
  let rs ← readings
  Calc.step "Counted the reforms with at least one series off the trend."
  return { value := (rs.filter (·.2.any (·.outsideBand > 0))).size.toFloat, decimals := 0 }

/-- The chance that at least one of `n` independent observations lies outside a 95% range. -/
def chanceOutside (n : Nat) : Float := 1 - Float.pow 0.95 n.toFloat

def chanceOneOfWindow : Calc Quantity := do
  Calc.step s!"The chance that at least one of {window} observations lies outside a 95% range if \
    each does so independently with a chance of 5%." (some "1 − 0.95ⁿ")
  return { value := chanceOutside window * 100, decimals := 0, unit := "%" }

def expectedOff : Calc Quantity := do
  let rs ← readings
  Calc.step "Added up, over the series read, the chance that at least one of its observations \
    after the reform lies outside the range by chance alone, if the observations scatter \
    independently around the trend." (some "Σ (1 − 0.95^(observations after))")
  let e := rs.foldl (fun x p => p.2.foldl (fun x e => x + chanceOutside e.postCount) x) 0
  return { value := e, decimals := 0 }

def notComparableTotal : Calc Quantity := do
  let es := (← tableReforms.mapM evaluations).flatten
  Calc.step "Counted the series of the reforms left out because the provider or the catalogue \
    marks a break after the years the trend is fitted to and before any year after the reform."
  return { value := (es.filter (!·.comparable)).size.toFloat, decimals := 0 }

def shortenedTotal : Calc Quantity := do
  let rs ← readings
  Calc.step "Counted the series read that the provider or the catalogue marks a break in after \
    the reform, and that are read only up to it."
  return { value := (countOf rs (·.readUntil.isSome)).toFloat, decimals := 0 }

def financialCrisisId : String := "financial-crisis-2008"

def crisisWindows : Calc Quantity := do
  let es ← tableReforms.filterMapM fun r => do
    let es ← evaluations r
    return if es.any (·.overlapping.contains financialCrisisId) then some r else none
  Calc.step "Counted the reforms in whose window the financial crisis of 2008 falls."
  return { value := es.size.toFloat, decimals := 0 }

/-- The trends frozen for the reforms to come. -/
def frozenTrends : Calc (Array Baseline) := do
  let store := (← read).store
  return (Catalog.reformsOf focus).foldl (init := #[]) fun acc r =>
    acc ++ store.baselines.getD (focus, r.id) #[]

def frozenCount : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step "Counted the trends frozen for the reforms to come."
  return { value := bs.size.toFloat, decimals := 0 }

def refrozenCount : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step "Counted the frozen trends that replace one fitted across a break."
  return { value := (bs.filter (·.refrozenAcross.isSome)).size.toFloat, decimals := 0 }

/-- The series of the reforms to come for which no trend could be frozen, because too few of
their observations before the reform come after a break, with their names. -/
def unfrozenAfterBreak : Calc Quantity := do
  let store := (← read).store
  let mut names := #[]
  for r in Catalog.reformsOf focus do
    let stored := store.baselines.getD (focus, r.id) #[]
    if stored.isEmpty then continue
    let some known := r.knownFrom? | continue
    for id in r.indicators ++ r.comparisons.map (·.id) do
      if stored.any (·.indicator == id) then continue
      let some e ← tryCatch (some <$> evaluation r id) fun _ => pure none | continue
      if e.preTrend.isSome then continue
      let mut broken := false
      for i in seriesIds r id do
        if let some s ← Calc.series? focus i then
          broken := broken || s.observations.any fun o => o.isBreak &&
            known - (window + 8).toFloat ≤ o.period.midpoint && o.period.endpoint ≤ known
      if broken then names := names.push (inSentence (nameOf r id))
  Calc.step "Counted the series of the reforms to come for which no trend was frozen, because a \
    break leaves too few observations before the reform for one."
  let n := names.size
  let count := (#["No", "One", "Two", "Three", "Four", "Five", "Six"][n]?).getD (toString n)
  return { value := n.toFloat, decimals := 0,
           text := if n == 0 then "No series of the reforms to come lacks a trend for a break."
             else s!"{count} series of the reforms to come \
               {if n == 1 then "has" else "have"} too few observations since a break for a trend \
               at all: {andList names}." }

/-- Fewer observations than this make a trend uncertain (`Polity.evaluate` notes it). -/
def thin : Nat := 5

def thinLimit : Calc Quantity := do
  Calc.step "The number of observations below which a trend is called uncertain."
  return { value := thin.toFloat, decimals := 0 }

def frozenThin : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step s!"Counted the frozen trends fitted to fewer than {thin} observations."
  return { value := (bs.filter (·.trend.fit.n < thin)).size.toFloat, decimals := 0 }

def frozenFewest : Calc Quantity := do
  let bs ← frozenTrends
  let n := bs.foldl (fun m b => min m b.trend.fit.n) (bs[0]?.map (·.trend.fit.n) |>.getD 0)
  let names := (bs.filter (·.trend.fit.n == n)).map fun b =>
    match Catalog.reform? focus b.reform with
    | some r => inSentence (nameOf r b.indicator)
    | none => b.indicator
  Calc.step "Took the fewest observations a frozen trend is fitted to, and the series fitted to so \
    few."
  return { value := n.toFloat, decimals := 0,
           text := s!"{n} observations ({andList names.toList.eraseDups.toArray})" }

end Polity.Analyses.Reforms

open Polity Polity.Doc Polity.Analyses.Reforms

def Polity.Analyses.Reforms.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Reforms and what followed" =>
%%%
slug := "reforms"
date := "2026-12-16"
summary := "Laws, policies and events in Germany, each read against the trend of the years before it: what changed after, and what was expected."
tags := #["reforms", "Germany"]
%%%

Did the series each reform was expected to move leave the course of the years before it? The catalogue holds {value reformCount}[] reforms and events, all of them in Germany, the only country it covers so far. Each has a page of its own, where every series it was expected to move is read against the {model "trend-evaluation"}[trend of the years before it]: a line fitted to those years and carried forward with the range in which later observations would likely fall had nothing changed.

The reforms are a choice, not the result of a rule: the measures most discussed for their effect on the labour market, incomes, families, public finances and energy, and the events without which the series cannot be read. Measures not in the catalogue, such as the short-time work rules of the financial crisis or the 2019 law on the quality of day care, are missing because no one has recorded them yet, not because of what their series did.

A series that leaves that range moved more than its past makes likely, if the years scatter independently around the trend; in series that move in long swings the range is too narrow. That shows what happened, not what caused it: other reforms and events of the same years move the same series, and each page lists those in the catalogue.

For a reform not yet visible in the data, the trend was fixed before any data after the reform were published, and is not refitted; each page gives the date it was fixed.

# When they came

:::figure rail
Laws and policies above the line, events below. Each leads to its page.
:::

# The reforms

:::figure table
Every reform with the number of its series that left the range of the trend after it, of those with a trend before it and data after it. A series whose provider or the catalogue marks a break after the years the trend is fitted to is read only up to the break, and left out if the break comes before any year after the reform, since the years before cannot be compared with those after. A series is counted for every reform whose {value windowYears}[] years contain the departure, so one boom or recession is counted several times. Even with no change at all, at least one of {value windowYears}[] observations lies outside a 95% range with a chance of {value chanceOneOfWindow}[] if they scatter independently, and more often when the years move together. The last column names the other catalogued reforms and events of each reform's window.
:::

# What this shows, and what it does not

Of the {value readTotal}[] series of these reforms that can be read against a trend, {value offTotal}[] left their range at least once in the years after; they belong to {value reformsOff}[] of the {value reformsRead}[] reforms with a series read. Had no reform changed anything and the years scattered independently around their trends, about {value expectedOff}[] would have done so by chance. Another {value notComparableTotal}[] are left out because their series break after the years the trend is fitted to but before the first year after the reform.

Those counts are not a count of effects. A change in how a series is measured looks like one: the poverty rate around Hartz IV in 2005 compares the European Community Household Panel of the years before with EU-SILC after, and the gap between the two surveys would read as a move after the reform. Such readings are left out here, but only where the provider or the catalogue marks the break. A break that comes later costs the years from it on: {value shortenedTotal}[] of the series read are read only up to a break after the reform, and the {value notComparableTotal}[] left out lose the whole reading, since their break comes before any year after the reform. Of the trends frozen for the reforms to come, {value refrozenCount}[] had been fixed across a break; they were fixed again from the break on, before any data after their reform were published, and each page says so. {value unfrozenAfterBreak}[] Annual data cannot place a reform within its year: a year counts as after a reform once it ends after the reform took effect, so the year of the refugee arrivals of September 2015 counts as after them, though most of it came before. The windows overlap: the financial crisis of 2008 falls in the window of {value crisisWindows}[] of the reforms, and a departure in those years is counted for each of them. The range assumes that the years scatter independently around the trend, but most of these series move in long swings, so that the range is too narrow and departures are found too often. Of the {value frozenCount}[] trends frozen for the reforms to come, {value frozenThin}[] rest on fewer than {value thinLimit}[] observations, the fewest on {value frozenFewest}[], all from the Structure of Earnings Survey, held every few years. Those of the minimum wage of 2026 run through its introduction in 2015, and the rise to €12 in October 2022 and the further rises of 2024 and 2025 fall between their last wave and the next, so that the next wave will show all the rises since 2022 at once. And the catalogue is a selection, so that the reforms it holds are those that were discussed, not a sample of all.

No reading on these pages is an estimate of what a reform did. Each says how far a series moved from its own past, and names the catalogued reforms and events that may have moved it too. The step that would come closer to an effect is a comparison with countries the reform did not reach, a difference-in-differences against a control group, once the catalogue holds their reforms and series.
