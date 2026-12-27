import Polity.Data.Ingest.Store
import Polity.I18n

/-!
# Figures and their computation

A figure in an analysis is not a picture but a computation over the stored data: a `Calc Figure`.
Running it on the store gives the figure and, beside it, a `Trace` of everything it read and did:
each series with its provenance, each step in words and, where it has one, as a formula, and each
model it used. The website shows the trace with the figure, so that a reader can see the exact
numbers drawn, where they came from and how they were made from the data.

A number quoted in the text is computed the same way, as a `Calc Quantity`, and carries its own
trace.

The types are flat structures with a `kind`, not variants with arguments, so that the TypeScript
generated from them (`Polity.Api.TypeScript`) is plain interfaces.
-/

namespace Polity

open Lean

/-- A model: a method used to turn data into a figure or a number, documented on its own page. -/
structure Model where
  id : String
  name : String
  /-- One sentence on what it does. -/
  summary : String
  /-- How it works, one paragraph each. -/
  description : Array String := #[]
  /-- Its formulas, one per line. -/
  formulas : Array String := #[]
  /-- What it takes for granted, which a reader should weigh. -/
  assumptions : Array String := #[]
  /-- Its fixed numbers: name and value with unit. -/
  parameters : Array (String × String) := #[]
  /-- Published work it follows. -/
  references : Array String := #[]
  /-- The Lean declaration that implements it. -/
  implementation : String
  /-- The file and line of the implementation (`source%`). -/
  source : String
  /-- Set in a language other than English when the model's words are the English ones, not yet
  translated; absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson Model :=
  ⟨fun m => Json.withoutNulls ["fallback"] (instToJsonModel.toJson m)⟩

/-- One series a computation read. -/
structure SeriesUse where
  country : String
  indicator : String
  /-- The indicator's name and unit, from the catalog. -/
  name : String
  unit : String
  provenance : Provenance
  /-- The first and last period of the series as stored. -/
  first : String
  last : String
  /-- Set in a language other than English when the indicator's name is the English one, not
  yet translated; absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson SeriesUse :=
  ⟨fun u => Json.withoutNulls ["fallback"] (instToJsonSeriesUse.toJson u)⟩

/-- A series by country and indicator. -/
structure SeriesKey where
  country : String
  indicator : String
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- One step from the data to the result. -/
structure Step where
  /-- What was done, in words. -/
  description : String
  /-- The formula, if the step has one. -/
  formula : Option String := none
  /-- The model the step applies, by id. -/
  model : Option String := none
  /-- Set in a language other than English when the description is the English one, not yet
  translated; absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson Step :=
  ⟨fun s => Json.withoutNulls ["fallback"] (instToJsonStep.toJson s)⟩

/-- Everything a computation read and did, in order. -/
structure Trace where
  /-- The series read, by key. -/
  sources : Array SeriesKey := #[]
  /-- The same series with their provenance: the page keeps them once, in its own table. -/
  series : Array SeriesUse := #[]
  steps : Array Step := #[]
  /-- The ids of the models used. -/
  models : Array String := #[]
  /-- Published tables and reports the computation took numbers from, besides the series. -/
  references : Array Link := #[]
  /-- What a reader should know about the result: gaps, breaks, caveats. -/
  notes : Array String := #[]
  /-- Set in a language other than English when a note, a reference or a text of the figure is
  the English one, not yet translated; absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson Trace :=
  ⟨fun t => Json.withoutNulls ["fallback"] (instToJsonTrace.toJson t)⟩

/-- What a computation can read: the stored series, and the language it writes its words in. -/
structure Calc.Env where
  store : Store
  locale : Locale := .en

/-- A computation over the stored data that records what it reads and does. -/
abbrev Calc := ReaderT Calc.Env (StateT Trace (Except String))

namespace Calc

/-- Run a computation on the store, writing its words in a language (English by default). -/
def run {α : Type} (c : Calc α) (store : Store) (locale : Locale := .en) :
    Except String (α × Trace) :=
  (ReaderT.run c { store, locale }).run {}

/-- The language the computation writes its words in. -/
def locale : Calc Locale := return (← read).locale

/-- Mark the trace as holding a text not yet translated into its language. -/
private def markFallback : Calc Unit :=
  modify fun t => { t with fallback := some true }

/-- A text in the computation's language; English, and the trace marked, where it has none. -/
def text (t : LText) : Calc String := do
  let l ← locale
  unless t.has l do markFallback
  return t.get l

/-- A number as the computation's language writes it (`formatNumberIn`). -/
def fmt (v : Float) (decimals : Nat := 1) : Calc String :=
  return formatNumberIn (← locale) v decimals

/-- Record that a series was read, once. -/
private def recordSeries (s : Series) : Calc Unit := do
  let l ← locale
  let ind := (Catalog.indicator? s.indicator).map (Catalog.localize l)
  let periodText (o : Option Observation) := (o.map (toString ·.period)).getD ""
  let use : SeriesUse :=
    { country := s.country, indicator := s.indicator,
      name := (ind.map (·.1.name)).getD s.indicator, unit := (ind.map (·.1.unit)).getD "",
      provenance := s.provenance, first := periodText s.observations[0]?,
      last := periodText s.observations.back?,
      fallback := if ind.any (·.2) then some true else none }
  let key : SeriesKey := { country := s.country, indicator := s.indicator }
  modify fun t =>
    if t.sources.contains key then t
    else { t with sources := t.sources.push key, series := t.series.push use }

/-- The series of an indicator for a country, if it is stored. -/
def series? (country indicator : String) : Calc (Option Series) := do
  match (← read).store.find? country indicator with
  | some s => recordSeries s; return some s
  | none => return none

/-- The series of an indicator for a country; the computation fails if it is not stored. -/
def series (country indicator : String) : Calc Series := do
  let some s ← series? country indicator
    | throw s!"no series {indicator} for {country} in the store"
  return s

/-- A lookup of the given indicators for the given countries, for a model that takes one: every
series it can see is recorded, whether it ends up using it or not. -/
def finder (countries : Array String) (indicators : Array String) :
    Calc (String → String → Option Series) := do
  let store := (← read).store
  for c in countries do
    for i in indicators do
      if let some s := store.find? c i then recordSeries s
  return fun c i => if indicators.contains i then store.find? c i else none

/-- A store with only the given series, each recorded: for a model that reads a whole store. -/
def storeOf (countries indicators : Array String) : Calc Store := do
  let store := (← read).store
  let mut out : Store := {}
  for c in countries do
    for i in indicators do
      if let some s := store.find? c i then
        recordSeries s
        out := { out with series := out.series.insert (c, i) s }
  return out

/-- A step's description in the computation's language, and whether it is the English one in
another language. -/
private def stepText (d : LText) : Calc (String × Option Bool) := do
  let l ← locale
  return (d.get l, if d.has l then none else some true)

/-- Record a step. -/
def step (description : LText) (formula : Option String := none) : Calc Unit := do
  let (description, fallback) ← stepText description
  modify fun t => { t with steps := t.steps.push { description, formula, fallback } }

/-- Record that a model was used, with the step that applies it. -/
def uses (m : Model) (description : LText) (formula : Option String := none) : Calc Unit := do
  let (description, fallback) ← stepText description
  modify fun t =>
    { t with steps := t.steps.push { description, formula, model := some m.id, fallback },
             models := if t.models.contains m.id then t.models else t.models.push m.id }

/-- Record a published table or report that numbers were taken from, once. -/
def cite (link : Link) : Calc Unit :=
  modify fun t =>
    if t.references.any (·.url == link.url) then t
    else { t with references := t.references.push link }

/-- Record a published table or report, with its label in each language, once. -/
def citeText (label : LText) (url : String) : Calc Unit := do
  cite { label := ← text label, url }

/-- Record a note for the reader, once. -/
def note (note : LText) : Calc Unit := do
  let note ← text note
  modify fun t => if t.notes.contains note then t else { t with notes := t.notes.push note }

/-- Fail with a message unless the value is there. -/
def need {α : Type} (what : String) : Option α → Calc α
  | some a => pure a
  | none => throw s!"no {what}"

end Calc

instance : Repr Json := ⟨fun j _ => j.compress⟩

/-- The kinds of figure the website draws. -/
inductive FigureKind where
  /-- Lines over time, with an optional band (an interval), markers (dated events) and spans. -/
  | line
  /-- Horizontal bars, one row each, optionally stacked from several segments. -/
  | bars
  /-- Points on two measures, optionally with the frontier of the best. -/
  | scatter
  /-- A table of figures. -/
  | table
  /-- A chart of its own kind, drawn by the frontend component `Figure.component` from
  `Figure.payload`; its data table is `columns` and `cells`. -/
  | custom
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- What a line shows: observed data, or a fitted or modelled trend. -/
inductive LineKind where
  | data
  | trend
  deriving Repr, Inhabited, BEq, ToJson, FromJson

structure LinePoint where
  /-- The time, as a fractional year. -/
  t : Float
  v : Float
  /-- The period as written in the data (`2023`, `2023-Q2`). -/
  period : String
  deriving Repr, Inhabited, ToJson, FromJson

structure Line where
  id : String
  name : String
  kind : LineKind := .data
  /-- A colour token of the stylesheet; the series colour by default. -/
  color : Option String := none
  points : Array LinePoint
  /-- The times (`t`) of the points the line starts again at, after observations are missing: the
  line is not drawn across the gap. -/
  breaks : Array Float := #[]
  deriving Repr, Inhabited, ToJson, FromJson

structure BandPoint where
  t : Float
  lo : Float
  hi : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- An interval around a line, such as the 95% prediction interval of a trend. -/
structure Band where
  name : String
  points : Array BandPoint
  deriving Repr, Inhabited, ToJson, FromJson

/-- A dated event drawn as a vertical line. -/
structure Marker where
  id : String
  t : Float
  title : String
  /-- Where the marker links to, if anywhere. -/
  href : String := ""
  emphasis : Bool := false
  deriving Repr, Inhabited, ToJson, FromJson

/-- A stretch of time shaded behind the lines, such as a crisis. -/
structure Span where
  id : String
  title : String
  /-- Start and end as fractional years. -/
  «from» : Float
  to : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- One row of a bar figure. -/
structure BarRow where
  id : String
  label : String
  /-- One value per segment, in the order of `Figure.segments`; one for a plain bar. -/
  values : Array Float
  /-- The text after the bar; the total by default. -/
  note : Option String := none
  emphasis : Bool := false
  /-- A colour token for a plain bar, overriding the default. -/
  color : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

/-- A named segment of stacked bars, or a group of plain bars, with its colour. -/
structure Segment where
  name : String
  color : String
  deriving Repr, Inhabited, ToJson, FromJson

structure ScatterPoint where
  id : String
  /-- A short label drawn beside the point. -/
  label : String
  /-- The name in the tooltip. -/
  name : String
  x : Float
  y : Float
  emphasis : Bool := false
  /-- Further lines of the tooltip. -/
  detail : Array String := #[]
  deriving Repr, Inhabited, ToJson, FromJson

/-- One cell of a table: the number, if it is one, and the text shown. -/
structure Cell where
  text : String
  value : Option Float := none
  /-- A link from the cell, as a route of the site (`#/analyses/pensions`) or an address. -/
  href : String := ""
  deriving Repr, Inhabited, ToJson, FromJson

/-- A statistic shown with a figure: a fit, a sample size, a p-value. -/
structure Stat where
  label : String
  value : Float
  decimals : Nat := 2
  /-- Written after the number. -/
  unit : String := ""
  /-- What it means, in words. -/
  note : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

/-- A figure, as drawn: its numbers are exactly those of the chart. Each kind uses its own fields
and leaves the others empty. -/
structure Figure where
  title : String
  kind : FigureKind
  /-- The decimals of the values in tooltips and in the data table. -/
  decimals : Nat := 1
  xUnit : String := ""
  yUnit : String := ""
  lines : Array Line := #[]
  band : Option Band := none
  markers : Array Marker := #[]
  spans : Array Span := #[]
  /-- The time axis of a line figure, if not the span of its lines. -/
  xDomain : Option (Float × Float) := none
  rows : Array BarRow := #[]
  segments : Array Segment := #[]
  /-- The end of a bar figure's scale, if not the longest bar (100 for shares that add up). -/
  max : Option Float := none
  points : Array ScatterPoint := #[]
  /-- The ids of the points on the frontier, in order of `x`. -/
  frontier : Array String := #[]
  /-- Reference values drawn as dashed lines, such as medians. -/
  xReference : Option Float := none
  yReference : Option Float := none
  /-- The table of a table figure, and the data table of a custom one. -/
  columns : Array String := #[]
  cells : Array (Array Cell) := #[]
  stats : Array Stat := #[]
  /-- The frontend component of a custom figure. -/
  component : String := ""
  payload : Json := Json.null
  deriving Repr, Inhabited, ToJson, FromJson

/-- A number quoted in the text. -/
structure Quantity where
  value : Float
  decimals : Nat := 1
  /-- Written after the number: `%`, ` points`, ` years`. -/
  unit : String := ""
  /-- Text shown instead of the number, for a result that is a name or a period (`the 1970s`). -/
  text : String := ""
  deriving Repr, Inhabited, ToJson, FromJson

/-- A number with a fixed count of decimals, a minus sign for negatives and a space (U+0020) between
thousands, as the website writes numbers: `formatNumber 12345.678 1 = "12 345.7"`. -/
def formatNumber (v : Float) (decimals : Nat := 1) : String :=
  formatNumberIn .en v decimals

/-- The text of an optional number: `–` if there is none. -/
def formatOpt (v : Option Float) (decimals : Nat := 1) : String :=
  (v.map (formatNumber · decimals)).getD "–"

/-- The times of the points that follow a gap: a step from the point before more than one and a
half times the median step between points (the lower of two middle ones). A year missing from an
annual series is a gap, as `missingRuns` in the captions counts it, but one round of four years
among rounds every three years (PISA) is not. -/
def gapsOf (points : Array LinePoint) : Array Float := Id.run do
  let steps : Array Float := (points.zip (points.extract 1 points.size)).map fun (a, b) =>
    b.t - a.t
  if steps.isEmpty then return #[]
  let sorted := steps.qsort (· < ·)
  let median : Float := sorted[(sorted.size - 1) / 2]!
  let mut out : Array Float := #[]
  for i in [0:steps.size] do
    if steps[i]! > 1.5 * median then out := out.push points[i + 1]!.t
  return out

/-- The line of a series, its observations as points, from the year `since` if given. With
`gaps`, the line is broken where observations are missing (`gapsOf`). -/
def Line.ofSeries (s : Series) (name : String) (id := s.indicator) (since : Nat := 0)
    (color : Option String := none) (gaps := false) : Line :=
  let points := (s.observations.filter (·.period.year ≥ since)).map fun o =>
    { t := o.period.midpoint, v := o.value, period := toString o.period : LinePoint }
  { id, name, color, points, breaks := if gaps then gapsOf points else #[] }

/-- The series of a country as lines, as published, each with the name given; the series that are
not stored are left out, and the figure fails if none is. Several lines get the categorical
colours. The axis takes the unit of the first series unless `yUnit` is given. With `gaps`, lines
are broken where observations are missing. -/
def Calc.seriesFigure (title country : String) (series : Array (String × String))
    (decimals : Nat := 1) (since : Nat := 0) (yUnit : Option String := none) (gaps := false) :
    Calc Figure := do
  let found ← series.filterMapM fun (id, name) => do
    return (← Calc.series? country id).map (·, name)
  if found.isEmpty then throw s!"no series of {title} for {country}"
  Calc.step (if gaps then tr "Drew the series as published, broken where observations are missing."
      "Die Reihen wie veröffentlicht gezeichnet, unterbrochen, wo Beobachtungen fehlen."
    else tr "Drew the series as published." "Die Reihen wie veröffentlicht gezeichnet.")
  let l ← Calc.locale
  let unit := yUnit.getD (((Catalog.indicator? found[0]!.1.indicator).map
    fun i => (Catalog.localize l i).1.unit).getD "")
  let several := found.size > 1
  return { title, kind := .line, decimals, yUnit := unit,
           lines := found.zipIdx.map fun ((s, name), i) =>
             Line.ofSeries s name (since := since) (gaps := gaps)
               (color := if several then some s!"--cat-{i + 1}" else none) }

/-- The value of a line in a year: the mean of its points in that year. -/
def Line.valueIn (l : Line) (year : Nat) : Option Float :=
  let ps := l.points.filter fun p => p.t.floor.toUInt64.toNat == year
  if ps.isEmpty then none else some (ps.foldl (· + ·.v) 0 / ps.size.toFloat)

def Line.years (l : Line) : Array Nat :=
  l.points.foldl (init := #[]) fun acc p =>
    let y := p.t.floor.toUInt64.toNat
    if acc.contains y then acc else acc.push y

/-- The latest value of each line of a figure, as its statistics. -/
def Figure.withLatest (f : Figure) (unit : String := "") : Figure :=
  { f with stats := f.lines.filterMap fun l => l.points.back?.map fun p =>
      { label := s!"{l.name}, {p.period}", value := p.v, decimals := f.decimals, unit } }

/-- The value of a series in a year, or the mean of the year's observations. -/
def Series.yearValue? (s : Series) (year : Nat) : Option Float := s.annualValue? year

/-- The same period `years` years before: the same year, half, quarter or month. -/
def Period.yearsBefore (p : Period) (years : Nat) : Period :=
  (List.range years).foldl (fun q _ => q.previousYear) p

/-- The years after `start` and up to `stop` in which the provider marks a break in the series
(flag `b`). -/
def Series.breaksBetween (s : Series) (start stop : Period) : Array Nat :=
  s.observations.foldl (init := #[]) fun acc o =>
    if start < o.period && !(stop < o.period) && o.flag.any (·.contains 'b')
      && !acc.contains o.period.year then acc.push o.period.year
    else acc

/-- Items as words: `a`, `a and b`, `a, b and c`. -/
def wordList (xs : Array String) : String :=
  match xs.toList.reverse with
  | [] => ""
  | [x] => x
  | last :: rest => s!"{", ".intercalate rest.reverse} and {last}"

/-- Years as words: `2018`, `2018 and 2024`, `2018, 2020 and 2024`. -/
def yearList (ys : Array Nat) : String := wordList (ys.map toString)

/-- Years as words in the language: `2018, 2020 and 2024`, `2018, 2020 und 2024`. -/
def yearListIn (l : Locale) (ys : Array Nat) : String := wordListIn l (ys.map toString)

/-- The years a break is marked in, after "in" in English (`2018 and 2024`), with the
preposition in German (`im Jahr 2018`, `in den Jahren 2018 und 2024`). -/
def breakYearsIn (l : Locale) (ys : Array Nat) : String :=
  match l with
  | .en => yearList ys
  | .de => if ys.size == 1 then s!"im Jahr {ys[0]!}" else s!"in den Jahren {yearListIn .de ys}"

/-- A period in the language: `2015`, and a month as `2017-01` in English and `01/2017` in German. -/
def periodTextIn (l : Locale) : Period → String
  | .month y m => if l == Locale.de then s!"{if m < 10 then "0" else ""}{m}/{y}" else toString (Period.month y m)
  | p => toString p

/-- A table of indicators of a country: the latest value, the value of the same period ten
years before, and the change. Indicators that are not stored are left out. Where the provider
marks a break in a series between the two periods, a note says so. The words are those of the
computation's language. -/
def Calc.latestTable (title : LText) (country : String) (ids : Array String) : Calc Figure := do
  let l ← Calc.locale
  let rows ← ids.filterMapM fun id => do
    let some s ← Calc.series? country id | return none
    let some last := s.observations.back? | return none
    let ind := (Catalog.indicator? id).map fun i => (Catalog.localize l i).1
    let name := (ind.map (·.name)).getD id
    let d := (ind.map (·.decimals)).getD 1
    let unit := (ind.map (·.unit)).getD ""
    let start := last.period.yearsBefore 10
    let before := (s.find? start).map (·.value)
    if before.isSome then
      let breaks := s.breaksBetween start last.period
      unless breaks.isEmpty do
        Calc.note (tr s!"{name}: the provider marks a break in the series in {yearList breaks}, \
          between the two periods compared."
          s!"{name}: Der Anbieter kennzeichnet einen Bruch der Reihe {breakYearsIn .de breaks}, \
          zwischen den beiden verglichenen Zeiträumen.")
    let cell (v : Option Float) : Cell :=
      { text := (v.map (formatNumberIn l · d)).getD "–", value := v }
    return some #[{ text := name }, { text := unit }, cell (some last.value),
      { text := periodTextIn l last.period }, cell before,
      cell (before.map (last.value - ·))]
  if rows.isEmpty then throw s!"no series of {title.en} for {country}"
  Calc.step (tr "Took the latest observation of each series, and the observation of the same period \
    ten years before: the same year, or the same month of a monthly series."
    "Die letzte Beobachtung jeder Reihe genommen und die Beobachtung desselben Zeitraums zehn \
    Jahre zuvor: desselben Jahres oder bei einer Monatsreihe desselben Monats.")
    (some (if l == Locale.de then "Veränderung = letzter Wert − Wert zehn Jahre zuvor"
      else "change = latest − value ten years before"))
  let w (en de : String) := (tr en de).get l
  return { title := ← Calc.text title, kind := .table,
           columns := #[w "Indicator" "Indikator", w "Unit" "Einheit", w "Latest" "Letzter Wert",
             w "Period" "Zeitraum", w "Ten years before" "Zehn Jahre zuvor",
             w "Change" "Veränderung"],
           cells := rows }

end Polity
