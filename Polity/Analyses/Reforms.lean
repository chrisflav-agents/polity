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

/-- The German cases of a trend, all masculine: `der lineare Trend`, `den Wachstumstrend`. -/
structure TrendWordsDe where
  nom : String
  acc : String
  dat : String
  /-- With the indefinite article, in the accusative: `einen linearen Trend`. -/
  accIndef : String

def trendDe : TrendModel → TrendWordsDe
  | .linear => { nom := "der lineare Trend", acc := "den linearen Trend",
                 dat := "dem linearen Trend", accIndef := "einen linearen Trend" }
  | .exponential => { nom := "der Wachstumstrend", acc := "den Wachstumstrend",
                      dat := "dem Wachstumstrend", accIndef := "einen Wachstumstrend" }
  | .level => { nom := "der Durchschnitt", acc := "den Durchschnitt",
                dat := "dem Durchschnitt", accIndef := "einen Durchschnitt" }

/-- A reform or event in a language (`Catalog.localizeReform`). -/
def inLocale (l : Locale) (r : Reform) : Reform := (Catalog.localizeReform l r).1

/-- A reform or event in the computation's language; the trace is marked where it has no words
there. -/
def localized (r : Reform) : Calc Reform := do
  let (out, missing) := Catalog.localizeReform (← Calc.locale) r
  if missing then discard <| Calc.text r.title
  return out

/-- The name of an indicator or of one of the reform's comparisons, in a language; `r` is the
reform in that language. -/
def nameOf (r : Reform) (id : String) (l : Locale := .en) : String :=
  match Catalog.indicator? id with
  | some i => (Catalog.localize l i).1.name
  | none => ((r.comparisons.find? (·.id == id)).map (·.label)).getD id

/-- First words of indicator names that keep their capital inside a sentence. -/
def properNouns : Array String := #["Gini"]

/-- A name inside a sentence: its first letter in lower case, unless it begins with an acronym
(`GDP growth`, `CO₂ emissions`) or a proper noun (`Gini index of income`). German keeps it. -/
def inSentence (name : String) (l : Locale := .en) : String :=
  if l == .de then name else
  let first := (name.splitOn " ").headD ""
  match name.toList with
  | c :: d :: rest =>
    if d.isUpper || properNouns.contains first then name else String.ofList (c.toLower :: d :: rest)
  | _ => name

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) (empty : String := "none") (l : Locale := .en) : String :=
  if l == .de then (if names.isEmpty then empty else wordListIn .de names) else
  match names.toList.reverse with
  | [] => empty
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

/-- "reform" or "event". -/
def noun (r : Reform) : String := if r.kind == .event then "event" else "reform"

/-- "der Reform" or "dem Ereignis", after "vor" and "nach". -/
def nounDat (r : Reform) : String := if r.kind == .event then "dem Ereignis" else "der Reform"

/-- A provider as German names it. -/
def providerDe (p : String) : String := if p == "World Bank" then "Weltbank" else p

/-- The indicators whose recorded breaks an evaluation of `id` can meet: a comparison's two
groups, or the indicator itself. -/
def seriesIds (r : Reform) (id : String) : Array String :=
  match r.comparisons.find? (·.id == id) with
  | some c => #[c.treated, c.control]
  | none => #[id]

/-- What changed at a break, if the catalog records it: in English a clause after "when", in
German one after "als". -/
def breakReason? (r : Reform) (id : String) (p : Period) (l : Locale := .en) : Option String :=
  (seriesIds r id).findSome? fun i =>
    (Catalog.seriesBreak? r.country i p).map (·.reasonText.get l)

/-- Periods of breaks, each with what changed if the catalog records it; in German with the
preposition (`im Jahr 2005 (als …)`). -/
def breakYears (r : Reform) (e : Evaluation) (ps : Array Period) (l : Locale := .en) : String :=
  match l with
  | .en => andList <| ps.map fun p =>
    match breakReason? r e.indicator p with
    | some why => s!"{p} ({why})"
    | none => toString p
  | .de => periodsAtDe ps fun p =>
    match breakReason? r e.indicator p .de with
    | some why => s!"{p} (als {why})"
    | none => toString p

/-- "einen Bruch" or "Brüche". -/
def breaksDe (ps : Array Period) : String := if ps.size == 1 then "einen Bruch" else "Brüche"

/-- Why an evaluation gives no gap, or where a break cuts its reading short, as a sentence. -/
def breakText (r : Reform) (e : Evaluation) (l : Locale := .en) : String :=
  if !e.fittedAcross.isEmpty then
    (tr s!"The frozen trend was fitted across a break in the series in \
      {breakYears r e e.fittedAcross}: it cannot be compared with later years, so no gap is given."
      s!"Der festgeschriebene Trend wurde über {breaksDe e.fittedAcross} der Reihe \
      {breakYears r e e.fittedAcross .de} hinweg angepasst: Er lässt sich nicht mit späteren \
      Jahren vergleichen, daher wird keine Abweichung angegeben.").get l
  else if let some last := e.readUntil then
    let read := if e.postCount == 1 then "wird nur 1 Beobachtung"
      else s!"werden nur die {e.postCount} Beobachtungen"
    (tr s!"The series breaks in {breakYears r e e.breaks}: only the {e.postCount} \
      {if e.postCount == 1 then "observation" else "observations"} after the {noun r} up to \
      {last} are read."
      s!"Die Reihe hat {breaksDe e.breaks} {breakYears r e e.breaks .de}: Ausgewertet {read} \
      nach {nounDat r} bis {last}.").get l
  else
    (tr s!"The series breaks in {breakYears r e e.breaks}, before any year after the {noun r}: the \
      years before are not comparable with those after, so no gap is given."
      s!"Die Reihe hat {breaksDe e.breaks} {breakYears r e e.breaks .de}, noch vor dem ersten \
      Jahr nach {nounDat r}: Die Jahre davor sind mit denen danach nicht vergleichbar, daher \
      wird keine Abweichung angegeben.").get l

/-- The titles of the other catalogued reforms and events in an evaluation's window. -/
def overlappingTitles (r : Reform) (e : Evaluation) (l : Locale := .en) : Array String :=
  e.overlapping.filterMap fun o => (Catalog.reform? r.country o).map fun x => (inLocale l x).title

/-- The evaluation of a reform against one indicator or comparison. -/
def evaluation (r : Reform) (id : String) : Calc Evaluation := do
  let some country := Catalog.country? r.country | throw s!"no country {r.country}"
  let l ← Calc.locale
  let rl ← localized r
  let comparison := r.comparisons.find? (·.id == id)
  let comparisonL := rl.comparisons.find? (·.id == id)
  let ind := Catalog.indicator? id
  let transforms := (ind.map Api.defaultTransforms).getD ""
  let ids := match comparison with
    | some c => #[c.treated, c.control]
    | none => #[id] ++ (if transforms.isEmpty then #[] else #[Catalog.deflatorId])
  let store ← Calc.storeOf #[r.country] ids
  let baselines := (← read).store.baselines.getD (r.country, r.id) #[]
  let store := { store with baselines := store.baselines.insert (r.country, r.id) baselines }
  if let (some c, some cl) := (comparison, comparisonL) then
    let relative := ((Catalog.indicator? c.treated).map (·.measure.relativeChange)).getD false
    if relative then Calc.step (tr s!"Divided {nameOf r c.treated} by {nameOf r c.control}: \
      {c.description}"
      s!"„{nameOf rl c.treated .de}“ durch „{nameOf rl c.control .de}“ geteilt: \
      {cl.description}")
    else Calc.step (tr s!"Subtracted {inSentence (nameOf r c.control)} from \
      {inSentence (nameOf r c.treated)}: {c.description}"
      s!"„{nameOf rl c.control .de}“ von „{nameOf rl c.treated .de}“ abgezogen: \
      {cl.description}")
  if !transforms.isEmpty then
    Calc.uses Models.realPrices (tr "Converted the series to today's prices."
      "Die Reihe in heutige Preise umgerechnet.")
      (some (if l == Locale.de then "realer Wert(t) = Wert(t) × VPI(letzter) ÷ VPI(t)"
        else "real value(t) = value(t) × CPI(latest) ÷ CPI(t)"))
  match Api.evaluation store country r id window transforms none l with
  | .error reply =>
    throw ((reply.body.getObjValAs? String "error").toOption.getD s!"no evaluation of {id}")
  | .ok e =>
    let compared := s!"compared each observation whose period ends after the {noun r} took \
      effect with it."
    let afterEffect := if r.kind == .event then "nach dem Ereignis"
      else "nach dem Inkrafttreten der Reform"
    let comparedDe := s!"jede Beobachtung, deren Zeitraum {afterEffect} endet, mit ihm verglichen."
    let t := trendDe e.model
    let gapFormula := some (if l == Locale.de then "Abweichung(t) = beobachtet(t) − Trend(t)"
      else "gap(t) = observed(t) − trend(t)")
    match e.preTrend, e.frozenAt, e.dataUntil with
    | some f, some fixedOn, some dataTo =>
      Calc.uses Models.trendEvaluation
        (tr s!"Carried forward the {trendName e.model} fixed on {fixedOn}, fitted to the {f.fit.n} \
          observations up to {dataTo}, with its 95% prediction interval; {compared}"
          s!"{t.acc.capitalize} fortgeschrieben, der am {dateIn .de fixedOn} festgelegt und an \
          die {f.fit.n} Beobachtungen bis {dataTo} angepasst wurde, mit seinem \
          95-%-Prognoseintervall; {comparedDe}")
        gapFormula
    | some _, _, _ =>
      Calc.uses Models.trendEvaluation
        (tr s!"{if e.model == .level then "Took the average" else s!"Fitted a {trendName e.model}"} \
          {if e.model == .level then "of" else "to"} the {(e.pre.map (·.n)).getD 0} observations of the \
          {window} years before the {noun r} whose period had ended by then, and carried it \
          forward with its 95% prediction interval; {compared}"
          s!"{if e.model == .level then "Den Durchschnitt der" else s!"{t.accIndef.capitalize} an die"} \
          {(e.pre.map (·.n)).getD 0} Beobachtungen der \
          {window} Jahre vor {nounDat r} {if e.model == .level then "gebildet" else "angepasst"}, \
          deren Zeitraum bis dahin abgelaufen war, und \
          mit seinem 95-%-Prognoseintervall fortgeschrieben; {comparedDe}")
        gapFormula
    | none, _, _ =>
      Calc.uses Models.trendEvaluation
        (tr s!"Looked for the observations of the {window} years before the {noun r} whose period \
          had ended by then, to fit a {trendName e.model} to, and found \
          {(e.pre.map (·.n)).getD 0}: too few for a trend."
          s!"Nach den Beobachtungen der {window} Jahre vor {nounDat r} gesucht, deren Zeitraum \
          bis dahin abgelaufen war, um {t.accIndef} anzupassen, und \
          {(e.pre.map (·.n)).getD 0} gefunden: zu wenige für einen Trend.")
    for n in e.notes do Calc.note (tr n n)
    -- A period that holds the date counts as after, even where most of it came before the date:
    -- counted before, it would put part of what the reform brought into the reference.
    if let some p := (e.points.find? (·.post)).map (·.period) then
      let start := p.endpoint - p.months.toFloat / 12
      if start + p.months.toFloat / 24 < e.effectiveAt then
        let (which, it) := if r.kind == .event then ("dem Ereignis, das am", "ihm")
          else ("der Reform, die am", "ihr")
        let tookEffect := if r.kind == .event then "eintrat" else "in Kraft trat"
        let what := if r.kind == .event then "das Ereignis" else "die Reform"
        Calc.note (tr s!"Most of {p} came before the {noun r}, which took effect on {r.date}; {p} \
          still counts as after it, as it ends after it, and the {trendName e.model} rests only \
          on periods that ended before it. Counted before, {p} would put part of what the \
          {noun r} brought into the reference."
          s!"Der größte Teil von {p} lag vor {which} {dateIn .de r.date} {tookEffect}; {p} \
          zählt dennoch als danach, da es nach {it} endet, und {t.nom} beruht nur auf \
          Zeiträumen, die vor {it} endeten. Als davor gezählt, brächte {p} einen Teil dessen, \
          was {what} bewirkte, in den Vergleichsmaßstab.")
    -- A series that ends years before the others of the country says how old it is.
    let lastYear (s : Series) : Nat := (s.observations.back?.map (·.period.year)).getD 0
    let latest := (← read).store.series.fold (init := 0) fun m k s =>
      if k.1 == r.country then max m (lastYear s) else m
    for i in seriesIds r id do
      if let some s := store.find? r.country i then
        if lastYear s + 2 < latest then
          let provider := toString s.provenance.provider
          Calc.note (tr s!"The latest observation of {inSentence (nameOf r i)} is from \
            {lastYear s} ({s.provenance.provider}); other series run to {latest}."
            s!"Die letzte Beobachtung der Reihe „{nameOf rl i .de}“ stammt aus dem Jahr \
            {lastYear s} ({providerDe provider}); andere Reihen reichen bis {latest}.")
    -- The breaks the catalog records, where the reading meets them.
    for i in seriesIds r id do
      for b in Catalog.seriesBreaks do
        if b.country == r.country && b.indicator == i && e.points.any (·.period == b.period) then
          Calc.cite (b.sourceIn l)
    let others := overlappingTitles r e
    unless others.isEmpty do
      Calc.note (tr s!"Other catalogued reforms and events of these years that move this series: \
        {", ".intercalate others.toList}."
        s!"Andere Reformen und Ereignisse dieser Jahre im Katalog, die diese Reihe bewegen: \
        {", ".intercalate (overlappingTitles r e .de).toList}.")
    return e

/-- The unit of an evaluation in German: the indicator's German unit, with the words the
transforms add (`, prices of 2025`) in German, or the unit of a comparison. -/
def unitDe (id : String) (unit : String) : String :=
  if unit == "% of the comparison group" then "% der Vergleichsgruppe"
  else if unit == "points above the comparison group" then "Punkte über der Vergleichsgruppe"
  else match Catalog.indicator? id with
    | none => unit
    | some i =>
      let de := (Catalog.localize .de i).1.unit
      if unit == i.unit then de
      else if unit.startsWith i.unit then
        let rest := (unit.drop i.unit.length).toString
        de ++ (if rest.startsWith ", prices of " then
          s!", Preise von {(rest.drop ", prices of ".length).toString}" else rest)
      else unit

/-- What the evaluation found, in one or two sentences. -/
def headline (r : Reform) (id : String) : Calc Quantity := do
  let e ← evaluation r id
  let l ← Calc.locale
  let rl ← localized r
  let text :=
    if !e.comparable then breakText r e l
    else if e.preTrend.isNone then (tr s!"Too few observations before the {noun r} to fit a trend."
      s!"Zu wenige Beobachtungen vor {nounDat r}, um einen Trend anzupassen.").get l
    else if e.postCount == 0 then (tr s!"No observations after the {noun r} yet."
      s!"Noch keine Beobachtungen nach {nounDat r}.").get l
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
      let en := s!"After the {noun r}, {inSentence (nameOf r id)} was on average \
        {formatNumber gap.abs d}{unit} {dir} {reference}. {e.outsideBand} of {e.postCount} \
        observations since then fall outside the range {if e.model == .level then "that \
          average" else "that trend"} \
        makes likely.{cut}"
      let unitDe' := match unit with
        | " percentage points" => " Prozentpunkte"
        | " points" => " Punkte"
        | _ => s!" ({unitDe id e.unit})"
      let lie := if e.outsideBand == 1 then "liegt" else "liegen"
      let this := if e.model == .level then "dieser Durchschnitt" else "dieser Trend"
      let cutDe := if e.readUntil.isSome then s!" {breakText r e .de}" else ""
      let de := s!"Nach {nounDat r} lag die Reihe „{nameOf rl id .de}“ im Durchschnitt \
        {formatNumberIn .de gap.abs d}{unitDe'} {if gap > 0 then "über" else "unter"} \
        {(trendDe e.model).dat} der {n} Beobachtungen davor. {e.outsideBand} von {e.postCount} \
        Beobachtungen seither {lie} außerhalb des Bereichs, den {this} erwarten lässt.{cutDe}"
      (tr en de).get l
  return { value := (e.meanGap.getD 0), text }

/-- The series around a reform, with the trend before it, its 95% range and the reform marked. -/
def evaluationFigure (r : Reform) (id : String) : Calc Figure := do
  let e ← evaluation r id
  let l ← Calc.locale
  let rl ← localized r
  let w (en de : String) : String := (tr en de).get l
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
                    title := w s!"Break in the series, {b}: not read from here"
                      s!"Bruch der Reihe, {b}: ab hier nicht ausgewertet" }]
    | none => #[]
  let others := (e.overlapping.filterMap (Catalog.reform? r.country)).map (inLocale l)
  let announced := r.announced.getD ""
  let markers : Array Marker :=
    #[{ id := r.id, t := e.effectiveAt, title := rl.title, href := hrefOf r, emphasis := true }] ++
    (if e.fittedBefore < e.effectiveAt then
      #[{ id := "announced", t := e.fittedBefore,
          title := w s!"Announced, {announced}" s!"Angekündigt, {dateIn .de announced}" }]
    else #[]) ++
    (others.map fun o => { id := o.id, t := (fractionalYearOfDate? o.date).getD 0,
                           title := s!"{o.title}, {(o.date.take 4).toString}", href := hrefOf o }) ++
    breakMarker
  let stat (label : String) (v : Option Float) (dec : Nat) (unit := "") : Option Stat :=
    v.map fun value => { label, value, decimals := dec, unit }
  -- A gap as a percentage of the trend only means something for amounts, not for shares or rates.
  let relative := ((Catalog.indicator? id).map (·.measure.relativeChange)).getD false
  let what := if e.model == .exponential then w "Growth" "Wachstum" else "Trend"
  let rateUnit := if e.model == .exponential then "%" else ""
  let stats := if e.model == .level then
      #[stat (w "Gap to the average before" "Abweichung vom Durchschnitt davor") e.meanGap d,
        stat (w "Average before" "Durchschnitt davor") (e.pre.map (·.mean)) d,
        stat (w "Average after" "Durchschnitt danach") (e.post.map (·.mean)) d]
    else
      #[stat (w "Average gap to the trend" "Mittlere Abweichung vom Trend") e.meanGap d,
        stat (w "Gap as a share of the trend" "Abweichung als Anteil am Trend")
          (if relative then e.meanGapPct else none) 1 "%",
        stat (w s!"{what} before, per year" s!"{what} davor, je Jahr")
          (e.preTrend.map (·.perYear)) d rateUnit,
        stat (w s!"{what} after, per year" s!"{what} danach, je Jahr")
          (e.postTrend.map (·.perYear)) d rateUnit,
        stat (w "Fit of the trend before (R²)" "Anpassungsgüte des Trends davor (R²)")
          (e.preTrend.map (·.fit.r2)) 2]
  return {
    title := nameOf rl id l, kind := .line, decimals := d,
    yUnit := if l == Locale.de then unitDe id e.unit else e.unit,
    lines := #[{ id := "actual", name := w "Observed" "Beobachtet", points := actual }] ++
      (if unread.isEmpty then #[] else
        #[{ id := "unread", name := w "Observed after the break, not read"
              "Beobachtet nach dem Bruch, nicht ausgewertet", color := some "--muted",
            points := unread }]) ++
      (if trend.isEmpty then #[] else
        #[{ id := "trend", kind := .trend, points := trend,
            name := if e.model == .level then w "Average before" "Durchschnitt davor"
              else w s!"Trend before the {noun r}" s!"Trend vor {nounDat r}" }]),
    band := if band.isEmpty then none else
      some { name := w "95% range" "95-%-Bereich", points := band },
    markers,
    xDomain := some ((e.fittedBefore - window.toFloat).floor,
      (e.effectiveAt + window.toFloat).ceil),
    stats := stats.filterMap fun x => x }

def directionWord (d : Direction) (l : Locale := .en) : String :=
  match d, l with
  | .up, .en => "▲ Up"
  | .down, .en => "▼ Down"
  | .unclear, .en => "◆ Disputed"
  | .up, .de => "▲ Steigt"
  | .down, .de => "▼ Sinkt"
  | .unclear, .de => "◆ Umstritten"

/-- What the data say so far about one expectation. The direction is that of the observations
outside the range, not of the mean gap; the other catalogued reforms and events of the window are
named with any departure. -/
def soFar (r : Reform) (x : Expectation) (e : Option Evaluation) (l : Locale := .en) : String :=
  let w (en de : String) : String := (tr en de).get l
  match e with
  | none => w "No data for this indicator yet." "Noch keine Daten zu diesem Indikator."
  | some e =>
    let last := (e.points.back?.map (toString ·.period)).getD "–"
    let fromLast := match e.points.back?.map (·.period) with
      | some (.annual y) => s!"aus dem Jahr {y}"
      | _ => s!"aus {last}"
    if !e.fittedAcross.isEmpty then
      w s!"Not comparable: the frozen trend was fitted across a break in \
        {andList (e.fittedAcross.map toString)}."
        s!"Nicht vergleichbar: Der festgeschriebene Trend wurde über {breaksDe e.fittedAcross} \
        {periodsAtDe e.fittedAcross} hinweg angepasst."
    else if !e.comparable then
      w s!"Not comparable: the series breaks in {andList (e.breaks.map toString)}, before any year \
        after the {noun r}."
        s!"Nicht vergleichbar: Die Reihe hat {breaksDe e.breaks} {periodsAtDe e.breaks}, noch vor \
        dem ersten Jahr nach {nounDat r}."
    else if e.preTrend.isNone then w "No trend to compare with: too few observations before it."
      "Kein Trend zum Vergleich: zu wenige Beobachtungen davor."
    else if e.postCount == 0 then
      w s!"Waiting for data after the reform; the latest is from {last}."
      s!"Noch keine Daten nach {nounDat r}; die neuesten stammen {fromLast}."
    else
      let upTo := (e.readUntil.map fun p => w s!", read up to the break after {p}"
        s!", ausgewertet bis zum Bruch nach {p}").getD ""
      let outside := w s!"{e.outsideBand} of {e.postCount} observations outside the range of the \
        trend{upTo}"
        s!"{e.outsideBand} von {e.postCount} Beobachtungen außerhalb des Bereichs des \
        Trends{upTo}"
      let off := e.points.filter fun p =>
        p.gap.isSome && match p.lower, p.upper with
          | some l, some u => p.actual < l ∨ p.actual > u
          | _, _ => false
      let ups := (off.filter fun p => p.gap.any (· > 0)).size
      let downs := off.size - ups
      let others := overlappingTitles r e l
      let also := if others.isEmpty then "" else
        w s!" Other catalogued reforms and events of its window: {andList others}."
          s!" Andere Reformen und Ereignisse des Katalogs im selben Zeitfenster: \
          {andList others (l := .de)}."
      if e.outsideBand == 0 then w s!"Not clearly off the trend yet ({outside})."
        s!"Noch nicht deutlich vom Trend entfernt ({outside})."
      else if ups > 0 && downs > 0 then
        w s!"Mixed: observations outside the range on both sides of the trend ({outside}).{also}"
          s!"Uneinheitlich: Beobachtungen außerhalb des Bereichs auf beiden Seiten des Trends \
          ({outside}).{also}"
      else
        let moved := if ups > 0 then Direction.up else .down
        if x.direction == .unclear then
          w s!"Moved {if ups > 0 then "up" else "down"} from the trend ({outside}).{also}"
            s!"Vom Trend nach {if ups > 0 then "oben" else "unten"} abgewichen \
            ({outside}).{also}"
        else if x.direction == moved then
          w s!"As expected so far ({outside}).{also}" s!"Bisher wie erwartet ({outside}).{also}"
        else w s!"The opposite of what was expected, so far ({outside}).{also}"
          s!"Bisher das Gegenteil des Erwarteten ({outside}).{also}"

/-- What was expected of a reform, and what the data say so far. -/
def expectations (r : Reform) : Calc Figure := do
  let l ← Calc.locale
  let w (en de : String) : String := (tr en de).get l
  let rl ← localized r
  Calc.step (tr "Listed what was expected of the reform, each written down before the data could \
    show it, and read each against the trend of its series."
    "Aufgelistet, was von der Reform erwartet wurde, jeweils festgehalten, bevor die Daten es \
    zeigen konnten, und jede Erwartung am Trend ihrer Reihe gemessen.")
  for x in rl.expectations do
    if let some k := x.source then Calc.cite k
    for k in x.moreSources do Calc.cite k
  let year := (Crises.yearOf? r.date).getD 0
  let rows ← rl.expectations.mapM fun x => do
    let e ← tryCatch (some <$> evaluation r x.indicator) fun _ => pure none
    return #[{ text := nameOf rl x.indicator l },
      { text := directionWord x.direction l ++ ((x.size.map (", " ++ ·)).getD "") },
      { text := toString (year + x.horizon), value := some (year + x.horizon).toFloat },
      { text := x.claim ++ ((x.source.map (" — " ++ ·.label)).getD ""),
        href := (x.source.map (·.url)).getD "" },
      ({ text := soFar r x e l } : Cell)]
  return { title := w "What is expected" "Was erwartet wird", kind := .table,
           columns := #[w "Indicator" "Indikator", w "Expected" "Erwartet", w "By" "Bis",
             w "Who says so" "Wer das sagt", w "So far" "Bisher"], cells := rows }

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

def kindName (k : ReformKind) (l : Locale := .en) : String :=
  match k, l with
  | .law, .en => "law"
  | .policy, .en => "policy"
  | .event, .en => "event"
  | .law, .de => "Gesetz"
  | .policy, .de => "Maßnahme"
  | .event, .de => "Ereignis"

/-- The page of one reform, in a language. -/
def page (r : Reform) (l : Locale := .en) : Verso.Doc.Part Analysis :=
  let rl := inLocale l r
  let w (en de : String) : String := (tr en de).get l
  let evaluated := r.indicators ++ r.comparisons.map (·.id)
  let readings := evaluated.map fun id =>
    part (nameOf rl id l) id #[
      .para #[valueInline r s!"{id}_headline" (headline r id)],
      figureBlock r id (evaluationFigure r id)]
  let inForce := match l with
    | .en => s!" · {kindName r.kind}, in force from {r.date}"
    | .de => if r.kind == .event then s!" · Ereignis vom {longDateDe r.date}"
      else s!" · {kindName r.kind .de}, in Kraft ab dem {longDateDe r.date}"
  let intro : Array Block := #[
    .para #[.text rl.summary],
    .para #[.emph #[.text r.nativeTitle], .text inForce]] ++
    (if rl.links.isEmpty then #[] else
      #[.ul (rl.links.map fun k => ⟨#[.para #[.link #[.text k.label] k.url]]⟩)]) ++
    (match l with
     | .en => #[.para #[.text "Each series is read against the ",
        .other (.model "trend-evaluation") #[.text s!"trend of the years before the {noun r}"],
        .text ". The gap shows what happened, not what caused it."]]
     | .de => #[.para #[.text "Jede Reihe wird am ",
        .other (.model "trend-evaluation") #[.text s!"Trend der Jahre vor {nounDat r}"],
        .text " gemessen. Die Abweichung zeigt, was geschah, nicht, was es verursachte."]])
  let expected := if r.expectations.isEmpty then #[] else
    #[part (w "What is expected" "Was erwartet wird") "expected"
      #[figureBlock r "expectations" (expectations r)
      #[.para #[.text (w "Each was written down, with who expects it, before the data could show \
        it, and is checked against the trend as new data come in."
        "Jede Erwartung wurde mit ihrem Urheber festgehalten, bevor die Daten sie zeigen konnten, \
        und wird am Trend geprüft, sobald neue Daten vorliegen.")]]]]
  { title := #[.text rl.title], titleString := rl.title,
    metadata := some { slug := slugOf r, date := r.date, summary := rl.summary,
                       tags := #[kindName r.kind l], buildsOn := #["reforms"], listed := false },
    content := intro, subParts := expected ++ readings }

/-- The pages of every reform of the focus country, in English and German. -/
def pages : Array Site.Entry :=
  (Catalog.reformsOf focus).map fun r =>
    { doc := page r, source := source% page, translations := #[(.de, page r .de)] }

/-- The reforms and events on a time line. -/
def rail : Calc Figure := do
  let l ← Calc.locale
  let w (en de : String) : String := (tr en de).get l
  let rs := Catalog.reformsOf focus
  let rls ← rs.mapM localized
  Calc.step (tr "Placed every catalogued reform and event at the date it took effect."
    "Jede Reform und jedes Ereignis des Katalogs an dem Tag eingetragen, an dem es wirksam wurde.")
  let years := rs.filterMap (Crises.yearOf? ·.date)
  let first := years.foldl min (years[0]?.getD 0)
  return { title := w s!"Reforms and events since {first}" s!"Reformen und Ereignisse seit {first}",
           kind := .custom,
           component := "reformRail",
           payload := toJson rls,
           columns := #[w "Date" "Datum", w "Reform or event" "Reform oder Ereignis",
             w "Kind" "Art"],
           cells := rls.map fun r =>
             #[{ text := dateIn l r.date }, { text := r.title, href := hrefOf r },
               { text := kindName r.kind l }] }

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
  let l ← Calc.locale
  let w (en de : String) : String := (tr en de).get l
  Calc.step (tr "Counted, for each reform, its series with at least one observation after it outside \
    the 95% range of the trend, of those with a trend before it, observations after it and no \
    break flagged in between; and listed the other catalogued reforms and events of its window."
    "Für jede Reform die Reihen gezählt, bei denen mindestens eine Beobachtung nach ihr außerhalb \
    des 95-%-Bereichs des Trends liegt, unter denen mit einem Trend davor, Beobachtungen danach \
    und keinem dazwischen gekennzeichneten Bruch; und die anderen Reformen und Ereignisse des \
    Katalogs in ihrem Zeitfenster aufgeführt.")
  let rows ← tableReforms.mapM fun r => do
    let es ← evaluations r
    let rl ← localized r
    let read := es.filter (·.readable)
    let off := (read.filter (·.outsideBand > 0)).size
    let year := (Crises.yearOf? r.date).getD 0
    let count := if !read.isEmpty then w s!"{off} of {read.size}" s!"{off} von {read.size}"
      else if es.all (·.postCount == 0) then w "waiting for data" "noch keine Daten"
      else w "none comparable" "keine vergleichbar"
    let others := (es.foldl (init := #[]) fun acc e =>
      e.overlapping.foldl (init := acc) fun acc o => if acc.contains o then acc else acc.push o)
    let others := (Catalog.reformsOf focus).filter (others.contains ·.id) |>.map
      fun x => (inLocale l x).title
    return #[{ text := (r.date.take 4).toString, value := some year.toFloat },
      { text := rl.title, href := hrefOf r }, { text := rl.summary },
      { text := count, value := if read.isEmpty then none else some off.toFloat },
      ({ text := "; ".intercalate others.toList } : Cell)]
  return { title := w "The reforms" "Die Reformen", kind := .table,
           columns := #[w "Year" "Jahr", w "Reform" "Reform", w "What it does" "Was sie regelt",
             w "Series off the trend" "Reihen abseits des Trends",
             w "Other catalogued reforms and events in the window"
               "Andere Reformen und Ereignisse des Katalogs im Zeitfenster"], cells := rows }

def reformCount : Calc Quantity := do
  Calc.step (tr "Counted the catalogued reforms and events."
    "Die Reformen und Ereignisse des Katalogs gezählt.")
  return { value := (Catalog.reformsOf focus).size.toFloat, decimals := 0 }

def windowYears : Calc Quantity := do
  Calc.step (tr "The years on each side of a reform that an evaluation reads."
    "Die Jahre auf jeder Seite einer Reform, die eine Auswertung betrachtet.")
  return { value := window.toFloat, decimals := 0 }

/-- The readable evaluations of every reform in the table. -/
def readings : Calc (Array (Reform × Array Evaluation)) :=
  tableReforms.mapM fun r => return (r, (← evaluations r).filter (·.readable))

/-- The evaluations among `rs` for which `f` holds. -/
def countOf (rs : Array (Reform × Array Evaluation)) (f : Evaluation → Bool) : Nat :=
  rs.foldl (fun n p => n + (p.2.filter f).size) 0

def readTotal : Calc Quantity := do
  let rs ← readings
  Calc.step (tr "Counted the series of the reforms that have a trend before the reform, observations \
    after it and no break flagged in between."
    "Die Reihen der Reformen gezählt, die einen Trend vor der Reform, Beobachtungen danach und \
    keinen dazwischen gekennzeichneten Bruch haben.")
  return { value := (countOf rs fun _ => true).toFloat, decimals := 0 }

def offTotal : Calc Quantity := do
  let rs ← readings
  Calc.step (tr "Counted those of them with at least one observation after the reform outside the \
    95% range of the trend."
    "Diejenigen unter ihnen gezählt, bei denen mindestens eine Beobachtung nach der Reform \
    außerhalb des 95-%-Bereichs des Trends liegt.")
  return { value := (countOf rs (·.outsideBand > 0)).toFloat, decimals := 0 }

def reformsRead : Calc Quantity := do
  let rs ← readings
  Calc.step (tr "Counted the reforms with at least one series read."
    "Die Reformen gezählt, von denen mindestens eine Reihe ausgewertet wird.")
  return { value := (rs.filter (!·.2.isEmpty)).size.toFloat, decimals := 0 }

def reformsOff : Calc Quantity := do
  let rs ← readings
  Calc.step (tr "Counted the reforms with at least one series off the trend."
    "Die Reformen gezählt, von denen mindestens eine Reihe vom Trend abweicht.")
  return { value := (rs.filter (·.2.any (·.outsideBand > 0))).size.toFloat, decimals := 0 }

/-- The chance that at least one of `n` independent observations lies outside a 95% range. -/
def chanceOutside (n : Nat) : Float := 1 - Float.pow 0.95 n.toFloat

def chanceOneOfWindow : Calc Quantity := do
  let l ← Calc.locale
  Calc.step (tr s!"The chance that at least one of {window} observations lies outside a 95% range if \
    each does so independently with a chance of 5%."
    s!"Die Wahrscheinlichkeit, dass mindestens eine von {window} Beobachtungen außerhalb eines \
    95-%-Bereichs liegt, wenn jede das unabhängig mit einer Wahrscheinlichkeit von 5 % tut.")
    (some (if l == Locale.de then "1 − 0,95ⁿ" else "1 − 0.95ⁿ"))
  return { value := chanceOutside window * 100, decimals := 0, unit := "%" }

def expectedOff : Calc Quantity := do
  let l ← Calc.locale
  let rs ← readings
  Calc.step (tr "Added up, over the series read, the chance that at least one of its observations \
    after the reform lies outside the range by chance alone, if the observations scatter \
    independently around the trend."
    "Über die ausgewerteten Reihen die Wahrscheinlichkeit aufsummiert, dass mindestens eine ihrer \
    Beobachtungen nach der Reform allein durch Zufall außerhalb des Bereichs liegt, wenn die \
    Beobachtungen unabhängig um den Trend streuen.")
    (some (if l == Locale.de then "Σ (1 − 0,95^(Beobachtungen danach))"
      else "Σ (1 − 0.95^(observations after))"))
  let e := rs.foldl (fun x p => p.2.foldl (fun x e => x + chanceOutside e.postCount) x) 0
  return { value := e, decimals := 0 }

def notComparableTotal : Calc Quantity := do
  let es := (← tableReforms.mapM evaluations).flatten
  Calc.step (tr "Counted the series of the reforms left out because the provider or the catalogue \
    marks a break after the years the trend is fitted to and before any year after the reform."
    "Die Reihen der Reformen gezählt, die außen vor bleiben, weil der Anbieter oder der Katalog \
    einen Bruch nach den Jahren kennzeichnet, an die der Trend angepasst ist, und noch vor dem \
    ersten Jahr nach der Reform.")
  return { value := (es.filter (!·.comparable)).size.toFloat, decimals := 0 }

def shortenedTotal : Calc Quantity := do
  let rs ← readings
  Calc.step (tr "Counted the series read that the provider or the catalogue marks a break in after \
    the reform, and that are read only up to it."
    "Die ausgewerteten Reihen gezählt, in denen der Anbieter oder der Katalog nach der Reform \
    einen Bruch kennzeichnet und die nur bis zu ihm ausgewertet werden.")
  return { value := (countOf rs (·.readUntil.isSome)).toFloat, decimals := 0 }

def financialCrisisId : String := "financial-crisis-2008"

def crisisWindows : Calc Quantity := do
  let es ← tableReforms.filterMapM fun r => do
    let es ← evaluations r
    return if es.any (·.overlapping.contains financialCrisisId) then some r else none
  Calc.step (tr "Counted the reforms in whose window the financial crisis of 2008 falls."
    "Die Reformen gezählt, in deren Zeitfenster die Finanzkrise von 2008 fällt.")
  return { value := es.size.toFloat, decimals := 0 }

/-- The trends frozen for the reforms to come. -/
def frozenTrends : Calc (Array Baseline) := do
  let store := (← read).store
  return (Catalog.reformsOf focus).foldl (init := #[]) fun acc r =>
    acc ++ store.baselines.getD (focus, r.id) #[]

def frozenCount : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step (tr "Counted the trends frozen for the reforms to come."
    "Die für die kommenden Reformen festgeschriebenen Trends gezählt.")
  return { value := bs.size.toFloat, decimals := 0 }

def refrozenCount : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step (tr "Counted the frozen trends that replace one fitted across a break."
    "Die festgeschriebenen Trends gezählt, die einen über einen Bruch hinweg angepassten \
    ersetzen.")
  return { value := (bs.filter (·.refrozenAcross.isSome)).size.toFloat, decimals := 0 }

/-- The series of the reforms to come for which no trend could be frozen, because too few of
their observations before the reform come after a break, with their names. -/
def unfrozenAfterBreak : Calc Quantity := do
  let l ← Calc.locale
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
      if broken then names := names.push (inSentence (nameOf (inLocale l r) id l) l)
  Calc.step (tr "Counted the series of the reforms to come for which no trend was frozen, because a \
    break leaves too few observations before the reform for one."
    "Die Reihen der kommenden Reformen gezählt, für die kein Trend festgeschrieben wurde, weil ein \
    Bruch zu wenige Beobachtungen vor der Reform dafür übrig lässt.")
  let n := names.size
  let count := (#["No", "One", "Two", "Three", "Four", "Five", "Six"][n]?).getD (toString n)
  let countDe := (#["Keine", "Eine", "Zwei", "Drei", "Vier", "Fünf", "Sechs"][n]?).getD (toString n)
  let en := if n == 0 then "No series of the reforms to come lacks a trend for a break."
    else s!"{count} series of the reforms to come \
      {if n == 1 then "has" else "have"} too few observations since a break for a trend \
      at all: {andList names}."
  let de := if n == 0 then "Keiner Reihe der kommenden Reformen fehlt wegen eines Bruchs ein Trend."
    else s!"{countDe} {if n == 1 then "Reihe" else "Reihen"} der kommenden Reformen \
      {if n == 1 then "hat" else "haben"} seit einem Bruch zu wenige Beobachtungen, für überhaupt \
      einen Trend: {andList names (l := .de)}."
  return { value := n.toFloat, decimals := 0, text := (tr en de).get l }

/-- Fewer observations than this make a trend uncertain (`Polity.evaluate` notes it). -/
def thin : Nat := 5

def thinLimit : Calc Quantity := do
  Calc.step (tr "The number of observations below which a trend is called uncertain."
    "Die Zahl der Beobachtungen, unter der ein Trend als unsicher gilt.")
  return { value := thin.toFloat, decimals := 0 }

def frozenThin : Calc Quantity := do
  let bs ← frozenTrends
  Calc.step (tr s!"Counted the frozen trends fitted to fewer than {thin} observations."
    s!"Die festgeschriebenen Trends gezählt, die an weniger als {thin} Beobachtungen angepasst \
    sind.")
  return { value := (bs.filter (·.trend.fit.n < thin)).size.toFloat, decimals := 0 }

def frozenFewest : Calc Quantity := do
  let l ← Calc.locale
  let bs ← frozenTrends
  let n := bs.foldl (fun m b => min m b.trend.fit.n) (bs[0]?.map (·.trend.fit.n) |>.getD 0)
  let names := (bs.filter (·.trend.fit.n == n)).map fun b =>
    match Catalog.reform? focus b.reform with
    | some r => inSentence (nameOf (inLocale l r) b.indicator l) l
    | none => b.indicator
  Calc.step (tr "Took the fewest observations a frozen trend is fitted to, and the series fitted to so \
    few."
    "Die kleinste Zahl von Beobachtungen ermittelt, an die ein festgeschriebener Trend angepasst \
    ist, und die Reihen, die an so wenige angepasst sind.")
  let names := names.toList.eraseDups.toArray
  let list := andList names (l := l)
  let listDe := andList (names.map fun x => s!"„{x}“") (l := l)
  return { value := n.toFloat, decimals := 0,
           text := (tr s!"{n} observations ({list})" s!"{n} Beobachtungen ({listDe})").get l }

end Polity.Analyses.Reforms

open Polity Polity.Doc Polity.Analyses.Reforms

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.Reforms.docDe "Reformen und was folgte" :=
:::::::
%%%
slug := "reforms"
date := "2026-12-16"
summary := "Gesetze, Maßnahmen und Ereignisse in Deutschland, jeweils am Trend der Jahre davor gemessen: was sich danach änderte und was erwartet wurde."
tags := #["Reformen", "Deutschland"]
%%%

Haben die Reihen, die eine Reform bewegen sollte, den Verlauf der Jahre davor verlassen? Der Katalog enthält {value reformCount}[] Reformen und Ereignisse, alle in Deutschland, dem einzigen Land, das er bisher abdeckt. Jede hat eine eigene Seite, auf der jede Reihe, die sie bewegen sollte, am {model "trend-evaluation"}[Trend der Jahre davor] gemessen wird: an einer Linie, die an diese Jahre angepasst und mit dem Bereich fortgeschrieben ist, in den spätere Beobachtungen wahrscheinlich fielen, hätte sich nichts geändert.

Die Reformen sind eine Auswahl, nicht das Ergebnis einer Regel: die Maßnahmen, deren Wirkung auf den Arbeitsmarkt, die Einkommen, die Familien, die öffentlichen Finanzen und die Energie am meisten diskutiert wurde, und die Ereignisse, ohne die sich die Reihen nicht lesen lassen. Maßnahmen, die nicht im Katalog stehen, etwa die Sonderregeln zum Kurzarbeitergeld in der Finanzkrise oder das Gesetz von 2019 zur Qualität der Kindertagesbetreuung, fehlen, weil sie noch niemand erfasst hat, nicht wegen des Verlaufs ihrer Reihen.

Eine Reihe, die diesen Bereich verlässt, hat sich stärker bewegt, als ihre Vergangenheit erwarten lässt, sofern die Jahre unabhängig um den Trend streuen; bei Reihen, die sich in langen Wellen bewegen, ist der Bereich zu eng. Das zeigt, was geschah, nicht, was es verursachte: Andere Reformen und Ereignisse derselben Jahre bewegen dieselben Reihen, und jede Seite nennt die, die im Katalog stehen.

Für eine Reform, die sich in den Daten noch nicht zeigt, wurde der Trend festgelegt, bevor Daten nach der Reform veröffentlicht waren, und er wird nicht neu angepasst; jede Seite nennt das Datum, an dem er festgelegt wurde.

# Wann sie kamen
%%%
anchor := "when-they-came"
%%%

:::figure rail
Gesetze und Maßnahmen über der Linie, Ereignisse darunter. Jeder Eintrag führt zu seiner Seite.
:::

# Die Reformen
%%%
anchor := "the-reforms"
%%%

:::figure table
Jede Reform mit der Zahl ihrer Reihen, die nach ihr den Bereich des Trends verließen, unter denen mit einem Trend davor und Daten danach. Eine Reihe, in der der Anbieter oder der Katalog einen Bruch nach den Jahren kennzeichnet, an die der Trend angepasst ist, wird nur bis zum Bruch ausgewertet und bleibt außen vor, wenn der Bruch noch vor dem ersten Jahr nach der Reform liegt, da sich die Jahre davor nicht mit denen danach vergleichen lassen. Eine Reihe wird für jede Reform gezählt, in deren {value windowYears}[] Jahren die Abweichung liegt, ein Aufschwung oder eine Rezession also mehrfach. Selbst ganz ohne Veränderung liegt mindestens eine von {value windowYears}[] Beobachtungen mit einer Wahrscheinlichkeit von {value chanceOneOfWindow}[] außerhalb eines 95-%-Bereichs, wenn sie unabhängig streuen, und häufiger, wenn sich die Jahre gemeinsam bewegen. Die letzte Spalte nennt die anderen Reformen und Ereignisse des Katalogs im Zeitfenster jeder Reform.
:::

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Von den {value readTotal}[] Reihen dieser Reformen, die sich an einem Trend messen lassen, verließen {value offTotal}[] in den Jahren danach mindestens einmal ihren Bereich; sie gehören zu {value reformsOff}[] der {value reformsRead}[] Reformen, von denen mindestens eine Reihe ausgewertet wird. Hätte keine Reform etwas verändert und streuten die Jahre unabhängig um ihre Trends, hätten das etwa {value expectedOff}[] durch Zufall getan. Weitere {value notComparableTotal}[] bleiben außen vor, weil ihre Reihen nach den Jahren brechen, an die der Trend angepasst ist, aber vor dem ersten Jahr nach der Reform.

Diese Zahlen zählen keine Wirkungen. Eine Änderung in der Messung einer Reihe sieht aus wie eine: Die Armutsgefährdungsquote um Hartz IV im Jahr 2005 vergleicht das Europäische Haushaltspanel der Jahre davor mit EU-SILC danach, und der Abstand zwischen den beiden Erhebungen sähe aus wie eine Bewegung nach der Reform. Solche Auswertungen bleiben hier außen vor, aber nur, wo der Anbieter oder der Katalog den Bruch kennzeichnet. Ein späterer Bruch kostet die Jahre ab dem Bruch: {value shortenedTotal}[] der ausgewerteten Reihen werden nur bis zu einem Bruch nach der Reform ausgewertet, und die {value notComparableTotal}[], die außen vor bleiben, verlieren die ganze Auswertung, da ihr Bruch noch vor dem ersten Jahr nach der Reform liegt. Von den für die kommenden Reformen festgeschriebenen Trends waren {value refrozenCount}[] über einen Bruch hinweg festgelegt worden; sie wurden ab dem Bruch neu festgelegt, bevor Daten nach ihrer Reform veröffentlicht waren, und jede Seite sagt das. {value unfrozenAfterBreak}[] Jahresdaten können eine Reform nicht innerhalb ihres Jahres verorten: Ein Jahr zählt als nach einer Reform, sobald es nach ihrem Inkrafttreten endet, das Jahr der Flüchtlingszuwanderung vom September 2015 also als danach, obwohl der größte Teil davor lag. Die Zeitfenster überlappen sich: Die Finanzkrise von 2008 fällt in das Zeitfenster von {value crisisWindows}[] der Reformen, und eine Abweichung in diesen Jahren wird für jede von ihnen gezählt. Der Bereich setzt voraus, dass die Jahre unabhängig um den Trend streuen, aber die meisten dieser Reihen bewegen sich in langen Wellen, sodass der Bereich zu eng ist und Abweichungen zu oft gefunden werden. Von den {value frozenCount}[] für die kommenden Reformen festgeschriebenen Trends beruhen {value frozenThin}[] auf weniger als {value thinLimit}[] Beobachtungen, die wenigsten auf {value frozenFewest}[], alle aus der Verdienststrukturerhebung, die nur alle paar Jahre stattfindet. Die Trends des Mindestlohns von 2026 reichen über seine Einführung 2015 zurück, und die Erhöhung auf 12 € im Oktober 2022 und die weiteren Erhöhungen 2024 und 2025 fallen zwischen ihre letzte Welle und die nächste, sodass die nächste Welle alle Erhöhungen seit 2022 auf einmal zeigen wird. Und der Katalog ist eine Auswahl: Die Reformen, die er enthält, sind die, über die diskutiert wurde, keine Stichprobe aller.

Keine Auswertung auf diesen Seiten ist eine Schätzung dessen, was eine Reform bewirkte. Jede sagt, wie weit sich eine Reihe von ihrer eigenen Vergangenheit entfernte, und nennt die Reformen und Ereignisse des Katalogs, die sie ebenfalls bewegt haben könnten. Näher an eine Wirkung käme ein Vergleich mit Ländern, die die Reform nicht erreichte, ein Differenz-von-Differenzen-Vergleich (Difference-in-Differences) mit einer Kontrollgruppe, sobald der Katalog deren Reformen und Reihen enthält.
:::::::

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
