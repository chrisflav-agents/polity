import Polity.Models.Stats
import Polity.Models.Transform
import Polity.Data.Reform
import Polity.I18n

/-!
# Evaluating a reform against one indicator

The method is an interrupted time series: fit a trend to the observations in the `window` years
before the reform took effect, extrapolate it over the `window` years after, and compare. The gap
between what happened and the extrapolated trend, and whether an observation lies outside the
trend's 95% prediction interval, describe how far the series departed from its earlier course.

The trend is one of three models (`TrendModel`). Amounts and prices grow by a percentage, so a
straight line through them falls behind and makes any later year look like a gain: they get
constant growth, a line through the logarithm. Shares move by points and get a straight line, cut
off at 0 and 100 where they are parts of a whole. Rates of change and balances swing with the
business cycle around a level, and a line through a boom or a bust is an accident of the window:
they are compared with the mean before the reform. Any model can be asked for instead, to see
whether a finding depends on the choice.

A reform announced well before it took effect is fitted to the years before the announcement:
people adjust as soon as they know, and a trend through the months between would absorb part of
the effect. For a reform still to come, or just come, the trend is frozen (`Baseline`) and every
later evaluation extends the frozen trend rather than refitting it, so that neither revised data
nor a choice made after seeing the outcome can move the comparison.

An observation counts as before the reform only if its period ends by the time the reform became
known, and as after it once its period ends after the reform took effect: a year in which a reform
took effect in September is not part of the trend it is read against.

A trend is not fitted across a break the provider flags (`b`) or the catalogue records, nor
read against observations after one. If the series breaks among the years before, the trend is
fitted to the years from the break on. If it breaks after the reform, only the years after the
reform up to the break are read; if it breaks before any of them, the years before are not
comparable with those after, and the evaluation gives no gap. A frozen trend that was fitted
across a break is not read at all (`Baseline.breaksWithin`).

This is descriptive, not causal. A departure can have any cause in the window — a recession,
another reform — and an absent one does not prove the reform did nothing. The evaluation lists the
other catalogued reforms in the window that were expected to move the same indicator, and the
recessions and the pandemic, which move every series, as the first candidates for an alternative
explanation; comparing with other countries (a difference-in-differences against a control group)
is the natural next step once the store holds them.
-/

namespace Polity

open Lean

/-- Summary of the observations on one side of the reform. -/
structure WindowStats where
  first : Period
  last : Period
  n : Nat
  mean : Float
  startValue : Float
  endValue : Float
  deriving Repr, Inhabited, ToJson, FromJson

/-- A trend fitted with one of the models. -/
structure TrendFit where
  model : TrendModel
  /-- The least-squares fit, of the logarithm of the values for `exponential`: its `r2` is on
  that scale. -/
  fit : Stats.LinearFit
  /-- Change per year: in the unit for `linear`, in percent for `exponential`, 0 for `level`. -/
  perYear : Float
  deriving Repr, Inhabited, ToJson, FromJson

namespace TrendFit

/-- The observations a model needs to be fitted at all. -/
def minPoints : TrendModel → Nat
  | .level => 2
  | .linear | .exponential => 3

def fit? (model : TrendModel) (pts : Array (Float × Float)) : Option TrendFit := do
  match model with
  | .linear =>
    let f ← Stats.ols? pts
    return { model, fit := f, perYear := f.slope }
  | .exponential =>
    guard (pts.all (·.2 > 0))
    let f ← Stats.ols? (pts.map fun (t, y) => (t, Float.log y))
    return { model, fit := f, perYear := (Float.exp f.slope - 1) * 100 }
  | .level =>
    let f ← Stats.constant? pts
    return { model, fit := f, perYear := 0 }

/-- The trend at `t`, in the unit of the values. -/
def predict (f : TrendFit) (t : Float) : Float :=
  match f.model with
  | .exponential => Float.exp (f.fit.predict t)
  | .linear | .level => f.fit.predict t

/-- The 95% prediction interval at `t`, in the unit of the values. -/
def interval (f : TrendFit) (t : Float) : Float × Float :=
  let p := f.fit.predict t
  let h := f.fit.predictionHalfWidth t
  match f.model with
  | .exponential => (Float.exp (p - h), Float.exp (p + h))
  | .linear | .level => (p - h, p + h)

end TrendFit

/-- A trend fitted before a reform could be observed and kept fixed from then on. -/
structure Baseline where
  reform : String
  /-- The indicator, or the id of one of the reform's comparisons. -/
  indicator : String
  transforms : String
  unit : String
  /-- When the trend was frozen (ISO 8601 date). -/
  frozenAt : String
  /-- The last period of the data the trend was fitted to. -/
  dataUntil : Period
  /-- The trend was fitted to the observations before this, in fractional years. -/
  fittedBefore : Float
  trend : TrendFit
  /-- If an earlier trend was replaced because it was fitted across a break: when that one was
  frozen. -/
  firstFrozenAt : Option String := none
  /-- The breaks the replaced trend was fitted across. -/
  refrozenAcross : Option (Array Period) := none
  deriving Repr, Inhabited, ToJson, FromJson

/-- From when on a reform can have had an effect: its announcement, if one is recorded and comes
before the date it took effect, otherwise that date. -/
def Reform.knownFrom? (r : Reform) : Option Float := do
  let eff ← fractionalYearOfDate? r.date
  match r.announced.bind fractionalYearOfDate? with
  | some a => if a < eff then some a else some eff
  | none => some eff

/-- The model that suits a series of `indicator` after transforms: the indicator's own choice
while the transforms keep the kind of quantity, otherwise the one for the new kind. -/
def suggestedTrend (indicator : Indicator) (series : Transformed) : TrendModel :=
  if series.measure == indicator.measure then indicator.trend.getD series.measure.defaultTrend
  else series.measure.defaultTrend

structure EvalPoint where
  period : Period
  /-- The period's midpoint in fractional years. -/
  t : Float
  actual : Float
  /-- The pre-reform trend at this period; after the reform, its extrapolation. -/
  trend : Option Float := none
  /-- Lower end of the 95% prediction interval of the trend, after the reform. -/
  lower : Option Float := none
  upper : Option Float := none
  /-- `actual - trend`, after the reform. -/
  gap : Option Float := none
  /-- Whether the period ends after the reform took effect. -/
  post : Bool
  deriving Repr, Inhabited, ToJson, FromJson

/-- The trend and its 95% range at a year still without an observation. -/
structure ProjectionPoint where
  /-- Mid-year, in fractional years. -/
  t : Float
  trend : Float
  lower : Float
  upper : Float
  deriving Repr, Inhabited, ToJson, FromJson

structure Evaluation where
  reform : String
  indicator : String
  /-- Unit of `points`, after the transforms. -/
  unit : String
  /-- The transform chain the series went through, as in the query (`real,index:2015`). -/
  transforms : String
  /-- When the reform took effect, in fractional years. -/
  effectiveAt : Float
  /-- The trend is fitted to the observations before this: the announcement or `effectiveAt`. -/
  fittedBefore : Float
  /-- When the trend was frozen, if it was (`Baseline`). -/
  frozenAt : Option String := none
  /-- The last period of the data a frozen trend was fitted to. -/
  dataUntil : Option Period := none
  /-- Years considered on each side. -/
  window : Nat
  /-- The trend model used. -/
  model : TrendModel
  /-- The model that suits the series (`suggestedTrend`), used unless another is asked for. -/
  suggested : TrendModel
  pre : Option WindowStats := none
  post : Option WindowStats := none
  /-- The trend of the years before, which is extended past the reform. -/
  preTrend : Option TrendFit := none
  /-- The same model fitted to the years after, to compare the rates. -/
  postTrend : Option TrendFit := none
  points : Array EvalPoint
  /-- The trend carried on, year by year, from after the last observation to the end of the
  window: what later observations will be read against. -/
  projection : Array ProjectionPoint := #[]
  /-- Mean of the post-reform gaps. -/
  meanGap : Option Float := none
  /-- Mean gap relative to the mean extrapolated trend, in percent. -/
  meanGapPct : Option Float := none
  /-- Post-reform observations outside the 95% prediction interval. -/
  outsideBand : Nat
  postCount : Nat
  /-- Ids of other catalogued reforms in the window expected to move the same indicator, and of
  the events in it that move every series (`Reform.economyWide`). -/
  overlapping : Array String
  /-- Whether the observations after the trend can be compared with it: not if a break is
  flagged before the first of them, nor if a frozen trend was fitted across one. Without that,
  there is no gap and no count outside the range. -/
  comparable : Bool := true
  /-- The periods with a flagged break after the years the trend is fitted to. -/
  breaks : Array Period := #[]
  /-- If a break cuts the years after the reform short: the last period read, before it. -/
  readUntil : Option Period := none
  /-- The breaks among the years a frozen trend was fitted to. -/
  fittedAcross : Array Period := #[]
  notes : Array String
  deriving Repr, Inhabited, ToJson, FromJson

private def windowStats? (obs : Array Observation) : Option WindowStats := do
  let first ← obs[0]?
  let last ← obs.back?
  let mean ← Stats.mean? (obs.map (·.value))
  return { first := first.period, last := last.period, n := obs.size, mean,
           startValue := first.value, endValue := last.value }

/-- Other reforms of the same country within `window` years of `reform` that name one of
`indicators`, and the events in those years that move every series (`Reform.economyWide`). -/
def overlappingReforms (reform : Reform) (indicators : Array String) (window : Nat)
    (all : Array Reform) : Array String := Id.run do
  let some t := fractionalYearOfDate? reform.date | return #[]
  return all.filterMap fun r =>
    if r.id != reform.id && r.country == reform.country &&
        (r.economyWide || indicators.any r.indicators.contains) then
      match fractionalYearOfDate? r.date with
      | some t' => if (t' - t).abs ≤ window.toFloat then some r.id else none
      | none => none
    else none

/-- The trend model actually used for `obs`: constant growth cannot describe values of zero or
below, which get a straight line instead. -/
def usableModel (model : TrendModel) (obs : Array Observation) : TrendModel :=
  if model == .exponential && obs.any (·.value ≤ 0) then .linear else model

/-- Whether the provider flags a break in the series at this observation. -/
def Observation.isBreak (o : Observation) : Bool := o.flag.any (·.contains 'b')

/-- The observations from the last flagged break among them on: a trend is not fitted across a
change in how the series is measured. -/
def sinceLastBreak (obs : Array Observation) : Array Observation :=
  match (obs.zipIdx.filter (·.1.isBreak)).back? with
  | some (_, i) => obs.extract i obs.size
  | none => obs

/-- The observations a trend for `reform` is fitted to: those in the `window` years before it
became known whose period has ended by then, from the last break among them on. -/
def fitObservations (reform : Reform) (window : Nat) (obs : Array Observation) :
    Array Observation :=
  match reform.knownFrom? with
  | some k => sinceLastBreak <| obs.filter fun o =>
    k - window.toFloat ≤ o.period.midpoint ∧ o.period.endpoint ≤ k
  | none => #[]

/-- The breaks among the observations a frozen trend was fitted to, after the first of them:
its `n` observations ending with `dataUntil`. A trend fitted from a break on does not span it. -/
def Baseline.breaksWithin (b : Baseline) (obs : Array Observation) : Array Period :=
  let upTo := obs.filter (·.period.endpoint ≤ b.dataUntil.endpoint)
  let fitted := upTo.extract (upTo.size - b.trend.fit.n) upTo.size
  (fitted.extract 1 fitted.size).filter (·.isBreak) |>.map (·.period)

/-- Freeze the trend of `series` for `reform` as of `today`, if one can be fitted. A survey every
few years may have too few observations in `window`, which then widens by up to eight years. -/
def freeze (reform : Reform) (indicator transforms today : String) (window : Nat)
    (series : Transformed) (model : TrendModel) : Option Baseline := do
  let known ← reform.knownFrom?
  let enough (w : Nat) := (fitObservations reform w series.observations).size ≥
    TrendFit.minPoints model
  let w := [window, window + 4, window + 8].find? enough |>.getD window
  let obs := fitObservations reform w series.observations
  let last ← obs.back?
  let pts := obs.map fun o => (o.period.midpoint, o.value)
  let trend ← TrendFit.fit? (usableModel model obs) pts
  return { reform := reform.id, indicator, transforms, unit := series.unit, frozenAt := today,
           dataUntil := last.period, fittedBefore := known, trend }

/-- Periods in German with their preposition: `im Jahr 2005`, `in den Jahren 2005 und 2011`,
`im Zeitraum 2005-Q1`, each written by `text` (by default as it is). -/
def periodsAtDe (ps : Array Period) (text : Period → String := toString) : String :=
  let annual := ps.all fun p => p matches .annual _
  let items := wordListIn .de (ps.map text)
  if ps.size == 1 then (if annual then "im Jahr " else "im Zeitraum ") ++ items
  else (if annual then "in den Jahren " else "in den Zeiträumen ") ++ items

/-- Evaluate `reform` against a series of one indicator after the transforms `transforms`, with
the trend model `model`, or `suggested` if none is asked for. A frozen `baseline` replaces the
fit, and its model the choice. Other reforms overlap if they name one of `related`, by default
the indicator itself (a comparison names its two groups). The notes are written in `locale`. -/
def evaluate (reform : Reform) (indicator transforms : String) (window : Nat)
    (series : Transformed) (suggested : TrendModel) (model : Option TrendModel)
    (all : Array Reform) (baseline : Option Baseline := none) (related : Array String := #[])
    (locale : Locale := .en) :
    Except String Evaluation := do
  let some eff := fractionalYearOfDate? reform.date
    | throw s!"reform {reform.id} has no valid date: {reform.date}"
  let noun := if reform.kind == .event then "event" else "reform"
  -- The German noun with its article, after "vor" and "nach" (dative) and as a subject.
  let nounDat := if reform.kind == .event then "dem Ereignis" else "der Reform"
  let nounGen := if reform.kind == .event then "des Ereignisses" else "der Reform"
  let nounNom := if reform.kind == .event then "das Ereignis" else "die Reform"
  let say (en de : String) : String := (tr en de).get locale
  let date (d : String) : String := dateIn locale d
  let known := match baseline with
    | some b => b.fittedBefore
    | none => reform.knownFrom?.getD eff
  let w := window.toFloat
  let clamp (v : Float) : Float := if series.bounded then max 0 (min 100 v) else v
  let inRange := series.observations.filter fun o =>
    let t := o.period.midpoint
    known - w ≤ t ∧ t ≤ eff + w
  -- Before: the period has ended when the reform became known; after: it ends after it took effect.
  let before (p : Period) : Bool := p.endpoint ≤ known
  let after (p : Period) : Bool := p.endpoint > eff
  let allPre := inRange.filter (before ·.period)
  let preObs := if baseline.isSome then allPre else sinceLastBreak allPre
  -- The trend ends with the last period fitted; the years after it are read up to a break.
  let fittedTo := match baseline with
    | some b => b.dataUntil.endpoint
    | none => known
  let breaks := inRange.filter fun o => o.isBreak && o.period.endpoint > fittedTo
  let readable (p : Period) : Bool := match breaks[0]? with
    | some b => p.endpoint < b.period.endpoint
    | none => true
  let allPost := inRange.filter (after ·.period)
  let postObs := allPost.filter (readable ·.period)
  let fittedAcross := match baseline with
    | some b => b.breaksWithin series.observations
    | none => #[]
  let comparable := fittedAcross.isEmpty && (breaks.isEmpty || !postObs.isEmpty)
  let readUntil := if breaks.isEmpty || !comparable then none else postObs.back?.map (·.period)
  let mut notes := #[]
  let asked := model.getD suggested
  let model := match baseline with
    | some b => b.trend.model
    | none => usableModel asked inRange
  if baseline.isNone && model != asked then
    notes := notes.push <| say "The series has values at or below zero, which steady growth \
      cannot describe, so the trend is a straight line."
      "Die Reihe hat Werte von null oder darunter, die stetiges Wachstum nicht beschreiben kann; \
      der Trend ist daher eine Gerade."
  if let some b := baseline then
    notes := notes.push <| say s!"The trend was fixed on {b.frozenAt}, from the data up to \
      {b.dataUntil}, and is carried forward unchanged: later data and revisions do not move it."
      s!"Der Trend wurde am {date b.frozenAt} aus den Daten bis {b.dataUntil} festgelegt und \
      wird unverändert fortgeschrieben: Spätere Daten und Revisionen verschieben ihn nicht."
  else if known < eff then
    notes := notes.push <| say s!"The trend uses only the years before the {noun} was announced, \
      since people could adjust from then on."
      s!"Der Trend beruht nur auf den Jahren vor der Ankündigung {nounGen}, da man sich von \
      da an darauf einstellen konnte."
  let pairs (os : Array Observation) := os.map fun o => (o.period.midpoint, o.value)
  let preTrend := match baseline with
    | some b => some b.trend
    | none => TrendFit.fit? model (pairs preObs)
  let postTrend := TrendFit.fit? model (pairs postObs)
  let points := inRange.map fun o =>
    let t := o.period.midpoint
    let post := after o.period
    match preTrend with
    | none => { period := o.period, t, actual := o.value, post }
    | some fit =>
      let trend := clamp (fit.predict t)
      if !before o.period then
        let (lo, hi) := fit.interval t
        { period := o.period, t, actual := o.value, post, trend := some trend,
          lower := some (clamp lo), upper := some (clamp hi),
          gap := if post && comparable && readable o.period then some (o.value - trend)
            else none }
      else { period := o.period, t, actual := o.value, post, trend := some trend }
  let lastT := (series.observations.back?.map (·.period.midpoint)).getD known
  let projection := match preTrend with
    | none => #[]
    | some fit =>
      let first := (lastT + 0.5).floor.toUInt64.toNat
      let last := (eff + w).floor.toUInt64.toNat
      ((List.range (last + 1 - first)).map (· + first)).toArray.map fun y =>
        let t := y.toFloat + 0.5
        let (lo, hi) := fit.interval t
        { t, trend := clamp (fit.predict t), lower := clamp lo, upper := clamp hi }
  let postPoints := points.filter fun p => p.post && (!comparable || readable p.period)
  let gaps := postPoints.filterMap (·.gap)
  let meanGap := Stats.mean? gaps
  let meanTrend := Stats.mean? (postPoints.filterMap (·.trend))
  let meanGapPct := match meanGap, meanTrend with
    | some g, some m => if m != 0 then some (g / m.abs * 100) else none
    | _, _ => none
  let outsideBand := if !comparable then 0 else postPoints.filter (fun p =>
    match p.lower, p.upper with
    | some l, some u => p.actual < l ∨ p.actual > u
    | _, _ => false) |>.size
  let observations (n : Nat) := if n == 1 then "1 observation" else s!"{n} observations"
  let observationsDe (n : Nat) := if n == 1 then "1 Beobachtung" else s!"{n} Beobachtungen"
  let verbDe (n : Nat) := if n == 1 then "wird" else "werden"
  if baseline.isSome then pure ()
  else if preObs.size < TrendFit.minPoints model then
    notes := notes.push <| say s!"Only {observations preObs.size} before the {noun}: too few for \
      a trend."
      s!"Nur {observationsDe preObs.size} vor {nounDat}: zu wenige für einen Trend."
  else if preObs.size < 5 then
    notes := notes.push <| say
      s!"Only {preObs.size} observations before the {noun}: the trend is uncertain."
      s!"Nur {preObs.size} Beobachtungen vor {nounDat}: Der Trend ist unsicher."
  if allPost.isEmpty then
    notes := notes.push <| say s!"No observations after the {noun} yet."
      s!"Noch keine Beobachtungen nach {nounDat}."
  if preObs.size < allPre.size then
    if let some first := preObs[0]? then
      notes := notes.push <| say s!"A break is marked in the series in {first.period}: the trend \
        is fitted only to the years from then on."
        s!"In der Reihe ist {periodsAtDe #[first.period]} ein Bruch gekennzeichnet: Der Trend \
        wird nur an die Jahre von da an angepasst."
  let periods (ps : Array Period) := match (ps.toList.map toString).reverse with
    | [] => ""
    | [p] => p
    | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last
  let markedDe (ps : Array Period) : String :=
    s!"In der Reihe {if ps.size == 1 then "ist ein Bruch" else "sind Brüche"} {periodsAtDe ps} \
      gekennzeichnet"
  let acrossDe (ps : Array Period) : String :=
    s!"über {if ps.size == 1 then "einen Bruch" else "Brüche"} der Reihe {periodsAtDe ps} hinweg"
  if let some b := baseline then
    if let (some first, some across) := (b.firstFrozenAt, b.refrozenAcross) then
      notes := notes.push <| say s!"A trend fixed on {first} was fitted across a break in the \
        series in {periods across}; it was fixed again on {b.frozenAt}, from the break on, before \
        any data after the {noun} were published."
        s!"Ein am {date first} festgelegter Trend war {acrossDe across} angepasst worden; er \
        wurde am {date b.frozenAt} ab dem Bruch neu festgelegt, bevor Daten nach {nounDat} \
        veröffentlicht waren."
  if !fittedAcross.isEmpty then
    notes := notes.push <| say s!"The frozen trend was fitted across a break in the series in \
      {periods fittedAcross}: it cannot be compared with later years, so no gap is given."
      s!"Der festgeschriebene Trend wurde {acrossDe fittedAcross} angepasst: Er lässt sich nicht \
      mit späteren Jahren vergleichen, daher wird keine Abweichung angegeben."
  else if !comparable then
    notes := notes.push <| say s!"A break is marked in the series in \
      {periods (breaks.map (·.period))}, before any year after the {noun}: the years before are \
      not comparable with those after, so no gap is given."
      s!"{markedDe (breaks.map (·.period))}, noch vor dem ersten Jahr nach {nounDat}: Die Jahre \
      davor sind mit denen danach nicht vergleichbar, daher wird keine Abweichung angegeben."
  else if let (some last, some _) := (readUntil, preTrend) then
    notes := notes.push <| say s!"A break is marked in the series in \
      {periods (breaks.map (·.period))}: only the {observations postObs.size} after the \
      {noun}, up to {last}, are read."
      s!"{markedDe (breaks.map (·.period))}: Ausgewertet {verbDe postObs.size} nur \
      {if postObs.size == 1 then "" else "die "}{observationsDe postObs.size} nach {nounDat} bis {last}."
  if let some f := preTrend then
    let fitted := if baseline.isSome then f.fit.n else preObs.size
    if f.model != .level && f.fit.r2 < 0.5 && (fitted ≥ 5 || baseline.isSome) then
      notes := notes.push <| say
        s!"The series did not follow the trend before the {noun} (R² below 0.5), so carrying \
        it forward says little. A flat line at the average may fit better."
        s!"Die Reihe folgte vor {nounDat} nicht dem Trend (R² unter 0,5); seine Fortschreibung \
        sagt daher wenig. Eine waagerechte Linie auf Höhe des Durchschnitts passt womöglich \
        besser."
  return { reform := reform.id, indicator, unit := series.unit, transforms, effectiveAt := eff,
           fittedBefore := known, frozenAt := baseline.map (·.frozenAt),
           dataUntil := baseline.map (·.dataUntil), window, model, suggested,
           pre := windowStats? preObs, post := windowStats? postObs, preTrend, postTrend, points,
           projection,
           meanGap, meanGapPct, outsideBand, postCount := postPoints.size,
           overlapping := overlappingReforms reform (if related.isEmpty then #[indicator] else related)
             window all,
           comparable, breaks := breaks.map (·.period), readUntil, fittedAcross, notes }

end Polity
