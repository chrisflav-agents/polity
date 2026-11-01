import Polity.Analysis.Stats
import Polity.Analysis.Transform
import Polity.Model.Reform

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

This is descriptive, not causal. A departure can have any cause in the window — a recession,
another reform — and an absent one does not prove the reform did nothing. The evaluation lists the
other catalogued reforms in the window that were expected to move the same indicator, as the
first candidates for an alternative explanation; comparing with other countries (a
difference-in-differences against a control group) is the natural next step once the store holds
them.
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
  /-- Whether the period lies after the reform took effect. -/
  post : Bool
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
  /-- Mean of the post-reform gaps. -/
  meanGap : Option Float := none
  /-- Mean gap relative to the mean extrapolated trend, in percent. -/
  meanGapPct : Option Float := none
  /-- Post-reform observations outside the 95% prediction interval. -/
  outsideBand : Nat
  postCount : Nat
  /-- Ids of other catalogued reforms in the window expected to move the same indicator. -/
  overlapping : Array String
  notes : Array String
  deriving Repr, Inhabited, ToJson, FromJson

private def windowStats? (obs : Array Observation) : Option WindowStats := do
  let first ← obs[0]?
  let last ← obs.back?
  let mean ← Stats.mean? (obs.map (·.value))
  return { first := first.period, last := last.period, n := obs.size, mean,
           startValue := first.value, endValue := last.value }

/-- Other reforms of the same country within `window` years of `reform` that name `indicator`. -/
def overlappingReforms (reform : Reform) (indicator : String) (window : Nat)
    (all : Array Reform) : Array String := Id.run do
  let some t := fractionalYearOfDate? reform.date | return #[]
  return all.filterMap fun r =>
    if r.id != reform.id && r.country == reform.country && r.indicators.contains indicator then
      match fractionalYearOfDate? r.date with
      | some t' => if (t' - t).abs ≤ window.toFloat then some r.id else none
      | none => none
    else none

/-- Evaluate `reform` against a series of one indicator after the transforms `transforms`, with
the trend model `model`, or `suggested` if none is asked for. -/
def evaluate (reform : Reform) (indicator transforms : String) (window : Nat)
    (series : Transformed) (suggested : TrendModel) (model : Option TrendModel)
    (all : Array Reform) : Except String Evaluation := do
  let some eff := fractionalYearOfDate? reform.date
    | throw s!"reform {reform.id} has no valid date: {reform.date}"
  let w := window.toFloat
  let clamp (v : Float) : Float := if series.bounded then max 0 (min 100 v) else v
  let inRange := series.observations.filter fun o =>
    let t := o.period.midpoint
    eff - w ≤ t ∧ t ≤ eff + w
  let preObs := inRange.filter (·.period.midpoint < eff)
  let postObs := inRange.filter (·.period.midpoint ≥ eff)
  let mut notes := #[]
  let mut model := model.getD suggested
  if model == .exponential && inRange.any (·.value ≤ 0) then
    notes := notes.push "The series has values of zero or below, which constant growth cannot \
      describe: the trend is a straight line."
    model := .linear
  let pairs (os : Array Observation) := os.map fun o => (o.period.midpoint, o.value)
  let preTrend := TrendFit.fit? model (pairs preObs)
  let postTrend := TrendFit.fit? model (pairs postObs)
  let points := inRange.map fun o =>
    let t := o.period.midpoint
    let post := t ≥ eff
    match preTrend with
    | none => { period := o.period, t, actual := o.value, post }
    | some fit =>
      let trend := clamp (fit.predict t)
      if post then
        let (lo, hi) := fit.interval t
        { period := o.period, t, actual := o.value, post, trend := some trend,
          lower := some (clamp lo), upper := some (clamp hi), gap := some (o.value - trend) }
      else { period := o.period, t, actual := o.value, post, trend := some trend }
  let postPoints := points.filter (·.post)
  let gaps := postPoints.filterMap (·.gap)
  let meanGap := Stats.mean? gaps
  let meanTrend := Stats.mean? (postPoints.filterMap (·.trend))
  let meanGapPct := match meanGap, meanTrend with
    | some g, some m => if m != 0 then some (g / m.abs * 100) else none
    | _, _ => none
  let outsideBand := postPoints.filter (fun p =>
    match p.lower, p.upper with
    | some l, some u => p.actual < l ∨ p.actual > u
    | _, _ => false) |>.size
  if preObs.size < TrendFit.minPoints model then
    notes := notes.push s!"Only {preObs.size} observations before the reform: no trend is fitted."
  else if preObs.size < 5 then
    notes := notes.push
      s!"Only {preObs.size} observations before the reform: the trend is uncertain."
  if postObs.isEmpty then
    notes := notes.push "No observations after the reform yet."
  let breaks := inRange.filter fun o => o.flag.any (·.contains 'b')
  unless breaks.isEmpty do
    let ps := ", ".intercalate (breaks.toList.map (toString ·.period))
    notes := notes.push s!"The provider marks a break in the series in {ps}: a change of method \
      or definition there can look like an effect."
  if let some f := preTrend then
    if f.model != .level && f.fit.r2 < 0.5 && preObs.size ≥ 5 then
      notes := notes.push
        "The series did not follow the trend before the reform (R² below 0.5): the extrapolation \
        says little. A constant level may describe it better."
  return { reform := reform.id, indicator, unit := series.unit, transforms, effectiveAt := eff,
           window, model, suggested, pre := windowStats? preObs, post := windowStats? postObs,
           preTrend, postTrend, points, meanGap, meanGapPct, outsideBand, postCount := postPoints.size,
           overlapping := overlappingReforms reform indicator window all, notes }

end Polity
