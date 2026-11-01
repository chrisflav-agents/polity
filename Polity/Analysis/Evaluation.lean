import Polity.Analysis.Stats
import Polity.Model.Reform
import Polity.Model.Series

/-!
# Evaluating a reform against one indicator

The method is an interrupted time series: fit a line to the observations in the `window` years
before the reform took effect, extrapolate it over the `window` years after, and compare. The gap
between what happened and the extrapolated trend, and whether an observation lies outside the
trend's 95% prediction interval, describe how far the series departed from its earlier course.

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
  /-- Slope of the window's own least-squares line, per year. -/
  trendPerYear : Option Float := none
  deriving Repr, Inhabited, ToJson, FromJson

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
  pre : Option WindowStats := none
  post : Option WindowStats := none
  preTrend : Option Stats.LinearFit := none
  postTrend : Option Stats.LinearFit := none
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
  let fit := Stats.ols? (obs.map fun o => (o.period.midpoint, o.value))
  return { first := first.period, last := last.period, n := obs.size, mean,
           startValue := first.value, endValue := last.value,
           trendPerYear := fit.map (·.slope) }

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

/-- Evaluate `reform` against the observations of one indicator (already transformed). -/
def evaluate (reform : Reform) (indicator unit transforms : String) (window : Nat)
    (obs : Array Observation) (all : Array Reform) : Except String Evaluation := do
  let some eff := fractionalYearOfDate? reform.date
    | throw s!"reform {reform.id} has no valid date: {reform.date}"
  let w := window.toFloat
  let inRange := obs.filter fun o =>
    let t := o.period.midpoint
    eff - w ≤ t ∧ t ≤ eff + w
  let preObs := inRange.filter (·.period.midpoint < eff)
  let postObs := inRange.filter (·.period.midpoint ≥ eff)
  let preTrend := Stats.ols? (preObs.map fun o => (o.period.midpoint, o.value))
  let postTrend := Stats.ols? (postObs.map fun o => (o.period.midpoint, o.value))
  let points := inRange.map fun o =>
    let t := o.period.midpoint
    let post := t ≥ eff
    match preTrend with
    | none => { period := o.period, t, actual := o.value, post }
    | some fit =>
      let trend := fit.predict t
      if post then
        let h := fit.predictionHalfWidth t
        { period := o.period, t, actual := o.value, post, trend := some trend,
          lower := some (trend - h), upper := some (trend + h), gap := some (o.value - trend) }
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
  let mut notes := #[]
  if preObs.size < 3 then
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
  if let some fit := preTrend then
    if fit.r2 < 0.5 && preObs.size ≥ 5 then
      notes := notes.push
        "The series did not follow a line before the reform (R² below 0.5): the extrapolation \
        says little."
  return { reform := reform.id, indicator, unit, transforms, effectiveAt := eff, window,
           pre := windowStats? preObs, post := windowStats? postObs, preTrend, postTrend, points,
           meanGap, meanGapPct, outsideBand, postCount := postPoints.size,
           overlapping := overlappingReforms reform indicator window all, notes }

end Polity
