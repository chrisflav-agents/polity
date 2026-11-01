import Lean.Data.Json

/-!
# Descriptive statistics and least squares

What the evaluations need: means, an ordinary least-squares line with its fit statistics, and the
95% prediction interval of that line, which is what decides whether an observation after a reform
lies outside what the earlier trend would have produced. A constant is the line with its slope
fixed at zero.
-/

namespace Polity.Stats

open Lean

def sum (xs : Array Float) : Float := xs.foldl (· + ·) 0

def mean? (xs : Array Float) : Option Float :=
  if xs.isEmpty then none else some (sum xs / xs.size.toFloat)

/-- The 97.5% quantile of Student's t distribution with `df` degrees of freedom, the factor of a
two-sided 95% interval. Tabulated up to 30, then the normal value. -/
def tQuantile975 (df : Nat) : Float :=
  let table : Array Float := #[12.706, 4.303, 3.182, 2.776, 2.571, 2.447, 2.365, 2.306, 2.262,
    2.228, 2.201, 2.179, 2.160, 2.145, 2.131, 2.120, 2.110, 2.101, 2.093, 2.086, 2.080, 2.074,
    2.069, 2.064, 2.060, 2.056, 2.052, 2.048, 2.045, 2.042]
  if df == 0 then 0 else table.getD (df - 1) 1.960

/-- A fitted line `y = intercept + slope * t`, or a constant `y = intercept`. -/
structure LinearFit where
  slope : Float
  intercept : Float
  /-- Coefficient of determination. -/
  r2 : Float
  /-- Standard deviation of the residuals, with `n - params` degrees of freedom. -/
  residualSd : Float
  n : Nat
  /-- Mean of the regressor. -/
  meanT : Float
  /-- Sum of squared deviations of the regressor. -/
  sxx : Float
  /-- Parameters estimated: 2 for a line, 1 for a constant. -/
  params : Nat := 2
  deriving Repr, Inhabited, ToJson, FromJson

namespace LinearFit

def predict (f : LinearFit) (t : Float) : Float := f.intercept + f.slope * t

/-- Half the width of the 95% prediction interval for a new observation at `t`. -/
def predictionHalfWidth (f : LinearFit) (t : Float) : Float :=
  if f.n ≤ f.params then 0 else
    let d := t - f.meanT
    let slopeTerm := if f.params ≥ 2 && f.sxx > 0 then d * d / f.sxx else 0
    tQuantile975 (f.n - f.params) * f.residualSd * Float.sqrt (1 + 1 / f.n.toFloat + slopeTerm)

end LinearFit

/-- Ordinary least squares on `(t, y)` pairs. Needs three points with distinct `t`. -/
def ols? (pts : Array (Float × Float)) : Option LinearFit := do
  guard (pts.size ≥ 3)
  let n := pts.size.toFloat
  let mt ← mean? (pts.map (·.1))
  let my ← mean? (pts.map (·.2))
  let sxx := sum (pts.map fun (t, _) => (t - mt) * (t - mt))
  guard (sxx > 0)
  let sxy := sum (pts.map fun (t, y) => (t - mt) * (y - my))
  let syy := sum (pts.map fun (_, y) => (y - my) * (y - my))
  let slope := sxy / sxx
  let intercept := my - slope * mt
  let sse := sum (pts.map fun (t, y) => let r := y - (intercept + slope * t); r * r)
  let r2 := if syy > 0 then 1 - sse / syy else 1
  return { slope, intercept, r2, residualSd := Float.sqrt (sse / (n - 2)), n := pts.size,
           meanT := mt, sxx }

/-- The mean of `(t, y)` pairs as a constant fit. Needs two points. Its `r2` is 0: a constant
explains none of the variation around itself. -/
def constant? (pts : Array (Float × Float)) : Option LinearFit := do
  guard (pts.size ≥ 2)
  let mt ← mean? (pts.map (·.1))
  let my ← mean? (pts.map (·.2))
  let sse := sum (pts.map fun (_, y) => (y - my) * (y - my))
  return { slope := 0, intercept := my, r2 := 0,
           residualSd := Float.sqrt (sse / (pts.size.toFloat - 1)), n := pts.size, meanT := mt,
           sxx := sum (pts.map fun (t, _) => (t - mt) * (t - mt)), params := 1 }

end Polity.Stats
