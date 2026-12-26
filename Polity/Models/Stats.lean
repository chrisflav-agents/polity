import Lean.Data.Json

/-!
# Descriptive statistics and least squares

Means, Student's t distribution, and ordinary least squares with standard errors, confidence
intervals and p-values for its coefficients, and the 95% prediction interval of the line, which
decides whether an observation after a reform lies outside what the earlier trend would have
produced. A constant is the line with its slope fixed at zero.
-/

namespace Polity.Stats

open Lean

def sum (xs : Array Float) : Float := xs.foldl (· + ·) 0

def mean? (xs : Array Float) : Option Float :=
  if xs.isEmpty then none else some (sum xs / xs.size.toFloat)

/-- The natural logarithm of the gamma function, by Lanczos' approximation (g = 7, nine terms),
accurate to about 15 digits for `x > 0`. -/
partial def logGamma (x : Float) : Float :=
  if x < 0.5 then
    -- Reflection: Γ(x) Γ(1 - x) = π / sin(πx).
    Float.log (pi / Float.abs (Float.sin (pi * x))) - logGamma (1 - x)
  else
    let c : Array Float := #[0.99999999999980993, 676.5203681218851, -1259.1392167224028,
      771.32342877765313, -176.61502916214059, 12.507343278686905, -0.13857109526572012,
      9.9843695780195716e-6, 1.5056327351493116e-7]
    let x := x - 1
    let a := (List.range 8).foldl (fun acc i => acc + c[i + 1]! / (x + (i + 1).toFloat)) c[0]!
    let t := x + 7.5
    0.5 * Float.log (2 * pi) + (x + 0.5) * Float.log t - t + Float.log a
where
  pi : Float := 3.141592653589793

/-- The continued fraction of the incomplete beta function (Numerical Recipes, `betacf`). -/
private def betaFraction (a b x : Float) : Float := Id.run do
  let tiny := 1e-300
  let qab := a + b
  let qap := a + 1
  let qam := a - 1
  let mut c := 1.0
  let mut d := 1 - qab * x / qap
  if Float.abs d < tiny then d := tiny
  d := 1 / d
  let mut h := d
  for i in [1:300] do
    let m := i.toFloat
    let m2 := 2 * m
    let aa := m * (b - m) * x / ((qam + m2) * (a + m2))
    d := 1 + aa * d
    if Float.abs d < tiny then d := tiny
    c := 1 + aa / c
    if Float.abs c < tiny then c := tiny
    d := 1 / d
    h := h * d * c
    let aa := -(a + m) * (qab + m) * x / ((a + m2) * (qap + m2))
    d := 1 + aa * d
    if Float.abs d < tiny then d := tiny
    c := 1 + aa / c
    if Float.abs c < tiny then c := tiny
    d := 1 / d
    let del := d * c
    h := h * del
    if Float.abs (del - 1) < 1e-15 then break
  return h

/-- The regularized incomplete beta function `I_x(a, b)`, for `a, b > 0` and `0 ≤ x ≤ 1`. -/
def incompleteBeta (a b x : Float) : Float :=
  if x ≤ 0 then 0 else if x ≥ 1 then 1 else
    let front := Float.exp (logGamma (a + b) - logGamma a - logGamma b + a * Float.log x +
      b * Float.log (1 - x))
    if x < (a + 1) / (a + b + 2) then front * betaFraction a b x / a
    else 1 - front * betaFraction b a (1 - x) / b

/-- The cumulative distribution of Student's t with `df` degrees of freedom. -/
def tCdf (df : Nat) (t : Float) : Float :=
  if df == 0 then 0.5 else
    let v := df.toFloat
    let tail := 0.5 * incompleteBeta (v / 2) 0.5 (v / (v + t * t))
    if t ≥ 0 then 1 - tail else tail

/-- The two-sided p-value of a t statistic: the chance of one at least as far from zero if the
true value were zero. -/
def tPValue (df : Nat) (t : Float) : Float := 2 * (1 - tCdf df (Float.abs t))

/-- The `p` quantile of Student's t with `df` degrees of freedom, by bisection on `tCdf`. -/
def tQuantile (df : Nat) (p : Float) : Float := Id.run do
  if df == 0 then return 0
  let mut lo := -1000.0
  let mut hi := 1000.0
  for _ in [0:200] do
    let mid := (lo + hi) / 2
    if tCdf df mid < p then lo := mid else hi := mid
  return (lo + hi) / 2

/-- The 97.5% quantile of Student's t distribution with `df` degrees of freedom: the factor of a
two-sided 95% interval. -/
def tQuantile975 (df : Nat) : Float := tQuantile df 0.975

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

/-- The standard error of the slope. -/
def slopeSe (f : LinearFit) : Float :=
  if f.params < 2 || f.sxx ≤ 0 then 0 else f.residualSd / Float.sqrt f.sxx

/-- The standard error of the intercept, the value at `t = 0`. -/
def interceptSe (f : LinearFit) : Float :=
  let slopeTerm := if f.params ≥ 2 && f.sxx > 0 then f.meanT * f.meanT / f.sxx else 0
  f.residualSd * Float.sqrt (1 / f.n.toFloat + slopeTerm)

/-- The degrees of freedom of the residuals. -/
def df (f : LinearFit) : Nat := f.n - f.params

/-- The p-value of the slope against no trend at all. -/
def slopePValue (f : LinearFit) : Float :=
  let se := f.slopeSe
  if se ≤ 0 then 1 else tPValue f.df (f.slope / se)

/-- The 95% confidence interval of the slope. -/
def slopeInterval (f : LinearFit) : Float × Float :=
  let h := tQuantile975 f.df * f.slopeSe
  (f.slope - h, f.slope + h)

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

/-- A fitted plane `y = intercept + slope1 * x1 + slope2 * x2`: two regressors at once, so that
each slope is the change with its regressor when the other is held fixed. -/
structure PlaneFit where
  intercept : Float
  slope1 : Float
  slope2 : Float
  /-- The standard errors of the two slopes. -/
  se1 : Float
  se2 : Float
  /-- Coefficient of determination. -/
  r2 : Float
  n : Nat
  deriving Repr, Inhabited, ToJson, FromJson

namespace PlaneFit

/-- The degrees of freedom of the residuals: three parameters are estimated. -/
def df (f : PlaneFit) : Nat := f.n - 3

/-- The p-value of the first slope against none, the second held fixed. -/
def pValue1 (f : PlaneFit) : Float := if f.se1 ≤ 0 then 1 else tPValue f.df (f.slope1 / f.se1)

/-- The p-value of the second slope against none, the first held fixed. -/
def pValue2 (f : PlaneFit) : Float := if f.se2 ≤ 0 then 1 else tPValue f.df (f.slope2 / f.se2)

end PlaneFit

/-- Ordinary least squares on `(x1, x2, y)` triples. Needs four points, and regressors that are
not proportional to each other once centred. -/
def ols2? (pts : Array (Float × Float × Float)) : Option PlaneFit := do
  guard (pts.size ≥ 4)
  let n := pts.size.toFloat
  let m1 ← mean? (pts.map (·.1))
  let m2 ← mean? (pts.map (·.2.1))
  let my ← mean? (pts.map (·.2.2))
  let s11 := sum (pts.map fun (a, _, _) => (a - m1) * (a - m1))
  let s22 := sum (pts.map fun (_, b, _) => (b - m2) * (b - m2))
  let s12 := sum (pts.map fun (a, b, _) => (a - m1) * (b - m2))
  let s1y := sum (pts.map fun (a, _, y) => (a - m1) * (y - my))
  let s2y := sum (pts.map fun (_, b, y) => (b - m2) * (y - my))
  let syy := sum (pts.map fun (_, _, y) => (y - my) * (y - my))
  let det := s11 * s22 - s12 * s12
  guard (s11 > 0 && s22 > 0 && det > 1e-12 * s11 * s22)
  let slope1 := (s22 * s1y - s12 * s2y) / det
  let slope2 := (s11 * s2y - s12 * s1y) / det
  let intercept := my - slope1 * m1 - slope2 * m2
  let sse := sum (pts.map fun (a, b, y) =>
    let r := y - (intercept + slope1 * a + slope2 * b); r * r)
  let r2 := if syy > 0 then 1 - sse / syy else 1
  let v := sse / (n - 3)
  return { intercept, slope1, slope2, se1 := Float.sqrt (v * s22 / det),
           se2 := Float.sqrt (v * s11 / det), r2, n := pts.size }

end Polity.Stats
