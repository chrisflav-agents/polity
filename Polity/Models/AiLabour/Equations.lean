import Polity.Models.AiLabour.Params

/-!
# Model equations (Float)

The equations of the model of AI and the labour market that need `exp`, `log` or real powers,
written for `Float`. Each definition carries the equation label of the specification in
chrisflav/ai-and-society (`docs/model.md`).
-/

namespace Polity.AiLabour

/-! ## Numerical helpers -/

/-- `max lo (min hi x)`. -/
def fclamp (lo hi x : Float) : Float := max lo (min hi x)

/-- Standard logistic function. -/
def logistic (x : Float) : Float := 1 / (1 + Float.exp (-x))

/-- Root of a function that is increasing on `[lo, hi]` (or the nearer endpoint if the sign does
not change), by bisection to machine precision. -/
def bisectIncreasing (f : Float → Float) (lo hi : Float) (iters : Nat := 200) : Float := Id.run do
  let mut a := lo
  let mut b := hi
  for _ in [0:iters] do
    let m := (a + b) / 2
    if m == a || m == b then break
    if f m < 0 then a := m else b := m
  return (a + b) / 2

/-! ## Exogenous paths (X1–X6, T1) -/

/-- (X1) Total factor productivity, normalised to 1 initially. -/
def tfp (p : Params) (τ : Float) : Float := Float.exp (p.production.tfpGrowth * τ)


/-- (T1) AI capability index in `(0, 1)`: logistic in calendar time. -/
def capability (p : Params) (year : Float) : Float :=
  logistic (p.capability.steepness * (year - p.capability.midpointYear))

/-- (X2) Labour productivity of group `g`: trend growth times the augmentation gain from AI,
`A_g(t) = A_g e^{g_A,g τ} (1 + α_g (c(t) − c(0)) / (1 − c(0)))`. -/
def laborProductivity (p : Params) (g : Group) (τ : Float) : Float :=
  let c0 := capability p p.simulation.startYear.toFloat
  let c := capability p (p.simulation.startYear.toFloat + τ)
  g.productivity * Float.exp (g.productivityGrowth * τ) * (1 + g.aiAugmentation * (c - c0) / (1 - c0))

/-- (X3) Price of AI capital per efficiency unit, normalised to 1 initially. -/
def aiPrice (p : Params) (τ : Float) : Float := Float.exp (-p.aiCapital.priceDecline * τ)

/-- (T1') Hazard at which automatable tasks become feasible, `λ_I = ċ / (1 − c) = k c`. -/
def frontierHazard (p : Params) (year : Float) : Float :=
  p.capability.steepness * capability p year

/-- (X4) Policy intensity: 0 before `startYear`, rising linearly to 1 over `phaseInYears`. -/
def policyIntensity (p : Params) (year : Float) : Float :=
  if p.policy.phaseInYears ≤ 0 then (if year ≥ p.policy.startYear then 1 else 0)
  else fclamp 0 1 ((year - p.policy.startYear) / p.policy.phaseInYears)

/-- (X5) Hours per worker relative to the initial year. -/
def hours (p : Params) (year : Float) : Float :=
  1 - policyIntensity p year * p.policy.hoursReduction

/-- (X6) Adult population, normalised to 1 initially. -/
def population (p : Params) (τ : Float) : Float := Float.exp (p.population.growth * τ)

/-- (A6') Saving rate: rises with the after-tax return `r (1 − τ_K)` relative to its initial
value `r₀ (1 − τ_K)`, within `[0, maxRate]`. -/
def savingRate (p : Params) (r r0 : Float) : Float :=
  fclamp 0 p.savings.maxRate
    (p.savings.rate + p.savings.returnSensitivity * (1 - p.fiscal.capitalTax) * (r - r0))

/-! ## Production (P1–P5) -/

/-- A factor of the task aggregate: the share `S_i` of tasks it performs and its effective
input `x_i`. -/
structure Factor where
  share : Float
  input : Float
  deriving Repr, Inhabited

/-- (P2) Task aggregate: the CES power mean of `x_i / S_i` with weights `S_i` and exponent
`ρ = (σ − 1)/σ`, i.e. `X = (Σ_i S_i^{1/σ} x_i^{(σ−1)/σ})^{σ/(σ−1)}`; the geometric mean when
`σ = 1`. Factors with zero share are left out. -/
def taskAggregate (σ : Float) (fs : Array Factor) : Float :=
  let fs := fs.filter (·.share > 0)
  if (σ - 1).abs < 1e-9 then
    Float.exp (fs.foldl (fun acc f => acc + f.share * Float.log (f.input / f.share)) 0)
  else
    let ρ := (σ - 1) / σ
    (fs.foldl (fun acc f => acc + f.share * (f.input / f.share) ^ ρ) 0) ^ (1 / ρ)

/-- (P5) Marginal product of factor `i` in the task aggregate:
`∂X/∂x_i = (S_i X / x_i)^{1/σ}` (zero for a factor without tasks). -/
def taskMarginal (σ X : Float) (f : Factor) : Float :=
  if f.share > 0 then (f.share * X / f.input) ^ (1 / σ) else 0

/-- (P1) Output `Y = Z K^β X^{1−β}`. -/
def output (β Z K X : Float) : Float := Z * K ^ β * X ^ (1 - β)

/-! ## Labour market (L1–L3, L5', L9) -/

/-- (L1) Job-finding hazard `f(θ) = μ θ^{1−ξ}`. -/
def jobFinding (μ ξ θ : Float) : Float := μ * θ ^ (1 - ξ)

/-- (L1) Vacancy-filling hazard `q(θ) = μ θ^{−ξ}`. -/
def vacancyFilling (μ ξ θ : Float) : Float := μ * θ ^ (-ξ)

/-- (L2) Labour-market tightness from the job-creation condition
`c y / q(θ) = (1 − η)(y − z) / (r + s + η f(θ))`; zero if work is not worth more than
non-work (`z ≥ y`). -/
def tightness (lm : LabourMarket) (μ c r s y z : Float) : Float :=
  if y ≤ 0 || z ≥ y then 0 else
  let η := lm.bargainingPower
  let ξ := lm.matchingElasticity
  let gap (logθ : Float) : Float :=
    let θ := Float.exp logθ
    c * θ ^ ξ / μ - (1 - η) * (1 - z / y) / (r + s + η * jobFinding μ ξ θ)
  Float.exp (bisectIncreasing gap (-40) 15)

/-- (L3) Nash-bargained wage `w = (1 − η) z + η y (1 + c θ)`, never above productivity. -/
def wage (η c y z θ : Float) : Float := min y ((1 - η) * z + η * y * (1 + c * θ))

/-- (L5') Gross hires and separations over a step of length `dt` from the exact solution of
`dU/dt = s E − f U` with `E + U` constant: `H = f ∫U`, `S = s ∫E`. The flow steady state
`u* = s/(s + f)` is therefore exact, whatever the step length. -/
def matchingFlows (s f E U dt : Float) : Float × Float :=
  let L := E + U
  let lam := s + f
  if lam ≤ 0 || L ≤ 0 then (0, 0) else
  let ustar := s / lam
  let u0 := U / L
  let intU := L * (ustar * dt + (u0 - ustar) * (1 - Float.exp (-lam * dt)) / lam)
  let intE := L * dt - intU
  (f * intU, s * intE)

/-- (L9) Vacancy cost (per vacancy and year, as a share of productivity) that makes the
initial tightness `θ = 1` for a group with separation hazard `s`, given the initial
job-finding hazard `f₀ = μ`. -/
def calibratedVacancyCost (lm : LabourMarket) (replacement r s : Float) : Float :=
  let η := lm.bargainingPower
  let μ := lm.jobFindingRate
  let ζ := replacement + lm.homeProduction
  let A := ζ * η / (1 - (1 - η) * ζ)
  let D := r + s + η * μ
  μ * (1 - η) * (1 - A) / (D + μ * (1 - η) * A)

/-- Initial wage-to-productivity ratio on the calibrated steady state (`θ = 1`). -/
def calibratedWageRatio (lm : LabourMarket) (replacement c : Float) : Float :=
  let η := lm.bargainingPower
  let ζ := replacement + lm.homeProduction
  min 1 (η * (1 + c) / (1 - (1 - η) * ζ))

/-! ## Distribution -/

/-- Gini coefficient of a discrete distribution given as (population weight, income) pairs:
`G = Σ_i Σ_j p_i p_j |y_i − y_j| / (2 P Σ_i p_i y_i)` with `P = Σ_i p_i`. -/
def gini (xs : Array (Float × Float)) : Float := Id.run do
  let P := xs.foldl (· + ·.1) 0
  let total := xs.foldl (fun acc (p, y) => acc + p * y) 0
  if P ≤ 0 || total ≤ 0 then return 0
  let mut s := 0
  for (pi, yi) in xs do
    for (pj, yj) in xs do
      s := s + pi * pj * (yi - yj).abs
  return s / (2 * P * total)

end Polity.AiLabour
