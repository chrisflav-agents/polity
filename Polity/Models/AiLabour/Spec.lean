/-!
# Scalar-generic model equations

The equations of the model of AI and the labour market that are pure arithmetic (no `exp`,
`log` or real powers), stated once for an arbitrary scalar type `α`. The simulator instantiates
them at `Float`. The study this model comes from, chrisflav/ai-and-society, proves facts about
the same definitions for every ordered field (`AiSocietyProofs`: the income shares add up to
one, the budget balances, the automated share stays between zero and the frontier). Equation
labels (P1, L3, A4, …) are those of its specification, `docs/model.md`.

Float is not a field, so for the simulator these identities hold up to rounding; the tests
check them numerically.
-/

namespace Polity.AiLabour.Spec

variable {α : Type} [Add α] [Sub α] [Mul α] [Div α]

/-! ## Clamping and positive parts -/

/-- `clamp lo hi x`: `x` cut off to the interval `[lo, hi]`. -/
def clamp [LT α] [DecidableLT α] (lo hi x : α) : α :=
  if x < lo then lo else if hi < x then hi else x

/-- Positive part `max x 0`. -/
def pos [LT α] [DecidableLT α] [OfNat α 0] (x : α) : α :=
  if x < 0 then 0 else x

/-! ## Task frontier and adoption (equations T2, T3) -/

/-- (T2) Feasible-automation frontier, one Euler step of
`dφ/dt = λ_I (φ_max − φ) − ν φ`, clamped to `[0, 1]`. -/
def frontierStep [LT α] [DecidableLT α] [OfNat α 0] [OfNat α 1]
    (dt lamI phiMax nu phi : α) : α :=
  clamp 0 1 (phi + dt * (lamI * (phiMax - phi) - nu * phi))

/-- Newly adopted share of all tasks in one step: adoption hazard `κ π` applied to the
feasible-but-unadopted gap (T3). -/
def adoptionFlow [LT α] [DecidableLT α] [OfNat α 0]
    (dt kappa profitable phiNext a : α) : α :=
  dt * kappa * profitable * pos (phiNext - a)

/-- (T3) Adopted automation share: adoption minus dilution by new tasks, never above the
frontier and never below zero. -/
def adoptionStep [LT α] [DecidableLT α] [OfNat α 0]
    (dt kappa profitable nu phiNext a : α) : α :=
  clamp 0 phiNext (a + adoptionFlow dt kappa profitable phiNext a - dt * nu * a)

/-! ## Labour-market flows (equations L5–L7) -/

/-- (L5) Employment next step: hires minus separations, automation displacement and
retirement. -/
def employmentStep (e hires separations displaced retired : α) : α :=
  e + hires - separations - displaced - retired

/-- (L6) Job-ready unemployment next step: inflows from separation, labour-force entry,
completed retraining and reallocation from other groups; outflows to jobs, to other groups and
to retirement. -/
def unemploymentStep (u hires separations entrants retrained reallocIn reallocOut retired : α) :
    α :=
  u - hires + separations + entrants + retrained + reallocIn - reallocOut - retired

/-- (L7) Structural (mismatch) unemployment next step: workers displaced by automation enter,
workers who complete retraining or retire leave. -/
def mismatchStep (m displaced retrained retired : α) : α :=
  m + displaced - retrained - retired

/-- Flow steady state of unemployment for separation hazard `s` and finding hazard `f`. -/
def flowSteadyStateUnemployment (s f : α) : α := s / (s + f)

/-! ## Income accounting (equations A1–A8) -/

/-- Inputs of the income accounts of one period, all as annual flows. -/
structure Accounts (α : Type) where
  /-- Output `Y`. -/
  output : α
  /-- Wage bill `Σ_g w_g E_g`. -/
  wageBill : α
  /-- Rental income of traditional capital `MPK · K`. -/
  rentK : α
  /-- Rental income of automation/AI capital `MPC · C`. -/
  rentC : α
  /-- Vacancy (recruiting) costs `Σ_g c_g y_g V_g`. -/
  vacancyCost : α
  /-- Depreciation of traditional capital `δ_K K`. -/
  capitalDepreciation : α
  /-- Economic depreciation of AI capital `(δ_C + g_p) p_C C`: physical wear plus the capital
  loss from the falling AI price (obsolescence). -/
  aiDepreciation : α
  /-- Labour income tax rate. -/
  laborTax : α
  /-- Capital income tax rate (on income net of depreciation). -/
  capitalTax : α
  /-- Extra tax on net automation/AI capital income, levied on the income left after the capital
  income tax (A3). -/
  aiTax : α
  /-- Government consumption. -/
  govConsumption : α
  /-- Unemployment benefits paid. -/
  benefits : α
  /-- Universal basic income paid (total). -/
  ubi : α
  /-- Retraining costs. -/
  retraining : α
  /-- Gross saving rate out of disposable income. -/
  savingRate : α
  deriving Inhabited

namespace Accounts

variable [OfNat α 1] (x : Accounts α)

/-- (A1) Pure profits (match rents): output not paid to labour or as factor rentals. -/
def rents : α := x.output - x.wageBill - x.rentK - x.rentC

/-- (A2) Gross capital income: everything that is not wages or recruiting costs. -/
def capitalIncome : α := x.rentK + x.rentC + x.rents - x.vacancyCost

/-- Depreciation `Dep = δ_K K + (δ_C + g_p) p_C C`. -/
def depreciation : α := x.capitalDepreciation + x.aiDepreciation

/-- Net AI-capital income `MPC·C − (δ_C + g_p) p_C C`, the base of the AI tax. -/
def netAiIncome : α := x.rentC - x.aiDepreciation

/-- Taxes on capital income: the capital income tax on net capital income and the AI tax on
net AI income after the capital income tax, so that an owner keeps `(1 − τ_K)(1 − τ_C)` of
net AI income and `(1 − τ_K)` of all other net capital income (A3). -/
def capitalTaxRevenue : α :=
  x.capitalTax * (x.capitalIncome - x.depreciation) +
    x.aiTax * ((1 - x.capitalTax) * x.netAiIncome)

/-- (A3) Tax revenue. -/
def taxRevenue : α := x.laborTax * x.wageBill + x.capitalTaxRevenue

/-- (D1) Capital income net of depreciation and of the taxes on it. -/
def netCapitalIncome : α := x.capitalIncome - x.depreciation - x.capitalTaxRevenue

/-- (A4) The budget-balancing transfer to households (negative: a levy); it is distributed in
proportion to market income (D2). -/
def lumpSum : α := x.taxRevenue - x.govConsumption - x.benefits - x.ubi - x.retraining

/-- (A5) Household disposable income (gross of depreciation). -/
def disposable : α :=
  x.wageBill + x.capitalIncome - x.taxRevenue + x.benefits + x.ubi + x.lumpSum

/-- (A6) Gross saving = gross investment. -/
def saving : α := x.savingRate * x.disposable

/-- (A7) Household consumption. -/
def consumption : α := x.disposable - x.saving

/-- (A8) Income shares of output: labour, traditional capital, AI capital, rents. -/
def laborShare : α := x.wageBill / x.output
def capitalShare : α := x.rentK / x.output
def aiShare : α := x.rentC / x.output
def rentShare : α := x.rents / x.output

end Accounts

end Polity.AiLabour.Spec
