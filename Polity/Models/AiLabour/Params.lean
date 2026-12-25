import Lean.Data.Json

/-!
# Scenario parameters

One structure per block of the model's specification (chrisflav/ai-and-society,
`docs/model.md`); field names are the JSON keys of that study's scenario files, so that a
scenario there and here can be compared field by field. Rates are per year unless stated
otherwise; money values are in model units (results are reported relative to initial GDP per
adult). The scenarios themselves are in `Polity.Models.AiLabour.Scenarios`.
-/

namespace Polity.AiLabour

open Lean

/-- Time grid. -/
structure Simulation where
  /-- Calendar year of the initial state. -/
  startYear : Nat
  /-- Number of simulated years. -/
  years : Nat
  /-- Euler steps per year. -/
  stepsPerYear : Nat
  deriving FromJson, ToJson, Repr, Inhabited

/-- Production block (P1–P5). -/
structure Production where
  /-- `β`: output elasticity of traditional capital. -/
  capitalElasticity : Float
  /-- `σ`: elasticity of substitution between AI-performed tasks and the bundle of
  labour-performed tasks. -/
  taskElasticity : Float
  /-- `σ_L`: elasticity of substitution between the tasks of different skill groups within the
  labour bundle (P2). With `σ_L = σ` the aggregate is a single CES over all tasks. -/
  skillElasticity : Float
  /-- `g_Z`: growth rate of total factor productivity. -/
  tfpGrowth : Float
  /-- `Ω`: initial ratio of wealth (K + p_C C) to annual output. -/
  wealthToOutput : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Traditional capital. -/
structure Capital where
  /-- `δ_K`. -/
  depreciation : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Automation/AI capital (software, compute, robots). -/
structure AiCapital where
  /-- `δ_C`. -/
  depreciation : Float
  /-- `g_p`: rate at which the price of AI capital (per efficiency unit) falls. -/
  priceDecline : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- AI capability path (T1): logistic in calendar time. -/
structure Capability where
  /-- Year at which capability reaches half of its ceiling. -/
  midpointYear : Float
  /-- `k`: logistic steepness per year. -/
  steepness : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Adoption of feasible automation (T3, T4). -/
structure Adoption where
  /-- `κ`: hazard at which profitable feasible tasks get automated. -/
  speed : Float
  /-- `ς`: width of the logistic profitability switch (in log cost ratio). -/
  costSensitivity : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Households' saving. -/
structure Savings where
  /-- `s̄`: gross saving rate out of disposable income at the initial after-tax return. -/
  rate : Float
  /-- `ε_s`: increase of the saving rate per unit increase of the after-tax return. -/
  returnSensitivity : Float
  /-- Upper bound of the saving rate. -/
  maxRate : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Population. -/
structure Population where
  /-- `n`: growth rate of the adult population. -/
  growth : Float
  /-- Share of adults who are pure capital owners (no labour income). -/
  ownerShare : Float
  /-- Wealth per owner relative to the economy-wide average wealth per adult. -/
  ownerRelativeWealth : Float
  /-- Hazard at which workers (employed, unemployed or displaced) leave the labour force for
  retirement; they are replaced by entrants (L6). -/
  retirementRate : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Search-and-matching labour market (L1–L9), common to all groups. -/
structure LabourMarket where
  /-- `ξ`: elasticity of the matching function with respect to unemployment. -/
  matchingElasticity : Float
  /-- `η`: workers' bargaining power. -/
  bargainingPower : Float
  /-- `f₀`: initial job-finding hazard (per year), used to calibrate vacancy costs. -/
  jobFindingRate : Float
  /-- Discount rate used in the job-creation condition. -/
  discountRate : Float
  /-- Value of non-work (home production, leisure) as a share of the previous wage. -/
  homeProduction : Float
  /-- `χ`: share of workers in newly automated tasks who lose their job immediately. -/
  displacementIntensity : Float
  /-- `ρ_M`: hazard at which displaced (mismatched) workers complete retraining and become
  job-ready. -/
  retrainingRate : Float
  /-- `ρ`: hazard at which job-ready unemployed workers move to a better-paid group, per unit of
  relative wage gap. -/
  reallocationRate : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- One skill group (and its task domain). -/
structure Group where
  name : String
  /-- Share of the working-age (non-owner) population in this group initially. -/
  laborForceShare : Float
  /-- Share of this group among labour-force entrants (population growth and replacement of
  retirees). -/
  entrantShare : Float
  /-- `m_g`: share of all tasks that belong to this group's domain. -/
  taskShare : Float
  /-- `A_g`: initial labour productivity in its tasks. -/
  productivity : Float
  /-- `g_A,g`: growth rate of `A_g`. -/
  productivityGrowth : Float
  /-- `α_g`: proportional productivity gain of workers in non-automated tasks from using AI,
  reached when capability goes from its initial level to 1. -/
  aiAugmentation : Float
  /-- `s_g`: job separation hazard (per year). -/
  separationRate : Float
  /-- `a_g(0) = φ_g(0)`: share of the group's tasks automated initially. -/
  initialAutomation : Float
  /-- `φ̄_g`: share of the group's tasks AI can perform at full capability. -/
  maxAutomation : Float
  /-- `ν_g`: rate of creation of new (labour-intensive) tasks. -/
  newTaskRate : Float
  /-- Wealth per member relative to the economy-wide average wealth per adult. -/
  relativeWealth : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Fiscal status quo. -/
structure Fiscal where
  laborTax : Float
  capitalTax : Float
  /-- Government consumption as a share of output. -/
  govConsumptionShare : Float
  /-- Unemployment benefit as a share of the previous wage. -/
  unemploymentReplacement : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Policy levers; all phase in linearly over `phaseInYears` from `startYear`. -/
structure Policy where
  startYear : Float
  phaseInYears : Float
  /-- `τ_C`: tax on net AI-capital income (after depreciation, obsolescence and the capital
  income tax). -/
  aiTax : Float
  /-- UBI per adult as a share of current output per adult. -/
  ubiShare : Float
  /-- Multiplier on the retraining rate `ρ_M` and the reallocation rate `ρ` (retraining
  programmes). -/
  retrainingBoost : Float
  /-- Public cost per additionally retrained or reallocated worker, in multiples of the mean
  annual wage. -/
  retrainingCost : Float
  /-- Proportional reduction of hours per worker. -/
  hoursReduction : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- A complete parameter set. -/
structure Params where
  simulation : Simulation
  production : Production
  capital : Capital
  aiCapital : AiCapital
  capability : Capability
  adoption : Adoption
  savings : Savings
  population : Population
  labourMarket : LabourMarket
  groups : Array Group
  fiscal : Fiscal
  policy : Policy
  deriving FromJson, ToJson, Repr, Inhabited

/-- Basic sanity checks; returns the list of violations. -/
def Params.validate (p : Params) : List String := Id.run do
  let mut errs : List String := []
  let check (ok : Bool) (msg : String) (errs : List String) := if ok then errs else errs ++ [msg]
  errs := check (p.simulation.stepsPerYear > 0) "simulation.stepsPerYear must be positive" errs
  errs := check (p.groups.size > 0) "at least one group is required" errs
  errs := check (0 < p.production.capitalElasticity && p.production.capitalElasticity < 1)
    "production.capitalElasticity must lie in (0, 1)" errs
  errs := check (p.production.taskElasticity > 0) "production.taskElasticity must be positive" errs
  errs := check (p.production.skillElasticity > 0) "production.skillElasticity must be positive"
    errs
  errs := check (p.production.wealthToOutput > 0) "production.wealthToOutput must be positive" errs
  errs := check (0 < p.labourMarket.bargainingPower && p.labourMarket.bargainingPower < 1)
    "labourMarket.bargainingPower must lie in (0, 1)" errs
  errs := check (0 < p.labourMarket.matchingElasticity && p.labourMarket.matchingElasticity < 1)
    "labourMarket.matchingElasticity must lie in (0, 1)" errs
  errs := check (p.labourMarket.jobFindingRate > 0) "labourMarket.jobFindingRate must be positive" errs
  errs := check (0 ≤ p.savings.rate && p.savings.rate < 1) "savings.rate must lie in [0, 1)" errs
  errs := check (0 ≤ p.population.ownerShare && p.population.ownerShare < 1)
    "population.ownerShare must lie in [0, 1)" errs
  errs := check (0 ≤ p.policy.aiTax && p.policy.aiTax < 1) "policy.aiTax must lie in [0, 1)" errs
  errs := check (p.adoption.costSensitivity > 0) "adoption.costSensitivity must be positive" errs
  errs := check (0 ≤ p.policy.hoursReduction && p.policy.hoursReduction < 1)
    "policy.hoursReduction must lie in [0, 1)" errs
  errs := check (p.population.retirementRate ≥ 0) "population.retirementRate must be non-negative"
    errs
  let lf := p.groups.foldl (· + ·.laborForceShare) 0
  let es := p.groups.foldl (· + ·.entrantShare) 0
  let ts := p.groups.foldl (· + ·.taskShare) 0
  errs := check ((lf - 1).abs < 1e-6) "group laborForceShare values must sum to 1" errs
  errs := check ((ts - 1).abs < 1e-6) "group taskShare values must sum to 1" errs
  errs := check ((es - 1).abs < 1e-6) "group entrantShare values must sum to 1" errs
  for g in p.groups do
    errs := check (g.productivity > 0) s!"group {g.name}: productivity must be positive" errs
    errs := check (g.laborForceShare > 0) s!"group {g.name}: laborForceShare must be positive" errs
    errs := check (g.taskShare > 0) s!"group {g.name}: taskShare must be positive" errs
    errs := check (g.entrantShare ≥ 0) s!"group {g.name}: entrantShare must be non-negative" errs
    errs := check (g.separationRate > 0) s!"group {g.name}: separationRate must be positive" errs
    errs := check (0 ≤ g.initialAutomation && g.initialAutomation < 1)
      s!"group {g.name}: initialAutomation must lie in [0, 1)" errs
    errs := check (0 ≤ g.maxAutomation && g.maxAutomation ≤ 1)
      s!"group {g.name}: maxAutomation must lie in [0, 1]" errs
    errs := check (g.newTaskRate ≥ 0) s!"group {g.name}: newTaskRate must be non-negative" errs
  return errs

end Polity.AiLabour
