import Polity.Models.AiLabour.Spec
import Polity.Models.AiLabour.Equations

/-!
# Simulation

`State` holds the predetermined variables of one step; `Flows` everything computed within the
step; `step` maps a state to the next one. `simulate` runs a parameter set and samples one
`YearRecord` per calendar year.
-/

namespace Polity.AiLabour

open Spec (Accounts)

/-- Predetermined variables of one skill group. -/
structure GroupState where
  /-- `E_g`: employed workers. -/
  employed : Float
  /-- `U_g`: job-ready unemployed workers (searching). -/
  unemployed : Float
  /-- `M_g`: workers displaced by automation who must retrain before they can search. -/
  mismatched : Float
  /-- `φ_g`: share of the group's tasks that AI can perform. -/
  feasible : Float
  /-- `a_g`: share of the group's tasks that are automated. -/
  automated : Float
  /-- Wage of the previous step (sets benefits and the value of non-work). -/
  prevWage : Float
  deriving Repr, Inhabited

/-- Predetermined variables of the economy. -/
structure State where
  /-- Years since the start. -/
  time : Float
  /-- `K`: traditional capital. -/
  capital : Float
  /-- `C`: automation/AI capital, in efficiency units. -/
  aiCapital : Float
  groups : Array GroupState
  deriving Repr, Inhabited

/-- Constants derived from the parameters once, before the simulation. -/
structure Calibration where
  /-- `c_g`: vacancy cost per vacancy-year as a share of the group's productivity. -/
  vacancyCost : Array Float
  /-- Output per adult in the initial state (the unit of all reported money values). -/
  unit : Float
  /-- Net return on traditional capital in the initial state (reference for saving). -/
  initialReturn : Float
  deriving Repr, Inhabited

/-- Exogenous variables at a point in time. -/
structure Exogenous where
  year : Float
  tfp : Float
  aiPrice : Float
  capability : Float
  frontierHazard : Float
  policy : Float
  hours : Float
  population : Float
  laborProductivity : Array Float
  aiTax : Float
  deriving Repr, Inhabited

def exogenous (p : Params) (τ : Float) : Exogenous :=
  let year := p.simulation.startYear.toFloat + τ
  let ι := policyIntensity p year
  { year, tfp := tfp p τ, aiPrice := aiPrice p τ, capability := capability p year,
    frontierHazard := frontierHazard p year, policy := ι, hours := hours p year,
    population := population p τ,
    laborProductivity := p.groups.map (laborProductivity p · τ),
    aiTax := ι * p.policy.aiTax }

/-- Outcome of the production block. -/
structure Production' where
  output : Float
  taskAggregate : Float
  /-- `MPK`. -/
  mpk : Float
  /-- `MPC`, per efficiency unit of AI capital. -/
  mpc : Float
  /-- `MPL_g`, per worker. -/
  mpl : Array Float
  deriving Repr, Inhabited

/-- (P1–P5) Output and marginal products for given capital stocks, employment and automation.
The task aggregate is nested (P2): the labour-performed tasks of all groups form a bundle `B`
with elasticity `σ_L` between groups, and `B` and the AI-performed tasks are combined with
elasticity `σ`. -/
def produce (p : Params) (x : Exogenous) (K C : Float) (employed automated : Array Float) :
    Production' :=
  let β := p.production.capitalElasticity
  let σ := p.production.taskElasticity
  let σL := p.production.skillElasticity
  let n := p.groups.size
  -- (P3) task shares, (P4) effective inputs
  let sC := (List.range n).foldl (fun acc i => acc + automated[i]! * p.groups[i]!.taskShare) (0 : Float)
  let sL := 1 - sC
  let aiFactor : Factor := { share := sC, input := max C 1e-12 }
  let laborFactors : Array Factor := (Array.range n).map fun i =>
    { share := (1.0 - automated[i]!) * p.groups[i]!.taskShare,
      input := max (x.hours * x.laborProductivity[i]! * employed[i]!) 1e-12 }
  -- (P2) labour bundle: `B = S_L · M`, `M` the CES power mean of `x_g / S_g` with weights
  -- `S_g / S_L`, so that `B` enters the outer aggregate like a factor with share `S_L`
  let inner : Array Factor := laborFactors.map fun f =>
    { share := if sL > 0 then f.share / sL else 0, input := if sL > 0 then f.input / sL else 0 }
  let M := taskAggregate σL inner
  let bundle : Factor := { share := sL, input := max (sL * M) 1e-12 }
  let X := taskAggregate σ #[aiFactor, bundle]
  let Y := output β x.tfp K X
  let common := (1 - β) * Y / X
  let dXdB := taskMarginal σ X bundle
  { output := Y, taskAggregate := X,
    mpk := β * Y / K,
    mpc := common * taskMarginal σ X aiFactor,
    mpl := (Array.range n).map fun i =>
      common * dXdB * taskMarginal σL M inner[i]! * x.hours * x.laborProductivity[i]! }

/-- (K1) Split of wealth `W` into traditional capital and AI capital (in efficiency units) that
equalises the after-tax net returns `(1 − τ_K)(MPK − δ_K) = (1 − τ_K)(1 − τ_C)(MPC / p_C − δ_C − g_p)`
(D1); `1 − τ_K` cancels. -/
def splitWealth (p : Params) (x : Exogenous) (W : Float) (employed automated : Array Float) :
    Float × Float :=
  let sC := (List.range p.groups.size).foldl
    (fun acc i => acc + automated[i]! * p.groups[i]!.taskShare) (0 : Float)
  if sC ≤ 0 then (W, 0) else
  let gap (v : Float) : Float :=
    let K := W * (1 - v)
    let C := W * v / x.aiPrice
    let pr := produce p x K C employed automated
    (pr.mpk - p.capital.depreciation) -
      (1 - x.aiTax) *
        (pr.mpc / x.aiPrice - p.aiCapital.depreciation - p.aiCapital.priceDecline)
  let v := bisectIncreasing gap 1e-12 (1 - 1e-12)
  (W * (1 - v), W * v / x.aiPrice)

/-- Everything computed within one step, as annual flows. -/
structure Flows where
  exo : Exogenous
  prod : Production'
  /-- Per group: tightness, job-finding hazard, wage. -/
  tightness : Array Float
  jobFinding : Array Float
  wages : Array Float
  /-- Per group, per step: hires, separations, displaced workers, retrained workers, entrants,
  reallocation. -/
  hires : Array Float
  separations : Array Float
  displaced : Array Float
  retrained : Array Float
  entrants : Array Float
  reallocIn : Array Float
  reallocOut : Array Float
  /-- Next-step frontier and automation shares. -/
  feasibleNext : Array Float
  automatedNext : Array Float
  /-- Probability-weighted profitability of automation `π_g`. -/
  profitable : Array Float
  accounts : Accounts Float
  /-- Disposable income per adult of each household type, with its population. -/
  incomes : Array (Float × Float)
  gini : Float
  interestRate : Float
  deriving Inhabited

/-- Unemployment benefits and the value of non-work as shares of the previous wage. -/
def replacement (p : Params) : Float := p.fiscal.unemploymentReplacement

/-- The calibration (L9) and the initial state. -/
def initialState (p : Params) : Calibration × State := Id.run do
  let lm := p.labourMarket
  let n := p.groups.size
  let x := exogenous p 0
  let vac := p.groups.map fun g =>
    calibratedVacancyCost lm (replacement p) lm.discountRate g.separationRate
  let laborForce := 1 - p.population.ownerShare
  -- groups start in their flow steady state at θ = 1 (job-finding hazard f₀)
  let employed := p.groups.map fun g =>
    laborForce * g.laborForceShare * (1 - Spec.flowSteadyStateUnemployment g.separationRate lm.jobFindingRate)
  let automated := p.groups.map (·.initialAutomation)
  -- wealth: fixed point of W = Ω Y(K(W), C(W))
  let mut W := p.production.wealthToOutput
  for _ in [0:200] do
    let (K, C) := splitWealth p x W employed automated
    let W' := p.production.wealthToOutput * (produce p x K C employed automated).output
    let done := (W' - W).abs ≤ 1e-15 * W
    W := W'
    if done then break
  let (K, C) := splitWealth p x W employed automated
  let prod := produce p x K C employed automated
  let groups := (Array.range n).map fun i =>
    let g := p.groups[i]!
    let e := employed[i]!
    { employed := e, unemployed := laborForce * g.laborForceShare - e, mismatched := 0,
      feasible := g.initialAutomation, automated := g.initialAutomation,
      prevWage := prod.mpl[i]! * calibratedWageRatio lm (replacement p) vac[i]! }
  return ({ vacancyCost := vac, unit := prod.output / x.population,
             initialReturn := prod.mpk - p.capital.depreciation },
          { time := 0, capital := K, aiCapital := C, groups })

/-- Per-step probability for an annual hazard. -/
def stepProb (hazard dt : Float) : Float := 1 - Float.exp (-hazard * dt)

/-- One step: compute the period and the next state. -/
def step (p : Params) (cal : Calibration) (s : State) : Flows × State := Id.run do
  let dt := 1 / p.simulation.stepsPerYear.toFloat
  let lm := p.labourMarket
  let n := p.groups.size
  let x := exogenous p s.time
  let x' := exogenous p (s.time + dt)
  let employed := s.groups.map (·.employed)
  let unemployed := s.groups.map (·.unemployed)
  let automated := s.groups.map (·.automated)
  let prod := produce p x s.capital s.aiCapital employed automated
  let Y := prod.output
  let r := prod.mpk - p.capital.depreciation
  -- labour market (L1–L4): z = outside option (L4)
  let ζ := replacement p + lm.homeProduction
  let μ := lm.jobFindingRate
  let zs := s.groups.map (ζ * ·.prevWage)
  let θs := (Array.range n).map fun i =>
    tightness lm μ cal.vacancyCost[i]! lm.discountRate p.groups[i]!.separationRate prod.mpl[i]! zs[i]!
  let fs := θs.map (jobFinding μ lm.matchingElasticity ·)
  let ws := (Array.range n).map fun i =>
    wage lm.bargainingPower cal.vacancyCost[i]! prod.mpl[i]! zs[i]! θs[i]!
  let gross := (Array.range n).map fun i =>
    matchingFlows p.groups[i]!.separationRate fs[i]! employed[i]! unemployed[i]! dt
  let hires := gross.map (·.1)
  let seps := gross.map (·.2)
  -- tasks (T2–T4)
  let lamI := x.frontierHazard
  let feasibleNext := (Array.range n).map fun i =>
    let g := p.groups[i]!
    Spec.frontierStep dt lamI g.maxAutomation g.newTaskRate s.groups[i]!.feasible
  let aiUserCost := x.aiPrice * (r / (1 - x.aiTax) + p.aiCapital.depreciation +
    p.aiCapital.priceDecline)
  let profitable := (Array.range n).map fun i =>
    let laborCost := ws[i]! / (x.hours * x.laborProductivity[i]!)
    if aiUserCost ≤ 0 then 1 else
    logistic (Float.log (laborCost / aiUserCost) / p.adoption.costSensitivity)
  let automatedNext := (Array.range n).map fun i =>
    Spec.adoptionStep dt p.adoption.speed profitable[i]! p.groups[i]!.newTaskRate
      feasibleNext[i]! automated[i]!
  -- (L7) displacement: workers in newly automated tasks enter the mismatch pool
  let displaced := (Array.range n).map fun i =>
    let a := automated[i]!
    let flow := Spec.adoptionFlow dt p.adoption.speed profitable[i]! feasibleNext[i]! a
    let d := lm.displacementIntensity * flow / max (1 - a) 1e-12 * employed[i]!
    min d (employed[i]! - seps[i]!)
  -- (L6) retirement from every labour-market state, and labour-force entry: population growth
  -- plus the replacement of retirees, split across groups by `entrantShare`
  let retire := stepProb p.population.retirementRate dt
  let retiredE := (Array.range n).map fun i =>
    min (retire * employed[i]!) (employed[i]! - seps[i]! - displaced[i]!)
  -- job seekers over the step: the time average `∫U dt / dt = H / (f dt)` of unemployment
  -- (hires within a step can exceed the stock at its start when `f dt > 1`)
  let seekers : Array Float := (Array.range n).map fun (i : Nat) =>
    let f : Float := fs[i]!
    if f > 0 then hires[i]! / (f * dt) else unemployed[i]!
  let retiredU := (Array.range n).map fun i => retire * min unemployed[i]! seekers[i]!
  let retiredM := s.groups.map (retire * ·.mismatched)
  let retiredTotal := retiredE.foldl (· + ·) 0 + retiredU.foldl (· + ·) 0 +
    retiredM.foldl (· + ·) 0
  let entrantsTotal := (1 - p.population.ownerShare) * (x'.population - x.population) +
    retiredTotal
  let entrants := p.groups.map (entrantsTotal * ·.entrantShare)
  -- (L7) retraining of displaced workers; (L8) reallocation of unemployed towards better-paid
  -- groups. Both hazards scale with the retraining policy.
  let boostNow := 1 + x.policy * (p.policy.retrainingBoost - 1)
  let retrained := s.groups.map fun gs => stepProb (lm.retrainingRate * boostNow) dt * gs.mismatched
  let ρ := lm.reallocationRate * boostNow
  let mut reallocIn := Array.replicate n 0.0
  let mut reallocOut := Array.replicate n 0.0
  if n > 1 then
    for i in [0:n] do
      let rates := (Array.range n).map fun j =>
        if j == i || ws[j]! ≤ ws[i]! then 0 else ρ * (ws[j]! - ws[i]!) / ws[j]! / (n - 1).toFloat
      let total := rates.foldl (· + ·) 0
      if total > 0 then
        let movers := stepProb total dt * seekers[i]!
        reallocOut := reallocOut.set! i movers
        for j in [0:n] do
          reallocIn := reallocIn.set! j (reallocIn[j]! + movers * rates[j]! / total)
  let moved := reallocOut.foldl (· + ·) 0 + retrained.foldl (· + ·) 0
  -- accounts (A1–A8), annual flows
  let wageBill := (Array.range n).foldl (fun acc i => acc + ws[i]! * employed[i]!) 0
  let employedTotal := employed.foldl (· + ·) 0
  let meanWage := if employedTotal > 0 then wageBill / employedTotal else 0
  let boost := p.policy.retrainingBoost
  let publicShare := if boost > 1 then x.policy * (boost - 1) / (1 + x.policy * (boost - 1)) else 0
  let acc : Accounts Float :=
    { output := Y, wageBill,
      rentK := prod.mpk * s.capital, rentC := prod.mpc * s.aiCapital,
      vacancyCost := (Array.range n).foldl (fun acc i =>
        acc + cal.vacancyCost[i]! * prod.mpl[i]! * θs[i]! * unemployed[i]!) 0,
      capitalDepreciation := p.capital.depreciation * s.capital,
      aiDepreciation :=
        (p.aiCapital.depreciation + p.aiCapital.priceDecline) * x.aiPrice * s.aiCapital,
      laborTax := p.fiscal.laborTax, capitalTax := p.fiscal.capitalTax, aiTax := x.aiTax,
      govConsumption := p.fiscal.govConsumptionShare * Y,
      benefits := (Array.range n).foldl (fun acc i =>
        acc + replacement p * s.groups[i]!.prevWage * (unemployed[i]! + s.groups[i]!.mismatched)) 0,
      ubi := x.policy * p.policy.ubiShare * Y,
      retraining := p.policy.retrainingCost * meanWage * publicShare * moved / dt,
      savingRate := savingRate p r cal.initialReturn }
  -- distribution (D1–D3): disposable income per adult of each household type
  let owners := p.population.ownerShare * x.population
  let wealthWeights := owners * p.population.ownerRelativeWealth +
    (Array.range n).foldl (fun a i => a + p.groups[i]!.relativeWealth *
      (employed[i]! + unemployed[i]! + s.groups[i]!.mismatched)) 0
  let netCapital := acc.netCapitalIncome
  let ubiPer := acc.ubi / x.population
  let share (rel : Float) := if wealthWeights > 0 then rel / wealthWeights else 0
  -- (D2) the budget-balancing transfer is a proportional rebate (or surcharge) on market income
  let marketBase := acc.wageBill + acc.capitalIncome - acc.depreciation
  let rebate := if marketBase > 0 then acc.lumpSum / marketBase else 0
  let income (wageIncome rel : Float) : Float :=
    (1 - p.fiscal.laborTax) * wageIncome + share rel * netCapital + ubiPer +
      rebate * (wageIncome + share rel * (acc.capitalIncome - acc.depreciation))
  let mut incomes : Array (Float × Float) := #[(owners, income 0 p.population.ownerRelativeWealth)]
  for i in [0:n] do
    let g := p.groups[i]!
    incomes := incomes.push (employed[i]!, income ws[i]! g.relativeWealth)
    incomes := incomes.push (unemployed[i]! + s.groups[i]!.mismatched,
      replacement p * s.groups[i]!.prevWage + income 0 g.relativeWealth)
  let period : Flows :=
    { exo := x, prod, tightness := θs, jobFinding := fs, wages := ws, hires, separations := seps,
      displaced, retrained, entrants, reallocIn, reallocOut, feasibleNext, automatedNext, profitable,
      accounts := acc, incomes, gini := gini incomes, interestRate := r }
  -- next state: labour (L5–L7)
  let groups' := (Array.range n).map fun i =>
    { employed := Spec.employmentStep employed[i]! hires[i]! seps[i]! displaced[i]! retiredE[i]!,
      unemployed := Spec.unemploymentStep unemployed[i]! hires[i]! seps[i]! entrants[i]!
        retrained[i]! reallocIn[i]! reallocOut[i]! retiredU[i]!,
      mismatched := Spec.mismatchStep s.groups[i]!.mismatched displaced[i]! retrained[i]!
        retiredM[i]!,
      feasible := feasibleNext[i]!, automated := automatedNext[i]!, prevWage := ws[i]! }
  -- next state: capital (K1, K2), irreversible investment
  let invest := acc.saving * dt
  let kDep := (1 - p.capital.depreciation * dt) * s.capital
  let cDep := (1 - p.aiCapital.depreciation * dt) * s.aiCapital
  let W' := kDep + x'.aiPrice * cDep + invest
  let (_, cTarget) := splitWealth p x' W' (groups'.map (·.employed)) automatedNext
  let investC := fclamp 0 invest (x'.aiPrice * (cTarget - cDep))
  return (period, { time := s.time + dt, capital := kDep + invest - investC,
                    aiCapital := cDep + investC / x'.aiPrice, groups := groups' })

/-- Annual output record (money values relative to initial output per adult). -/
structure YearRecord where
  year : Float
  capability : Float
  policyIntensity : Float
  hours : Float
  gdpPerAdult : Float
  consumptionPerAdult : Float
  unemploymentRate : Float
  /-- Unemployment that the current flow rates would sustain without displacement:
  `Σ_g L_g s_g/(s_g + f_g) / L`. -/
  frictionalUnemploymentRate : Float
  /-- Displaced workers not yet retrained, as a share of the labour force. -/
  structuralUnemploymentRate : Float
  unemploymentRateByGroup : Array Float
  /-- Annual wage per employed worker. -/
  wageByGroup : Array Float
  meanWage : Float
  laborForceShareByGroup : Array Float
  laborShare : Float
  capitalShare : Float
  aiCapitalShare : Float
  rentShare : Float
  gini : Float
  feasibleAutomation : Array Float
  automation : Array Float
  /-- Probability-weighted profitability of automation `π_g` (T4). -/
  profitability : Array Float
  interestRate : Float
  capitalPerAdult : Float
  aiCapitalValuePerAdult : Float
  /-- Gross investment (= saving) as a share of output. -/
  investmentShare : Float
  /-- Wealth `K + p_C C` relative to annual output. -/
  wealthToOutput : Float
  /-- Value of AI capital `p_C C` relative to annual output. -/
  aiCapitalToOutput : Float
  taxRevenueShare : Float
  ubiPerAdult : Float
  lumpSumPerAdult : Float
  deriving Lean.ToJson, Lean.FromJson, Repr, Inhabited

def record (p : Params) (cal : Calibration) (s : State) (per : Flows) : YearRecord :=
  let n := p.groups.size
  let x := per.exo
  let acc := per.accounts
  let N := x.population
  let u := cal.unit
  let lf := (Array.range n).map fun i =>
    s.groups[i]!.employed + s.groups[i]!.unemployed + s.groups[i]!.mismatched
  let lfTotal := lf.foldl (· + ·) 0
  let unemp := s.groups.foldl (fun a g => a + g.unemployed + g.mismatched) 0
  let mism := s.groups.foldl (· + ·.mismatched) 0
  let emp := s.groups.foldl (· + ·.employed) 0
  let frictional := (Array.range n).foldl (fun a i =>
    a + lf[i]! * Spec.flowSteadyStateUnemployment p.groups[i]!.separationRate per.jobFinding[i]!) 0
  { year := x.year, capability := x.capability, policyIntensity := x.policy, hours := x.hours,
    gdpPerAdult := acc.output / N / u,
    consumptionPerAdult := acc.consumption / N / u,
    unemploymentRate := unemp / lfTotal,
    frictionalUnemploymentRate := frictional / lfTotal,
    structuralUnemploymentRate := mism / lfTotal,
    unemploymentRateByGroup := (Array.range n).map fun i =>
      (s.groups[i]!.unemployed + s.groups[i]!.mismatched) / lf[i]!,
    wageByGroup := per.wages.map (· / u),
    meanWage := acc.wageBill / emp / u,
    laborForceShareByGroup := lf.map (· / lfTotal),
    laborShare := acc.laborShare, capitalShare := acc.capitalShare,
    aiCapitalShare := acc.aiShare, rentShare := acc.rentShare,
    gini := per.gini,
    feasibleAutomation := s.groups.map (·.feasible),
    automation := s.groups.map (·.automated),
    profitability := per.profitable,
    interestRate := per.interestRate,
    capitalPerAdult := s.capital / N / u,
    aiCapitalValuePerAdult := x.aiPrice * s.aiCapital / N / u,
    investmentShare := acc.saving / acc.output,
    wealthToOutput := (s.capital + x.aiPrice * s.aiCapital) / acc.output,
    aiCapitalToOutput := x.aiPrice * s.aiCapital / acc.output,
    taxRevenueShare := acc.taxRevenue / acc.output,
    ubiPerAdult := acc.ubi / N / u,
    lumpSumPerAdult := acc.lumpSum / N / u }

/-- Full simulation output: the calibration, all annual records, and the periods of all steps
(for tests). -/
structure Run where
  calibration : Calibration
  records : Array YearRecord
  periods : Array Flows
  states : Array State

/-- Run a parameter set: `years · stepsPerYear` steps, one record per calendar year (the first
step of each year), including the initial and final year. -/
def simulate (p : Params) : Run := Id.run do
  let (cal, s0) := initialState p
  let spy := p.simulation.stepsPerYear
  let steps := p.simulation.years * spy
  let mut s := s0
  let mut records := #[]
  let mut periods := #[]
  let mut states := #[]
  for k in [0:steps + 1] do
    let (per, s') := step p cal s
    if k % spy == 0 then records := records.push (record p cal s per)
    periods := periods.push per
    states := states.push s
    s := s'
  return { calibration := cal, records, periods, states }

end Polity.AiLabour
