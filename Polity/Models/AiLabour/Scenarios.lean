import Polity.Models.AiLabour.ValueChain.Model

/-!
# The scenarios of the model of AI and the labour market

The parameter sets the analysis runs, as Lean values. They are those of the study
chrisflav/ai-and-society (`scenarios/`), where `baseline` and the two back-tests are written by
its calibration (`ai-society calibrate`, from US data; method and report in its
`docs/calibration.md`) and every other scenario changes a few values of one of them. Here a
scenario that extends another is a record update of it, so that what it changes is all it says.

The calibration itself, a moment-matching search of about half an hour, is not run here: the
estimates are copied, and `Polity.Analyses.AiLabour` sets the moments it matched beside the data
series they come from.
-/

namespace Polity.AiLabour

/-- A scenario of the economy: what it assumes, and its parameters. -/
structure Scenario where
  id : String
  name : String
  /-- What it assumes, in a sentence or two. -/
  description : String
  params : Params

/-- The groups of a parameter set, each changed by the function of its position. -/
def Params.mapGroups (p : Params) (f : Nat → Group → Group) : Params :=
  { p with groups := p.groups.mapIdx fun i g => f i g }

/-- The calibrated baseline, United States 2025 (the study's `scenarios/baseline.json`). -/
def baseline : Params where
  simulation := { startYear := 2025, years := 50, stepsPerYear := 4 }
  production :=
    { capitalElasticity := 0.355782, taskElasticity := 0.7, skillElasticity := 1.4,
      tfpGrowth := 0.003, wealthToOutput := 3.339212 }
  capital := { depreciation := 0.036633 }
  aiCapital := { depreciation := 0.285727, priceDecline := 0.040853 }
  capability := { midpointYear := 2040.0, steepness := 0.2 }
  adoption := { speed := 0.094033, costSensitivity := 0.3 }
  savings := { rate := 0.272011, returnSensitivity := 0.5, maxRate := 0.4 }
  population :=
    { growth := 0.006036, ownerShare := 0.01, ownerRelativeWealth := 33.0, retirementRate := 0.0 }
  labourMarket :=
    { matchingElasticity := 0.5, bargainingPower := 0.5, jobFindingRate := 5.531089,
      discountRate := 0.04, homeProduction := 0.15, displacementIntensity := 0.5,
      retrainingRate := 0.5, reallocationRate := 0.2 }
  fiscal :=
    { laborTax := 0.3, capitalTax := 0.25, govConsumptionShare := 0.2,
      unemploymentReplacement := 0.4 }
  policy :=
    { startYear := 2027.0, phaseInYears := 5.0, aiTax := 0.0, ubiShare := 0.0,
      retrainingBoost := 1.0, retrainingCost := 0.5, hoursReduction := 0.0 }
  groups := #[
    { name := "routine", laborForceShare := 0.558616, entrantShare := 0.558616,
      taskShare := 0.341858, productivity := 1.0, productivityGrowth := 0.005648,
      aiAugmentation := 0.1, separationRate := 0.243982, initialAutomation := 0.177673,
      maxAutomation := 0.45, newTaskRate := 0.004, relativeWealth := 0.4 },
    { name := "nonroutine", laborForceShare := 0.441384, entrantShare := 0.441384,
      taskShare := 0.658142, productivity := 1.0, productivityGrowth := 0.005648,
      aiAugmentation := 0.15, separationRate := 0.127143, initialAutomation := 0.059224,
      maxAutomation := 0.4, newTaskRate := 0.006, relativeWealth := 1.0 }]

/-- The computerisation back-test, United States 1980–2024, with ICT capital as the AI capital
(the study's `scenarios/backtest/computerisation.json`). Calibrated to the 1980 economy, the path
of ICT capital, the growth of output per worker and the college share of 2015; the labour share,
wages by education and unemployment are left free. -/
def computerisation : Params where
  simulation := { startYear := 1980, years := 44, stepsPerYear := 4 }
  production :=
    { capitalElasticity := 0.328625, taskElasticity := 0.7, skillElasticity := 1.4,
      tfpGrowth := 0.003, wealthToOutput := 3.647474 }
  capital := { depreciation := 0.031897 }
  aiCapital := { depreciation := 0.22897, priceDecline := 0.052654 }
  capability := { midpointYear := 1975.043148, steepness := 0.13219 }
  adoption := { speed := 0.094033, costSensitivity := 0.3 }
  savings := { rate := 0.306489, returnSensitivity := 0.5, maxRate := 0.4 }
  population :=
    { growth := 0.011189, ownerShare := 0.01, ownerRelativeWealth := 33.0, retirementRate := 0.025 }
  labourMarket :=
    { matchingElasticity := 0.5, bargainingPower := 0.5, jobFindingRate := 6.392161,
      discountRate := 0.04, homeProduction := 0.15, displacementIntensity := 0.5,
      retrainingRate := 0.5, reallocationRate := 0.2 }
  fiscal :=
    { laborTax := 0.3, capitalTax := 0.25, govConsumptionShare := 0.2,
      unemploymentReplacement := 0.4 }
  policy :=
    { startYear := 2027.0, phaseInYears := 5.0, aiTax := 0.0, ubiShare := 0.0,
      retrainingBoost := 1.0, retrainingCost := 0.5, hoursReduction := 0.0 }
  groups := #[
    { name := "routine", laborForceShare := 0.814921, entrantShare := 0.624598,
      taskShare := 0.660377, productivity := 1.0, productivityGrowth := -0.001456,
      aiAugmentation := 0.1, separationRate := 0.577039, initialAutomation := 0.084985,
      maxAutomation := 0.23236, newTaskRate := 0.004, relativeWealth := 0.4 },
    { name := "nonroutine", laborForceShare := 0.185079, entrantShare := 0.375402,
      taskShare := 0.339623, productivity := 1.0, productivityGrowth := -0.001456,
      aiAugmentation := 0.15, separationRate := 0.288519, initialAutomation := 0.028328,
      maxAutomation := 0.077453, newTaskRate := 0.006, relativeWealth := 1.0 }]

/-- The back-test with a productivity trend of its own for college workers, estimated to match
the college premium of 2015 (the study's `scenarios/backtest/computerisation-sbtc.json`). -/
def computerisationSkillBias : Params where
  simulation := { startYear := 1980, years := 44, stepsPerYear := 4 }
  production :=
    { capitalElasticity := 0.324865, taskElasticity := 0.7, skillElasticity := 1.4,
      tfpGrowth := 0.003, wealthToOutput := 3.647474 }
  capital := { depreciation := 0.031897 }
  aiCapital := { depreciation := 0.22897, priceDecline := 0.052654 }
  capability := { midpointYear := 1975.06379, steepness := 0.124509 }
  adoption := { speed := 0.094033, costSensitivity := 0.3 }
  savings := { rate := 0.297763, returnSensitivity := 0.5, maxRate := 0.4 }
  population :=
    { growth := 0.011189, ownerShare := 0.01, ownerRelativeWealth := 33.0, retirementRate := 0.025 }
  labourMarket :=
    { matchingElasticity := 0.5, bargainingPower := 0.5, jobFindingRate := 6.392161,
      discountRate := 0.04, homeProduction := 0.15, displacementIntensity := 0.5,
      retrainingRate := 0.5, reallocationRate := 0.2 }
  fiscal :=
    { laborTax := 0.3, capitalTax := 0.25, govConsumptionShare := 0.2,
      unemploymentReplacement := 0.4 }
  policy :=
    { startYear := 2027.0, phaseInYears := 5.0, aiTax := 0.0, ubiShare := 0.0,
      retrainingBoost := 1.0, retrainingCost := 0.5, hoursReduction := 0.0 }
  groups := #[
    { name := "routine", laborForceShare := 0.814921, entrantShare := 0.757614,
      taskShare := 0.652176, productivity := 1.0, productivityGrowth := -0.009994,
      aiAugmentation := 0.1, separationRate := 0.575874, initialAutomation := 0.085814,
      maxAutomation := 0.236586, newTaskRate := 0.004, relativeWealth := 0.4 },
    { name := "nonroutine", laborForceShare := 0.185079, entrantShare := 0.242386,
      taskShare := 0.347824, productivity := 1.0, productivityGrowth := 0.04475,
      aiAugmentation := 0.15, separationRate := 0.287937, initialAutomation := 0.028605,
      maxAutomation := 0.078862, newTaskRate := 0.006, relativeWealth := 1.0 }]

/-- Fast AI: capability reaches half its ceiling in 2031 and rises steeply, AI can eventually
do most tasks of both groups (75% of routine, 70% of non-routine), firms adopt 3.2 times as
fast as the median past technology (0.30 against 0.094), and AI capital gets 10% cheaper a year instead of the 4%
measured for ICT in 2010–2024. -/
def fastAi : Params :=
  let p := { baseline with
    capability := { midpointYear := 2031, steepness := 0.45 },
    adoption := { baseline.adoption with speed := 0.30 },
    aiCapital := { baseline.aiCapital with priceDecline := 0.10 } }
  p.mapGroups fun i g => { g with maxAutomation := if i == 0 then 0.75 else 0.70 }

/-- The baseline path of capability, adopted slowly (an average lag of about 25 years) and only
where AI is clearly cheaper than labour. -/
def slowAdoption : Params :=
  { baseline with adoption := { speed := 0.04, costSensitivity := 0.15 } }

/-- The baseline with more new labour-intensive tasks: 1.5% of the tasks a year in both groups,
against 0.4% (routine) and 0.6% (non-routine). -/
def newTasks : Params :=
  baseline.mapGroups fun _ g => { g with newTaskRate := 0.015 }

/-- Fast AI with retraining from 2027: displaced workers retrain, and the unemployed move to the
better-paid group, three times as fast; the state pays half a mean annual wage for each worker
it moves. -/
def fastAiRetraining : Params :=
  { fastAi with
    policy := { fastAi.policy with retrainingBoost := 3.0, retrainingCost := 0.5 } }

/-- Fast AI with a 30% tax on the net income of AI capital and a basic income of 10% of output
per adult, phased in over 2027–2032; the transfer that balances the budget closes any gap. -/
def fastAiTaxUbi : Params :=
  { fastAi with policy := { fastAi.policy with aiTax := 0.30, ubiShare := 0.10 } }

/-- Fast AI with 10% shorter hours per worker, phased in over 2027–2032. -/
def fastAiWorkingTime : Params :=
  { fastAi with policy := { fastAi.policy with hoursReduction := 0.10 } }

/-- A limiting case, not a forecast: AI can eventually do every task, no new tasks appear, and
adoption is fast; over 75 years. -/
def fullAutomation : Params :=
  let p := { baseline with
    simulation := { baseline.simulation with years := 75 },
    capability := { midpointYear := 2031, steepness := 0.45 },
    adoption := { baseline.adoption with speed := 0.30 } }
  p.mapGroups fun _ g => { g with maxAutomation := 1.0, newTaskRate := 0.0 }

/-- The scenarios the analysis compares, in the order of its figures. -/
def scenarios : Array Scenario := #[
  { id := "baseline", name := "Baseline", params := baseline,
    description := "Calibrated to the United States; AI capability half way to its ceiling in \
      2040, adoption at the median speed of past technologies, new tasks at the pace of recent \
      decades, no new policy." },
  { id := "fast-ai", name := "Fast AI", params := fastAi,
    description := "Capability half way in 2031, most tasks eventually automatable, adoption \
      3.2 times as fast, AI capital 10% cheaper each year." },
  { id := "slow-adoption", name := "Slow adoption", params := slowAdoption,
    description := "The baseline capability, adopted slowly and only where clearly cheaper." },
  { id := "new-tasks", name := "Many new tasks", params := newTasks,
    description := "The baseline with new labour-intensive tasks at 1.5% of the tasks a \
      year, against 0.4% and 0.6%." },
  { id := "fast-ai-retraining", name := "Fast AI, retraining", params := fastAiRetraining,
    description := "Fast AI with retraining and moves between groups three times as fast." },
  { id := "fast-ai-ai-tax-ubi", name := "Fast AI, AI tax and basic income",
    params := fastAiTaxUbi,
    description := "Fast AI with a 30% AI tax and a basic income of 10% of output per adult." },
  { id := "fast-ai-working-time", name := "Fast AI, shorter hours", params := fastAiWorkingTime,
    description := "Fast AI with 10% shorter hours." },
  { id := "full-automation", name := "Full automation", params := fullAutomation,
    description := "A limiting case: everything automatable, no new tasks." }]

def scenario? (id : String) : Option Scenario := scenarios.find? (·.id == id)

/-! ## Value chain -/

namespace ValueChain

/-- The central value chain: compute scarce at first (markup 150%, falling to 30% with a
half-life of four years), three frontier providers whose markup open-weight models cap as they
close the gap, competitive intermediaries that firms could bypass, and adopting firms that pass
a rising share of their gain on to prices. Every value is provisional, set from the evidence of
the study's `docs/value-capture.md`, not calibrated. -/
def central : Params where
  costShares := { compute := 0.5, provider := 0.2, intermediary := 0.3 }
  compute := { markup := { initial := 1.5, final := 0.3, halfLife := 4 } }
  providers :=
    { number := .const 3, fixedCostShare := 0.0005,
      openWeightPremium := { initial := 1.0, final := 0.2, halfLife := 5 },
      openWeightShare := { initial := 0.2, final := 0.35, halfLife := 5 } }
  intermediaries := { number := .const 8, inHousePremium := 0.3 }
  adopters := { passThrough := { initial := 0.5, final := 0.7, halfLife := 5 } }
  discountRate := 0.03

/-- One or two frontier providers, open-weight models far behind (premium 200%, 5% of use), and
twice the spending on training and research. -/
def concentratedProviders : Params :=
  { central with
    providers :=
      { number := .const 1.5, fixedCostShare := 0.001, openWeightPremium := .const 2.0,
        openWeightShare := .const 0.05 } }

/-- Eight comparable providers, and open-weight models that close the gap within a few years and
carry most use. -/
def commoditisedModels : Params :=
  { central with
    providers :=
      { central.providers with
        number := .const 8,
        openWeightPremium := { initial := 0.3, final := 0.02, halfLife := 3 },
        openWeightShare := { initial := 0.3, final := 0.7, halfLife := 4 } } }

/-- Chips, data centres and power stay scarce: the compute markup starts at 300% and falls only
to 150%, and compute is a larger part of the cost. -/
def computeBottleneck : Params :=
  { central with
    costShares := { compute := 0.6, provider := 0.15, intermediary := 0.25 },
    compute := { markup := { initial := 3.0, final := 1.5, halfLife := 8 } } }

/-- A few platforms control the distribution of AI services and cannot easily be bypassed. -/
def platformIntermediaries : Params :=
  { central with intermediaries := { number := .const 1.2, inHousePremium := 2.0 } }

/-- Competitive adopting sectors: 80% of their gain passed on at once, rising to all of it. -/
def strongPassThrough : Params :=
  { central with adopters := { passThrough := { initial := 0.8, final := 1.0, halfLife := 2 } } }

/-- Concentrated adopting sectors that keep most of their gain. -/
def weakPassThrough : Params :=
  { central with adopters := { passThrough := { initial := 0.1, final := 0.2, halfLife := 10 } } }

/-- One provider without open-weight competition, cheap compute, and half of the adopters' gain
passed on. -/
def monopolyProvider : Params :=
  { central with
    compute := { markup := .const 0.3 },
    providers :=
      { central.providers with
        number := .const 1, openWeightPremium := .const 100, openWeightShare := .const 0 },
    adopters := { passThrough := .const 0.5 } }

/-- Monopolies at every layer: scarce compute (markup 200%), one provider, one platform. -/
def concentratedChain : Params :=
  { central with
    compute := { markup := .const 2.0 },
    providers :=
      { central.providers with
        number := .const 1, openWeightPremium := .const 100, openWeightShare := .const 0 },
    intermediaries := { number := .const 1, inHousePremium := 100 } }

/-- The same chain with linear instead of constant-elasticity demand for AI services. -/
def Params.linear (p : Params) : Params := { p with demand := some "linear" }

/-- A value-chain scenario: the chain, and the economy it runs on. -/
structure Scenario where
  id : String
  name : String
  economy : String
  params : Params

def scenarios : Array Scenario := #[
  { id := "central", name := "Central", economy := "fast-ai", params := central },
  { id := "central-baseline", name := "Central, baseline economy", economy := "baseline",
    params := central },
  { id := "concentrated-providers", name := "Concentrated providers", economy := "fast-ai",
    params := concentratedProviders },
  { id := "commoditised-models", name := "Commoditised models", economy := "fast-ai",
    params := commoditisedModels },
  { id := "compute-bottleneck", name := "Compute bottleneck", economy := "fast-ai",
    params := computeBottleneck },
  { id := "platform-intermediaries", name := "Platform intermediaries", economy := "fast-ai",
    params := platformIntermediaries },
  { id := "strong-pass-through", name := "Strong pass-through", economy := "fast-ai",
    params := strongPassThrough },
  { id := "weak-pass-through", name := "Weak pass-through", economy := "fast-ai",
    params := weakPassThrough },
  { id := "automation-central", name := "Central, full automation", economy := "full-automation",
    params := central },
  { id := "automation-monopoly-provider", name := "Monopoly provider, full automation",
    economy := "full-automation", params := monopolyProvider },
  { id := "automation-concentrated-chain", name := "Monopolies at every layer, full automation",
    economy := "full-automation", params := concentratedChain },
  { id := "automation-strong-pass-through", name := "Strong pass-through, full automation",
    economy := "full-automation", params := strongPassThrough },
  { id := "automation-weak-pass-through", name := "Weak pass-through, full automation",
    economy := "full-automation", params := weakPassThrough },
  { id := "central-linear-demand", name := "Central, linear demand", economy := "fast-ai",
    params := central.linear },
  { id := "concentrated-providers-linear-demand", name := "Concentrated providers, linear demand",
    economy := "fast-ai", params := concentratedProviders.linear },
  { id := "automation-central-linear-demand", name := "Central, full automation, linear demand",
    economy := "full-automation", params := central.linear },
  { id := "automation-monopoly-provider-linear-demand",
    name := "Monopoly provider, full automation, linear demand", economy := "full-automation",
    params := monopolyProvider.linear }]

def scenario? (id : String) : Option Scenario := scenarios.find? (·.id == id)

end ValueChain

end Polity.AiLabour
