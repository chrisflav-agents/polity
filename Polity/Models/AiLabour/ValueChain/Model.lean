import Polity.Models.AiLabour.Model
import Polity.Models.AiLabour.ValueChain.Spec
import Polity.Models.AiLabour.ValueChain.Params

/-!
# Value chain: who captures the AI surplus

The value-chain block (chrisflav/ai-and-society, `docs/model.md`, section 13) runs the economy of a scenario twice: as
specified (AI scenario) and without AI progress (counterfactual: no new automatable tasks, no
augmentation). The difference gives the AI gain in the competitive benchmark, in which every
layer of the value chain sells at cost. The block then prices AI services through the chain —
compute and energy, model providers, intermediaries — with markups set by market structure and
open-weight competition, scales AI use down along the demand curve, and splits the resulting
surplus between workers, the three layers, the owners of the adopting firms and consumers.
-/

namespace Polity.AiLabour.ValueChain

open Polity.AiLabour.ValueChain.Spec (Chain Split)

/-- (V5) Cournot markup over marginal cost with `n` symmetric firms facing demand elasticity
`ε`: Lerner index `L = min(1/(n ε), L̄)`, markup `μ = L / (1 − L)`. -/
def cournotMarkup (n ε : Float) : Float :=
  let L := min maxLerner (1 / (max n 1 * ε))
  L / (1 - L)

/-- (V7) AI use relative to the competitive benchmark at delivered price `m`, `q = m^{−ε}`. -/
def aiUse (ε m : Float) : Float := Float.exp (-ε * Float.log m)

/-- (V7) Deadweight loss per unit of competitive AI spending at delivered price `m` with
constant-elasticity demand `Q(P) = Q* P^{−ε}`: the area under the demand curve between `1` and
`m` minus the rents `(m − 1) Q(m)` it transfers, `∫₁^m P^{−ε} dP − (m − 1) m^{−ε}`. -/
def deadweightLoss (ε m : Float) : Float :=
  let area := if (1 - ε).abs < 1e-9 then Float.log m
    else (Float.exp ((1 - ε) * Float.log m) - 1) / (1 - ε)
  area - (m - 1) * aiUse ε m

/-- (V7′) AI use relative to the competitive benchmark at delivered price `m` with linear demand
through the competitive point `(Q*, 1)` whose surplus above the competitive cost equals that of
the constant-elasticity curve with elasticity `ε`, `Q*/(ε − 1)`. Its choke price is
`P̄ = 1 + 2/(ε − 1)`, so `q = max(0, 1 − (m − 1)(ε − 1)/2)`. -/
def aiUseLinear (ε m : Float) : Float := max 0 (1 - (m - 1) * (ε - 1) / 2)

/-- (V7′) Deadweight loss per unit of competitive AI spending at delivered price `m` with the
linear demand of `aiUseLinear`: the triangle `(m − 1)(1 − q)/2` below the choke price, all of
the surplus `1/(ε − 1)` above it. -/
def deadweightLossLinear (ε m : Float) : Float :=
  if aiUseLinear ε m > 0 then (m - 1) * (1 - aiUseLinear ε m) / 2 else 1 / (ε - 1)

/-- The economy without AI progress: nothing beyond the initially automated tasks becomes
automatable and AI does not augment labour. -/
def counterfactual (p : AiLabour.Params) : AiLabour.Params :=
  { p with groups := p.groups.map fun g =>
      { g with maxAutomation := g.initialAutomation, aiAugmentation := 0 } }

/-- (V6) Demand elasticity implied by a year of the economy: constant-elasticity demand
`Q(P) = Q* P^{−ε}` for AI services whose surplus above the competitive cost, `Q*/(ε − 1)`, equals
the gain in net output `ΔY*`, so `ε = 1 + Q*/ΔY*`. `none` while there is no gain yet. -/
def impliedElasticity (gain qStar : Float) : Option Float :=
  if gain > 0 && qStar > 0 then some (1 + qStar / gain) else none

/-- (V5) The chain's cost shares and markups at time `τ`, for demand elasticity `ε`. -/
def chain (vc : Params) (ε τ : Float) : Chain Float :=
  let μM := min (cournotMarkup (vc.providers.number.at τ) ε) (vc.providers.openWeightPremium.at τ)
  let μI := min (cournotMarkup (vc.intermediaries.number.at τ) ε) vc.intermediaries.inHousePremium
  { computeCost := vc.costShares.compute, providerCost := vc.costShares.provider,
    intermediaryCost := vc.costShares.intermediary,
    computeMarkup := vc.compute.markup.at τ, providerMarkup := μM, intermediaryMarkup := μI,
    openShare := vc.providers.openWeightShare.at τ }

/-- Annual record of the value-chain block. All money values are shares of the output of the
AI scenario in that year. -/
structure YearRecord where
  year : Float
  /-- `ε`: demand elasticity for AI services (V6). -/
  demandElasticity : Float
  /-- `ΔY*`: gain in net output (output minus depreciation) over the counterfactual, in the
  competitive benchmark. -/
  outputGain : Float
  /-- `ΔWB*`: gain in the wage bill over the counterfactual, competitive benchmark. -/
  wageGain : Float
  /-- `Q*`: spending on AI services in the competitive benchmark (AI-capital rentals above the
  counterfactual). -/
  competitiveAiSpending : Float
  /-- `m Q`: spending on AI services at chain prices. -/
  aiSpending : Float
  /-- `m − 1`: markup of the delivered price over the competitive cost. -/
  deliveredMarkup : Float
  /-- `q`: AI use relative to the competitive benchmark. -/
  aiUse : Float
  computeMarkup : Float
  providerMarkup : Float
  intermediaryMarkup : Float
  openWeightShare : Float
  passThrough : Float
  /-- Deadweight loss of the chain's markups. -/
  deadweightLoss : Float
  /-- Fixed costs of the frontier providers. -/
  fixedCost : Float
  /-- `S`: AI surplus. -/
  surplus : Float
  workers : Float
  compute : Float
  providers : Float
  intermediaries : Float
  /-- Owners of the adopting firms. -/
  owners : Float
  /-- Consumers, through lower prices. -/
  consumers : Float
  deriving Lean.ToJson, Lean.FromJson, Repr, Inhabited

/-- Present values (discounted to the start year, in model units) of the surplus and its parts
over the horizon, and the shares of the surplus they imply. -/
structure Summary where
  discountRate : Float
  surplus : Float
  workers : Float
  compute : Float
  providers : Float
  intermediaries : Float
  owners : Float
  consumers : Float
  workersShare : Float
  computeShare : Float
  providersShare : Float
  intermediariesShare : Float
  ownersShare : Float
  consumersShare : Float
  /-- The group with the largest present value. -/
  largest : String
  deriving Lean.ToJson, Lean.FromJson, Repr, Inhabited

/-- The split of one year in model units, together with its record. -/
structure Year where
  split : Split Float
  record : YearRecord
  deriving Inhabited

/-- Gain in net output, and AI spending, over the counterfactual in the competitive benchmark. -/
def gains (ai base : AiLabour.Flows) : Float × Float :=
  let a := ai.accounts
  let b := base.accounts
  ((a.output - a.depreciation) - (b.output - b.depreciation), max 0 (a.rentC - b.rentC))

/-- (V6–V9) Value chain in one year, from the periods of the AI scenario and the counterfactual
at the same time `τ`. -/
def year (vc : Params) (ε τ yr : Float) (ai base : AiLabour.Flows) : Year :=
  let Y := ai.accounts.output
  let (gain, qStar) := gains ai base
  let wageGain := ai.accounts.wageBill - base.accounts.wageBill
  let c := chain vc ε τ
  let m := c.deliveredPrice
  let q := if vc.linearDemand then aiUseLinear ε m else aiUse ε m
  let Q := q * qStar
  let dwl := (if vc.linearDemand then deadweightLossLinear ε m else deadweightLoss ε m) * qStar
  let fixed := vc.providers.number.at τ * vc.providers.fixedCostShare * Y
  let ρ := vc.adopters.passThrough.at τ
  -- (V8) the markups shrink the gain by the deadweight loss; the wage gain shrinks in proportion
  let retained := if gain > 0 then fclamp 0 1 (1 - dwl / gain) else 1
  let split : Split Float :=
    { surplus := gain - dwl - fixed,
      workers := retained * wageGain,
      compute := c.computeRent * Q,
      providers := c.providerRent * Q - fixed,
      intermediaries := c.intermediaryRent * Q,
      passThrough := ρ }
  let rec_ : YearRecord :=
    { year := yr, demandElasticity := ε, outputGain := gain / Y, wageGain := wageGain / Y,
      competitiveAiSpending := qStar / Y, aiSpending := m * Q / Y, deliveredMarkup := m - 1,
      aiUse := q, computeMarkup := c.computeMarkup, providerMarkup := c.providerMarkup,
      intermediaryMarkup := c.intermediaryMarkup, openWeightShare := c.openShare,
      passThrough := ρ, deadweightLoss := dwl / Y, fixedCost := fixed / Y,
      surplus := split.surplus / Y, workers := split.workers / Y, compute := split.compute / Y,
      providers := split.providers / Y, intermediaries := split.intermediaries / Y,
      owners := split.owners / Y, consumers := split.consumers / Y }
  { split, record := rec_ }

/-- Output of the value-chain block. -/
structure Run where
  economy : AiLabour.Run
  counterfactual : AiLabour.Run
  years : Array Year
  summary : Summary

/-- Present values and shares of a list of years (annual, discounted at `d` from year 0). -/
def summarize (d : Float) (years : Array Year) : Summary := Id.run do
  let mut pv : Array Float := Array.replicate 7 0
  for i in [0:years.size] do
    let s := years[i]!.split
    let w := Float.exp (-Float.log (1 + d) * i.toFloat)
    let parts := #[s.surplus, s.workers, s.compute, s.providers, s.intermediaries, s.owners,
      s.consumers]
    pv := (Array.range 7).map fun j => pv[j]! + w * parts[j]!
  let S := pv[0]!
  let share (x : Float) := if S.abs > 0 then x / S else 0
  let names := #["workers", "compute", "providers", "intermediaries", "owners", "consumers"]
  let mut best := 1
  for j in [2:7] do
    if pv[j]! > pv[best]! then best := j
  return { discountRate := d, surplus := S, workers := pv[1]!, compute := pv[2]!,
           providers := pv[3]!, intermediaries := pv[4]!, owners := pv[5]!, consumers := pv[6]!,
           workersShare := share pv[1]!, computeShare := share pv[2]!,
           providersShare := share pv[3]!, intermediariesShare := share pv[4]!,
           ownersShare := share pv[5]!, consumersShare := share pv[6]!,
           largest := names[best - 1]! }

/-- Run the economy and its counterfactual and evaluate the value chain once per year. Years
without an AI gain yet (V6 undefined) use the elasticity of the nearest later year that has one
(`2` if none has). -/
def simulate (p : AiLabour.Params) (vc : Params) : Run := Id.run do
  let ai := AiLabour.simulate p
  let base := AiLabour.simulate (counterfactual p)
  let spy := p.simulation.stepsPerYear
  let n := ai.records.size
  let raw := (Array.range n).map fun j =>
    let (gain, qStar) := gains ai.periods[j * spy]! base.periods[j * spy]!
    impliedElasticity gain qStar
  let mut eps := Array.replicate n 2.0
  let mut next := 2.0
  for i in [0:n] do
    let j := n - 1 - i
    if let some e := raw[j]! then next := e
    eps := eps.set! j next
  let years := (Array.range n).map fun j =>
    year vc eps[j]! j.toFloat ai.records[j]!.year ai.periods[j * spy]! base.periods[j * spy]!
  return { economy := ai, counterfactual := base, years,
           summary := summarize vc.discountRate years }

end Polity.AiLabour.ValueChain
