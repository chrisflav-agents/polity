import Lean.Data.Json

/-!
# Value-chain parameters

Parameters of the value-chain block (chrisflav/ai-and-society, `docs/model.md`, section 13);
field names are the JSON keys under `"valueChain"` of that study's value-chain scenario files.
Times are in years since the start of the simulation. The scenarios are in
`Polity.Models.AiLabour.Scenarios`.
-/

namespace Polity.AiLabour.ValueChain

open Lean

/-- A parameter that moves from `initial` towards `final`, halving the remaining distance every
`halfLife` years: `x(τ) = x_∞ + (x_0 − x_∞) 2^{−τ / h}`. With `halfLife ≤ 0` it equals `final`
throughout. -/
structure Path where
  initial : Float
  final : Float
  halfLife : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Value of a path at time `τ`. -/
def Path.at (x : Path) (τ : Float) : Float :=
  if x.halfLife ≤ 0 then x.final
  else x.final + (x.initial - x.final) * Float.exp (-Float.log 2 * τ / x.halfLife)

/-- A constant path. -/
def Path.const (v : Float) : Path := { initial := v, final := v, halfLife := 0 }

/-- Cost shares of the competitive delivered cost of AI services (sum to one). -/
structure CostShares where
  /-- `θ_H`: compute and energy. -/
  compute : Float
  /-- `θ_M`: model providers' own variable costs. -/
  provider : Float
  /-- `θ_I`: intermediaries' own variable costs. -/
  intermediary : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Compute and energy layer (chips, data centres, power). -/
structure Compute where
  /-- `μ_H`: markup over cost (scarcity and market power of chip makers, clouds, power). -/
  markup : Path
  deriving FromJson, ToJson, Repr, Inhabited

/-- Model-provider layer. -/
structure Providers where
  /-- `N_M`: effective number of frontier providers (inverse Herfindahl index). -/
  number : Path
  /-- `f_M`: fixed cost (training, research) per frontier provider, as a share of output. -/
  fixedCostShare : Float
  /-- `g`: markup above the cost of self-hosting an open-weight model that users accept for the
  better closed model (the quality premium); caps the provider markup. -/
  openWeightPremium : Path
  /-- `ω`: share of AI services built on open-weight models. -/
  openWeightShare : Path
  deriving FromJson, ToJson, Repr, Inhabited

/-- Intermediary layer (application companies, software vendors, integrators). -/
structure Intermediaries where
  /-- `N_I`: effective number of competing intermediaries per market. -/
  number : Path
  /-- `h`: markup over cost at which adopting firms would rather build the service in-house or
  call the model directly; caps the intermediary markup. -/
  inHousePremium : Float
  deriving FromJson, ToJson, Repr, Inhabited

/-- Adopting sectors (firms that use AI services to produce other goods). -/
structure Adopters where
  /-- `ρ`: share of the adopting firms' net gain passed on to customers through lower prices. -/
  passThrough : Path
  deriving FromJson, ToJson, Repr, Inhabited

/-- A complete value-chain parameter set. -/
structure Params where
  costShares : CostShares
  compute : Compute
  providers : Providers
  intermediaries : Intermediaries
  adopters : Adopters
  /-- Discount rate for the present values of the surplus and its parts. -/
  discountRate : Float
  /-- Shape of the demand curve for AI services: `"isoelastic"` (default) or `"linear"` (a
  sensitivity check). -/
  demand : Option String := none
  deriving FromJson, ToJson, Repr, Inhabited

/-- Whether the scenario uses linear demand instead of the default constant-elasticity demand. -/
def Params.linearDemand (p : Params) : Bool := p.demand == some "linear"

/-- Largest Lerner index the Cournot markup rule may reach (keeps markups finite when
`N ε ≤ 1`). -/
def maxLerner : Float := 0.9

private def checkPath (name : String) (x : Path) (lo hi : Float) (errs : List String) :
    List String :=
  let ok := lo ≤ x.initial && x.initial ≤ hi && lo ≤ x.final && x.final ≤ hi
  if ok then errs else errs ++ [s!"{name}: initial and final must lie in [{lo}, {hi}]"]

/-- Basic sanity checks; returns the list of violations. -/
def Params.validate (p : Params) : List String := Id.run do
  let mut errs : List String := []
  let check (ok : Bool) (msg : String) (errs : List String) := if ok then errs else errs ++ [msg]
  let cs := p.costShares
  errs := check (cs.compute ≥ 0 && cs.provider ≥ 0 && cs.intermediary ≥ 0)
    "valueChain.costShares must be non-negative" errs
  errs := check ((cs.compute + cs.provider + cs.intermediary - 1).abs < 1e-6)
    "valueChain.costShares must sum to 1" errs
  errs := checkPath "valueChain.compute.markup" p.compute.markup 0 100 errs
  errs := checkPath "valueChain.providers.number" p.providers.number 1 1000 errs
  errs := checkPath "valueChain.providers.openWeightPremium" p.providers.openWeightPremium 0 100 errs
  errs := checkPath "valueChain.providers.openWeightShare" p.providers.openWeightShare 0 1 errs
  errs := checkPath "valueChain.intermediaries.number" p.intermediaries.number 1 1000 errs
  errs := checkPath "valueChain.adopters.passThrough" p.adopters.passThrough 0 1 errs
  errs := check (p.providers.fixedCostShare ≥ 0)
    "valueChain.providers.fixedCostShare must be non-negative" errs
  errs := check (p.intermediaries.inHousePremium ≥ 0)
    "valueChain.intermediaries.inHousePremium must be non-negative" errs
  errs := check (p.discountRate > -1) "valueChain.discountRate must exceed -1" errs
  errs := check (p.demand.all fun d => d == "isoelastic" || d == "linear")
    "valueChain.demand must be \"isoelastic\" or \"linear\"" errs
  return errs

end Polity.AiLabour.ValueChain
