/-!
# Value chain: scalar-generic equations

The pricing and surplus-accounting equations of the value-chain block (equations V1–V9 of
chrisflav/ai-and-society, `docs/model.md`, section 13), stated once for an arbitrary scalar
type `α`. The simulator uses them at `Float`; the study's `AiSocietyProofs.ValueChain` proves
the identities for every field.

Prices are per unit of AI services, in units of the *competitive delivered cost*: if every
layer priced at marginal cost, a unit of AI services would cost `1`, made up of the cost shares
`θ_H` (compute and energy), `θ_M` (the model provider's own variable costs) and `θ_I` (the
intermediary's own variable costs), `θ_H + θ_M + θ_I = 1`.
-/

namespace Polity.AiLabour.ValueChain.Spec

variable {α : Type} [Add α] [Sub α] [Mul α] [Div α] [OfNat α 1]

/-- Cost shares and markups of the value chain in one period. -/
structure Chain (α : Type) where
  /-- `θ_H`: share of compute and energy in the competitive delivered cost. -/
  computeCost : α
  /-- `θ_M`: share of the model provider's own variable costs (serving, staff). -/
  providerCost : α
  /-- `θ_I`: share of the intermediary's own variable costs (integration, sales, support). -/
  intermediaryCost : α
  /-- `μ_H`: markup of compute and energy over their cost. -/
  computeMarkup : α
  /-- `μ_M`: markup of the providers of closed (proprietary) models. -/
  providerMarkup : α
  /-- `μ_I`: markup of intermediaries. -/
  intermediaryMarkup : α
  /-- `ω`: share of AI services built on open-weight models (no provider markup). -/
  openShare : α
  deriving Inhabited

namespace Chain

variable (c : Chain α)

/-- (V1) Price of the compute in one unit of AI services, `(1 + μ_H) θ_H`. -/
def computePrice : α := (1 + c.computeMarkup) * c.computeCost

/-- (V2) Price of the model input of one unit for a closed model,
`(1 + μ_M)((1 + μ_H) θ_H + θ_M)`. -/
def closedModelPrice : α := (1 + c.providerMarkup) * (c.computePrice + c.providerCost)

/-- (V2) Cost of the model input of one unit for a self-hosted open-weight model,
`(1 + μ_H) θ_H + θ_M`. -/
def openModelPrice : α := c.computePrice + c.providerCost

/-- Average model-input price, weighted by the open-weight share. -/
def modelPrice : α := (1 - c.openShare) * c.closedModelPrice + c.openShare * c.openModelPrice

/-- (V3) Delivered price of one unit of AI services, `m = (1 + μ_I)(p_M + θ_I)`. -/
def deliveredPrice : α := (1 + c.intermediaryMarkup) * (c.modelPrice + c.intermediaryCost)

/-- (V4) Rent of compute and energy per unit, `μ_H θ_H`. -/
def computeRent : α := c.computeMarkup * c.computeCost

/-- (V4) Margin of closed-model providers per unit (before fixed costs),
`(1 − ω) μ_M ((1 + μ_H) θ_H + θ_M)`. -/
def providerRent : α :=
  (1 - c.openShare) * c.providerMarkup * (c.computePrice + c.providerCost)

/-- (V4) Margin of intermediaries per unit, `μ_I (p_M + θ_I)`. -/
def intermediaryRent : α := c.intermediaryMarkup * (c.modelPrice + c.intermediaryCost)

end Chain

/-- The AI surplus of one period and the parts of it that are determined directly; the gain of
the adopting firms is the remainder (V8). -/
structure Split (α : Type) where
  /-- `S`: total AI surplus. -/
  surplus : α
  /-- `S_W`: change of the wage bill. -/
  workers : α
  /-- `S_H`: rents of compute and energy. -/
  compute : α
  /-- `S_M`: profits of model providers (margins minus fixed costs). -/
  providers : α
  /-- `S_I`: profits of intermediaries. -/
  intermediaries : α
  /-- `ρ`: rate at which adopting firms pass their net gain on to prices. -/
  passThrough : α
  deriving Inhabited

namespace Split

variable (s : Split α)

/-- (V8) Net gain of the adopting firms: what is left of the surplus after workers and the
AI value chain, `A = S − S_W − S_H − S_M − S_I`. -/
def adopters : α := s.surplus - s.workers - s.compute - s.providers - s.intermediaries

/-- (V9) Consumers' gain through lower prices, `S_C = ρ A`. -/
def consumers : α := s.passThrough * s.adopters

/-- (V9) Gain retained by the owners of the adopting firms, `S_O = (1 − ρ) A`. -/
def owners : α := (1 - s.passThrough) * s.adopters

/-- Shares of the surplus. -/
def workersShare : α := s.workers / s.surplus
def computeShare : α := s.compute / s.surplus
def providersShare : α := s.providers / s.surplus
def intermediariesShare : α := s.intermediaries / s.surplus
def ownersShare : α := s.owners / s.surplus
def consumersShare : α := s.consumers / s.surplus

end Split

end Polity.AiLabour.ValueChain.Spec
