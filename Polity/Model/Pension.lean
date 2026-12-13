import Polity.Model.Reform

/-!
# Pension systems

What a pension costs depends on how it is paid for. A pay-as-you-go scheme pays today's pensions
out of today's contributions, so the "return" on a contribution is the growth of the wage bill
that pays the pension back. A funded scheme invests the contributions, so it earns the return of
the capital market. Many states top up either kind with taxes.

The figures here have no provider API: contribution rates and tax shares are taken from
publications, investment returns from the funds' and the OECD's reports. Each one cites where it
was taken from. The series that do have an API (spending, income of the old, assets) are
indicators like any other.
-/

namespace Polity

open Lean

/-- How a pension scheme is paid for. -/
inductive Financing where
  /-- Contributions pay the current pensions; the return is the growth of the wage bill. -/
  | payAsYouGo
  /-- Contributions are invested by private pension funds or insurers. -/
  | funded
  /-- A public buffer or reserve fund invests the surplus of a public scheme. -/
  | reserveFund
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- Mandatory pension contributions in a country, in percent of the gross wage. -/
structure ContributionRate where
  country : String
  year : Nat
  /-- To public schemes, mostly pay-as-you-go. -/
  publicRate : Float
  /-- To mandatory or quasi-mandatory private, funded schemes. -/
  privateRate : Float
  /-- The total at average earnings, after contribution ceilings. -/
  effective : Float
  source : Link
  deriving Repr, Inhabited, ToJson, FromJson

/-- The average annual real return a pension scheme earned. -/
structure RealReturn where
  id : String
  country : String
  scheme : String
  financing : Financing
  /-- Average annual return above inflation, in percent. -/
  value : Float
  /-- The years averaged over (`2005–2024`). -/
  period : String
  /-- How it was measured, where that matters for comparing it. -/
  note : Option String := none
  source : Link
  deriving Repr, Inhabited, ToJson, FromJson

/-- The part of a public pension scheme paid from general taxes rather than contributions. -/
structure TaxFinancing where
  country : String
  /-- The scheme the share is of: the shares differ in scope. -/
  scheme : String
  year : Nat
  /-- In percent of the scheme's spending or revenue. -/
  share : Float
  note : String
  source : Link
  deriving Repr, Inhabited, ToJson, FromJson

/-- One year of a statutory pension scheme's accounts, in billions of the national currency. -/
structure PensionAccounts where
  country : String
  year : Nat
  /-- Money from the state budget: grants and the contributions the state pays for others. -/
  stateFunds : Float
  /-- Contributions, including those the state pays. -/
  contributions : Float
  expenditure : Float
  source : Link
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
