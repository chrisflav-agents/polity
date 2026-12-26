import Polity.Data.Crisis
import Polity.Data.Indicator

/-!
# Reforms and events

A reform is a dated change of policy — a law taking effect, a programme starting. Events that are
not policy (reunification, a pandemic) are recorded the same way, since they explain breaks in
series just as much. Each names the indicators it was expected to move, which is what the
evaluation looks at first.

A reform still to come is recorded before it takes effect, with what is expected of it: the
direction each indicator should move, by when, and who says so. Its evaluation trend is then frozen
on the data available today (`Polity.Baseline`), so that the expectation can be checked later
against a comparison fixed in advance.
-/

namespace Polity

open Lean

inductive ReformKind where
  /-- A statute taking effect. -/
  | law
  /-- A policy or programme without a statute of its own. -/
  | policy
  /-- Something that happened to the state rather than something it decided. -/
  | event
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- How far a measure has come. -/
inductive ReformStatus where
  /-- Announced or agreed by the government, no bill in parliament yet. -/
  | proposed
  /-- A bill before parliament. -/
  | inParliament
  /-- Passed or decreed, not yet in effect. -/
  | enacted
  /-- In effect (or, for an event, happened). -/
  | inForce
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

inductive Direction where
  | up
  | down
  /-- Expected to move, in a direction that is disputed. -/
  | unclear
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- What someone expects a reform to do to one indicator, written down before it can be seen. -/
structure Expectation where
  /-- An indicator id, or the id of one of the reform's `Comparison`s. -/
  indicator : String
  direction : Direction
  /-- The size expected, in words (`€10 billion a year less revenue`). -/
  size : Option String := none
  /-- Years after the reform took effect by which the change should show. -/
  horizon : Nat
  /-- Who expects it, and why. A claim no one is quoted for begins "Polity's reading:". -/
  claim : String
  source : Option Link := none
  /-- Further sources of the claim, when it quotes more than one side. -/
  moreSources : Array Link := #[]
  deriving Repr, Inhabited, ToJson, FromJson

/-- A group a reform targets read against a similar group it leaves alone: the bottom of the
earnings distribution against the middle for a minimum wage. What moves both is taken out; what
moves only the targeted group remains. -/
structure Comparison where
  /-- Stable identifier, unique within the reform. -/
  id : String
  /-- The indicator of the group the reform targets. -/
  treated : String
  /-- The indicator of the comparison group. -/
  control : String
  label : String
  description : String
  deriving Repr, Inhabited, ToJson, FromJson

structure Reform where
  /-- Stable identifier, unique within the country (`minimum-wage-2015`). -/
  id : String
  /-- ISO 3166-1 alpha-2 code of the country. -/
  country : String
  title : String
  /-- The title in the country's language, as it is known there. -/
  nativeTitle : String
  /-- The date the measure took or takes effect, ISO 8601 (`2015-01-01`). -/
  date : String
  /-- When the measure became known in its final form, if well before it took effect: from then
  on people can adjust to it, so the trend is fitted to the years before. -/
  announced : Option String := none
  status : ReformStatus := .inForce
  kind : ReformKind
  category : Category
  summary : String
  /-- Ids of the indicators the measure was expected to affect. -/
  indicators : Array String
  links : Array Link := #[]
  expectations : Array Expectation := #[]
  comparisons : Array Comparison := #[]
  /-- What makes an event a crisis, if it is one by the rule of its domain. -/
  crisis : Option Crisis := none
  /-- Whether the event moves every series of its years, not only its `indicators`: a recession
  or a pandemic that closes much of the economy. It then overlaps every reading in its window. -/
  economyWide : Bool := false
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
