import Polity.Model.Indicator

/-!
# Reforms and events

A reform is a dated change of policy — a law taking effect, a programme starting. Events that are
not policy (reunification, a pandemic) are recorded the same way, since they explain breaks in
series just as much. Each names the indicators it was expected to move, which is what the
evaluation looks at first.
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

structure Link where
  label : String
  url : String
  deriving Repr, Inhabited, ToJson, FromJson

structure Reform where
  /-- Stable identifier, unique within the country (`minimum-wage-2015`). -/
  id : String
  /-- ISO 3166-1 alpha-2 code of the country. -/
  country : String
  title : String
  /-- The title in the country's language, as it is known there. -/
  nativeTitle : String
  /-- The date the measure took effect, ISO 8601 (`2015-01-01`). -/
  date : String
  kind : ReformKind
  category : Category
  summary : String
  /-- Ids of the indicators the measure was expected to affect. -/
  indicators : Array String
  links : Array Link := #[]
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
