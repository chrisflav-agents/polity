import Lean.Data.Json

/-!
# Crises

Whether a time had more crises than another depends first on what is counted as one. A crisis is
therefore not whatever seems one in hindsight: each domain has a rule with a threshold and a
source (`CrisisCriterion`), and an event is recorded as a crisis only if it meets the rule of its
domain. What it took to meet it is written down with the event (`Crisis.basis`).

Economic crises are not recorded at all but found in the series, by their rule
(`Polity.Analysis.Crises`); an economic event in the catalog only names the episode it falls in.
-/

namespace Polity

open Lean

/-- The kinds of crisis that are counted, each with its own rule. -/
inductive CrisisDomain where
  /-- War in Europe, German soldiers in combat, a confrontation of the nuclear powers. -/
  | war
  /-- Falling output or high inflation, found in the series. -/
  | economy
  | pandemic
  /-- A natural or technological disaster in Germany, a severe nuclear accident anywhere. -/
  | disaster
  | terror
  /-- Many people seeking protection in the country within a year. -/
  | refugees
  deriving Repr, BEq, DecidableEq, Hashable, Inhabited, ToJson, FromJson

def CrisisDomain.all : Array CrisisDomain :=
  #[.war, .economy, .pandemic, .disaster, .terror, .refugees]

/-- A labelled reference: a statute, a dataset, a report. -/
structure Link where
  label : String
  url : String
  deriving Repr, Inhabited, ToJson, FromJson

/-- The rule by which events of a domain are counted as crises. -/
structure CrisisCriterion where
  domain : CrisisDomain
  name : String
  /-- The rule, with its threshold. -/
  rule : String
  /-- What the rule leaves out on purpose, and why. -/
  excludes : String
  sources : Array Link
  deriving Repr, Inhabited, ToJson, FromJson

/-- What makes an event a crisis. -/
structure Crisis where
  domain : CrisisDomain
  /-- The first year it meets the rule of its domain, if that is later than the event's date. -/
  firstYear : Option Nat := none
  /-- The last year of the crisis, if it lasted beyond the year it began. A crisis spans the
  years from its first to its last year that meet the rule, gaps included. -/
  lastYear : Option Nat := none
  /-- Whether it has not ended: it lasts until today, past `lastYear`. -/
  ongoing : Bool := false
  /-- How the event meets the rule of its domain: the number the rule asks for, from where. -/
  basis : String
  /-- The catalogued crisis of another domain this one follows from, if any: the refugees of a
  war, the price shock of an invasion. Crises linked so are one event counted in several
  domains. -/
  linkedTo : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
