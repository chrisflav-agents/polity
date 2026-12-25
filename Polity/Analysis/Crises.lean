import Polity.Model.Reform
import Polity.Model.Series

/-!
# Counting crises

How often crises came, decade by decade, with every crisis counted by the rule of its domain
(`Polity.Catalog.crisisCriteria`). The catalogued events that are crises are counted as they are;
economic crises are found in the series of GDP growth and inflation, as runs of consecutive years
in which output fell or prices rose by the threshold or more.

A crisis is counted in the decade it began in. Besides the count, each decade says in how many of
its years some crisis was going on and how many domains were in crisis at once at most: crises
that overlap weigh differently from crises that follow one another.
-/

namespace Polity

open Lean

/-- A crisis as counted: a catalogued event, or a run of years the economic series show. -/
structure CrisisEpisode where
  /-- The catalogued event's id, or `economy-<first year>` for a crisis found in the series. -/
  id : String
  domain : CrisisDomain
  title : String
  firstYear : Nat
  lastYear : Nat
  /-- Whether it has not ended. -/
  ongoing : Bool
  /-- How it meets the rule of its domain. -/
  basis : String
  /-- The catalogued events it is, or for an economic crisis the events that name it. -/
  events : Array String
  deriving Repr, Inhabited, ToJson, FromJson

/-- The domains in crisis in one year. -/
structure CrisisYear where
  year : Nat
  domains : Array CrisisDomain
  deriving Repr, Inhabited, ToJson, FromJson

structure DomainCount where
  domain : CrisisDomain
  count : Nat
  deriving Repr, Inhabited, ToJson, FromJson

/-- The crises of one decade. -/
structure CrisisDecade where
  /-- The first year of the decade (`1970`). -/
  decade : Nat
  /-- The last year of the decade that is counted: the decade's last, or the last year counted
  at all for the current decade. -/
  throughYear : Nat
  /-- Crises that began in the decade, by domain, in the order of `CrisisDomain.all`. -/
  counts : Array DomainCount
  total : Nat
  /-- Years of the decade in which at least one crisis was going on. -/
  yearsInCrisis : Nat
  /-- The most domains in crisis in one year of the decade. -/
  mostConcurrent : Nat
  /-- Domains that could not be counted in every year of the decade, for lack of data. -/
  incomplete : Array CrisisDomain
  deriving Repr, Inhabited, ToJson, FromJson

namespace Crises

/-- The year of an ISO 8601 date. -/
def yearOf? (date : String) : Option Nat := (date.take 4).toNat?

/-- The catalogued events that are crises by a rule other than the economy's. -/
def catalogued (reforms : Array Reform) (through : Nat) : Array CrisisEpisode :=
  reforms.filterMap fun r => do
    let c ← r.crisis
    guard (c.domain != .economy)
    let first ← yearOf? r.date
    let last := if c.ongoing then max through (c.lastYear.getD first) else c.lastYear.getD first
    return { id := r.id, domain := c.domain, title := r.title, firstYear := first,
             lastYear := max first last, ongoing := c.ongoing, basis := c.basis,
             events := #[r.id] }

private def fmt (v : Float) : String :=
  let r := (v * 10).round / 10
  let s := toString r.abs
  -- `toString` of a float prints many decimals: keep one.
  let s := match s.splitOn "." with
    | [i, d] => s!"{i}.{d.take 1}"
    | _ => s
  if r < 0 then s!"−{s}" else s

/-- Why a year is an economic crisis, or `none` if it is not one. -/
def economicYear (growth inflation : Option Float) (threshold : Float) : Option String :=
  let fell := growth.filter (· < 0) |>.map fun g => s!"GDP {fmt g}%"
  let rose := inflation.filter (· ≥ threshold) |>.map fun i => s!"inflation {fmt i}%"
  match fell, rose with
  | some f, some r => some s!"{f}, {r}"
  | some f, none => some f
  | none, some r => some r
  | none, none => none

/-- The economic crises in the series: runs of consecutive years in which real GDP fell or
consumer prices rose by `threshold` percent or more, named after the catalogued economic events
from the year before such a run to its end. -/
def economic (growth inflation : Option Series) (threshold : Float) (reforms : Array Reform) :
    Array CrisisEpisode := Id.run do
  let years : Array Nat := (growth.toArray ++ inflation.toArray).flatMap fun s =>
    s.observations.map (·.period.year)
  let some first := years.min? | return #[]
  let some last := years.max? | return #[]
  let value (s : Option Series) (y : Nat) := s.bind (·.annualValue? y)
  let names := reforms.filter fun r => r.crisis.any (·.domain == .economy)
  let mut out := #[]
  let mut run : Array (Nat × String) := #[]
  for y in (List.range (last + 2 - first)).map (· + first) do
    match economicYear (value growth y) (value inflation y) threshold with
    | some why => run := run.push (y, why)
    | none =>
      if let (some (a, _), some (b, _)) := (run[0]?, run.back?) then
        let named := names.filter fun r => (yearOf? r.date).any fun d => a ≤ d + 1 && d ≤ b
        let span := if a == b then s!"{a}" else s!"{a}–{b}"
        let kind :=
          if run.all (·.2.startsWith "inflation") then "Inflation"
          else if run.any (·.2.startsWith "inflation") || run.any (·.2.contains ',') then
            "Recession and inflation"
          else "Recession"
        let title := if named.isEmpty then s!"{kind} {span}"
          else " and ".intercalate (named.map (·.title)).toList
        out := out.push { id := s!"economy-{a}", domain := .economy, title, firstYear := a,
                          lastYear := b, ongoing := false,
                          basis := "; ".intercalate (run.map fun (y, w) => s!"{y}: {w}").toList,
                          events := named.map (·.id) }
      run := #[]
  return out

/-- The domains in crisis in each year from `start` to `through`. -/
def byYear (episodes : Array CrisisEpisode) (start through : Nat) : Array CrisisYear :=
  ((List.range (through + 1 - start)).map (· + start)).toArray.map fun y =>
    { year := y,
      domains := CrisisDomain.all.filter fun d =>
        episodes.any fun e => e.domain == d && e.firstYear ≤ y && y ≤ e.lastYear }

/-- The decades from `start` to `through`, each with its crises. A domain is incomplete in a
decade if it can only be counted from `countedFrom d`, a year after the decade began. -/
def byDecade (episodes : Array CrisisEpisode) (years : Array CrisisYear) (start through : Nat)
    (countedFrom : CrisisDomain → Nat) : Array CrisisDecade :=
  let first := start / 10 * 10
  ((List.range (through / 10 + 1 - first / 10)).map (fun k => first + 10 * k)).toArray.map
    fun d =>
      let upTo := min (d + 9) through
      let inDecade (y : Nat) := d ≤ y && y ≤ upTo
      let counts := CrisisDomain.all.map fun dom =>
        { domain := dom,
          count := (episodes.filter fun e => e.domain == dom && inDecade e.firstYear).size }
      let ys := years.filter (inDecade ·.year)
      { decade := d, throughYear := upTo, counts,
        total := counts.foldl (· + ·.count) 0,
        yearsInCrisis := (ys.filter (!·.domains.isEmpty)).size,
        mostConcurrent := ys.foldl (fun m y => max m y.domains.size) 0,
        incomplete := CrisisDomain.all.filter fun dom => countedFrom dom > max d start }

end Crises

end Polity
