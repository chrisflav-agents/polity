import Polity.Data.Reform
import Polity.Data.Series

/-!
# Counting crises

How often crises came, decade by decade, with every crisis counted by the rule of its domain
(`Polity.Catalog.crisisCriteria`). The catalogued events that are crises are counted as they are;
economic crises are found in the series of GDP growth and inflation, as runs of consecutive years
in which output fell or prices rose by the threshold or more.

A crisis is counted in the decade it began in. Besides the count, each decade says in how many of
its years some crisis was going on and how many domains were in crisis at once at most: crises
that overlap weigh differently from crises that follow one another. One event can be a crisis in
several domains, as a war that drives out refugees: the count once per event leaves out the
crises that follow from another one counted (`CrisisDecade.distinct`).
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
  /-- The crisis of another domain it follows from (`Crisis.linkedTo`); for an economic crisis,
  that of the first of the events that name it that has one: an event later in the run cannot
  have caused its first years. -/
  linkedTo : Option String := none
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
  /-- The first year of the decade that is counted: the decade's first, or the first year from
  which every domain is counted (`1951` when the economic series begin then). -/
  fromYear : Nat
  /-- The last year of the decade that is counted: the decade's last, or the last year counted
  at all for the current decade. -/
  throughYear : Nat
  /-- Crises that began in the years counted, by domain, in the order of `CrisisDomain.all`. -/
  counts : Array DomainCount
  total : Nat
  /-- The crises counted once per event: without those that follow from another crisis counted
  (`CrisisEpisode.linkedTo`), such as the refugees of a war counted with the war. -/
  distinct : Nat
  /-- Years of the decade in which at least one crisis was going on. -/
  yearsInCrisis : Nat
  /-- The most domains in crisis in one year of the decade. -/
  mostConcurrent : Nat
  /-- Domains that could not be counted from the decade's first year, for lack of data: the
  decade is counted from `fromYear`. -/
  incomplete : Array CrisisDomain
  deriving Repr, Inhabited, ToJson, FromJson

namespace Crises

/-- The year of an ISO 8601 date. -/
def yearOf? (date : String) : Option Nat := (date.take 4).toNat?

private def fmt (v : Float) : String :=
  let r := (v * 10).round / 10
  let s := toString r.abs
  -- `toString` of a float prints many decimals: keep one.
  let s := match s.splitOn "." with
    | [i, d] => s!"{i}.{d.take 1}"
    | _ => s
  if r < 0 then s!"−{s}" else s

/-- The words the crises are written in: the titles and the reasons of the catalogued events,
and how an economic crisis found in the series is named and why its years count. English by
default. -/
structure EpisodeWords where
  /-- The title of a catalogued event. -/
  title : Reform → String := (·.title)
  /-- How a catalogued event meets the rule of its domain. -/
  basis : Reform → Crisis → String := fun _ c => c.basis
  recession : String := "Recession"
  inflation : String := "Inflation"
  recessionAndInflation : String := "Recession and inflation"
  /-- Joins the titles of the events a crisis is named after. -/
  titleSeparator : String := " and "
  /-- An event later in the run, mentioned with its year. -/
  later : String → Nat → String := fun t y => s!"{t} in {y}"
  /-- The fall of GDP in a year. -/
  gdpFell : Float → String := fun g => s!"GDP {fmt g}%"
  /-- The rise of consumer prices in a year. -/
  pricesRose : Float → String := fun i => s!"inflation {fmt i}%"

/-- The catalogued events that are crises by a rule other than the economy's. -/
def catalogued (reforms : Array Reform) (through : Nat) (words : EpisodeWords := {}) :
    Array CrisisEpisode :=
  reforms.filterMap fun r => do
    let c ← r.crisis
    guard (c.domain != .economy)
    let first := c.firstYear.getD (← yearOf? r.date)
    let last := if c.ongoing then max through (c.lastYear.getD first) else c.lastYear.getD first
    return { id := r.id, domain := c.domain, title := words.title r, firstYear := first,
             lastYear := max first last, ongoing := c.ongoing, basis := words.basis r c,
             events := #[r.id], linkedTo := c.linkedTo }

/-- The economic crises in the series: runs of consecutive years in which real GDP fell or
consumer prices rose by `threshold` percent or more. The catalogued economic events from the year
before such a run to its end are its events. It is named after those of them that fall in its
first year or the year before, and takes their link to a crisis of another domain; an event that
comes later in the run is only mentioned, for it cannot have caused the years before it. -/
def economic (growth inflation : Option Series) (threshold : Float) (reforms : Array Reform)
    (words : EpisodeWords := {}) : Array CrisisEpisode := Id.run do
  let years : Array Nat := (growth.toArray ++ inflation.toArray).flatMap fun s =>
    s.observations.map (·.period.year)
  let some first := years.min? | return #[]
  let some last := years.max? | return #[]
  let value (s : Option Series) (y : Nat) := s.bind (·.annualValue? y)
  let names := reforms.filter fun r => r.crisis.any (·.domain == .economy)
  let mut out := #[]
  -- The years of the run, each with the fall of GDP and the rise of prices that make it count.
  let mut run : Array (Nat × Option Float × Option Float) := #[]
  for y in (List.range (last + 2 - first)).map (· + first) do
    let fell := (value growth y).filter (· < 0)
    let rose := (value inflation y).filter (· ≥ threshold)
    if fell.isSome || rose.isSome then run := run.push (y, fell, rose)
    else
      if let (some (a, _), some (b, _)) := (run[0]?, run.back?) then
        let during := names.filter fun r => (yearOf? r.date).any fun d => a ≤ d + 1 && d ≤ b
        let named := during.filter fun r => (yearOf? r.date).any (· ≤ a)
        let later := during.filter fun r => (yearOf? r.date).any (· > a)
        let span := if a == b then s!"{a}" else s!"{a}–{b}"
        let kind :=
          if run.all (·.2.1.isNone) then words.inflation
          else if run.any (·.2.2.isSome) then words.recessionAndInflation
          else words.recession
        let mention := ", ".intercalate (later.map fun r =>
          words.later (words.title r) ((yearOf? r.date).getD a)).toList
        let title :=
          if !named.isEmpty then words.titleSeparator.intercalate (named.map words.title).toList
          else if later.isEmpty then s!"{kind} {span}"
          else s!"{kind} {span} ({mention})"
        let why (fell rose : Option Float) : String :=
          ", ".intercalate ((fell.map words.gdpFell).toList ++ (rose.map words.pricesRose).toList)
        out := out.push { id := s!"economy-{a}", domain := .economy, title, firstYear := a,
                          lastYear := b, ongoing := false,
                          basis := "; ".intercalate (run.map fun (y, f, r) =>
                            s!"{y}: {why f r}").toList,
                          events := during.map (·.id),
                          linkedTo := named.findSome? (·.crisis.bind (·.linkedTo)) }
      run := #[]
  return out

/-- The domains in crisis in each year from `start` to `through`. -/
def byYear (episodes : Array CrisisEpisode) (start through : Nat) : Array CrisisYear :=
  ((List.range (through + 1 - start)).map (· + start)).toArray.map fun y =>
    { year := y,
      domains := CrisisDomain.all.filter fun d =>
        episodes.any fun e => e.domain == d && e.firstYear ≤ y && y ≤ e.lastYear }

/-- Whether an episode is counted on its own: it follows from no other episode counted. -/
def isDistinct (episodes : Array CrisisEpisode) (e : CrisisEpisode) : Bool :=
  e.linkedTo.all fun l => !episodes.any (·.id == l)

/-- The decades from `start` to `through`, each with its crises. A domain is incomplete in a
decade if it can only be counted from `countedFrom d`, a year after the decade began; the decade
is then counted from that year, so that every domain is counted in the same years. -/
def byDecade (episodes : Array CrisisEpisode) (years : Array CrisisYear) (start through : Nat)
    (countedFrom : CrisisDomain → Nat) : Array CrisisDecade :=
  let first := start / 10 * 10
  ((List.range (through / 10 + 1 - first / 10)).map (fun k => first + 10 * k)).toArray.map
    fun d =>
      let upTo := min (d + 9) through
      let begins := max d start
      let fromYear := CrisisDomain.all.foldl (init := begins) fun m dom =>
        if countedFrom dom ≤ upTo then max m (countedFrom dom) else m
      let inDecade (y : Nat) := fromYear ≤ y && y ≤ upTo
      let counts := CrisisDomain.all.map fun dom =>
        { domain := dom,
          count := (episodes.filter fun e => e.domain == dom && inDecade e.firstYear).size }
      let ys := years.filter (inDecade ·.year)
      { decade := d, fromYear, throughYear := upTo, counts,
        total := counts.foldl (· + ·.count) 0,
        distinct := (episodes.filter fun e => inDecade e.firstYear && isDistinct episodes e).size,
        yearsInCrisis := (ys.filter (!·.domains.isEmpty)).size,
        mostConcurrent := ys.foldl (fun m y => max m y.domains.size) 0,
        incomplete := CrisisDomain.all.filter fun dom => countedFrom dom > begins }

/-- The range from `lo` to `hi` that a Poisson count with mean `mean` falls in with a
probability of `coverage` or more, leaving at most `(1 - coverage) / 2` below and above: the
range of the count of events that come independently at a constant rate. -/
def poissonRange (mean coverage : Float) : Nat × Nat := Id.run do
  let tail := (1 - coverage) / 2
  let mut p := Float.exp (-mean)
  let mut cdf := p
  let mut lo : Option Nat := none
  let mut k := 0
  -- `lo` is the first count whose cumulative probability exceeds the lower tail.
  while k < 10000 do
    if lo.isNone && cdf > tail then lo := some k
    if cdf ≥ 1 - tail then break
    k := k + 1
    p := p * mean / k.toFloat
    cdf := cdf + p
  return (lo.getD 0, k)

/-- The probability that a Poisson count with mean `mean` is below `k`. -/
def poissonBelow (mean : Float) (k : Nat) : Float := Id.run do
  let mut p := Float.exp (-mean)
  let mut cdf : Float := 0
  for i in [0:k] do
    cdf := cdf + p
    p := p * mean / (i + 1).toFloat
  return cdf

/-- The probability that, if crises came independently at `rate` a year, the busiest of spans
of `years` would bring `n` crises in `m` years or more a year: one minus the probability that
every span stays below that rate. The rates are compared as fractions, as `count × m < n × y`. -/
def busiestChance (rate : Float) (years : Array Nat) (n m : Nat) : Float :=
  1 - years.foldl (init := 1) fun acc y =>
    -- The smallest count of a span of `y` years that reaches `n` in `m` a year.
    let k := (n * y + m - 1) / m
    acc * poissonBelow (rate * y.toFloat) k

end Crises

end Polity
