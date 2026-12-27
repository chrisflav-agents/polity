import Polity.Api.Types
import Polity.Data.Catalog
import Polity.Data.Ingest.Store

/-!
# API handlers

Every endpoint is a pure function of the store and the request: the store is read once at start
and never changes while the server runs, so a handler needs no IO and can be tested by calling it.

```
GET /api/v1/health
GET /api/v1/catalog                                   CatalogResponse
GET /api/v1/countries/{c}                             CountryOverview
GET /api/v1/countries/{c}/series/{indicator}          SeriesView        ?transform=real,index:2015
GET /api/v1/countries/{c}/families/{family}           SeriesView[]      ?transform=real
GET /api/v1/countries/{c}/compare                     YearComparison[]  ?from=1995&to=2024
GET /api/v1/countries/{c}/pensions                    PensionComparison
GET /api/v1/countries/{c}/reforms                     Reform[]
GET /api/v1/countries/{c}/reforms/{id}                ReformDetail      ?window=8&model=…
GET /api/v1/countries/{c}/reforms/{id}/evaluation     Evaluation
    ?indicator=…&window=…&transform=…&model=linear|exponential|level
GET /api/v1/countries/{c}/crises                      CrisisOverview    ?to=2026
```

Errors are `ApiError` with status 400 or 404.
-/

namespace Polity.Api

open Lean Polity

/-- A status and a JSON body. -/
structure Reply where
  status : Nat
  body : Json

def ok {α : Type} [ToJson α] (a : α) : Reply := { status := 200, body := toJson a }

def fail (status : Nat) (msg : String) : Reply :=
  { status, body := toJson ({ error := msg } : ApiError) }

/-- The query parameters of a request. -/
abbrev Params := String → Option String

/-- The years on each side of a reform an evaluation considers, unless the query says. -/
def defaultWindow : Nat := 8

private def natParam (params : Params) (key : String) (default : Nat) : Except Reply Nat :=
  match params key with
  | none => .ok default
  | some s => match s.toNat? with
    | some n => .ok n
    | none => .error (fail 400 s!"{key} must be a number, not '{s}'")

private def modelParam (params : Params) : Except Reply (Option TrendModel) :=
  match params "model" with
  | none | some "" => .ok none
  | some s => match TrendModel.parse? s with
    | some m => .ok (some m)
    | none => .error (fail 400 s!"model must be linear, exponential or level, not '{s}'")

private def liftErr {α : Type} (status : Nat) : Except String α → Except Reply α
  | .ok a => .ok a
  | .error e => .error (fail status e)

def catalog : Reply :=
  ok ({ countries := Catalog.countries, indicators := Catalog.indicators,
         families := Catalog.families } : CatalogResponse)

/-- An indicator, its series, and the series after the transforms in the query. -/
def transformed (store : Store) (country : Country) (indicatorId transforms : String) :
    Except Reply (Indicator × Series × Transformed) := do
  let some indicator := Catalog.indicator? indicatorId
    | throw (fail 404 s!"unknown indicator {indicatorId}")
  let some s := store.find? country.code indicatorId
    | throw (fail 404 s!"no series of {indicatorId} for {country.code}")
  let chain ← liftErr 400 (Transform.parseChain? transforms)
  let t ← liftErr 400 (applyTransforms (store.transformEnv country.code) indicator s chain)
  return (indicator, s, t)

/-- The series of an indicator after the transforms in the query. -/
def seriesView (store : Store) (country : Country) (indicatorId transforms : String) :
    Except Reply SeriesView := do
  let (_, s, t) ← transformed store country indicatorId transforms
  return { country := country.code, indicator := indicatorId, unit := t.unit, transforms,
           nominal := t.nominal, frequency := s.frequency, provenance := s.provenance,
           observations := t.observations }

/-- The series of a family's members with data, then of its total, after the same transforms. -/
def familyView (store : Store) (country : Country) (familyId transforms : String) :
    Except Reply (Array SeriesView) := do
  let some family := Catalog.family? familyId | throw (fail 404 s!"unknown family {familyId}")
  let ids := family.members ++ family.total.toArray
  let views ← ids.filterMapM fun id =>
    if (store.find? country.code id).isNone then pure none
    else some <$> seriesView store country id transforms
  if views.isEmpty then throw (fail 404 s!"no series of {familyId} for {country.code}")
  return views

/-- The available year nearest to `year`, at most `slack` away; the later one on a tie. -/
def nearestYear (s : Series) (year slack : Nat) : Option Nat := Id.run do
  for d in List.range (slack + 1) do
    if (s.annualValue? (year + d)).isSome then return some (year + d)
    if d > 0 && d ≤ year && (s.annualValue? (year - d)).isSome then return some (year - d)
  return none

/-- How many years from the one asked for `compare` looks for a value. -/
def compareSlack : Nat := 2

/-- Every indicator of a country in two years, or the nearest years within `slack`, with its
change: relative for levels and indices, and after inflation for nominal amounts. -/
def compare (store : Store) (country : Country) (fromYear toYear : Nat)
    (slack : Nat := compareSlack) : Array YearComparison :=
  let cpi := store.find? country.code Catalog.deflatorId
  Catalog.indicators.filterMap fun i => do
    let s ← store.find? country.code i.id
    let fy := nearestYear s fromYear slack
    let ty := nearestYear s toYear slack
    let fv := fy.bind s.annualValue?
    let tv := ty.bind s.annualValue?
    let change := match fv, tv with
      | some a, some b => some (b - a)
      | _, _ => none
    let pct := match fv, tv with
      | some a, some b =>
        if i.measure.relativeChange && a != 0 then some ((b / a - 1) * 100) else none
      | _, _ => none
    let real := if !i.nominal then none else do
      let cpi ← cpi
      let (a, b, fy, ty) ← (do return (← fv, ← tv, ← fy, ← ty))
      let ca ← cpi.annualValue? fy
      let cb ← cpi.annualValue? ty
      if a == 0 then none
      some ((b / (a * cb / ca) - 1) * 100)
    return { indicator := i.id, fromYear := fy, fromValue := fv, toYear := ty, toValue := tv,
             change, pctChange := pct, realPctChange := real }

/-- The pension systems of every country, read for `country`. -/
def pensions (store : Store) (country : Country) : Pensions.PensionComparison :=
  Pensions.compare country.code Catalog.countries store.find? Catalog.contributionRates
    Catalog.realReturns Catalog.taxFinancing Catalog.pensionAccounts
    (wageBillEnd := some Catalog.pmfLastYear)

/-- The transforms an evaluation applies by default: nominal series are deflated first. -/
def defaultTransforms (i : Indicator) : String := if i.nominal then "real" else ""

/-- The frozen trend to evaluate against: the reform's for this series, unless another model than
the frozen one is asked for. -/
def frozen (store : Store) (country : Country) (reform : Reform) (id transforms : String)
    (model : Option TrendModel) : Option Baseline := do
  let b ← store.baseline? country.code reform.id id transforms
  if model.all (· == b.trend.model) then some b else none

/-- The series of a comparison: the targeted group's relative to the other group's. -/
def comparisonSeries (store : Store) (country : Country) (c : Comparison) :
    Except Reply Transformed := do
  let (_, _, treated) ← transformed store country c.treated ""
  let (_, _, control) ← transformed store country c.control ""
  liftErr 400 (Comparison.series treated control)

/-- Evaluate `reform` against one indicator or one of its comparisons, with the trend model
`model` or the suggested one, and against the frozen trend if there is one. -/
def evaluation (store : Store) (country : Country) (reform : Reform) (id : String)
    (window : Nat) (transforms : String) (model : Option TrendModel) (locale : Locale := .en) :
    Except Reply Evaluation := do
  let comparison := reform.comparisons.find? (·.id == id)
  let (series, suggested, transforms) ← match comparison with
    | some c => pure (← comparisonSeries store country c, TrendModel.linear, "")
    | none =>
      let (indicator, _, t) ← transformed store country id transforms
      pure (t, suggestedTrend indicator t, transforms)
  -- A comparison overlaps with the reforms that name either of its groups.
  let related := (comparison.map fun c => #[c.treated, c.control]).getD #[]
  liftErr 400 <| evaluate reform id transforms window series suggested model
    (Catalog.reformsOf country.code) (frozen store country reform id transforms model) related
    locale

def reformDetail (store : Store) (country : Country) (reform : Reform) (window : Nat)
    (model : Option TrendModel) : ReformDetail := Id.run do
  let mut evaluations := #[]
  let mut missing := #[]
  for id in reform.indicators do
    let transforms := (Catalog.indicator? id).map defaultTransforms |>.getD ""
    match evaluation store country reform id window transforms model with
    | .ok e => evaluations := evaluations.push e
    | .error _ => missing := missing.push id
  let comparisons := reform.comparisons.filterMap fun c =>
    (evaluation store country reform c.id window "" model).toOption
  return { reform, evaluations, comparisons, missing }

/-- The trends to freeze for a reform today: of each of its indicators and comparisons that has
no observation since the reform became known and no frozen trend yet (or any, with `refreeze`).
A stored trend fitted across a break is fitted again from the break on, and records when the one
it replaces was frozen; if no trend can be fitted from the break on, it is dropped (`none`). -/
def baselinesToFreeze (store : Store) (country : Country) (reform : Reform) (today : String)
    (refreeze : Bool) : Array (String × String × Option Baseline) := Id.run do
  let some known := reform.knownFrom? | return #[]
  let mut out := #[]
  let ids := reform.indicators ++ reform.comparisons.map (·.id)
  for id in ids do
    let transforms := (Catalog.indicator? id).map defaultTransforms |>.getD ""
    let stored := store.baseline? country.code reform.id id transforms
    let some (series, model) := (do
        match reform.comparisons.find? (·.id == id) with
        | some c => return (← comparisonSeries store country c, TrendModel.linear)
        | none =>
          let (i, _, t) ← transformed store country id transforms
          return (t, suggestedTrend i t) : Except Reply (Transformed × TrendModel)).toOption
      | continue
    let across := (stored.map (·.breaksWithin series.observations)).getD #[]
    if !refreeze && stored.isSome && across.isEmpty then continue
    -- Only a reform that has not shown in the data yet gets a trend fixed in advance.
    if series.observations.any (·.period.endpoint > known) then continue
    let fresh := (freeze reform id transforms today defaultWindow series model).map fun b =>
      match stored with
      | some old =>
        if across.isEmpty then { b with firstFrozenAt := old.firstFrozenAt,
                                        refrozenAcross := old.refrozenAcross }
        else { b with firstFrozenAt := some (old.firstFrozenAt.getD old.frozenAt),
                      refrozenAcross := some across }
      | none => b
    if fresh.isSome || !across.isEmpty then out := out.push (id, transforms, fresh)
  return out

/-- The crises of a country from `Catalog.crisisFrom` to `to`, by default to the last year with
data or a crisis on record, written in `words` and with the rules `criteria` (English by
default). -/
def crises (store : Store) (country : Country) (to : Option Nat)
    (words : Crises.EpisodeWords := {}) (criteria := Catalog.crisisCriteria) : CrisisOverview :=
  let reforms := Catalog.reformsOf country.code
  let growth := store.find? country.code Catalog.gdpGrowthId
  let inflation := store.find? country.code Catalog.inflationId
  let lastOf (s : Option Series) := s.bind fun s => s.observations.back?.map (·.period.year)
  let firstOf (s : Option Series) := s.bind fun s => s.observations[0]?.map (·.period.year)
  let dataTo := max ((lastOf growth).getD 0) ((lastOf inflation).getD 0)
  let eventsTo := reforms.foldl (init := 0) fun m r =>
    match r.crisis, Crises.yearOf? r.date with
    | some c, some y => max m (max y (c.lastYear.getD y))
    | _, _ => m
  let through := to.getD (max dataTo eventsTo)
  let economyFrom := match firstOf growth, firstOf inflation with
    | some a, some b => some (max a b)
    | _, _ => none
  let episodes := (Crises.catalogued reforms through words ++
      Crises.economic growth inflation Catalog.inflationThreshold reforms words)
    |>.filter (fun e => Catalog.crisisFrom ≤ e.firstYear && e.firstYear ≤ through)
  let episodes := (episodes.toList.mergeSort fun a b => a.firstYear ≤ b.firstYear).toArray
  let episodes := episodes.map fun e => { e with lastYear := min e.lastYear through }
  let years := Crises.byYear episodes Catalog.crisisFrom through
  let countedFrom : CrisisDomain → Nat
    | .economy => economyFrom.getD (through + 1)
    | _ => Catalog.crisisFrom
  { criteria, episodes, years, economyFrom, throughYear := through,
    decades := Crises.byDecade episodes years Catalog.crisisFrom through countedFrom }

/-- Answer a `GET` for the path segments after `/api/v1`. -/
def handle (store : Store) (segments : List String) (params : Params) : Reply :=
  match go with
  | .ok r => r
  | .error r => r
where
  go : Except Reply Reply := do
    match segments with
    | ["health"] =>
      return ok (Json.mkObj [("status", "ok"), ("series", toJson store.series.size)])
    | ["catalog"] => return catalog
    | "countries" :: code :: rest =>
      let some country := Catalog.country? code | throw (fail 404 s!"unknown country {code}")
      match rest with
      | [] =>
        return ok ({ country, series := store.ofCountry code,
                     reforms := Catalog.reformsOf code } : CountryOverview)
      | ["series", indicator] =>
        return ok (← seriesView store country indicator ((params "transform").getD ""))
      | ["families", family] =>
        return ok (← familyView store country family ((params "transform").getD ""))
      | ["compare"] =>
        let fromYear ← natParam params "from" 1995
        let toYear ← natParam params "to" 2024
        return ok (compare store country fromYear toYear)
      | ["pensions"] => return ok (pensions store country)
      | ["reforms"] => return ok (Catalog.reformsOf code)
      | ["crises"] =>
        let to ← match params "to" with
          | none | some "" => pure none
          | some _ => some <$> natParam params "to" 0
        if to.any (· < Catalog.crisisFrom) then
          throw (fail 400 s!"to must be {Catalog.crisisFrom} or later")
        return ok (crises store country to)
      | "reforms" :: id :: rest =>
        let some reform := Catalog.reform? code id | throw (fail 404 s!"unknown reform {id}")
        let window ← natParam params "window" defaultWindow
        if window == 0 then throw (fail 400 "window must be positive")
        let model ← modelParam params
        match rest with
        | [] => return ok (reformDetail store country reform window model)
        | ["evaluation"] =>
          let indicator := (params "indicator").orElse (fun _ => reform.indicators[0]?)
          let some indicator := indicator | throw (fail 400 "indicator is required")
          let transforms := (params "transform").getD
            ((Catalog.indicator? indicator).map defaultTransforms |>.getD "")
          return ok (← evaluation store country reform indicator window transforms model)
        | _ => throw (fail 404 "not found")
      | _ => throw (fail 404 "not found")
    | _ => throw (fail 404 "not found")

end Polity.Api
