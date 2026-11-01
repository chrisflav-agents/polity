import Std.Data.HashMap
import Polity.Catalog
import Polity.Analysis.Transform
import Polity.Ingest.WorldBank
import Polity.Ingest.Eurostat
import Polity.Ingest.Oecd

/-!
# The series store

Series live as JSON files under `data/series/<country>/<indicator>.json`, one per series, written by
`polity fetch` and committed: the data the API serves is reproducible from the repository, a
refresh is a diff that can be reviewed, and the server needs no database. The whole store is a few
hundred kilobytes and is read into memory at start.
-/

namespace Polity

open Lean

structure Store where
  /-- Keyed by country code and indicator id. -/
  series : Std.HashMap (String × String) Series := {}

namespace Store

def seriesPath (dir : System.FilePath) (country indicator : String) : System.FilePath :=
  dir / "series" / country / s!"{indicator}.json"

def find? (s : Store) (country indicator : String) : Option Series :=
  s.series.get? (country, indicator)

/-- All series of a country, in catalog order. -/
def ofCountry (s : Store) (country : String) : Array Series :=
  Catalog.indicators.filterMap fun i => s.find? country i.id

/-- The auxiliary series of a country's transforms. -/
def transformEnv (s : Store) (country : String) : Transform.Env :=
  { deflator := s.find? country Catalog.deflatorId,
    population := s.find? country Catalog.populationId }

/-- Read every series of the catalog's countries and indicators that has a file. Returns the
problems with files that exist but do not parse. -/
def load (dir : System.FilePath) : IO (Store × Array String) := do
  let mut store : Store := {}
  let mut problems := #[]
  for c in Catalog.countries do
    for i in Catalog.indicators do
      let path := seriesPath dir c.code i.id
      unless ← path.pathExists do continue
      let text ← IO.FS.readFile path
      match Json.parse text >>= fromJson? (α := Series) with
      | .ok s => store := { series := store.series.insert (c.code, i.id) s }
      | .error e => problems := problems.push s!"{path}: {e}"
  return (store, problems)

def save (dir : System.FilePath) (s : Series) : IO Unit := do
  let path := seriesPath dir s.country s.indicator
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.FS.writeFile path ((toJson s).pretty 100 ++ "\n")

end Store

namespace Ingest

/-- The most frequent frequency among the observations. -/
def frequencyOf (obs : Array Observation) : Frequency :=
  let fs := #[Frequency.annual, .semiannual, .quarterly, .monthly]
  let counts := fs.map fun f => (f, (obs.filter (·.period.frequency == f)).size)
  (counts.foldl (fun best c => if c.2 > best.2 then c else best) (Frequency.annual, 0)).1

/-- What one source answered: its title, when it was updated, the observations, and the URL. -/
structure Fetched where
  label : String
  updated : Option String
  observations : Array Observation
  url : String

def _root_.Polity.Provider.name : Provider → String
  | .worldBank => "World Bank"
  | .eurostat => "Eurostat"
  | .oecd => "OECD"

/-- Fetch one source for one country, or `none` if the provider does not cover the country. The
observations are cut to `spec.fromYear` and scaled by `spec.scale`. -/
def fetchSource (country : Country) (spec : SourceSpec) : IO (Option Fetched) := do
  let lift {α : Type} (url : String) : Except String α → IO α
    | .ok a => pure a
    | .error e => throw <| IO.userError s!"{url}: {e}"
  let fetched ← match spec.provider with
    | .worldBank =>
      let some code := country.worldBankCode | return none
      let url := WorldBank.url code spec.dataset
      let (label, updated, obs) ← lift url (WorldBank.parse (← getJson url))
      pure { label, updated, observations := obs, url : Fetched }
    | .eurostat =>
      let some geo := country.eurostatCode | return none
      let url := Eurostat.url geo spec
      let (label, updated, obs) ← lift url (Eurostat.parse (← getJson url))
      pure { label, updated, observations := obs, url }
    | .oecd =>
      let url := Oecd.url country.iso3 spec
      let (label, obs) ← lift url (Oecd.parse (← getText url))
      pure { label, updated := none, observations := obs, url }
  let obs := fetched.observations.filter fun o => spec.fromYear.all (o.period.year ≥ ·)
  let obs := obs.map fun o => { o with value := o.value * spec.scale }
  return some { fetched with observations := obs }

/-- Fetch an indicator for a country: from the first of its sources that has observations, or
from all of them for an indicator that merges its sources. -/
def fetchSeries (country : Country) (indicator : Indicator) : IO Series := do
  let mut errors := #[]
  let mut parts : Array (SourceSpec × Fetched) := #[]
  for spec in indicator.sources do
    try
      match ← fetchSource country spec with
      | none => continue
      | some f =>
        if f.observations.isEmpty then
          errors := errors.push s!"{spec.dataset}: no observations"
          continue
        parts := parts.push (spec, f)
        unless indicator.merge do break
    catch e => errors := errors.push (toString e)
  let some (spec, first) := parts[0]? |
    if errors.isEmpty then
      throw <| IO.userError s!"no source of {indicator.id} covers {country.code}"
    else throw <| IO.userError ("; ".intercalate errors.toList)
  if indicator.merge && !errors.isEmpty then
    throw <| IO.userError s!"{indicator.id}: a source failed: {"; ".intercalate errors.toList}"
  -- `normaliseObservations` keeps the last of a period, so the earlier sources go last.
  let obs := normaliseObservations (parts.reverse.flatMap (·.2.observations))
  let datasets := ", ".intercalate (parts.toList.map (·.1.dataset))
  return { country := country.code, indicator := indicator.id, frequency := frequencyOf obs,
           observations := obs,
           provenance := { provider := spec.provider.name, dataset := datasets,
                           label := first.label, url := first.url, updated := first.updated,
                           retrievedAt := ← nowIso } }

end Ingest

end Polity
