import Std.Data.HashMap
import Polity.Data.Catalog
import Polity.Models.Evaluation
import Polity.Data.Ingest.WorldBank
import Polity.Data.Ingest.Eurostat
import Polity.Data.Ingest.Oecd
import Polity.Data.Ingest.Owid
import Polity.Data.Ingest.Rsf
import Polity.Data.Ingest.Dawum

/-!
# The series store

Series live as JSON files under `data/series/<country>/<indicator>.json`, one per series, written by
`polity fetch` and committed: the data the API serves is reproducible from the repository, a
refresh is a diff that can be reviewed, and the server needs no database. The whole store is a few
hundred kilobytes and is read into memory at start. The breaks the catalog records and the providers
do not flag (`Catalog.seriesBreaks`) are flagged as the series are read.
-/

namespace Polity

open Lean

structure Store where
  /-- Keyed by country code and indicator id. -/
  series : Std.HashMap (String × String) Series := {}
  /-- The frozen trends of the reforms, keyed by country code and reform id. -/
  baselines : Std.HashMap (String × String) (Array Baseline) := {}

namespace Store

def seriesPath (dir : System.FilePath) (country indicator : String) : System.FilePath :=
  dir / "series" / country / s!"{indicator}.json"

def find? (s : Store) (country indicator : String) : Option Series :=
  s.series.get? (country, indicator)

/-- Frozen trends live under `data/baselines/<country>/<reform>.json`, one file per reform. -/
def baselinePath (dir : System.FilePath) (country reform : String) : System.FilePath :=
  dir / "baselines" / country / s!"{reform}.json"

/-- The frozen trend of a reform for an indicator (or comparison) after the given transforms. -/
def baseline? (s : Store) (country reform indicator transforms : String) : Option Baseline :=
  (s.baselines.getD (country, reform) #[]).find? fun b =>
    b.indicator == indicator && b.transforms == transforms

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
      | .ok s =>
        let s := s.withBreaks Catalog.seriesBreaks
        store := { store with series := store.series.insert (c.code, i.id) s }
      | .error e => problems := problems.push s!"{path}: {e}"
    for r in Catalog.reformsOf c.code do
      let path := baselinePath dir c.code r.id
      unless ← path.pathExists do continue
      match Json.parse (← IO.FS.readFile path) >>= fromJson? (α := Array Baseline) with
      | .ok bs => store := { store with baselines := store.baselines.insert (c.code, r.id) bs }
      | .error e => problems := problems.push s!"{path}: {e}"
  return (store, problems)

def saveBaselines (dir : System.FilePath) (country reform : String) (bs : Array Baseline) :
    IO Unit := do
  let path := baselinePath dir country reform
  if let some parent := path.parent then IO.FS.createDirAll parent
  -- Fields without a value are left out, as in the trends frozen before they existed.
  let json := toJson <| bs.map fun b => match toJson b with
    | .obj kvs => Json.mkObj (kvs.foldl (init := []) fun acc (k : String) (v : Json) =>
        if v.isNull then acc else (k, v) :: acc)
    | j => j
  IO.FS.writeFile path (json.pretty 100 ++ "\n")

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
  /-- The dataset subtracted from this one, if any. -/
  less : Option SourceLink := none

def _root_.Polity.Provider.name : Provider → String
  | .worldBank => "World Bank"
  | .eurostat => "Eurostat"
  | .oecd => "OECD"
  | .owid => "Our World in Data"
  | .rsf => "Reporters Without Borders"
  | .dawum => "DAWUM"
  | .file => "File"

/-- The value of a source's filter `key`. -/
def filterValue (spec : SourceSpec) (key : String) : Option String :=
  (spec.filters.find? (·.key == key)).map (·.value)

/-- The name of the source's provider: for a file, the publisher it was taken from. -/
def providerName (spec : SourceSpec) : String :=
  if spec.provider == .file then (filterValue spec "publisher").getD "File" else spec.provider.name

/-- The observations of a `year,value` CSV. -/
def parseYearValues (text : String) : Except String (Array Observation) := do
  let rows := csvRows text
  let some header := rows[0]? | throw "empty file"
  let some y := column? header "year" | throw "no column year"
  let some v := column? header "value" | throw "no column value"
  let obs ← (rows.extract 1 rows.size).filterMapM fun r => do
    unless r.size == header.size do return none
    let some year := r[y]!.toNat? | throw s!"bad year {r[y]!}"
    let some value := parseNumber? r[v]! | throw s!"not a number: {r[v]!}"
    return some { period := .annual year, value }
  return normaliseObservations obs
/-- The press freedom score `spec.dataset` (`Score`, `Safety`) of every year RSF has published
since the current method. A year that fails after the last that answered is one not published
yet. -/
def fetchRsf (country : Country) (spec : SourceSpec) : IO Fetched := do
  let thisYear := ((← nowIso).take 4).toNat?.getD Rsf.firstYear
  let mut obs := #[]
  let mut failed : Array (Nat × String) := #[]
  for year in (List.range (thisYear + 1 - Rsf.firstYear)).map (· + Rsf.firstYear) do
    try
      match Rsf.parse (← getText (Rsf.url year)) country.iso3 spec.dataset with
      | .ok (some v) => obs := obs.push { period := .annual year, value := v : Observation }
      | .ok none => pure ()
      | .error e => failed := failed.push (year, s!"{Rsf.url year}: {e}")
    catch e => failed := failed.push (year, toString e)
  let some last := obs.back? | throw <| IO.userError s!"RSF: {failed.map (·.2)}"
  if let some (_, e) := failed.find? (·.1 < last.period.year) then throw <| IO.userError e
  return { label := s!"World Press Freedom Index: {spec.dataset}", updated := none,
           observations := obs, url := Rsf.url last.period.year }

/-- Fetch one dataset of a source for one country, or `none` if the provider does not cover the
country. -/
private def fetchDataset (country : Country) (spec : SourceSpec) : IO (Option Fetched) := do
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
    | .owid =>
      unless Owid.covers spec country.code do return none
      let url := Owid.url spec
      let some col := Owid.column spec | throw <| IO.userError s!"{spec.dataset}: no column"
      let code := (Owid.entity spec).getD country.iso3
      let obs ← lift url (Owid.parse (← getText url) code col)
      let (label, updated) := Owid.parseMetadata (← getJson (Owid.metadataUrl spec)) col
      pure { label, updated, observations := obs, url }
    | .rsf => fetchRsf country spec
    | .file =>
      let path : System.FilePath := spec.dataset.replace "{country}" country.code
      unless ← path.pathExists do return none
      let obs ← lift path.toString (parseYearValues (← IO.FS.readFile path))
      pure { label := (filterValue spec "label").getD spec.dataset,
             updated := filterValue spec "updated", observations := obs,
             url := (filterValue spec "url").getD spec.dataset }
    | .dawum =>
      if country.code != "DE" then return none
      let filter (k : String) := (spec.filters.find? (·.key == k)).map (·.value) |>.getD ""
      let (label, updated, obs) ← lift Dawum.url
        (Dawum.parse (← getJson Dawum.url) (filter "parliament") (filter "party"))
      pure { label, updated, observations := obs, url := Dawum.url }
  return some fetched

/-- Fetch one source for one country, or `none` if the provider does not cover the country: its
dataset, less the dataset `spec.minus` if there is one. The observations are cut to
`spec.fromYear` and scaled by `spec.scale`. -/
def fetchSource (country : Country) (spec : SourceSpec) : IO (Option Fetched) := do
  let some fetched ← fetchDataset country spec | return none
  let fetched ← match spec.minus with
    | none => pure fetched
    | some other =>
      let some sub ← fetchDataset country { spec with dataset := other } | return none
      pure { fetched with
               less := some { label := sub.label, url := sub.url, updated := sub.updated },
               observations := subtractObservations fetched.observations sub.observations }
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
  -- A source that reads another entity of the chart names it: `chart (OWID_GFR)`.
  let datasetOf (spec : SourceSpec) : String :=
    match spec.provider, Owid.entity spec with
    | .owid, some e => s!"{spec.dataset} ({e})"
    | _, _ => match spec.minus with
      | some other => s!"{spec.dataset} − {other}"
      | none => spec.dataset
  let datasets := ", ".intercalate (parts.toList.map (datasetOf ·.1))
  return { country := country.code, indicator := indicator.id, frequency := frequencyOf obs,
           observations := obs,
           provenance := { provider := providerName spec, dataset := datasets,
                           label := first.label, url := first.url, updated := first.updated,
                           retrievedAt := ← nowIso, less := first.less } }

/-- Whether an indicator is fetched from the OECD alone, and so can be fetched for many countries
in one request (`fetchOecdBatch`). -/
def oecdOnly (indicator : Indicator) : Bool :=
  indicator.sources.size == 1 && indicator.sources.all (·.provider == .oecd)

/-- Fetch an indicator whose source is the OECD's for many countries in one request, since
the OECD limits the requests of an address. Returns the series of the countries the answer has
observations for; each cites the request for its country alone. -/
def fetchOecdBatch (countries : Array Country) (indicator : Indicator) : IO (Array Series) := do
  let some spec := indicator.sources[0]? | return #[]
  unless spec.provider == .oecd && !countries.isEmpty do return #[]
  let url := Oecd.url ("+".intercalate (countries.toList.map (·.iso3))) spec
  let (label, areas) ← match Oecd.parseAreas (← getText url) with
    | .ok a => pure a
    | .error e => throw <| IO.userError s!"{url}: {e}"
  -- An answer without a single country asked for is a failed request, not missing data.
  unless countries.any fun c => areas.any (·.1 == c.iso3) do
    throw <| IO.userError s!"{url}: no observations for any country"
  let now ← nowIso
  return countries.filterMap fun c => do
    let (_, obs) ← areas.find? (·.1 == c.iso3)
    let obs := obs.filter fun o => spec.fromYear.all (o.period.year ≥ ·)
    let obs := obs.map fun o => { o with value := o.value * spec.scale }
    if obs.isEmpty then none
    some { country := c.code, indicator := indicator.id, frequency := frequencyOf obs,
           observations := obs,
           provenance := { provider := spec.provider.name, dataset := spec.dataset, label,
                           url := Oecd.url c.iso3 spec, retrievedAt := now } }

end Ingest

end Polity
