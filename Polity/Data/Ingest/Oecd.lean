import Polity.Data.Ingest.Csv
import Polity.Data.Ingest.Http
import Polity.Data.Indicator
import Polity.Data.Series

/-!
# OECD adapter

The OECD's SDMX API (`sdmx.oecd.org/public/rest`) selects series by a key of dimension values in
a fixed order, `.`-separated, with the country first. It answers in CSV with labels
(`format=csvfilewithlabels`): a header row, then one row per observation with the codes and labels
of each dimension, `TIME_PERIOD`, `OBS_VALUE` and `OBS_STATUS`. The name of the dataflow is in
`STRUCTURE_NAME`.

The API limits how many requests an address may make, and a request per country and indicator
soon exceeds it. Its key takes several countries joined by `+`, so `parseAreas` reads an answer
for many countries at once, split by `REF_AREA`.
-/

namespace Polity.Ingest.Oecd

open Polity

def base : String := "https://sdmx.oecd.org/public/rest/data"

def url (country : String) (spec : SourceSpec) : String :=
  let key := ".".intercalate (country :: spec.filters.toList.map (·.value))
  let start := match spec.fromYear with
    | some y => s!"&startPeriod={y}"
    | none => ""
  s!"{base}/{spec.dataset}/{key}?format=csvfilewithlabels{start}"

/-- The dataflow's name and the observations of rows of an answer under its header. -/
def parseRows (header : Array String) (body : Array (Array String)) :
    Except String (String × Array Observation) := do
  let col (name : String) : Except String Nat :=
    match header.findIdx? (· == name) with
    | some i => .ok i
    | none => .error s!"no column {name}"
  let time ← col "TIME_PERIOD"
  let value ← col "OBS_VALUE"
  let status := (col "OBS_STATUS").toOption
  let name := (col "STRUCTURE_NAME").toOption
  let label := (do body[0]?.bind (·[← name]?)).getD ""
  let obs ← body.filterMapM fun r => do
    let v := r[value]!
    if v == "" then return none
    let some value := parseNumber? v | throw s!"not a number: {v}"
    let some period := Period.parse? r[time]! | throw s!"unparseable period {r[time]!}"
    -- `A` is a normal value; other codes (`E` estimated, `P` provisional) are kept as flags.
    let flag := (status.bind (r[·]?)).filter fun f => f != "" && f != "A"
    return some { period, value, flag := flag.map String.toLower }
  return (label, normaliseObservations obs)

/-- The header and the complete rows of an answer in `csvfilewithlabels`. -/
private def table (text : String) : Except String (Array String × Array (Array String)) := do
  let rows := csvRows text
  let some header := rows[0]? | throw "empty answer"
  return (header, rows.extract 1 rows.size |>.filter (·.size == header.size))

/-- Parse an answer in `csvfilewithlabels`: the dataflow's name and the observations. -/
def parse (text : String) : Except String (String × Array Observation) := do
  let (header, body) ← table text
  parseRows header body

/-- Parse an answer for several countries: the dataflow's name and the observations of each
country, by its code in `REF_AREA`, in the order they first appear. -/
def parseAreas (text : String) : Except String (String × Array (String × Array Observation)) := do
  let (header, body) ← table text
  let some area := header.findIdx? (· == "REF_AREA") | throw "no column REF_AREA"
  let areas := body.foldl (init := #[]) fun acc r =>
    if acc.contains r[area]! then acc else acc.push r[area]!
  let mut label := ""
  let mut out := #[]
  for a in areas do
    let (l, obs) ← parseRows header (body.filter (·[area]! == a))
    label := l
    out := out.push (a, obs)
  return (label, out)

end Polity.Ingest.Oecd
