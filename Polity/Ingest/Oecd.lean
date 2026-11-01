import Polity.Ingest.Http
import Polity.Model.Indicator
import Polity.Model.Series

/-!
# OECD adapter

The OECD's SDMX API (`sdmx.oecd.org/public/rest`) selects series by a key of dimension values in
a fixed order, `.`-separated, with the country first. It answers in CSV with labels
(`format=csvfilewithlabels`): a header row, then one row per observation with the codes and labels
of each dimension, `TIME_PERIOD`, `OBS_VALUE` and `OBS_STATUS`. The name of the dataflow is in
`STRUCTURE_NAME`.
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

/-- The rows of a CSV text, with quoted fields (`"a, b"`, `""` for a quote). -/
def csvRows (text : String) : Array (Array String) := Id.run do
  let mut rows := #[]
  let mut row := #[]
  let mut field := ""
  let mut quoted := false
  let mut prevQuote := false
  for c in text.toList do
    if quoted then
      if c == '"' then
        quoted := false
        prevQuote := true
      else field := field.push c
    else if c == '"' then
      -- A quote right after a closing quote is an escaped quote.
      if prevQuote then field := field.push '"'
      quoted := true
      prevQuote := false
    else
      prevQuote := false
      if c == ',' then
        row := row.push field
        field := ""
      else if c == '\n' then
        rows := rows.push (row.push field)
        row := #[]
        field := ""
      else if c != '\r' then field := field.push c
  if !row.isEmpty || field != "" then rows := rows.push (row.push field)
  return rows

/-- Parse an answer in `csvfilewithlabels`: the dataflow's name and the observations. -/
def parse (text : String) : Except String (String × Array Observation) := do
  let rows := csvRows text
  let some header := rows[0]? | throw "empty answer"
  let col (name : String) : Except String Nat :=
    match header.findIdx? (· == name) with
    | some i => .ok i
    | none => .error s!"no column {name}"
  let time ← col "TIME_PERIOD"
  let value ← col "OBS_VALUE"
  let status := (col "OBS_STATUS").toOption
  let name := (col "STRUCTURE_NAME").toOption
  let body := rows.extract 1 rows.size |>.filter (·.size == header.size)
  let label := (do body[0]?.bind (·[← name]?)).getD ""
  let obs ← body.filterMapM fun r => do
    let v := r[value]!
    if v == "" then return none
    let some value := (Lean.Json.parse v).toOption.bind (·.getNum?.toOption) |>.map (·.toFloat)
      | throw s!"not a number: {v}"
    let some period := Period.parse? r[time]! | throw s!"unparseable period {r[time]!}"
    -- `A` is a normal value; other codes (`E` estimated, `P` provisional) are kept as flags.
    let flag := (status.bind (r[·]?)).filter fun f => f != "" && f != "A"
    return some { period, value, flag := flag.map String.toLower }
  return (label, normaliseObservations obs)

end Polity.Ingest.Oecd
