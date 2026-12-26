import Polity.Data.Ingest.Csv
import Polity.Data.Ingest.Http
import Polity.Data.Indicator
import Polity.Data.Series

/-!
# Our World in Data adapter

Our World in Data republishes datasets of other organisations (V-Dem, UNODC, Transparency
International, the OECD's PISA) as charts, each downloadable as CSV with one row per country and
year: `entity, code, year`, then one column per variable. A source names the chart (`dataset`),
the column to read (filter `column`) and the chart's other settings as query parameters (other
filters, e.g. `subject=reading`). The chart's metadata gives the variable's title.

A source can read another entity of the chart for one country (filters `country` and `entity`):
the scores of West Germany (`OWID_GFR`) for the years in which V-Dem has none for Germany.
-/

namespace Polity.Ingest.Owid

open Lean Polity

def base : String := "https://ourworldindata.org/grapher"

/-- The column a source reads. -/
def column (spec : SourceSpec) : Option String :=
  (spec.filters.find? (·.key == "column")).map (·.value)

/-- The entity a source reads instead of the country's own (`OWID_GFR`), if any. -/
def entity (spec : SourceSpec) : Option String :=
  (spec.filters.find? (·.key == "entity")).map (·.value)

/-- Whether a source covers a country: all countries, unless it names one (filter `country`). -/
def covers (spec : SourceSpec) (country : String) : Bool :=
  (spec.filters.find? (·.key == "country")).all (·.value == country)

private def query (spec : SourceSpec) : String :=
  let own := ["column", "entity", "country"]
  let params := spec.filters.filter (!own.contains ·.key) |>.toList.map fun f =>
    s!"&{f.key}={urlEncode f.value}"
  s!"v=1&csvType=full&useColumnShortNames=true{String.join params}"

def url (spec : SourceSpec) : String := s!"{base}/{spec.dataset}.csv?{query spec}"

def metadataUrl (spec : SourceSpec) : String := s!"{base}/{spec.dataset}.metadata.json?{query spec}"

/-- The observations of country `code` (ISO 3166-1 alpha-3) in column `col`. -/
def parse (text code col : String) : Except String (Array Observation) := do
  let rows := csvRows text
  let some header := rows[0]? | throw "empty answer"
  let some c := column? header "code" | throw "no column code"
  let some y := column? header "year" | throw "no column year"
  let some v := column? header col | throw s!"no column {col}"
  let obs ← rows.filterMapM fun r => do
    unless r.size == header.size && r[c]! == code do return none
    let some value := parseNumber? r[v]! | return none
    let some year := r[y]!.toNat? | throw s!"bad year {r[y]!}"
    return some { period := .annual year, value }
  return normaliseObservations obs

/-- The variable's long title and the date Our World in Data last fetched it, from the metadata. -/
def parseMetadata (j : Json) (col : String) : String × Option String :=
  let c := (j.getObjVal? "columns" >>= (·.getObjVal? col)).toOption
  let title := (c.bind fun c => (c.getObjValAs? String "titleLong").toOption).getD
    ((j.getObjVal? "chart" >>= (·.getObjValAs? String "title")).toOption.getD "")
  (title, (j.getObjValAs? String "dateDownloaded").toOption)

end Polity.Ingest.Owid
