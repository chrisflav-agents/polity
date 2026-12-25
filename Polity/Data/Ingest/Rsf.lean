import Polity.Data.Ingest.Csv
import Polity.Data.Ingest.Http
import Polity.Data.Series

/-!
# Reporters Without Borders adapter

RSF publishes its World Press Freedom Index as one CSV per year at
`rsf.org/sites/default/files/import_classement/<year>.csv`, `;`-separated with decimal commas:
`ISO`, the overall score (`Score`, from 2025 `Score <year>`), and the scores of the five
indicators (`Political Context`, `Economic Context`, `Legal Context`, `Social Context`, `Safety`).
Since 2022 the score runs from 0 to 100, higher is freer; the years before used another method and
are not comparable, so they are not read.
-/

namespace Polity.Ingest.Rsf

open Polity

/-- The first year of the current method. -/
def firstYear : Nat := 2022

def url (year : Nat) : String :=
  s!"https://rsf.org/sites/default/files/import_classement/{year}.csv"

/-- The score `which` (`Score`, `Safety`, …) of country `code` in one year's file. -/
def parse (text code which : String) : Except String (Option Float) := do
  let rows := csvRows text ';'
  let some header := rows[0]? | throw "empty answer"
  let some iso := column? header "ISO" | throw "no column ISO"
  let named (h : String) := h == which || (which == "Score" && h.startsWith "Score 2")
  let some col := header.findIdx? (named ·.trimAscii.toString) | throw s!"no column {which}"
  let some row := rows.find? fun r => r.size > max iso col && r[iso]! == code | return none
  return parseNumber? row[col]!

end Polity.Ingest.Rsf
