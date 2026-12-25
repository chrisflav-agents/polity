import Polity.Data.Ingest.Http
import Polity.Data.Series

/-!
# World Bank adapter

The World Bank's indicator API (`api.worldbank.org/v2`) answers with a two-element array: paging
metadata, then one row per year with `date` and `value` (`null` where there is no observation).
All observations of one country fit on one page with `per_page=20000`.
-/

namespace Polity.Ingest.WorldBank

open Lean Polity

def url (country code : String) : String :=
  s!"https://api.worldbank.org/v2/country/{country}/indicator/{code}?format=json&per_page=20000"

/-- Parse an indicator API answer. -/
def parse (j : Json) : Except String (String × Option String × Array Observation) := do
  let arr ← j.getArr?
  let some info := arr[0]? | throw "empty answer"
  if let .ok msg := info.getObjVal? "message" then
    throw s!"World Bank error: {msg.compress}"
  let some rows := arr[1]? | throw "no data rows (unknown indicator or country?)"
  let rows ← match rows with
    | .null => pure #[]
    | r => r.getArr?
  let updated := (info.getObjValAs? String "lastupdated").toOption
  let label := (rows[0]?.bind fun r =>
    (r.getObjVal? "indicator" >>= (·.getObjValAs? String "value")).toOption).getD ""
  let obs ← rows.filterMapM fun r => do
    let v := r.getObjValD "value"
    if v.isNull then return none
    let value ← fromJson? (α := Float) v
    let date ← r.getObjValAs? String "date"
    let some period := Period.parse? date | throw s!"unparseable date {date}"
    let flag := (r.getObjValAs? String "obs_status").toOption.filter (· != "")
    return some { period, value, flag }
  return (label, updated, normaliseObservations obs)

end Polity.Ingest.WorldBank
