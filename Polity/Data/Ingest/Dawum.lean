import Polity.Data.Ingest.Http
import Polity.Data.Series

/-!
# DAWUM adapter

DAWUM (`api.dawum.de`) collects the published polls on German elections in one JSON document
under the Open Database License: `Parliaments`, `Parties`, `Institutes`, and `Surveys` keyed by
id, each with a `Date`, a `Parliament_ID` and `Results` from party id to percent. A series is one
party's share in the polls for one parliament (filters `parliament` and `party`), as the mean of
the polls published in each month: polls of different institutes differ in method, and the mean
of a month smooths what one institute's house effect would add.
-/

namespace Polity.Ingest.Dawum

open Lean Polity

def url : String := "https://api.dawum.de/"

/-- The monthly mean share of `party` in the polls for `parliament`, with the names of both and
the database's last update. -/
def parse (j : Json) (parliament party : String) :
    Except String (String × Option String × Array Observation) := do
  let surveys ← j.getObjVal? "Surveys"
  let mut byMonth : Array ((Nat × Nat) × Float × Nat) := #[]
  for (_, s) in objEntries surveys do
    unless (s.getObjValAs? String "Parliament_ID").toOption == some parliament do continue
    let some v := ((s.getObjVal? "Results" >>= (·.getObjVal? party)).toOption.bind
      (·.getNum?.toOption)).map (·.toFloat) | continue
    let date ← s.getObjValAs? String "Date"
    let some y := (date.take 4).toNat? | throw s!"bad date {date}"
    let some m := ((date.drop 5).take 2).toNat? | throw s!"bad date {date}"
    byMonth := match byMonth.findIdx? (·.1 == (y, m)) with
      | some i => byMonth.modify i fun (k, sum, n) => (k, sum + v, n + 1)
      | none => byMonth.push ((y, m), v, 1)
  let obs := byMonth.map fun ((y, m), sum, n) =>
    { period := Period.month y m, value := sum / n.toFloat : Observation }
  let name (kind id : String) := (j.getObjVal? kind >>= (·.getObjVal? id) >>=
    (·.getObjValAs? String "Shortcut")).toOption.getD id
  let label := s!"Polls for the {name "Parliaments" parliament}: {name "Parties" party}"
  let updated := (j.getObjVal? "Database" >>= (·.getObjValAs? String "Last_Update")).toOption
  return (label, updated, normaliseObservations obs)

end Polity.Ingest.Dawum
