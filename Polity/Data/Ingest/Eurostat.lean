import Polity.Data.Ingest.Http
import Polity.Data.Series
import Polity.Data.Indicator

/-!
# Eurostat adapter

Eurostat's dissemination API answers in JSON-stat 2.0: a cube with dimensions listed in `id`, their
sizes in `size`, and the values in a sparse object keyed by the flat row-major index. A source
fixes every dimension but `time` with its filters and the country, so the cube has a single cell
in every other dimension and the index of a value is its position on the time axis. A cube with
more than one cell elsewhere means the filters are incomplete, and the adapter says which
dimension is left open rather than mixing series.
-/

namespace Polity.Ingest.Eurostat

open Lean Polity

def base : String := "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data"

def url (geo : String) (spec : SourceSpec) : String :=
  let filters := spec.filters.toList.map fun f => s!"{f.key}={urlEncode f.value}"
  let query := "&".intercalate ([s!"geo={geo}"] ++ filters ++ ["format=JSON", "lang=EN"])
  s!"{base}/{spec.dataset}?{query}"

/-- The members of a JSON object. -/
private def entries (kvs : Std.TreeMap.Raw String Json) : Array (String × Json) :=
  kvs.foldl (fun acc k v => acc.push (k, v)) #[]

/-- The category index of a dimension: code to position. -/
private def categoryIndex (dim : Json) : Except String (Array (String × Nat)) := do
  let idx ← dim.getObjVal? "category" >>= (·.getObjVal? "index")
  match idx with
  | .obj kvs => (entries kvs).mapM fun (k, v) => return (k, ← fromJson? v)
  | .arr codes => codes.mapIdxM fun i c => return (← c.getStr?, i)
  | _ => throw "dimension index is neither an object nor an array"

/-- Parse a JSON-stat answer. -/
def parse (j : Json) : Except String (String × Option String × Array Observation) := do
  if let .ok err := j.getObjVal? "error" then
    throw s!"Eurostat error: {err.compress}"
  let ids ← j.getObjValAs? (Array String) "id"
  let sizes ← j.getObjValAs? (Array Nat) "size"
  let dims ← j.getObjVal? "dimension"
  for (id, size) in ids.zip sizes do
    if id != "time" && size != 1 then
      throw s!"the filters leave dimension '{id}' open ({size} values): fix it in the source"
  let times ← categoryIndex (← dims.getObjVal? "time")
  let values ← match j.getObjValD "value" with
    | .obj kvs => pure (entries kvs)
    | .null => pure #[]
    | _ => throw "values are not an object"
  let status : Array (String × String) := match j.getObjValD "status" with
    | .obj kvs => (entries kvs).filterMap fun (k, v) => (Json.getStr? v).toOption.map (k, ·)
    | _ => #[]
  let obs ← values.filterMapM fun (k, v) => do
    if v.isNull then return none
    let some i := k.toNat? | throw s!"bad value index {k}"
    let some (code, _) := times.find? (·.2 == i) | throw s!"no period at index {i}"
    let some period := Period.parse? code | throw s!"unparseable period {code}"
    let value ← fromJson? (α := Float) v
    let flag := (status.find? (·.1 == k)).map (·.2)
    return some { period, value, flag }
  let label := (j.getObjValAs? String "label").toOption.getD ""
  let updated := (j.getObjValAs? String "updated").toOption
  return (label, updated, normaliseObservations obs)

end Polity.Ingest.Eurostat
