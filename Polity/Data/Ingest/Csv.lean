import Lean.Data.Json

/-!
# CSV

The OECD, Our World in Data and Reporters Without Borders publish CSV: a header row, then one row
per observation. The separator varies (RSF uses `;`), fields may be quoted.
-/

namespace Polity.Ingest

/-- The rows of a CSV text, with quoted fields (`"a, b"`, `""` for a quote), separated by `sep`. -/
def csvRows (text : String) (sep : Char := ',') : Array (Array String) := Id.run do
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
      if c == sep then
        row := row.push field
        field := ""
      else if c == '\n' then
        rows := rows.push (row.push field)
        row := #[]
        field := ""
      else if c != '\r' then field := field.push c
  if !row.isEmpty || field != "" then rows := rows.push (row.push field)
  return rows

/-- The position of a column in a header, ignoring a byte order mark before the first. -/
def column? (header : Array String) (name : String) : Option Nat :=
  header.findIdx? fun h => (h.dropWhile (· == '\uFEFF')).toString.trimAscii.toString == name

/-- A number as written in a CSV field, with a decimal point or comma. -/
def parseNumber? (s : String) : Option Float :=
  let s := s.trimAscii.toString.replace "," "."
  if s.isEmpty then none
  else (Lean.Json.parse s).toOption.bind (·.getNum?.toOption) |>.map (·.toFloat)

end Polity.Ingest
