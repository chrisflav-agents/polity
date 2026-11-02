import Lean.Data.Json

/-!
# Fetching over HTTPS

The providers serve HTTPS only, which `Std` does not speak, so a fetch runs `curl`. Fetching is a
batch job run by hand or by a timer, a process per request costs nothing worth measuring there.
-/

namespace Polity.Ingest

open Lean

/-- Bytes as UTF-8, or as Latin-1 where they are not valid UTF-8: some providers still serve it. -/
def decode (b : ByteArray) : String :=
  match String.fromUTF8? b with
  | some s => s
  | none => b.foldl (fun s c => s.push (Char.ofNat c.toNat)) ""

/-- `GET` a URL and return the body. -/
def getText (url : String) : IO String := do
  let child ← IO.Process.spawn {
    cmd := "curl"
    args := #["--silent", "--show-error", "--fail-with-body", "--location", "--max-time", "180",
      "--retry", "2", "--retry-all-errors",
      "--user-agent", "polity/0.1", url]
    stdout := .piped, stderr := .piped }
  let body := decode (← child.stdout.readBinToEnd)
  let err ← child.stderr.readToEnd
  let code ← child.wait
  if code != 0 then
    throw <| IO.userError s!"GET {url} failed ({code}): {err.trimAscii} {body.take 300}"
  return body

/-- `GET` a URL and parse the body as JSON. -/
def getJson (url : String) : IO Json := do
  match Json.parse (← getText url) with
  | .ok j => return j
  | .error e => throw <| IO.userError s!"GET {url}: not JSON: {e}"

/-- The members of a JSON object, in key order. -/
def objEntries (j : Json) : Array (String × Json) :=
  match j with
  | .obj kvs => kvs.foldl (fun acc k v => acc.push (k, v)) #[]
  | _ => #[]

/-- The current time as ISO 8601 UTC, to the second. -/
def nowIso : IO String := do
  let out ← IO.Process.output { cmd := "date", args := #["-u", "+%Y-%m-%dT%H:%M:%SZ"] }
  return out.stdout.trimAscii.toString

/-- Percent-encode a query parameter value. -/
def urlEncode (s : String) : String :=
  s.foldl (init := "") fun acc c =>
    if c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~' then acc.push c
    else
      (String.toUTF8 (String.singleton c)).foldl (init := acc) fun acc b =>
        let hex := "0123456789ABCDEF".toList
        acc.push '%' |>.push (hex.getD (b.toNat / 16) '0') |>.push (hex.getD (b.toNat % 16) '0')

end Polity.Ingest
