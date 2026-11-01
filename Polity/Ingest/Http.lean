import Lean.Data.Json

/-!
# Fetching over HTTPS

The providers serve HTTPS only, which `Std` does not speak, so a fetch runs `curl`. Fetching is a
batch job run by hand or by a timer, a process per request costs nothing worth measuring there.
-/

namespace Polity.Ingest

open Lean

/-- `GET` a URL and return the body. -/
def getText (url : String) : IO String := do
  let out ← IO.Process.output {
    cmd := "curl"
    args := #["--silent", "--show-error", "--fail-with-body", "--location", "--max-time", "180",
      "--user-agent", "polity/0.1", url] }
  if out.exitCode != 0 then
    let body := out.stdout.take 300
    throw <| IO.userError s!"GET {url} failed ({out.exitCode}): {out.stderr.trimAscii} {body}"
  return out.stdout

/-- `GET` a URL and parse the body as JSON. -/
def getJson (url : String) : IO Json := do
  match Json.parse (← getText url) with
  | .ok j => return j
  | .error e => throw <| IO.userError s!"GET {url}: not JSON: {e}"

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
