import Polity

/-!
# `polity`

```
polity fetch [--data dir] [--country CODE]... [--indicator ID]...   refresh the series store
polity serve [--data dir] [--port N] [--host H] [--static dir]      serve the API (and frontend)
polity freeze [--data dir] [--reform ID]... [--refreeze]            fix reform trends in advance
polity gen-ts [path]                                                write the TypeScript types
```
-/

open Polity

def usage : String :=
  "usage: polity fetch [--data dir] [--country CODE]... [--indicator ID]...\n\
  \x20      polity serve [--data dir] [--port N] [--host H] [--static dir]\n\
  \x20      polity freeze [--data dir] [--reform ID]... [--refreeze]\n\
  \x20      polity gen-ts [path]"

/-- The values of every `--flag value` occurrence. -/
def flagValues (flag : String) : List String → List String
  | f :: v :: rest => if f == flag then v :: flagValues flag rest else flagValues flag (v :: rest)
  | _ => []

def flagValue (flag : String) (args : List String) : Option String := (flagValues flag args).head?

def dataDir (args : List String) : System.FilePath := (flagValue "--data" args).getD "data"

def fetch (args : List String) : IO UInt32 := do
  let dir := dataDir args
  let countryCodes := flagValues "--country" args
  let indicatorIds := flagValues "--indicator" args
  let countries := Catalog.countries.filter fun c =>
    countryCodes.isEmpty || countryCodes.contains c.code
  let indicators := Catalog.indicators.filter fun i =>
    indicatorIds.isEmpty || indicatorIds.contains i.id
  for code in countryCodes do
    if (Catalog.country? code).isNone then IO.eprintln s!"unknown country {code}"; return 2
  for id in indicatorIds do
    if (Catalog.indicator? id).isNone then IO.eprintln s!"unknown indicator {id}"; return 2
  let mut failures := 0
  for c in countries do
    for i in indicators do
      try
        let s ← Ingest.fetchSeries c i
        Store.save dir s
        let span := match s.observations[0]?, s.observations.back? with
          | some a, some b => s!"{a.period}–{b.period}"
          | _, _ => "empty"
        IO.println s!"{c.code} {i.id}: {s.observations.size} observations, {span} \
          ({s.provenance.provider} {s.provenance.dataset})"
      catch e =>
        failures := failures + 1
        IO.eprintln s!"{c.code} {i.id}: {e}"
  return if failures == 0 then 0 else 1

def serve (args : List String) : IO UInt32 := do
  let dir := dataDir args
  let (store, problems) ← Store.load dir
  for p in problems do IO.eprintln s!"polity: {p}"
  IO.println s!"polity: {store.series.size} series loaded from {dir}"
  let port ← match flagValue "--port" args with
    | none => pure 8070
    | some p => match p.toNat? with
      | some n => if n > 0 && n < 65536 then pure n.toUInt16 else
          IO.eprintln s!"bad port {p}"; return 2
      | none => IO.eprintln s!"bad port {p}"; return 2
  let host := (flagValue "--host" args).getD "127.0.0.1"
  let staticDir := (flagValue "--static" args).map System.FilePath.mk
  Api.Server.run store { host, port, staticDir }
  return 0

/-- Freeze the trends of reforms that have not shown in the data yet, keeping those already
frozen unless `--refreeze`. -/
def freezeCmd (args : List String) : IO UInt32 := do
  let dir := dataDir args
  let reformIds := flagValues "--reform" args
  let refreeze := args.contains "--refreeze"
  let (store, problems) ← Store.load dir
  for p in problems do IO.eprintln p
  let today := ((← Ingest.nowIso).take 10).toString
  for c in Catalog.countries do
    for r in Catalog.reformsOf c.code do
      unless reformIds.isEmpty || reformIds.contains r.id do continue
      let fresh := Api.baselinesToFreeze store c r today refreeze
      if fresh.isEmpty then continue
      let kept := (store.baselines.getD (c.code, r.id) #[]).filter fun b =>
        !fresh.any fun f => f.indicator == b.indicator && f.transforms == b.transforms
      Store.saveBaselines dir c.code r.id (kept ++ fresh)
      for b in fresh do
        IO.println s!"{c.code} {r.id} {b.indicator}: {b.trend.model} trend fitted to the data \
          until {b.dataUntil}"
  return 0

/-- Where `gen-ts` writes unless told otherwise. -/
def typeScriptPath : System.FilePath := "frontend/src/api/types.gen.ts"

def genTs (args : List String) : IO UInt32 := do
  let path := args.head?.map System.FilePath.mk |>.getD typeScriptPath
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.FS.writeFile path Api.typeScript
  IO.println s!"wrote {path}"
  return 0

def main (args : List String) : IO UInt32 := do
  match args with
  | "fetch" :: rest => fetch rest
  | "serve" :: rest => serve rest
  | "freeze" :: rest => freezeCmd rest
  | "gen-ts" :: rest => genTs rest
  | _ => IO.eprintln usage; return 2
