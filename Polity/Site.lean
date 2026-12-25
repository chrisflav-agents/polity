import Polity.Doc.Export
import Polity.Api.Handlers

/-!
# The static site

`polity build-site` writes everything the website reads as JSON files, so that the site can be
served by any static file server and every number on it is fixed when it is built:

* `analyses.json`, the list of analyses, and `analyses/<slug>.json`, each analysis with its
  figures and numbers computed and traced;
* `models.json`, the models, each with the analyses that use it;
* `catalog.json`, `countries/<code>.json` and `series/<code>/<indicator>/<view>.json`, the data
  browser: every stored series in each of the views the browser offers.

The build fails, writing nothing, if a figure or number cannot be computed, or if an analysis
refers to an analysis, a model or a series that does not exist.
-/

namespace Polity.Site

open Lean Doc

/-- An analysis to publish: its document and the file it is written in. -/
structure Entry where
  doc : Verso.Doc.Part Analysis
  source : String

/-- An analysis in the list of analyses. -/
structure Summary where
  slug : String
  title : String
  date : String
  summary : String
  tags : Array String
  buildsOn : Array String
  usedBy : Array String
  figures : Nat
  deriving Repr, Inhabited, ToJson, FromJson

/-- A model with the analyses that use it. -/
structure ModelPage where
  model : Model
  usedBy : Array String
  deriving Repr, Inhabited, ToJson, FromJson

/-- The transforms of the data browser for an indicator, as the browser names them; they must
match `viewsFor` in `frontend/src/pages/Explorer.tsx`. -/
def views (i : Indicator) : Array String :=
  #[""] ++ (if i.nominal then #["real"] else #[]) ++
    (if i.measure == .level || i.measure == .index then
      #["pct", "index:2015"] ++ (if i.nominal then #["real,index:2015"] else #[])
    else #["diff"])

/-- The file name of a view: `published` for the series as published. -/
def viewFile (transform : String) : String :=
  if transform.isEmpty then "published"
  else (transform.replace ":" "-").replace "," "+"

/-- A file to write: its path below the output directory and its contents. -/
abbrev File := System.FilePath × Json

/-- The pages of the analyses, and the problems that keep them from being published. -/
def pages (store : Store) (entries : Array Entry) (models : Array Model) :
    Array Page × Array String := Id.run do
  let mut pages := #[]
  let mut problems := #[]
  let mut refs := #[]
  for e in entries do
    match exportPage store e.doc e.source with
    | .ok (p, st) =>
      if pages.any (·.slug == p.slug) then
        problems := problems.push s!"{e.source}: slug {p.slug} is taken"
      pages := pages.push p
      refs := refs.push (p.slug, st)
    | .error es => problems := problems ++ es
  let slugs := pages.map (·.slug)
  for (slug, st) in refs do
    for s in st.analysisRefs do
      unless slugs.contains s do problems := problems.push s!"{slug}: no analysis {s}"
    for m in st.modelRefs do
      unless models.any (·.id == m) do problems := problems.push s!"{slug}: no model {m}"
    for (c, i) in st.seriesRefs do
      if (store.find? c i).isNone then problems := problems.push s!"{slug}: no series {i} for {c}"
  for p in pages do
    for s in p.buildsOn do
      unless slugs.contains s do problems := problems.push s!"{p.slug}: builds on no analysis {s}"
    for f in p.figures do
      for m in f.trace.models do
        unless models.any (·.id == m) do problems := problems.push s!"{f.name}: no model {m}"
  let all := pages
  let usedBy (slug : String) := (all.filter (·.buildsOn.contains slug)).map (·.slug)
  return (all.map fun p => { p with usedBy := usedBy p.slug }, problems)

/-- The models a page uses, in its figures, its numbers or its links. -/
def modelsOf (p : Page) : Array String :=
  let traced := (p.figures.map (·.trace)) ++ (p.values.map (·.trace))
  traced.foldl (init := #[]) fun acc t =>
    t.models.foldl (init := acc) fun acc m => if acc.contains m then acc else acc.push m

/-- The files of the data browser. -/
def dataFiles (store : Store) : Array File := Id.run do
  let get (segments : List String) (params : List (String × String) := []) : Option Json :=
    let r := Api.handle store segments fun k => (params.find? (·.1 == k)).map (·.2)
    if r.status == 200 then some r.body else none
  let mut files : Array File := #[]
  if let some j := get ["catalog"] then files := files.push ("catalog.json", j)
  for c in Catalog.countries do
    if let some j := get ["countries", c.code] then
      files := files.push (System.FilePath.mk "countries" / s!"{c.code}.json", j)
    for i in Catalog.indicators do
      if (store.find? c.code i.id).isNone then continue
      for v in views i do
        if let some j := get ["countries", c.code, "series", i.id] [("transform", v)] then
          let path := System.FilePath.mk "series" / c.code / i.id / s!"{viewFile v}.json"
          files := files.push (path, j)
  return files

/-- Every file of the site, or the problems that keep it from being built. -/
def build (store : Store) (entries : Array Entry) (models : Array Model) :
    Except (Array String) (Array File) := do
  let (pages, problems) := pages store entries models
  if !problems.isEmpty then throw problems
  let summaries : Array Summary := (pages.filter (·.listed)).map fun p =>
    { slug := p.slug, title := p.title, date := p.date, summary := p.summary, tags := p.tags,
      buildsOn := p.buildsOn, usedBy := p.usedBy, figures := p.figures.size }
  -- Newest first.
  let summaries := summaries.qsort (·.date > ·.date)
  let modelPages : Array ModelPage := models.map fun m =>
    { model := m, usedBy := (pages.filter (modelsOf · |>.contains m.id)).map (·.slug) }
  let index : Array File :=
    #[("analyses.json", toJson summaries), ("models.json", toJson modelPages)]
  return index ++
    pages.map (fun p => (System.FilePath.mk "analyses" / s!"{p.slug}.json", toJson p)) ++
    dataFiles store

/-- Write the files below `out`, replacing what was there. -/
def write (out : System.FilePath) (files : Array File) : IO Unit := do
  if ← out.pathExists then IO.FS.removeDirAll out
  for (path, json) in files do
    let full := out / path
    if let some parent := full.parent then IO.FS.createDirAll parent
    IO.FS.writeFile full json.compress

end Polity.Site
