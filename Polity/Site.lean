import Polity.Doc.Export
import Polity.Api.Handlers
import Polity.Models.Translations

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

Each language other than English (`Locale.all`) has its own files below `<code>/`, such as
`de/analyses.json`:

* `analyses/<slug>.json` for each analysis written in the language, from its document there
  (`Entry.translations`), computed in the language. Its figures and numbers must be those of the
  English page: the same, and with the same values; only the words may differ, and every text
  Lean writes into a figure or a trace (a table cell, a text value, a step, a note) must carry the
  same numbers, as the language writes them (`numbersDiffer`). An analysis not
  written in the language has no file there: the website shows the English one, marked.
* `analyses.json`, every analysis, in the language where it is written in it and otherwise in
  English with `fallback` set;
* `models.json` and `catalog.json`, with the words of each model, indicator and country in the
  language where they are translated (`Polity.Models.localize`, `Polity.Catalog.localize`), and
  otherwise in English with `fallback` set.

The data browser's files of countries and series hold no words to translate, and are shared.
-/

namespace Polity.Site

open Lean Doc

/-- An analysis to publish: its document, the file it is written in, and its documents in other
languages. -/
structure Entry where
  doc : Verso.Doc.Part Analysis
  source : String
  /-- The analysis in each language it is written in besides English: the same slug, the same
  figures and numbers, its own words. -/
  translations : Array (Locale × Verso.Doc.Part Analysis) := #[]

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
  /-- Set in a language other than English when the analysis is not written in it, so that its
  title and summary are the English ones; absent in English. -/
  fallback : Option Bool := none
  deriving Repr, Inhabited, ToJson, FromJson

instance (priority := high) : ToJson Summary :=
  ⟨fun s => Json.withoutNulls ["fallback"] (instToJsonSummary.toJson s)⟩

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

/-- The summary of a page in the list of analyses. -/
def Summary.ofPage (p : Page) : Summary :=
  { slug := p.slug, title := p.title, date := p.date, summary := p.summary, tags := p.tags,
    buildsOn := p.buildsOn, usedBy := p.usedBy, figures := p.figures.size }

/-- The pieces of a text: runs of digits joined by `.` or `,` (`2.1`, `01.07.2026`), marked, and the
text between them. -/
private def numberPieces (s : String) : Array (Bool × String) := Id.run do
  let cs := s.toList.toArray
  let digit (i : Nat) : Bool := (cs[i]?.map Char.isDigit).getD false
  let mut out := #[]
  let mut cur := ""
  let mut i := 0
  while i < cs.size do
    if digit i then
      let mut j := i
      let mut joined := false
      while digit j || ((cs[j]? == some '.' || cs[j]? == some ',') && digit (j + 1)) do
        if !digit j then joined := true
        j := j + 1
      let piece := String.ofList (cs.extract i j).toList
      if joined then
        out := out.push (false, cur) |>.push (true, piece)
        cur := ""
      else cur := cur ++ piece
      i := j
    else
      cur := cur.push cs[i]!
      i := i + 1
  return out.push (false, cur)

/-- Two texts without the numbers written in the same characters in both, as often in each:
text copied between the languages, such as a German citation in the English page
(`Übersichten B 2.1 und B 2.3`, `zum 01.07.2026`), carries its numbers as they are. Only numbers
with a `.` or a `,` are taken out, which the two languages would read differently; a number
grouped by a space, as English writes it, is left in, so a German text that writes it so fails. -/
def withoutCopiedNumbers (a b : String) : String × String :=
  let pa := numberPieces a
  let pb := numberPieces b
  let marked (ps : Array (Bool × String)) := ps.filterMap fun (m, t) => if m then some t else none
  let (ma, mb) := (marked pa, marked pb)
  let count (xs : Array String) (t : String) := (xs.filter (· == t)).size
  let keep (ps : Array (Bool × String)) : String := String.join <| ps.toList.map fun (m, t) =>
    if m && count ma t == count mb t then " " else t
  (keep pa, keep pb)

/-- How the JSON of a figure or value in another language differs from the English in its
numbers: every number, list and key must be the same, except the marks of untranslated text
(`fallback`); and every text must write the same numbers, each as its language writes them, in
any order (`numbersIn`), apart from numbers copied as they are (`withoutCopiedNumbers`). So a table cell, a text value, a step, a note or a label that Lean
writes in German must carry exactly the numbers of the English one. -/
partial def jsonNumbersDiffer (l : Locale) (path : String) : Json → Json → Array String
  | .str a, .str b =>
    if a == b then #[] else
      let (a', b') := withoutCopiedNumbers a b
      let x := (numbersIn .en a').qsort (· < ·)
      let y := (numbersIn l b').qsort (· < ·)
      if x == y then #[] else
        #[s!"{path}: \"{a}\" has the numbers {x.toList} in English, but \"{b}\" has {y.toList}"]
  | .arr xs, .arr ys =>
    if xs.size != ys.size then
      #[s!"{path}: {xs.size} items in English, {ys.size} in the translation"]
    else
      (xs.zip ys).zipIdx.flatMap fun ((x, y), i) => jsonNumbersDiffer l s!"{path}[{i}]" x y
  | .obj a, .obj b =>
    let keys := (a.toList.map (·.1) ++ (b.toList.map (·.1)).filter fun k => !a.contains k)
      |>.filter (· != "fallback")
    keys.toArray.flatMap fun k =>
      jsonNumbersDiffer l s!"{path}.{k}" ((a.get? k).getD .null) ((b.get? k).getD .null)
  | x, y =>
    if x.compress == y.compress then #[] else
      #[s!"{path} is {x.compress} in English but {y.compress} in the translation"]

/-- How a page in another language differs from the English one in its figures and numbers:
each must be in both, with the same values, and its texts with the same numbers
(`jsonNumbersDiffer`). -/
def numbersDiffer (l : Locale) (en other : Page) : Array String := Id.run do
  let mut out := #[]
  let where_ := s!"{other.slug}"
  for f in en.figures do
    match other.figures.find? (·.name == f.name) with
    | none => out := out.push s!"{where_}: the translation has no figure {f.name}"
    | some g =>
      out := out ++ jsonNumbersDiffer l s!"{where_}: figure {f.name}"
        (toJson { f with source := "" }) (toJson { g with source := "" })
  for v in en.values do
    match other.values.find? (·.name == v.name) with
    | none => out := out.push s!"{where_}: the translation has no value {v.name}"
    | some w =>
      out := out ++ jsonNumbersDiffer l s!"{where_}: value {v.name}"
        (toJson { v with source := "" }) (toJson { w with source := "" })
  for f in other.figures do
    unless en.figures.any (·.name == f.name) do
      out := out.push s!"{where_}: figure {f.name} is not in the English page"
  for v in other.values do
    unless en.values.any (·.name == v.name) do
      out := out.push s!"{where_}: value {v.name} is not in the English page"
  return out

/-- The pages of the analyses written in a language, from their documents there, each checked
against its English page, with the problems that keep them from being published. -/
def translatedPages (store : Store) (entries : Array Entry) (english : Array Page)
    (l : Locale) : Array Page × Array String := Id.run do
  let mut pages := #[]
  let mut problems := #[]
  for e in entries do
    let some (_, doc) := e.translations.find? (·.1 == l) | continue
    let some en := english.find? (·.slug == (e.doc.metadata.getD {}).slug)
      | problems := problems.push s!"{e.source}: the {l} document has no English page"; continue
    match exportPage store doc e.source l with
    | .error es => problems := problems ++ es.map (s!"{l}: " ++ ·)
    | .ok (p, st) =>
      if p.slug != en.slug then
        problems := problems.push s!"{e.source}: the {l} document has the slug {p.slug}, not {en.slug}"
      problems := problems ++ numbersDiffer l en p
      for s in st.analysisRefs do
        unless english.any (·.slug == s) do problems := problems.push s!"{p.slug} ({l}): no analysis {s}"
      for s in p.buildsOn do
        unless english.any (·.slug == s) do
          problems := problems.push s!"{p.slug} ({l}): builds on no analysis {s}"
      pages := pages.push { p with usedBy := en.usedBy }
  return (pages, problems)

/-- The files of a language other than English, below its code: the analyses written in it, the
list of analyses, the models and the catalog. -/
def localeFiles (english : Array Page) (translated : Array Page)
    (modelPages : Array ModelPage) (l : Locale) : Array File :=
  let dir := System.FilePath.mk l.code
  let summaries := ((english.filter (·.listed)).map fun en =>
    match translated.find? (·.slug == en.slug) with
    | some p => Summary.ofPage p
    | none => { Summary.ofPage en with fallback := some true }).qsort (·.date > ·.date)
  let models : Array ModelPage := modelPages.map fun mp =>
    { mp with model := Models.localize l mp.model }
  let catalog : Api.CatalogResponse :=
    { countries := Catalog.countries.map (Catalog.localizeCountry l),
      indicators := Catalog.indicators.map (Catalog.localize l · |>.1),
      families := Catalog.families }
  #[(dir / "analyses.json", toJson summaries), (dir / "models.json", toJson models),
    (dir / "catalog.json", toJson catalog)] ++
    translated.map fun p => (dir / "analyses" / s!"{p.slug}.json", toJson p)

/-- Every file of the site, or the problems that keep it from being built. -/
def build (store : Store) (entries : Array Entry) (models : Array Model) :
    Except (Array String) (Array File) := do
  let (pages, problems) := pages store entries models
  if !problems.isEmpty then throw problems
  let summaries : Array Summary := (pages.filter (·.listed)).map Summary.ofPage
  -- Newest first.
  let summaries := summaries.qsort (·.date > ·.date)
  let modelPages : Array ModelPage := models.map fun m =>
    { model := m, usedBy := (pages.filter (modelsOf · |>.contains m.id)).map (·.slug) }
  let index : Array File :=
    #[("analyses.json", toJson summaries), ("models.json", toJson modelPages)]
  let mut others : Array File := #[]
  for l in Locale.all.filter (· != .en) do
    let (translated, problems) := translatedPages store entries pages l
    if !problems.isEmpty then throw problems
    others := others ++ localeFiles pages translated modelPages l
  return index ++
    pages.map (fun p => (System.FilePath.mk "analyses" / s!"{p.slug}.json", toJson p)) ++
    dataFiles store ++ others

/-- Write the files below `out`, replacing what was there. -/
def write (out : System.FilePath) (files : Array File) : IO Unit := do
  if ← out.pathExists then IO.FS.removeDirAll out
  for (path, json) in files do
    let full := out / path
    if let some parent := full.parent then IO.FS.createDirAll parent
    IO.FS.writeFile full json.compress

end Polity.Site
