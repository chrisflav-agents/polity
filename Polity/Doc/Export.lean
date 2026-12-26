import Polity.Doc.Genre

/-!
# Analyses as pages

The website does not read Verso documents: the site build turns each into a `Page`, its text as a
tree of `DocNode`s and its figures and numbers computed on the store, each with its trace. A figure
or number that cannot be computed is an error of the build, not a gap on the page.

Figures and numbers are referred to in the text by their Lean name; the page holds each once, with
its result, so that a figure shown twice is computed once.
-/

namespace Polity.Doc

open Lean Verso

/-- The kinds of text node. Inline: `text`, `emph`, `bold`, `code`, `math`, `displayMath`, `link`,
`footnote`, `image`, `span`, and the references `value`, `analysisLink`, `modelLink`,
`seriesLink`. Block: `para`, `codeBlock`, `ul`, `ol`, `item`, `dl`, `term`, `definition`,
`blockquote`, `group` and `figure`. -/
inductive NodeKind where
  | text | emph | bold | code | math | displayMath | link | footnote | image | span
  | value | analysisLink | modelLink | seriesLink
  | para | codeBlock | ul | ol | item | dl | term | definition | blockquote | group | figure
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- A node of text: what it holds depends on its kind. -/
structure DocNode where
  kind : NodeKind
  /-- The text of `text`, `code`, `math` and `codeBlock`, the alt text of `image`. -/
  text : String := ""
  /-- The address of `link` and `image`. -/
  url : String := ""
  /-- The Lean name of a figure or value, the slug of an analysis, the id of a model, or
  `country/indicator` of a series. -/
  ref : String := ""
  /-- The start of an ordered list. -/
  start : Int := 1
  children : Array DocNode := #[]
  deriving Repr, Inhabited, ToJson, FromJson

/-- A section of an analysis. -/
structure Section where
  title : String
  anchor : String
  content : Array DocNode
  sections : Array Section
  deriving Repr, Inhabited, ToJson, FromJson

/-- A figure as computed for the page. -/
structure FigureEntry where
  /-- The Lean name, by which the text refers to it. -/
  name : String
  /-- The file and line that define it. -/
  source : String
  figure : Figure
  trace : Trace
  deriving Repr, Inhabited, ToJson, FromJson

/-- A number in the text, as computed for the page. -/
structure ValueEntry where
  name : String
  source : String
  quantity : Quantity
  trace : Trace
  deriving Repr, Inhabited, ToJson, FromJson

/-- An analysis as the website shows it. -/
structure Page where
  slug : String
  title : String
  date : String
  summary : String
  tags : Array String
  /-- The slugs of the analyses it builds on. -/
  buildsOn : Array String
  listed : Bool := true
  /-- The slugs of the analyses that build on it, filled in by the site build. -/
  usedBy : Array String := #[]
  content : Array DocNode
  sections : Array Section
  figures : Array FigureEntry
  values : Array ValueEntry
  /-- Every series the figures and numbers read, with its provenance. -/
  series : Array SeriesUse
  /-- The Lean module of the analysis. -/
  source : String
  deriving Repr, Inhabited, ToJson, FromJson

/-- What the export collects while it walks a document. -/
structure ExportState where
  figures : Array FigureEntry := #[]
  values : Array ValueEntry := #[]
  series : Array SeriesUse := #[]
  /-- References to other analyses, models and series, checked by the site build. -/
  analysisRefs : Array String := #[]
  modelRefs : Array String := #[]
  seriesRefs : Array (String × String) := #[]
  errors : Array String := #[]

/-- The export reads the store and the language the page is written in. -/
abbrev ExportM := ReaderT Calc.Env (StateM ExportState)

private def addError (msg : String) : ExportM Unit :=
  modify fun s => { s with errors := s.errors.push msg }

/-- Keep a trace's series in the page's table, and the trace without them. -/
private def keepSeries (t : Trace) : ExportM Trace := do
  let known (acc : Array SeriesUse) (u : SeriesUse) : Bool :=
    acc.any fun v => v.country == u.country && v.indicator == u.indicator
  modify fun s =>
    { s with series := t.series.foldl (init := s.series) fun acc u =>
        if known acc u then acc else acc.push u }
  return { t with series := #[] }

private def addFigure (f : FigureRef) : ExportM Unit := do
  let name := f.name.toString
  if (← get).figures.any (·.name == name) then return
  let env ← read
  match f.run.run env.store env.locale with
  | .ok (figure, trace) => do
    let trace ← keepSeries trace
    modify fun s => { s with figures := s.figures.push { name, source := f.source, figure, trace } }
  | .error e => addError s!"figure {name} ({f.source}): {e}"

private def addValue (v : ValueRef) : ExportM Unit := do
  let name := v.name.toString
  if (← get).values.any (·.name == name) then return
  let env ← read
  match v.run.run env.store env.locale with
  | .ok (quantity, trace) => do
    let trace ← keepSeries trace
    modify fun s => { s with values := s.values.push { name, source := v.source, quantity, trace } }
  | .error e => addError s!"value {name} ({v.source}): {e}"

private def node (kind : NodeKind) (children : Array DocNode) : DocNode := { kind, children }

partial def exportInline : Doc.Inline Analysis → ExportM DocNode
  | .text s => pure { kind := .text, text := s }
  | .emph xs => node .emph <$> xs.mapM exportInline
  | .bold xs => node .bold <$> xs.mapM exportInline
  | .code s => pure { kind := .code, text := s }
  | .math .inline s => pure { kind := .math, text := s }
  | .math .display s => pure { kind := .displayMath, text := s }
  | .linebreak _ => pure { kind := .text, text := " " }
  | .link xs url => do pure { kind := .link, url, children := ← xs.mapM exportInline }
  | .footnote name xs => do
    pure { kind := .footnote, ref := name, children := ← xs.mapM exportInline }
  | .image alt url => pure { kind := .image, text := alt, url }
  | .concat xs => node .span <$> xs.mapM exportInline
  | .other ext xs => do
    let children ← xs.mapM exportInline
    match ext with
    | .value v =>
      addValue v
      pure { kind := .value, ref := v.name.toString }
    | .analysis slug =>
      modify fun s => { s with analysisRefs := s.analysisRefs.push slug }
      pure { kind := .analysisLink, ref := slug, children }
    | .model id =>
      modify fun s => { s with modelRefs := s.modelRefs.push id }
      pure { kind := .modelLink, ref := id, children }
    | .series c i =>
      modify fun s => { s with seriesRefs := s.seriesRefs.push (c, i) }
      pure { kind := .seriesLink, ref := s!"{c}/{i}", children }

partial def exportBlock : Doc.Block Analysis → ExportM DocNode
  | .para xs => node .para <$> xs.mapM exportInline
  | .code s => pure { kind := .codeBlock, text := s }
  | .ul items => node .ul <$> items.mapM fun i => node .item <$> i.contents.mapM exportBlock
  | .ol start items => do
    let children ← items.mapM fun i => node .item <$> i.contents.mapM exportBlock
    pure { kind := .ol, start, children }
  | .dl items => do
    let children ← items.flatMapM fun i => do
      pure #[node .term (← i.term.mapM exportInline), node .definition (← i.desc.mapM exportBlock)]
    pure (node .dl children)
  | .blockquote bs => node .blockquote <$> bs.mapM exportBlock
  | .concat bs => node .group <$> bs.mapM exportBlock
  | .other (.figure f) caption => do
    addFigure f
    pure { kind := .figure, ref := f.name.toString, children := ← caption.mapM exportBlock }

/-- The anchor of a section: its own if it has one, else its title in lower case with dashes. -/
def anchorOf (md : Option Meta) (title : String) : String :=
  match md with
  | some m => if m.anchor.isEmpty then slugify title else m.anchor
  | none => slugify title
where
  slugify (t : String) : String :=
    let cs := t.toList.map fun c => if c.isAlphanum then c.toLower else '-'
    let s := String.ofList cs
    "-".intercalate ((s.splitOn "-").filter (!·.isEmpty))

partial def exportSection (p : Doc.Part Analysis) : ExportM Section := do
  pure { title := p.titleString, anchor := anchorOf p.metadata p.titleString,
         content := ← p.content.mapM exportBlock, sections := ← p.subParts.mapM exportSection }

/-- An analysis as a page in a language, with what it refers to, or the errors that keep it from
being one. -/
def exportPage (store : Store) (doc : Doc.Part Analysis) (source : String)
    (locale : Locale := .en) : Except (Array String) (Page × ExportState) :=
  let md := doc.metadata.getD {}
  let ((content, sections), st) := (do
      let c ← doc.content.mapM exportBlock
      let s ← doc.subParts.mapM exportSection
      pure (c, s) : ExportM _).run { store, locale } |>.run {}
  let errors := st.errors ++
    (if md.slug.isEmpty then #[s!"{source}: the analysis has no slug"] else #[]) ++
    (if md.summary.isEmpty then #[s!"{source}: the analysis has no summary"] else #[])
  if !errors.isEmpty then .error errors else
    .ok ({ slug := md.slug, title := doc.titleString, date := md.date, summary := md.summary,
           tags := md.tags, buildsOn := md.buildsOn, listed := md.listed, content, sections,
           figures := st.figures, values := st.values, series := st.series, source }, st)

end Polity.Doc
