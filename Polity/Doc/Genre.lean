import Verso
import Polity.Figure
import Polity.Doc.Source

/-!
# The genre of analyses

An analysis is a Verso document in the genre `Analysis`. Besides prose it has:

* `:::figure name` … `:::`, a figure: `name` is a `Calc Figure` in Lean, and the contents are its
  caption. The document holds the computation itself, so a figure that names something missing,
  or something that is not a figure, does not compile.
* `{value name}[]`, a number in the text: `name` is a `Calc Quantity`.
* `{analysis "slug"}[text]`, `{model "id"}[text]` and `{series "DE" "cpi"}[text]`, links to
  another analysis, a model's page and a series in the data. The site build checks that each
  exists.

Each analysis starts with its metadata between `%%%` lines: the slug of its address, its date,
a summary for the list of analyses, its tags, and the analyses it builds on.
-/

namespace Polity.Doc

open Lean Verso Doc Elab ArgParse

/-- The metadata of an analysis, or of one of its sections. -/
structure Meta where
  /-- The address of the analysis: `/analyses/<slug>`. -/
  slug : String := ""
  /-- The date it was written or last revised, `YYYY-MM-DD`. -/
  date : String := ""
  /-- One or two sentences for the list of analyses. -/
  summary : String := ""
  tags : Array String := #[]
  /-- The slugs of the analyses it builds on. -/
  buildsOn : Array String := #[]
  /-- The anchor of a section. -/
  anchor : String := ""
  /-- Whether the analysis is in the list of analyses; pages made for each of many items, such as
  each reform, are reached from an analysis that lists them instead. -/
  listed : Bool := true
  deriving Repr, Inhabited, BEq

/-- A figure's computation, with the name it has in Lean. -/
structure FigureRef where
  name : Name
  /-- The file and line that define it. -/
  source : String
  run : Calc Figure

/-- A quoted number's computation, with the name it has in Lean. -/
structure ValueRef where
  name : Name
  source : String
  run : Calc Quantity

inductive BlockExt where
  | figure (fig : FigureRef)

inductive InlineExt where
  | value (v : ValueRef)
  | analysis (slug : String)
  | model (id : String)
  | series (country indicator : String)

-- Computations cannot be compared or printed: documents compare by the names they refer to.
instance : BEq BlockExt where
  beq | .figure a, .figure b => a.name == b.name
instance : Repr BlockExt where
  reprPrec | .figure f, _ => s!"figure {f.name}"
instance : BEq InlineExt where
  beq
    | .value a, .value b => a.name == b.name
    | .analysis a, .analysis b => a == b
    | .model a, .model b => a == b
    | .series a b, .series c d => a == c && b == d
    | _, _ => false
instance : Repr InlineExt where
  reprPrec
    | .value v, _ => s!"value {v.name}"
    | .analysis s, _ => s!"analysis {s}"
    | .model m, _ => s!"model {m}"
    | .series c i, _ => s!"series {c} {i}"

end Polity.Doc

namespace Polity

/-- The genre of analyses. -/
def Analysis : Verso.Doc.Genre :=
  ⟨Doc.Meta, Doc.BlockExt, Doc.InlineExt, Unit, Unit⟩

end Polity

namespace Polity.Doc

open Lean Verso Doc Elab ArgParse

structure NameArg where
  name : Ident

instance : FromArgs NameArg DocElabM where
  fromArgs := NameArg.mk <$> .positional `name .ident

structure StringArg where
  value : String

instance : FromArgs StringArg DocElabM where
  fromArgs := StringArg.mk <$> .positional `value .string

structure SeriesArgs where
  country : String
  indicator : String

instance : FromArgs SeriesArgs DocElabM where
  fromArgs := SeriesArgs.mk <$> .positional `country .string <*> .positional `indicator .string

/-- A figure, computed by the `Calc Figure` it names; the contents are its caption. -/
@[directive]
def figure : DirectiveExpanderOf NameArg
  | {name}, stxs => do
    let actual ← realizeGlobalConstNoOverloadWithInfo name
    let source ← declarationSource actual
    let contents ← stxs.mapM elabBlock
    ``(Verso.Doc.Block.other
        (BlockExt.figure (FigureRef.mk $(quote actual) $(quote source)
          $(mkIdentFrom name actual)))
        #[ $contents,* ])

/-- A number computed by the `Calc Quantity` it names. -/
@[role]
def value : RoleExpanderOf NameArg
  | {name}, stxs => do
    if h : stxs.size > 0 then logErrorAt stxs[0] "a value takes no text: it is computed"
    let actual ← realizeGlobalConstNoOverloadWithInfo name
    let source ← declarationSource actual
    ``(Verso.Doc.Inline.other
        (InlineExt.value (ValueRef.mk $(quote actual) $(quote source)
          $(mkIdentFrom name actual)))
        #[])

/-- A link to another analysis, by its slug. -/
@[role]
def analysis : RoleExpanderOf StringArg
  | {value}, stxs => do
    let contents ← stxs.mapM elabInline
    ``(Verso.Doc.Inline.other (InlineExt.analysis $(quote value)) #[ $contents,* ])

/-- A link to a model's page, by its id. -/
@[role]
def model : RoleExpanderOf StringArg
  | {value}, stxs => do
    let contents ← stxs.mapM elabInline
    ``(Verso.Doc.Inline.other (InlineExt.model $(quote value)) #[ $contents,* ])

/-- A link to a series in the data, by country and indicator. -/
@[role]
def series : RoleExpanderOf SeriesArgs
  | {country, indicator}, stxs => do
    let contents ← stxs.mapM elabInline
    ``(Verso.Doc.Inline.other (InlineExt.series $(quote country) $(quote indicator))
        #[ $contents,* ])

end Polity.Doc
