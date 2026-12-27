import Lean.Data.Json

/-!
# Languages

The site is written in English and German, and built so that more languages can follow. English
is the language everything is first written in; another language gives its own text where it has
one, and the site falls back to the English, marked as such, where it does not.

* `Locale` is a language of the site. `Locale.all` lists them; the site build writes the files of
  each language other than English below `site/<code>/`.
* `LText` is a text in each language, for the words a computation writes into its trace or its
  figure: an English text and, where translated, the German. A plain `String` is an `LText` with
  only English.
* `formatNumberIn` writes a number as the language does: `12 345.7` in English (as the site
  always has), `12.345,7` in German.

Numbers are not translated: a computation runs on the same store with the same code in every
language, and the site build checks that each language's page has the same numbers as the
English one (`Polity.Site`).
-/

namespace Polity

open Lean

/-- A language of the site. -/
inductive Locale where
  | en
  | de
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

namespace Locale

/-- Every language of the site, English first. -/
def all : Array Locale := #[.en, .de]

/-- The code of the language: in the site's addresses (`#/de/…`) and file paths (`site/de/`). -/
def code : Locale → String
  | .en => "en"
  | .de => "de"

instance : ToString Locale := ⟨code⟩

end Locale

/-- A text in each language of the site: the English, and the German if it is translated (empty
if not). -/
structure LText where
  en : String
  de : String := ""
  deriving Repr, Inhabited, BEq

instance : Coe String LText := ⟨fun en => { en }⟩

/-- A text given in English and German. -/
def tr (en de : String) : LText := { en, de }

namespace LText

/-- Whether the text has its own words in the language. -/
def has (t : LText) : Locale → Bool
  | .en => true
  | .de => !t.de.isEmpty

/-- The text in the language, or the English where it has none. -/
def get (t : LText) : Locale → String
  | .en => t.en
  | .de => if t.de.isEmpty then t.en else t.de

end LText

/-- The text a function gives in the language, falling back to English if it gives none. -/
def textIn (l : Locale) (f : Locale → Option String) (en : String) : String :=
  (f l).getD en

/-- A number with a fixed count of decimals, a minus sign for negatives and digits grouped in
threes, as the language writes numbers: `12 345.7` in English (grouped by a plain space, U+0020),
the site's style since its start, and `12.345,7` in German. -/
def formatNumberIn (l : Locale) (v : Float) (decimals : Nat := 1) : String :=
  let (group, point) := match l with
    | .en => (' ', '.')
    | .de => ('.', ',')
  let scale := Float.pow 10 decimals.toFloat
  let r := (v.abs * scale).round
  let whole := (r / scale).floor
  let frac := r - whole * scale
  let digits := toString whole.toUInt64.toNat
  let grouped := String.ofList <| (digits.toList.reverse.zipIdx.foldl (init := []) fun acc (c, i) =>
    if i > 0 && i % 3 == 0 then c :: group :: acc else c :: acc)
  let fracText :=
    if decimals == 0 then ""
    else
      let f := toString frac.toUInt64.toNat
      point.toString ++ String.ofList (List.replicate (decimals - f.length) '0') ++ f
  let sign := if v < 0 && r > 0 then "−" else ""
  sign ++ grouped ++ fracText

/-- The numbers a text writes, as the language writes them, each in one plain form (digits, and a
point before the decimals, with `−` for a negative): `numbersIn .de "1.643 € und 3,13 %"` and
`numbersIn .en "1 643 € and 3.13%"` are both `#["1643", "3.13"]`. Digits are grouped in threes by
`.` in German, by a space or a comma in English; a year (`1964`, `2 031`) is a number like any
other. This is what the site build compares between the languages of a page
(`Site.numbersDiffer`). -/
def numbersIn (l : Locale) (s : String) : Array String := Id.run do
  let (groups, point) : List Char × Char := match l with
    | .en => ([' ', ','], '.')
    | .de => (['.'], ',')
  let cs := s.toList.toArray
  let digit (i : Nat) : Bool := (cs[i]?.map Char.isDigit).getD false
  let mut out := #[]
  let mut i := 0
  while i < cs.size do
    unless digit i do
      i := i + 1
      continue
    let negative := i > 0 && cs[i - 1]! == '−'
    let mut whole := ""
    while digit i do
      whole := whole.push cs[i]!
      i := i + 1
    -- Groups of three digits after a separator, if the first group has at most three.
    if whole.length ≤ 3 then
      while (cs[i]?.map groups.contains).getD false &&
          digit (i + 1) && digit (i + 2) && digit (i + 3) && !digit (i + 4) do
        whole := whole ++ String.ofList [cs[i + 1]!, cs[i + 2]!, cs[i + 3]!]
        i := i + 4
    let mut frac := ""
    if cs[i]? == some point && digit (i + 1) then
      i := i + 1
      while digit i do
        frac := frac.push cs[i]!
        i := i + 1
    let int := match (whole.toList.dropWhile (· == '0')) with
      | [] => "0"
      | ds => String.ofList ds
    let n := if frac.isEmpty then int else int ++ "." ++ frac
    out := out.push (if negative then "−" ++ n else n)
  return out

/-- Whether a number without a unit is a year (`2026`, `1962`): a whole number from 1800 to 2200.
A year is an identifier, not a quantity, and no language groups its digits. -/
def isYear (unit : String) (v : Float) : Bool :=
  unit.isEmpty && v == v.round && 1800 ≤ v && v ≤ 2200

/-- A year as every language writes it, with its digits ungrouped: `2026`, not `2 026` or `2.026`. -/
def formatYear (v : Float) : String :=
  toString v.round.toUInt64.toNat

/-- A unit as written after a number in the language: German sets the per cent sign apart by a
space (`12,3 %`), English does not (`12.3%`). -/
def unitIn (l : Locale) (unit : String) : String :=
  match l with
  | .de => if unit.startsWith "%" then " " ++ unit else unit
  | .en => unit

/-- Items as words in the language: `a, b and c`, `a, b und c`. -/
def wordListIn (l : Locale) (xs : Array String) : String :=
  let and := match l with | .en => "and" | .de => "und"
  match xs.toList.reverse with
  | [] => ""
  | [x] => x
  | last :: rest => s!"{", ".intercalate rest.reverse} {and} {last}"

/-- A date of the form `2015-09-04` as the language writes it in a table or a note: as it is in
English, `04.09.2015` in German. A text of another form is returned as it is. -/
def dateIn (l : Locale) (iso : String) : String :=
  match l, iso.splitOn "-" with
  | .de, [y, m, d] => if y.length == 4 && m.length == 2 && d.length == 2 then s!"{d}.{m}.{y}"
    else iso
  | _, _ => iso

/-- The German names of the months. -/
def monthsDe : Array String := #["Januar", "Februar", "März", "April", "Mai", "Juni", "Juli",
  "August", "September", "Oktober", "November", "Dezember"]

/-- A date of the form `2015-09-04` in German words: `4. September 2015`. -/
def longDateDe (iso : String) : String :=
  match iso.splitOn "-" with
  | [y, m, d] => match m.toNat?, d.toNat? with
    | some m, some d => match monthsDe[m - 1]? with
      | some month => if m ≥ 1 then s!"{d}. {month} {y}" else iso
      | none => iso
    | _, _ => iso
  | _ => iso

/-- The JSON of a value without the given keys where they are `null`: the marks of untranslated
text (`fallback`) are left out where they are not set, so that the English files are as they were
before the site had languages. -/
def _root_.Lean.Json.withoutNulls (keys : List String) : Json → Json
  | .obj kvs => .obj (keys.foldl (init := kvs) fun acc k =>
      match acc.get? k with
      | some Json.null => acc.erase k
      | _ => acc)
  | j => j

end Polity
