import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers
import Polity.Analyses.Society

/-!
# Then and now

Germany in two years, on every indicator with data, side by side.
-/

namespace Polity.Analyses.ThenAndNow

open Polity

def focus : String := "DE"

def fromYear : Nat := 1995

def toYear : Nat := 2024

/-- The years a cyclical indicator is averaged over, up to and including each of the two years. -/
def meanYears : Nat := 5

/-- The fewest years with data a mean of `meanYears` needs. -/
def meanMinYears : Nat := 3

/-- No relative change is shown from a starting value below this, in the indicator's unit: a
percentage of almost nothing says little. -/
def smallStart : Float := 10

def categoryName : Category → String
  | .economy => "Economy"
  | .prices => "Prices"
  | .labour => "Work"
  | .income => "Income and poverty"
  | .socialProtection => "Social protection"
  | .publicFinance => "Public finances"
  | .demography => "Population"
  | .health => "Health"
  | .housing => "Housing"
  | .environment => "Environment"
  | .education => "Education and access"
  | .politics => "Democracy and politics"
  | .safety => "Crime and safety"

/-- The name of a category in the language. -/
def categoryNameIn (l : Locale) (cat : Category) : String :=
  if l == Locale.en then categoryName cat else
  match cat with
  | .economy => "Wirtschaft"
  | .prices => "Preise"
  | .labour => "Arbeit"
  | .income => "Einkommen und Armut"
  | .socialProtection => "Soziale Sicherung"
  | .publicFinance => "Öffentliche Finanzen"
  | .demography => "Bevölkerung"
  | .health => "Gesundheit"
  | .housing => "Wohnen"
  | .environment => "Umwelt"
  | .education => "Bildung und Teilhabe"
  | .politics => "Demokratie und Politik"
  | .safety => "Kriminalität und Sicherheit"

/-- A text in the language. -/
def w (l : Locale) (en de : String) : String := (tr en de).get l

/-- An indicator's name in the language. -/
def nameIn (l : Locale) (i : Indicator) : String := (Catalog.localize l i).1.name

/-- An indicator's unit in the language. -/
def unitOf (l : Locale) (i : Indicator) : String := (Catalog.localize l i).1.unit

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : Option String := some (w l en de)

def categoryOrder : Array Category := #[.economy, .income, .socialProtection, .labour, .prices,
  .housing, .publicFinance, .demography, .health, .education, .politics, .safety, .environment]

/-- The codes of the health accounts' split by function (`icha11_hc`) that the *Health* table
keeps: the total and the main functions. The split by provider (`icha11_hp`) and the items
within a function count the same money again, and are broken down in the analysis *Health*. -/
def mainFunctions : Array String := #["TOT_HC", "HC11_21", "HC12_22", "HC13_23", "HC14_24", "HC3",
  "HC4", "HC51", "HC52", "HC6", "HC7"]

/-- Health spending from other sources that is an item within a function: what public insurance
pays for psychotherapy and for remedies. -/
def healthItems : Array String := #["psychotherapy-public", "remedies-public"]

/-- Indicators that describe only a part of the country, and are left out. -/
def partOfCountry : Array String := #["youth-confidence"]

def inPps (i : Indicator) : Bool := i.unit.startsWith "PPS"

/-- Whether an indicator is a provider or an item within a function of health spending, in
whatever unit: by the dimension its source reads, not by its unit. -/
def healthDetail (i : Indicator) : Bool :=
  healthItems.contains i.id || i.sources.any fun s => s.filters.any fun f =>
    f.key == "icha11_hp" || (f.key == "icha11_hc" && !mainFunctions.contains f.value)

/-- The indicators of a category that the table considers. -/
def indicatorsOf (cat : Category) : Array Indicator :=
  Catalog.indicators.filter fun i =>
    i.category == cat && !healthDetail i && !partOfCountry.contains i.id

/-- Indicators whose value in one year depends on where the business cycle stood: rates of
change, balances of answers and flows, and the government's budget balance. -/
def cyclical (i : Indicator) : Bool :=
  i.measure == .growth || i.measure == .balance || i.id == "government-balance"

/-- Flows of people, averaged as the cyclical indicators are, but for a reason of their own: they
swing from year to year with wars and refugee movements more than with the business cycle. -/
def flows : Array String := #["net-migration"]

/-- Indicators whose change reads best in their own unit (years, rates per population), although
they are amounts. -/
def inUnit (i : Indicator) : Bool :=
  i.unit == "years" || i.unit == "days" || i.unit.startsWith "per " ||
    i.unit.startsWith "births per"

/-- Whether a change of the indicator is shown in percent. -/
def relative (i : Indicator) : Bool := i.measure.relativeChange && !inUnit i

/-- Written after a change in the unit: ` pp` for percentages (` Pp.` in German). -/
def pointSuffix (i : Indicator) (l : Locale := .en) : String :=
  if i.unit.startsWith "%" then w l " pp" " Pp."
  else if i.unit == "years" then w l " years" " Jahre"
  else if i.unit == "days" then w l " days" " Tage"
  else if i.unit == "persons" then w l " persons" " Personen"
  else ""

/-- The unit written after a change in the unit, with its space: ` pp`, ` years`,
` per 100,000`. -/
def unitSuffix (i : Indicator) (l : Locale := .en) : String :=
  let p := pointSuffix i l
  if !p.isEmpty then p
  else if i.unit.startsWith "index" || i.unit.endsWith "points" then w l " points" " Punkte"
  else " " ++ unitOf l i

def roundTo (x : Float) (d : Nat) : Float :=
  let k := Float.pow 10 d.toFloat
  (x * k).round / k

/-- A number with its sign: `+4.2`, `−1.0`, `0.0`. -/
def signed (x : Float) (d : Nat) (l : Locale := .en) : String :=
  (if roundTo x d > 0 then "+" else "") ++ formatNumberIn l x d

/-- A per cent sign after a number in the language: `4.2%`, `4,2 %`. -/
def percent (l : Locale) : String := w l "%" " %"

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) (l : Locale := .en) : String :=
  match names.toList.reverse with
  | [] => w l "none" "keine"
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ w l " and " " und " ++ last

/-- An indicator's name inside a German sentence, quoted: „Arbeitslosenquote“; in English as it is. -/
def quoted (l : Locale) (name : String) : String := if l == Locale.de then s!"„{name}“" else name

def yearList (ys : Array Nat) : String := ", ".intercalate (ys.toList.map toString)

/-- The mean of a series over the `meanYears` years up to `year`, with the first and last year
with data, if at least `meanMinYears` of them have data. -/
def meanUpTo (s : Series) (year : Nat) : Option (Float × Nat × Nat) := Id.run do
  let ys := (List.range meanYears).reverse.filterMap fun d =>
    if d ≤ year then (s.annualValue? (year - d)).map ((year - d), ·) else none
  if ys.length < meanMinYears then return none
  let some (first, _) := ys.head? | return none
  let some (last, _) := ys.getLast? | return none
  return some (ys.foldl (· + ·.2) 0 / ys.length.toFloat, first, last)

/-- The years after `lo` up to `hi` in which the series is flagged with a break (`b`), by its provider or
by the breaks the catalog records (`Catalog.seriesBreaks`). A recorded break that falls in a gap of
the series flags the first observation after it, and is given by its own year. -/
def breaksBetween (s : Series) (lo hi : Nat) : Array Nat :=
  let obs := s.observations
  obs.zipIdx.foldl (init := #[]) fun acc (o, i) =>
    if !(lo < o.period.year && o.period.year ≤ hi && o.flag.any (·.contains 'b')) then acc else
    let prev := if i == 0 then none else obs[i - 1]?.map (·.period)
    let recorded := Catalog.seriesBreaks.find? fun b =>
      b.country == s.country && b.indicator == s.indicator && !(o.period < b.period) &&
        prev.all (· < b.period)
    let y := (recorded.map (·.period.year)).getD o.period.year
    if acc.contains y then acc else acc.push y

/-- Why a change is not shown although both values are there. -/
inductive Withheld where
  | break
  | pps
  | small
  deriving BEq, Repr, Inhabited

/-- One indicator in the two years. -/
structure Row where
  indicator : Indicator
  /-- The first and last year each value stands for: one year, or the years of a mean. -/
  fromYears : Option (Nat × Nat) := none
  fromValue : Option Float := none
  toYears : Option (Nat × Nat) := none
  toValue : Option Float := none
  /-- The years with a break in the series between the two values. -/
  breaks : Array Nat := #[]
  /-- The change shown: in percent if `relative`, otherwise in the unit, from the rounded values. -/
  change : Option Float := none
  /-- The change in percent after inflation, for amounts in current prices. -/
  real : Option Float := none
  withheld : Option Withheld := none
  /-- The first and last year of the series. -/
  span : Nat × Nat := (0, 0)

/-- The row of an indicator from its series and its comparison by `Api.compare`. -/
def Row.of (i : Indicator) (s : Series) (c : Api.YearComparison) : Row :=
  let single (y : Option Nat) := y.map fun y => (y, y)
  let (fy, fv, ty, tv) :=
    if cyclical i then
      let a := meanUpTo s fromYear
      let b := meanUpTo s toYear
      (a.map (·.2), a.map (·.1), b.map (·.2), b.map (·.1))
    else (single c.fromYear, c.fromValue, single c.toYear, c.toValue)
  let breaks := match fy, ty with
    | some (f, _), some (_, t) => breaksBetween s f t
    | _, _ => #[]
  let d := i.decimals
  let (change, withheld) : Option Float × Option Withheld := match fv, tv with
    | some a, some b =>
      if !breaks.isEmpty then (none, some .break)
      else if inPps i then (none, some .pps)
      else if relative i then
        if (roundTo a d).abs < smallStart then (none, some .small) else (c.pctChange, none)
      else (some (roundTo b d - roundTo a d), none)
    | _, _ => (none, none)
  let first := (s.observations[0]?.map (·.period.year)).getD 0
  let last := (s.observations.back?.map (·.period.year)).getD 0
  { indicator := i, fromYears := fy, fromValue := fv, toYears := ty, toValue := tv, breaks,
    change, real := if change.isSome && relative i then c.realPctChange else none, withheld,
    span := (first, last) }

/-- Every indicator of a category with a series for the focus country, in the two years. -/
def rowsOf (cat : Category) : Calc (Array Row) := do
  let inds := indicatorsOf cat
  let store ← Calc.storeOf #[focus] ((inds.map (·.id)).push Catalog.deflatorId)
  let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
  let l ← Calc.locale
  Calc.step (tr s!"Took each indicator in {fromYear} and {toYear}, or the nearest year within \
    {Api.compareSlack}; for growth rates, balances and the budget balance the mean of the \
    {meanYears} years up to each. The change is in percent for amounts and indices, and in the \
    unit for shares, rates, years and rates per population, from the rounded values."
    s!"Jeden Indikator in den Jahren {fromYear} und {toYear} herangezogen oder im nächstgelegenen Jahr, \
    das höchstens {Api.compareSlack} Jahre davon entfernt liegt; bei Wachstumsraten, Salden und \
    dem Finanzierungssaldo des Staates das Mittel der {meanYears} Jahre bis zum jeweiligen Jahr. \
    Die Veränderung ist für Beträge und Indizes in Prozent angegeben, für Anteile, Quoten, Jahre \
    und Raten je Einwohner in der Einheit, jeweils aus den gerundeten Werten.")
    (formulaIn l "change in the unit = round(b) − round(a); change in percent = (b ÷ a − 1) × 100"
      "Veränderung in der Einheit = round(b) − round(a); Veränderung in Prozent = (b ÷ a − 1) × 100")
  Calc.uses Models.realPrices (tr "Deflated the change of amounts in current prices by consumer \
    prices." "Die Veränderung von Beträgen in jeweiligen Preisen mit dem Verbraucherpreisindex \
    preisbereinigt.")
    (formulaIn l "change after inflation = (b ÷ (a × CPI(to) ÷ CPI(from)) − 1) × 100"
      "preisbereinigte Veränderung = (b ÷ (a × VPI(bis) ÷ VPI(von)) − 1) × 100")
  let compared := Api.compare store country fromYear toYear
  return inds.filterMap fun i => do
    let s ← store.find? focus i.id
    let c ← compared.find? (·.indicator == i.id)
    return Row.of i s c

def yearText (asked : Nat) (years : Option (Nat × Nat)) (loc : Locale := .en) : String :=
  match years with
  | some (f, l) =>
    if f != l then w loc s!" (mean {f}–{l})" s!" (Mittel {f}–{l})"
    else if l != asked then s!" ({l})" else ""
  | none => ""

def valueCell (v : Option Float) (years : Option (Nat × Nat)) (asked d : Nat)
    (l : Locale := .en) : Cell :=
  match v with
  | some x => { text := formatNumberIn l x d ++ yearText asked years l, value := some x }
  | none => { text := w l "no data" "keine Daten" }

def changeCell (r : Row) (l : Locale := .en) : Cell :=
  let i := r.indicator
  match r.change, r.withheld with
  | some x, _ =>
    if relative i then { text := signed x 1 l ++ percent l, value := some x }
    else { text := signed x i.decimals l ++ pointSuffix i l, value := some x }
  | none, some .break => { text := w l s!"break ({yearList r.breaks})" s!"Bruch ({yearList r.breaks})" }
  | _, _ => { text := "–" }

/-- The year an event of the catalog began. -/
def eventYear (r : Reform) : Option Nat := (r.date.take 4).toString.toNat?

/-- A title in the middle of a sentence: `Energy price shock` becomes `energy price shock`, while
`COVID-19 pandemic` stays. -/
def inSentence (title : String) : String :=
  match title.toList with
  | c :: d :: rest => if d.isLower then String.ofList (c.toLower :: d :: rest) else title
  | _ => title

/-- A German title in the middle of a sentence: an ordinal at its start is an adjective there
(`Erste Ölkrise` becomes `erste Ölkrise`). -/
def nativeInSentence (title : String) : String :=
  match title.splitOn " " with
  | first :: rest =>
    if ["Erste", "Zweite", "Dritte"].contains first then " ".intercalate (first.decapitalize :: rest)
    else title
  | [] => title

/-- The crises of the economy and the pandemics of the catalog that began in the `meanYears`
years up to `y`, without those that follow from another of them, as prose. -/
def shocksBefore (y : Nat) : Calc Quantity := do
  let lo := y + 1 - meanYears
  let inWindow := (Catalog.reformsOf focus).filter fun r =>
    (eventYear r).any (fun t => lo ≤ t && t ≤ y) &&
      r.crisis.any fun c => c.domain == .economy || c.domain == .pandemic
  let ids := inWindow.map (·.id)
  let kept := inWindow.filter fun r => !(r.crisis.bind (·.linkedTo)).any ids.contains
  let l ← Calc.locale
  Calc.step (tr s!"Listed the economic crises and pandemics of the catalog that began from {lo} to \
    {y}, without those that follow from another of them."
    s!"Die Wirtschaftskrisen und Pandemien des Katalogs aufgelistet, die von {lo} bis {y} \
    begannen, ohne jene, die aus einer anderen von ihnen folgen.")
  let names := kept.map fun r =>
    let year := ((eventYear r).map fun t => w l s!" of {t}" s!" von {t}").getD ""
    -- The crises and pandemics are all feminine in German: Krise, Rezession, Pandemie, Grippe.
    w l s!"the {inSentence r.title}{year}" s!"die {nativeInSentence r.nativeTitle}{year}"
  return { value := kept.size.toFloat, decimals := 0,
           text := if kept.isEmpty then w l "no crisis of the catalog" "keine Krise des Katalogs"
             else andList names l }

/-- The years of the `meanYears` up to `y` in which GDP fell, as a clause. -/
def fallsBefore (y : Nat) : Calc Quantity := do
  let s ← Calc.series focus Catalog.gdpGrowthId
  let ys := ((List.range meanYears).map (y + 1 - meanYears + ·)).filter fun t =>
    (s.annualValue? t).any (· < 0)
  let l ← Calc.locale
  Calc.step (tr s!"Listed the years from {y + 1 - meanYears} to {y} in which GDP growth was below zero."
    s!"Die Jahre von {y + 1 - meanYears} bis {y} aufgelistet, in denen das BIP-Wachstum unter \
    null lag.")
  return { value := ys.length.toFloat, decimals := 0,
           text := if ys.isEmpty then w l "GDP grew in each of them" "in jedem davon wuchs das BIP"
             else w l s!"GDP fell in {andList (ys.toArray.map toString)}"
               s!"das BIP sank {andList (ys.toArray.map toString) l}" }

/-- The notes of a table: which rows show no change and why, and which indicators are absent. -/
def notesOf (cat : Category) (all : Array Row) : Calc Unit := do
  let l ← Calc.locale
  let name (r : Row) := nameIn l r.indicator
  let joined (rows : Array Row) (f : Row → String) := "; ".intercalate (rows.toList.map f)
  let broken := all.filter (·.withheld == some .break)
  unless broken.isEmpty do
    let list := joined broken fun r => s!"{name r} ({yearList r.breaks})"
    Calc.note (tr s!"No change is shown where the provider flags a break in the series, or the catalog \
      records one, between the two \
      years, as part of the change would be one of method: \
      {list}."
      s!"Keine Veränderung ist angegeben, wo der Anbieter zwischen den beiden Jahren einen Bruch \
      der Reihe kennzeichnet oder der Katalog einen verzeichnet, da ein Teil der Veränderung \
      methodisch bedingt wäre: {list}.")
    if cat == .income then
      Calc.citeText (tr "Eurostat: European Community Household Panel (ECHP), 1994–2001"
          "Eurostat: Europäisches Haushaltspanel (ECHP), 1994–2001")
        "https://ec.europa.eu/eurostat/web/microdata/european-community-household-panel"
      Calc.cite { label := "Destatis, WISTA 6/2019: Die Neuregelung des Mikrozensus ab 2020",
                  url := "https://www.destatis.de/DE/Methoden/WISTA-Wirtschaft-und-Statistik/2019/06/neuregelung-mikrozensus-062019.html" }
      Calc.note (tr "The income and poverty figures of the 1990s come from the European Community \
        Household Panel (ECHP), those from 2005 from EU-SILC, a different survey; from 2020 \
        Germany's EU-SILC is part of the Mikrozensus."
        "Die Einkommens- und Armutszahlen der 1990er Jahre stammen aus dem Europäischen \
        Haushaltspanel (ECHP), die ab 2005 aus EU-SILC, einer anderen Erhebung; seit 2020 ist \
        EU-SILC in Deutschland Teil des Mikrozensus.")
  if all.any fun r => inPps r.indicator && r.fromValue.isSome && r.toValue.isSome then
    let nac := ((Catalog.indicator? "health-spending-nac").map (nameIn .de)).getD ""
    Calc.note (tr "Spending in PPS is shown for its level; its change over time is given in euros \
      after inflation in the row Health spending per person, national currency."
      s!"Ausgaben in KKS sind für ihr Niveau angegeben; ihre Veränderung über die Zeit steht \
      preisbereinigt in Euro in der Zeile „{nac}“.")
  let small := all.filter (·.withheld == some .small)
  unless small.isEmpty do
    Calc.note (tr s!"No change in percent is shown from a starting value below \
      {formatNumber smallStart 0}: {andList (small.map name)}."
      s!"Keine Veränderung in Prozent ist bei einem Ausgangswert unter \
      {formatNumberIn .de smallStart 0} angegeben: {andList (small.map name) .de}.")
  let means := all.filter fun r => cyclical r.indicator && (r.fromValue.isSome || r.toValue.isSome)
  let cycle := means.filter (!flows.contains ·.indicator.id)
  unless cycle.isEmpty do
    let shocks ← shocksBefore toYear
    let fell ← fallsBefore toYear
    Calc.note (tr s!"{andList (cycle.map name)}: the mean of the {meanYears} years up to each year \
      (of at least {meanMinYears} with data), as a single year depends on where the business \
      cycle stood. The years {toYear + 1 - meanYears}–{toYear} include {shocks.text}, and \
      {fell.text}: their means average over these shocks rather than take out the cycle."
      s!"{andList (cycle.map name) .de}: das Mittel der {meanYears} Jahre bis zum jeweiligen Jahr \
      (von mindestens {meanMinYears} mit Daten), da ein einzelnes Jahr davon abhängt, wo die \
      Konjunktur stand. Die Jahre {toYear + 1 - meanYears}–{toYear} umfassen {shocks.text}, und \
      {fell.text}: Ihre Mittel schließen diese Schocks ein, statt die Konjunktur herauszurechnen.")
  let flowRows := means.filter (flows.contains ·.indicator.id)
  unless flowRows.isEmpty do
    Calc.note (tr s!"{andList (flowRows.map name)}: the mean of the {meanYears} years up to each year \
      (of at least {meanMinYears} with data), as flows of people swing from year to year with \
      wars and refugee movements."
      s!"{andList (flowRows.map name) .de}: das Mittel der {meanYears} Jahre bis zum jeweiligen \
      Jahr (von mindestens {meanMinYears} mit Daten), da die Wanderungen mit Kriegen und \
      Fluchtbewegungen von Jahr zu Jahr schwanken.")
  let fromOnly := all.filter fun r => r.fromValue.isSome && r.toValue.isNone
  unless fromOnly.isEmpty do
    Calc.note (tr s!"No value for {toYear}: \
      {joined fromOnly fun r => s!"{name r} (to {r.span.2})"}."
      s!"Kein Wert für {toYear}: {joined fromOnly fun r => s!"{name r} (bis {r.span.2})"}.")
  let toOnly := all.filter fun r => r.fromValue.isNone && r.toValue.isSome
  unless toOnly.isEmpty do
    Calc.note (tr s!"No value for {fromYear}, as the series begins later or too late for a mean: \
      {joined toOnly fun r =>
        if r.span.1 ≤ fromYear then s!"{name r} (from {r.span.1}, too few years for a mean)"
        else s!"{name r} (from {r.span.1})"}."
      s!"Kein Wert für {fromYear}, da die Reihe später beginnt oder zu spät für ein Mittel: \
      {joined toOnly fun r =>
        if r.span.1 ≤ fromYear then s!"{name r} (ab {r.span.1}, zu wenige Jahre für ein Mittel)"
        else s!"{name r} (ab {r.span.1})"}.")
  let neither := all.filter fun r => r.fromValue.isNone && r.toValue.isNone
  unless neither.isEmpty do
    let list := joined neither fun r => s!"{name r} ({r.span.1}–{r.span.2})"
    Calc.note (tr s!"Left out for want of a value near either year: {list}."
      s!"Weggelassen, da es um keines der beiden Jahre herum einen Wert gibt: {list}.")
  let stored := all.map (·.indicator.id)
  let absent := (indicatorsOf cat).filter fun i => !stored.contains i.id
  unless absent.isEmpty do
    let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
    Calc.note (tr s!"No series for {country.name}: {andList (absent.map (·.name))}."
      s!"Keine Reihe für {(Catalog.localizeCountry .de country).name}: \
      {andList (absent.map (nameIn .de)) .de}.")
  if cat == .health then
    Calc.note (tr "Health spending by provider, and the items within each function, count the same \
      money as the split by function and are left out here, whatever their unit, as are the \
      amounts public insurance pays for psychotherapy and remedies; the analysis Health breaks \
      them down."
      "Die Gesundheitsausgaben nach Leistungserbringern und die Posten innerhalb jeder Funktion \
      zählen dasselbe Geld wie die Aufteilung nach Funktionen und sind hier weggelassen, gleich in \
      welcher Einheit, ebenso die Beträge, die die gesetzliche Krankenversicherung für \
      Psychotherapie und Heilmittel zahlt; die Analyse „Gesundheitssysteme in Europa“ schlüsselt \
      sie auf.")
  for id in partOfCountry do
    if let some i := Catalog.indicator? id then
      if i.category == cat then
        let last := (← Calc.series? focus id).bind (·.observations.back?)
        Calc.note (tr s!"Left out: {i.name}, which covers West Germany only\
          {(last.map fun o => s!" and ends in {o.period.year}").getD ""}."
          s!"Weggelassen: „{nameIn .de i}“, eine Reihe nur für Westdeutschland\
          {(last.map fun o => s!", die {o.period.year} endet").getD ""}.")

/-- Every indicator of a category in the two years. -/
def table (cat : Category) : Calc Figure := do
  let all ← rowsOf cat
  let rows := all.filter fun r => r.fromValue.isSome || r.toValue.isSome
  if rows.isEmpty then throw s!"no indicator of {categoryName cat}"
  notesOf cat all
  let l ← Calc.locale
  return {
    title := categoryNameIn l cat, kind := .table,
    columns := #[w l "Indicator" "Indikator", w l "Unit" "Einheit", toString fromYear,
      toString toYear, w l "Change (% or points)" "Veränderung (% oder Punkte)",
      w l "After inflation" "Preisbereinigt"],
    cells := rows.map fun r =>
      let i := r.indicator
      #[{ text := nameIn l i }, { text := unitOf l i },
        valueCell r.fromValue r.fromYears fromYear i.decimals l,
        valueCell r.toValue r.toYears toYear i.decimals l, changeCell r l,
        { text := (r.real.map fun x => signed x 1 l ++ percent l).getD "–", value := r.real }] }

/-- The kinds of change a row can show. -/
inductive ChangeKind where
  /-- In percent, after inflation where there is one. -/
  | percent
  /-- In percentage points. -/
  | points
  /-- In the indicator's own unit: years, per 100,000, per 100 of working age. -/
  | unit
  deriving BEq, Repr, Inhabited

def Row.kind (r : Row) : ChangeKind :=
  if relative r.indicator then .percent
  else if r.indicator.unit.startsWith "%" then .points
  else .unit

/-- The size by which changes of a kind are ranked: the change in percent after inflation where
there is one; the change in points; a change in the unit relative to the starting value, as
units differ. A balance of answers is not ranked in the unit: it is above or below zero, and
relative to a start near zero any change would be large. -/
def Row.rankKey (r : Row) : Float :=
  match r.kind with
  | .percent => r.real.getD (r.change.getD 0)
  | .points => r.change.getD 0
  | .unit =>
    let a := (r.fromValue.map (roundTo · r.indicator.decimals)).getD 0
    if a == 0 || r.indicator.measure == .balance then 0 else r.change.getD 0 / a

/-- Whether an indicator is an index of prices, whose change in percent is before inflation. -/
def priceIndex (i : Indicator) : Bool :=
  i.measure == .index && (i.category == .prices || i.category == .housing) &&
    i.id != Catalog.deflatorId

/-- The change of a row as written in a sentence: `+18.6% after inflation`, `+232.2% before
inflation` for an index of prices, `−4.8 pp`, `+4.4 years`. -/
def Row.changeText (r : Row) (l : Locale := .en) : String :=
  let x := r.change.getD 0
  match r.kind with
  | .percent =>
    let what := if r.real.isSome then w l " after inflation" " preisbereinigt"
      else if priceIndex r.indicator then w l " before inflation" " nicht preisbereinigt" else ""
    s!"{signed r.rankKey 1 l}{percent l}{what}"
  | _ => signed x r.indicator.decimals l ++ unitSuffix r.indicator l

/-- The row with the largest change of a kind, by `Row.rankKey`. -/
def largestOf (rows : Array Row) (k : ChangeKind) : Option Row :=
  (rows.filter fun r => r.change.isSome && r.kind == k && r.rankKey != 0).foldl (init := none)
    fun acc r =>
    match acc with
    | some b => if r.rankKey.abs > b.rankKey.abs then some r else acc
    | none => some r

def rankStep : Calc Unit := do
  Calc.step (tr "Picked the largest change in percent (after inflation where there is one), the \
    largest in percentage points, and the largest in the unit relative to its starting value \
    (not for balances of answers), by size."
    "Die größte Veränderung in Prozent (preisbereinigt, wo es eine preisbereinigte gibt), die \
    größte in Prozentpunkten und die größte in der Einheit im Verhältnis zum Ausgangswert (nicht \
    bei Salden von Antworten) ausgewählt, jeweils dem Betrag nach.")
    (formulaIn (← Calc.locale) "size in the unit = |round(b) − round(a)| ÷ |round(a)|"
      "Größe in der Einheit = |round(b) − round(a)| ÷ |round(a)|")

/-- The largest changes of a category, as a sentence: the largest in percent (after inflation
where there is one), in percentage points, and in the unit. -/
def highlight (cat : Category) : Calc Quantity := do
  let all ← rowsOf cat
  let rows := all.filter fun r => r.fromValue.isSome || r.toValue.isSome
  let shown := rows.filter (·.change.isSome)
  rankStep
  let l ← Calc.locale
  let part (k : ChangeKind) (label : String) := (largestOf shown k).map fun r =>
    s!"{label} {quoted l (nameIn l r.indicator)} ({r.changeText l})"
  let parts := #[part .percent (w l "in percent in" "in Prozent bei"),
    part .points (w l "in percentage points in" "in Prozentpunkten bei"),
    part .unit (w l "in the unit in" "in der Einheit bei")].filterMap id
  let count := w l
    s!"{shown.size} of the {rows.size} rows {if shown.size == 1 then "shows" else "show"} \
    a change."
    s!"{shown.size} der {rows.size} Zeilen {if shown.size == 1 then "zeigt" else "zeigen"} \
    eine Veränderung."
  let text :=
    if shown.isEmpty then w l s!"No row of this table shows a change: the notes below it say why."
      "Keine Zeile dieser Tabelle zeigt eine Veränderung: Die Anmerkungen darunter nennen den Grund."
    else if shown.size == 1 then
      match shown[0]? with
      | some r => w l s!"{count} It is in {r.indicator.name} ({r.changeText})."
          s!"{count} Sie betrifft {quoted l (nameIn l r.indicator)} ({r.changeText l})."
      | none => count
    else if parts.isEmpty then count
    else w l s!"{count} The largest change is {andList parts}."
      s!"{count} Die größte Veränderung findet sich {andList parts l}."
  return { value := shown.size.toFloat, decimals := 0, text }

def economy : Calc Figure := table .economy
def income : Calc Figure := table .income
def socialProtection : Calc Figure := table .socialProtection
def labour : Calc Figure := table .labour
def prices : Calc Figure := table .prices
def housing : Calc Figure := table .housing
def publicFinance : Calc Figure := table .publicFinance
def demography : Calc Figure := table .demography
def health : Calc Figure := table .health
def education : Calc Figure := table .education
def politics : Calc Figure := table .politics
def safety : Calc Figure := table .safety
def environment : Calc Figure := table .environment

def economyChanges : Calc Quantity := highlight .economy
def incomeChanges : Calc Quantity := highlight .income
def socialProtectionChanges : Calc Quantity := highlight .socialProtection
def labourChanges : Calc Quantity := highlight .labour
def pricesChanges : Calc Quantity := highlight .prices
def housingChanges : Calc Quantity := highlight .housing
def publicFinanceChanges : Calc Quantity := highlight .publicFinance
def demographyChanges : Calc Quantity := highlight .demography
def healthChanges : Calc Quantity := highlight .health
def educationChanges : Calc Quantity := highlight .education
def politicsChanges : Calc Quantity := highlight .politics
def safetyChanges : Calc Quantity := highlight .safety
def environmentChanges : Calc Quantity := highlight .environment

/-! ## Numbers in the text -/

def year (y : Nat) : Quantity := { value := y.toFloat, decimals := 0, text := toString y }

def countryName : Calc Quantity := do
  let c ← Calc.need s!"country {focus}" (Catalog.country? focus)
  return { value := 0, text := (Catalog.localizeCountry (← Calc.locale) c).name }

def fromYearValue : Calc Quantity := return year fromYear
def toYearValue : Calc Quantity := return year toYear
def nextYearValue : Calc Quantity := return year (toYear + 1)

def slackValue : Calc Quantity := do
  return { value := Api.compareSlack.toFloat, decimals := 0,
           unit := w (← Calc.locale) " years" " Jahre" }

def meanYearsValue : Calc Quantity := do
  return { value := meanYears.toFloat, decimals := 0, unit := w (← Calc.locale) " years" " Jahre" }

/-- The series of the focus country for every indicator of the catalog. -/
def focusSeries : Calc (Array Series) := do
  let store ← Calc.storeOf #[focus] (Catalog.indicators.map (·.id))
  return Catalog.indicators.filterMap fun i => store.find? focus i.id

def seriesCount : Calc Quantity := do
  let ss ← focusSeries
  let country ← Calc.need s!"country {focus}" (Catalog.country? focus)
  Calc.step (tr s!"Counted the indicators of the catalog with a series for {country.name}."
    s!"Die Indikatoren des Katalogs mit einer Reihe für \
    {(Catalog.localizeCountry .de country).name} gezählt.")
  return { value := ss.size.toFloat, decimals := 0 }

def catalogCount : Calc Quantity := do
  Calc.step (tr "Counted the indicators of the catalog." "Die Indikatoren des Katalogs gezählt.")
  return { value := Catalog.indicators.size.toFloat, decimals := 0 }

def absentCount : Calc Quantity := do
  let ss ← focusSeries
  return { value := (Catalog.indicators.size - ss.size).toFloat, decimals := 0 }

/-- How many of the German series from Eurostat begin in `fromYear`, and whether more begin then
than in any other year, as a sentence. -/
def eurostatStart : Calc Quantity := do
  let ss := (← focusSeries).filter (·.provenance.provider == "Eurostat")
  let firsts := ss.filterMap fun s => s.observations[0]?.map (·.period.year)
  let countOf (y : Nat) := (firsts.filter (· == y)).size
  let k := countOf fromYear
  let others := firsts.filter (· != fromYear)
  let most := others.all fun y => countOf y < k
  let l ← Calc.locale
  Calc.step (tr s!"Counted the German series from Eurostat by their first year."
    "Die deutschen Reihen von Eurostat nach ihrem ersten Jahr gezählt.")
  let text := w l (s!"{k} of the {ss.size} German series from Eurostat begin in {fromYear}, " ++
    (if most then "more than in any other year"
     else "though not more than in every other year"))
    (s!"{k} der {ss.size} deutschen Reihen von Eurostat beginnen {fromYear}, " ++
    (if most then "mehr als in jedem anderen Jahr"
     else "wenn auch nicht mehr als in jedem anderen Jahr"))
  return { value := k.toFloat, decimals := 0, text }

/-- How many German series have a value in a year. -/
def coverageIn (y : Nat) : Calc Quantity := do
  let ss ← focusSeries
  Calc.step (tr s!"Counted the German series with a value in {y}."
    s!"Die deutschen Reihen mit einem Wert für {y} gezählt.")
  return { value := (ss.filter fun s => (s.annualValue? y).isSome).size.toFloat, decimals := 0 }

def toYearCoverage : Calc Quantity := coverageIn toYear
def nextYearCoverage : Calc Quantity := coverageIn (toYear + 1)

/-- The rows of all tables. -/
def allRows : Calc (Array Row) := do
  let mut out := #[]
  for cat in categoryOrder do
    out := out ++ (← rowsOf cat)
  return out

def brokenCount : Calc Quantity := do
  let rows ← allRows
  Calc.step (tr "Counted the rows without a change for a break in the series."
    "Die Zeilen ohne Veränderung wegen eines Bruchs der Reihe gezählt.")
  return { value := (rows.filter (·.withheld == some .break)).size.toFloat, decimals := 0 }

def incomeBrokenCount : Calc Quantity := do
  let rows ← rowsOf .income
  Calc.step (tr "Counted the rows of income and poverty without a change for a break in the series."
    "Die Zeilen zu Einkommen und Armut ohne Veränderung wegen eines Bruchs der Reihe gezählt.")
  return { value := (rows.filter (·.withheld == some .break)).size.toFloat, decimals := 0 }

def changeCount : Calc Quantity := do
  let rows ← allRows
  Calc.step (tr "Counted the rows with a change." "Die Zeilen mit einer Veränderung gezählt.")
  return { value := (rows.filter (·.change.isSome)).size.toFloat, decimals := 0 }

/-- The largest change of each kind over all tables, as a sentence: the same rule as each
table's sentence, applied to every row. -/
def mainChanges : Calc Quantity := do
  let rows ← allRows
  rankStep
  let l ← Calc.locale
  let part (k : ChangeKind) (label : String) := (largestOf rows k).map fun r =>
    s!"{label} {quoted l (nameIn l r.indicator)} ({r.changeText l})"
  let parts := #[part .percent (w l "in percent is in" "in Prozent bei"),
    part .points (w l "in percentage points in" "in Prozentpunkten bei"),
    part .unit (w l "in the unit, relative to where it started, in"
      "in der Einheit, gemessen am Ausgangswert, bei")].filterMap id
  let text := if parts.isEmpty then w l "No row of the tables shows a change."
      "Keine Zeile der Tabellen zeigt eine Veränderung."
    else w l s!"Over all tables, the largest change {andList parts}."
      s!"Über alle Tabellen hinweg findet sich die größte Veränderung {andList parts l}."
  return { value := parts.size.toFloat, decimals := 0, text }

/-- Whether a row's change went the way the catalog calls better (`some true`), worse
(`some false`), or neither: no change, or an indicator without a better direction. -/
def Row.better? (r : Row) : Option Bool :=
  if r.change.isNone then none
  else match r.kind with
    | .percent => Society.improved r.indicator.polarity r.rankKey 1
    | _ => Society.improved r.indicator.polarity (r.change.getD 0) r.indicator.decimals

/-- Groups of indicators that measure nearly the same thing, so that their rows overlap: each still
counts once in `betterCount`, which names the groups. -/
def overlapGroups : Array (LText × Array String) := #[
  (tr "rows of GDP and national income" "Zeilen zu BIP und Nationaleinkommen",
    #["gdp-current", "gdp-per-capita", "gdp-per-capita-ppp", "gni-current"]),
  (tr "unemployment rates" "Arbeitslosen- und Erwerbslosenquoten", #["unemployment-rate",
    "unemployment-rate-long", "unemployment-rate-lfs", "youth-unemployment-rate",
    "youth-unemployment-long"]),
  (tr "employment rates" "Erwerbstätigenquoten", #["employment-rate", "employment-rate-lfs"]),
  (tr "average wages" "Durchschnittslöhne", #["average-wage", "real-average-wage"]),
  (tr "ratios of the earnings deciles" "Verhältnisse der Verdienstdezile",
    #["earnings-p90-p10", "earnings-p50-p10", "earnings-p90-p50"]),
  (tr "shares of low pay" "Anteile der Niedriglöhne", #["low-pay-incidence", "low-wage-share"]),
  (tr "indices of democracy" "Demokratieindizes", #["electoral-democracy", "liberal-democracy"])]

/-- The groups of `overlapGroups` with at least two of `rows`, as "4 rows of GDP and national
income". -/
def overlapsAmong (rows : Array Row) (l : Locale := .en) : Array String :=
  overlapGroups.filterMap fun (label, ids) =>
    let n := (rows.filter (ids.contains ·.indicator.id)).size
    if n ≥ 2 then some s!"{n} {label.get l}" else none

/-- How many changes went the better way and how many the worse, as a sentence that names the
rows measuring nearly the same thing. -/
def betterCount : Calc Quantity := do
  let rows ← allRows
  let judgedRows := rows.filter (·.better?.isSome)
  let judged := judgedRows.filterMap (·.better?)
  let better := (judged.filter id).size
  let l ← Calc.locale
  Calc.step (tr "Counted the changes of indicators for which the catalog names a better direction \
    (higher or lower), by the direction they went: after inflation where there is one. Each row \
    counts once."
    "Die Veränderungen der Indikatoren, für die der Katalog eine bessere Richtung (höher oder \
    niedriger) nennt, nach der Richtung gezählt, in die sie gingen: preisbereinigt, wo es eine \
    preisbereinigte gibt. Jede Zeile zählt einmal.")
  let overlaps := overlapsAmong judgedRows l
  let caveat := if overlaps.isEmpty then "" else w l
    s!". Each row counts once, though some measure nearly the same thing ({andList overlaps}), \
      so the tally is not a weighting"
    s!". Jede Zeile zählt einmal, obwohl manche fast dasselbe messen ({andList overlaps l}); \
      die Zählung ist also keine Gewichtung"
  let text := w l s!"Of the {judged.size} changes in indicators where the catalog calls higher or \
    lower better, {better} went the better way and {judged.size - better} the worse{caveat}"
    s!"Von den {judged.size} Veränderungen bei Indikatoren, bei denen der Katalog einen höheren \
    oder niedrigeren Wert als besser ansieht, gingen {better} in die bessere Richtung und \
    {judged.size - better} in die schlechtere{caveat}"
  return { value := better.toFloat, decimals := 0, text }

def growthTo : Calc Quantity := do
  let s ← Calc.series focus Catalog.gdpGrowthId
  let v ← Calc.need s!"GDP growth in {toYear}" (s.annualValue? toYear)
  return { value := v, decimals := 1, unit := "%" }

def rowCount : Calc Quantity := do
  let rows ← allRows
  return { value := (rows.filter fun r => r.fromValue.isSome || r.toValue.isSome).size.toFloat,
           decimals := 0 }

end Polity.Analyses.ThenAndNow

open Polity Polity.Doc Polity.Analyses.ThenAndNow

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.ThenAndNow.docDe "Damals und heute" :=
:::::::
%%%
slug := "then-and-now"
date := "2026-12-26"
summary := "Deutschland einige Jahre nach der Wiedervereinigung und heute im Vergleich, bei jedem Indikator mit Daten: Beträge in Euro auch preisbereinigt, und keine Veränderung über einen Reihenbruch hinweg ausgewiesen."
tags := #["Überblick", "Deutschland"]
%%%

Wie hat sich {value countryName}[] bei jedem Indikator, den polity erfasst, zwischen {value fromYearValue}[], einige Jahre nach der Wiedervereinigung, und {value toYearValue}[] verändert? Die Tabellen unten stellen die beiden Jahre für ein Land nebeneinander. Sie umfassen die {value seriesCount}[] der {value catalogCount}[] Indikatoren des Katalogs, für die es eine Reihe für {value countryName}[] gibt; die übrigen sind unter jeder Tabelle genannt. Mit {value fromYearValue}[] beginnen viele Reihen für das vereinte Deutschland: {value eurostatStart}[]. {value toYearValue}[] ist das letzte Jahr mit breiter Abdeckung: {value toYearCoverage}[] der deutschen Reihen haben einen Wert dafür, nur {value nextYearCoverage}[] für {value nextYearValue}[]. Wo es für ein Jahr keinen Wert gibt, verwendet eine Tabelle das nächstgelegene Jahr, das höchstens {value slackValue}[] davon entfernt liegt, und gibt an, welches.

# Wie die Tabellen zu lesen sind
%%%
anchor := "how-to-read-the-tables"
%%%

Eine Veränderung ist für Beträge und Indexzahlen, etwa Einkommen oder Preise, in Prozent angegeben und für Anteile und Quoten, etwa die Arbeitslosenquote, in Prozentpunkten (Pp.): Eine Veränderung in Punkten ist die Differenz der beiden Quoten, eine Veränderung in Prozent wäre diese Differenz im Verhältnis zur ersten Quote. Die Lebenserwartung, Raten je Einwohner und andere Größen, die sich natürlicherweise in ihrer eigenen Einheit verändern, sind in dieser Einheit angegeben. Wachstumsraten, Salden von Antworten (der Anteil der Unternehmen oder Haushalte, die bessere Zeiten erwarten, abzüglich des Anteils derer, die schlechtere erwarten) und der Finanzierungssaldo des Staates bewegen sich mit der Konjunktur, und der Wanderungssaldo schwankt mit Kriegen und Fluchtbewegungen; für sie steht deshalb jedes Jahr für das Mittel der {value meanYearsValue}[] bis dahin.

Die Spalte *Preisbereinigt* ist für Beträge in Euro oder in Landeswährung zu jeweiligen Preisen angegeben: Sie ist die Veränderung zwischen den beiden Jahren {model "real-prices"}[nach Bereinigung um die Verbraucherpreise]. Beträge in konstanten Preisen sind bereits real, und Beträge in Kaufkraftstandards (KKS) sind ohne sie angegeben: Ein KKS ist eine Einheit, mit der man in jedem Land in einem Jahr denselben Warenkorb kaufen kann, gedacht für den Vergleich von Ländern, nicht von Jahren. Wo der Anbieter zwischen den beiden Jahren einen Bruch in einer Reihe kennzeichnet, etwa eine neue Erhebung, oder der Katalog einen verzeichnet, zeigt die Tabelle keine Veränderung. Jede Reihe lässt sich Jahr für Jahr in den {series "DE" "cpi"}[Daten] verfolgen.

# Wirtschaft
%%%
anchor := "economy"
%%%

{value economyChanges}[]

:::figure economy
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten; „Mittel“ kennzeichnet ein Mittel über die angegebenen Jahre. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Einkommen und Armut
%%%
anchor := "income-and-poverty"
%%%

{value incomeChanges}[]

:::figure income
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Soziale Sicherung
%%%
anchor := "social-protection"
%%%

{value socialProtectionChanges}[]

:::figure socialProtection
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Arbeit
%%%
anchor := "work"
%%%

{value labourChanges}[]

:::figure labour
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Preise
%%%
anchor := "prices"
%%%

{value pricesChanges}[]

:::figure prices
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten; „Mittel“ kennzeichnet ein Mittel über die angegebenen Jahre. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Wohnen
%%%
anchor := "housing"
%%%

{value housingChanges}[]

:::figure housing
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Öffentliche Finanzen
%%%
anchor := "public-finances"
%%%

{value publicFinanceChanges}[]

:::figure publicFinance
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten; „Mittel“ kennzeichnet ein Mittel über die angegebenen Jahre. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Bevölkerung
%%%
anchor := "population"
%%%

{value demographyChanges}[]

:::figure demography
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten; „Mittel“ kennzeichnet ein Mittel über die angegebenen Jahre. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Gesundheit
%%%
anchor := "health"
%%%

{value healthChanges}[] Die Ausgaben nach Leistungserbringern und die feineren Posten schlüsselt die Analyse {analysis "health"}[Gesundheitssysteme in Europa] auf.

:::figure health
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Bildung und Teilhabe
%%%
anchor := "education-and-access"
%%%

{value educationChanges}[]

:::figure education
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Demokratie und Politik
%%%
anchor := "democracy-and-politics"
%%%

{value politicsChanges}[]

:::figure politics
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Kriminalität und Sicherheit
%%%
anchor := "crime-and-safety"
%%%

{value safetyChanges}[]

:::figure safety
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Umwelt
%%%
anchor := "environment"
%%%

{value environmentChanges}[]

:::figure environment
{value countryName}[]. Ein Jahr in Klammern ist das nächstgelegene Jahr mit Daten. Die Anmerkungen nennen die Zeilen ohne Veränderung und die Indikatoren ohne Daten.
:::

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Die wichtigsten Veränderungen sind hier nach einer einzigen Regel ausgewählt, derselben, der der Satz zu jeder Tabelle folgt: die größte Veränderung in Prozent (preisbereinigt, wo es eine preisbereinigte gibt), in Prozentpunkten und in der Einheit im Verhältnis zum Ausgangswert. {value mainChanges}[] {value betterCount}[].

Die Tabellen zeigen, wie stark sich jeder Indikator zwischen den beiden Jahren bewegt hat und in welche Richtung: {value changeCount}[] der {value rowCount}[] Zeilen zeigen eine Veränderung. Sie beschreiben Veränderungen, nicht deren Ursachen: Eine Tabelle kann nicht sagen, was auf die Politik zurückgeht, auf die Wirtschaft, auf eine alternde Bevölkerung oder auf die übrige Welt.

Manches, was sie nicht zeigen können, ist eine Frage der Methode. In {value brokenCount}[] Zeilen kennzeichnet der Anbieter zwischen den beiden Jahren einen Bruch in der Reihe, oder der Katalog verzeichnet einen, und es ist keine Veränderung angegeben. {value incomeBrokenCount}[] davon betreffen Einkommen und Armut, wo die frühen Zahlen aus einer anderen Erhebung stammen, dem ECHP, als die späteren aus EU-SILC, das Deutschland später in den Mikrozensus eingliederte. Die Quoten der Arbeitskräfteerhebung haben 2005 einen Bruch, als der Mikrozensus zu einer unterjährigen Erhebung wurde, und die Zahl der registrierten Arbeitslosen hat im selben Jahr einen, als die erwerbsfähigen Bezieher von Arbeitslosengeld II hinzukamen; die Bildungsstände haben eigene Brüche. Die Anmerkungen unter jeder Tabelle nennen die Jahre. Wo eine Reihe einen Bruch hat, den ihr Anbieter nicht kennzeichnet, ist auch die gezeigte Veränderung zum Teil methodisch bedingt. Ein einzelnes Jahr hängt davon ab, wo die Konjunktur stand, und die Mittel über {value meanYearsValue}[] für die am stärksten konjunkturabhängigen Indikatoren mildern das nur: Das Wirtschaftswachstum lag {value toYearValue}[] bei {value growthTo}[]. Die Spalte *Preisbereinigt* rechnet mit dem Verbraucherpreisindex, der dem Warenkorb eines durchschnittlichen Haushalts folgt und nicht dem entsprechen muss, was ein bestimmter Haushalt kauft. Und {value absentCount}[] Indikatoren des Katalogs haben keine deutsche Reihe und fehlen, wie jedes Jahr dazwischen: Zwei Jahre sagen nichts über den Weg zwischen ihnen.
:::::::

def Polity.Analyses.ThenAndNow.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Then and now" =>
%%%
slug := "then-and-now"
date := "2026-12-26"
summary := "Germany a few years after reunification and today, side by side, on every indicator with data: amounts in euros also after inflation, and no change shown across a break in a series."
tags := #["overview", "Germany"]
%%%

How has {value countryName}[] changed between {value fromYearValue}[], a few years after reunification, and {value toYearValue}[], on every indicator polity tracks? The tables below set the two years side by side for one country. They cover the {value seriesCount}[] of the catalog's {value catalogCount}[] indicators that have a series for {value countryName}[]; the others are named under each table. {value fromYearValue}[] is the start of many series for unified Germany: {value eurostatStart}[]. {value toYearValue}[] is the latest year with broad coverage: {value toYearCoverage}[] of the German series have a value for it, only {value nextYearCoverage}[] for {value nextYearValue}[]. Where a year has no figure, a table uses the nearest year within {value slackValue}[] and shows which.

# How to read the tables

A change is given in percent for amounts and index numbers, such as income or prices, and in percentage points (pp) for shares and rates, such as the unemployment rate: a change in points is the difference of the two rates, while a change in percent would be that difference relative to the first rate. Life expectancy, rates per population and other quantities whose natural change is in their own unit change in that unit. Growth rates, balances of answers (the share of firms or households expecting better times less the share expecting worse) and the budget balance move with the business cycle, and net migration swings with wars and refugee movements, so for them each year stands for the mean of the {value meanYearsValue}[] up to it.

The column *After inflation* is given for amounts in current euros or national currency: it is the change {model "real-prices"}[after deflating by consumer prices] of the two years. Amounts in constant prices are already real, and amounts in purchasing power standards (PPS) are shown without it: a PPS is a unit that buys the same basket of goods in every country of a year, made for comparing countries, not years. Where the provider flags a break in a series between the two years, such as a new survey, or the catalog records one, the table shows no change. Each series can be followed year by year in the {series "DE" "cpi"}[data].

# Economy

{value economyChanges}[]

:::figure economy
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Income and poverty

{value incomeChanges}[]

:::figure income
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Social protection

{value socialProtectionChanges}[]

:::figure socialProtection
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Work

{value labourChanges}[]

:::figure labour
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Prices

{value pricesChanges}[]

:::figure prices
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Housing

{value housingChanges}[]

:::figure housing
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Public finances

{value publicFinanceChanges}[]

:::figure publicFinance
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Population

{value demographyChanges}[]

:::figure demography
{value countryName}[]. A year in parentheses is the nearest year with data; "mean" marks a mean over the years given. The notes name the rows without a change and the indicators without data.
:::

# Health

{value healthChanges}[] Spending by provider and the finer items are broken down in {analysis "health"}[Health systems in Europe].

:::figure health
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Education and access

{value educationChanges}[]

:::figure education
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Democracy and politics

{value politicsChanges}[]

:::figure politics
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Crime and safety

{value safetyChanges}[]

:::figure safety
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# Environment

{value environmentChanges}[]

:::figure environment
{value countryName}[]. A year in parentheses is the nearest year with data. The notes name the rows without a change and the indicators without data.
:::

# What this shows, and what it does not

The main changes are chosen here by one rule, the one each table's sentence follows: the largest change in percent (after inflation where there is one), in percentage points, and in the unit relative to where it started. {value mainChanges}[] {value betterCount}[].

The tables show how much each indicator moved between the two years, and which way: {value changeCount}[] of the {value rowCount}[] rows have a change. They describe change, not its causes: a table cannot tell what was the work of policy, of the economy, of an ageing population or of the world outside.

Some of what they cannot show is a matter of method. In {value brokenCount}[] rows the provider flags a break in the series between the two years, or the catalog records one, and no change is shown. {value incomeBrokenCount}[] of them are in income and poverty, where the early figures come from a different survey, the ECHP, than the later ones from EU-SILC, which Germany later made part of the Mikrozensus. The rates of the labour force survey break in 2005, when the Mikrozensus became a survey spread over the year, and the registered count of the unemployed in the same year, when it took in the recipients of Arbeitslosengeld II; education levels have breaks of their own. The notes under each table give the years. Where a series has a break that its provider does not flag, the change shown is partly one of method too. A single year depends on where the business cycle stood, and the means over {value meanYearsValue}[] for the most cyclical indicators only soften that: the economy grew by {value growthTo}[] in {value toYearValue}[]. *After inflation* deflates by the consumer price index, which follows the basket of an average household and may not match what a given household buys. And {value absentCount}[] indicators of the catalog have no German series and are absent, as is every year in between: two years say nothing of the path between them.
