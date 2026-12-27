import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Health systems in Europe

The figures of the analysis, then its text. Every country of the catalog that Eurostat covers is
compared; the high performers are found by `Models.highPerformers`, not chosen.
-/

namespace Polity.Analyses.Health

open Polity Polity.Health

def focus : String := "DE"

def countries : Array String :=
  (Catalog.countries.filter (·.eurostatCode.isSome)).map (·.code)

def nameOf (c : String) : String := ((Catalog.country? c).map (·.name)).getD c

/-- Names joined as prose: "A", "A and B", "A, B and C". -/
def andList (names : Array String) (empty : String := "none") : String :=
  match names.toList.reverse with
  | [] => empty
  | [a] => a
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

/-- A small count in words. -/
def countWord (n : Nat) : String :=
  (#["no", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten",
    "eleven", "twelve"][n]?).getD (toString n)

/-- "1st", "2nd", "3rd", "4th". -/
def ordinal (n : Nat) : String :=
  let suffix := if n % 100 ∈ [11, 12, 13] then "th"
    else match n % 10 with | 1 => "st" | 2 => "nd" | 3 => "rd" | _ => "th"
  s!"{n}{suffix}"

/-- A country's name in the language. -/
def nameIn (l : Locale) (c : String) : String :=
  ((Catalog.country? c).map fun k => (Catalog.localizeCountry l k).name).getD c

/-- A country's name as it stands in a sentence in the language: in German with its article where it
takes one, in the dative if `dat`. -/
def proseName (l : Locale) (c : String) (dat := false) : String :=
  if l == .en then nameOf c else
  match c with
  | "CH" => if dat then "der Schweiz" else "die Schweiz"
  | "SK" => if dat then "der Slowakei" else "die Slowakei"
  | "NL" => if dat then "den Niederlanden" else "die Niederlande"
  | "GB" => if dat then "dem Vereinigten Königreich" else "das Vereinigte Königreich"
  | "US" => if dat then "den Vereinigten Staaten" else "die Vereinigten Staaten"
  | _ => nameIn l c

/-- Names joined as prose in the language: as `andList` in English, "A, B und C" in German. -/
def andListIn (l : Locale) (names : Array String) (empty : LText := tr "none" "keines") : String :=
  match l with
  | .en => andList names empty.en
  | .de => if names.isEmpty then empty.get .de else wordListIn .de names

/-- A small count in words in the language. German declines "one": `one` is the form the sentence
needs ("ein", "eines", "einem"). -/
def countWordIn (l : Locale) (n : Nat) (one : String := "ein") : String :=
  match l with
  | .en => countWord n
  | .de => if n == 1 then one else
    (#["kein", "", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht", "neun", "zehn",
      "elf", "zwölf"][n]?).getD (toString n)

/-- A rank among a number of countries: "2nd of 25", "Platz 2 von 25". -/
def rankText (l : Locale) (k n : Nat) : String :=
  match l with
  | .en => s!"{ordinal k} of {n}"
  | .de => s!"Platz {k} von {n}"

/-- A unit after a number in the language, from its English form: " PPS", " years", "%". -/
def unitWord (l : Locale) (unit : String) : String :=
  match l with
  | .en => unit
  | .de => match unit with
    | " PPS" => " KKS"
    | " years" => " Jahre"
    | " days" => " Tage"
    | " weeks" => " Wochen"
    | " working days" => " Arbeitstage"
    | " points" => " Prozentpunkte"
    | u => unitIn .de u

/-- A measure as German prose needs it: with its article in each case, and whether it is plural. -/
structure DeName where
  nom : String
  acc : String
  dat : String
  gen : String
  plural : Bool := false

/-- The measures of the analysis in German prose. -/
def deNames : Array (String × DeName) := #[
  ("treatable-mortality",
    { nom := "die behandelbare Sterblichkeit", acc := "die behandelbare Sterblichkeit",
      dat := "der behandelbaren Sterblichkeit", gen := "der behandelbaren Sterblichkeit" }),
  ("preventable-mortality",
    { nom := "die durch Prävention vermeidbare Sterblichkeit",
      acc := "die durch Prävention vermeidbare Sterblichkeit",
      dat := "der durch Prävention vermeidbaren Sterblichkeit",
      gen := "der durch Prävention vermeidbaren Sterblichkeit" }),
  ("life-expectancy",
    { nom := "die Lebenserwartung bei Geburt", acc := "die Lebenserwartung bei Geburt",
      dat := "der Lebenserwartung bei Geburt", gen := "der Lebenserwartung bei Geburt" }),
  ("healthy-life-years",
    { nom := "die gesunden Lebensjahre bei Geburt",
      acc := "die gesunden Lebensjahre bei Geburt", dat := "den gesunden Lebensjahren bei Geburt",
      gen := "der gesunden Lebensjahre bei Geburt", plural := true }),
  ("healthy-life-years-65",
    { nom := "die gesunden Lebensjahre mit 65",
      acc := "die gesunden Lebensjahre mit 65", dat := "den gesunden Lebensjahren mit 65",
      gen := "der gesunden Lebensjahre mit 65", plural := true }),
  ("activity-limitation",
    { nom := "die Einschränkung im Alltag", acc := "die Einschränkung im Alltag",
      dat := "der Einschränkung im Alltag", gen := "der Einschränkung im Alltag" }),
  ("good-health",
    { nom := "die selbst eingeschätzte Gesundheit",
      acc := "die selbst eingeschätzte Gesundheit", dat := "der selbst eingeschätzten Gesundheit",
      gen := "der selbst eingeschätzten Gesundheit" }),
  ("unmet-medical-needs",
    { nom := "der ungedeckte Bedarf an ärztlicher Versorgung",
      acc := "den ungedeckten Bedarf an ärztlicher Versorgung",
      dat := "dem ungedeckten Bedarf an ärztlicher Versorgung",
      gen := "des ungedeckten Bedarfs an ärztlicher Versorgung" }),
  ("unmet-medical-cost",
    { nom := "der ungedeckte Bedarf aus Kostengründen",
      acc := "den ungedeckten Bedarf aus Kostengründen", dat := "dem ungedeckten Bedarf aus Kostengründen",
      gen := "des ungedeckten Bedarfs aus Kostengründen" }),
  ("unmet-medical-waiting",
    { nom := "der ungedeckte Bedarf wegen Wartezeiten",
      acc := "den ungedeckten Bedarf wegen Wartezeiten", dat := "dem ungedeckten Bedarf wegen Wartezeiten",
      gen := "des ungedeckten Bedarfs wegen Wartezeiten" }),
  ("sick-leave",
    { nom := "die krankheitsbedingten Fehlzeiten", acc := "die krankheitsbedingten Fehlzeiten",
      dat := "den krankheitsbedingten Fehlzeiten", gen := "der krankheitsbedingten Fehlzeiten",
      plural := true }),
  ("hospital-beds",
    { nom := "die Krankenhausbetten", acc := "die Krankenhausbetten",
      dat := "den Krankenhausbetten", gen := "der Krankenhausbetten", plural := true }),
  ("health-spending-pps",
    { nom := "die Gesundheitsausgaben je Einwohner",
      acc := "die Gesundheitsausgaben je Einwohner", dat := "den Gesundheitsausgaben je Einwohner",
      gen := "der Gesundheitsausgaben je Einwohner", plural := true }),
  ("health-prevention-pps",
    { nom := "die Präventionsausgaben je Einwohner",
      acc := "die Präventionsausgaben je Einwohner", dat := "den Präventionsausgaben je Einwohner",
      gen := "der Präventionsausgaben je Einwohner", plural := true }),
  ("health-prevention-share",
    { nom := "der Anteil der Prävention an den Gesundheitsausgaben",
      acc := "den Anteil der Prävention an den Gesundheitsausgaben",
      dat := "dem Anteil der Prävention an den Gesundheitsausgaben",
      gen := "des Anteils der Prävention an den Gesundheitsausgaben" }),
  ("health-prevention-nac",
    { nom := "die Präventionsausgaben in Landeswährung",
      acc := "die Präventionsausgaben in Landeswährung", dat := "den Präventionsausgaben in Landeswährung",
      gen := "der Präventionsausgaben in Landeswährung", plural := true }),
  ("health-outpatient-pps",
    { nom := "die ambulante Behandlung", acc := "die ambulante Behandlung",
      dat := "der ambulanten Behandlung", gen := "der ambulanten Behandlung" }),
  ("health-home-care-pps",
    { nom := "die häusliche Behandlung", acc := "die häusliche Behandlung",
      dat := "der häuslichen Behandlung", gen := "der häuslichen Behandlung" }),
  ("health-ancillary-pps",
    { nom := "die Nebenleistungen", acc := "die Nebenleistungen",
      dat := "den Nebenleistungen", gen := "der Nebenleistungen", plural := true }),
  ("health-pharmaceuticals-pps",
    { nom := "die Arzneimittel", acc := "die Arzneimittel",
      dat := "den Arzneimitteln", gen := "der Arzneimittel", plural := true }),
  ("health-appliances-pps",
    { nom := "die therapeutischen Hilfsmittel",
      acc := "die therapeutischen Hilfsmittel", dat := "den therapeutischen Hilfsmitteln",
      gen := "der therapeutischen Hilfsmittel", plural := true }),
  ("health-ambulatory-pps",
    { nom := "die Arztpraxen und ambulanten Einrichtungen",
      acc := "die Arztpraxen und ambulanten Einrichtungen",
      dat := "den Arztpraxen und ambulanten Einrichtungen",
      gen := "der Arztpraxen und ambulanten Einrichtungen", plural := true }),
  ("health-ancillary-providers-pps",
    { nom := "die Erbringer von Nebenleistungen",
      acc := "die Erbringer von Nebenleistungen", dat := "den Erbringern von Nebenleistungen",
      gen := "der Erbringer von Nebenleistungen", plural := true }),
  ("health-retail-pps",
    { nom := "die Apotheken und der sonstige Einzelhandel",
      acc := "die Apotheken und den sonstigen Einzelhandel",
      dat := "den Apotheken und dem sonstigen Einzelhandel",
      gen := "der Apotheken und des sonstigen Einzelhandels", plural := true })]

/-- A measure in German prose: from `deNames`, or the series by its German name. -/
def deName (id : String) : DeName :=
  match deNames.find? (·.1 == id) with
  | some (_, n) => n
  | none =>
    let name := ((Catalog.indicator? id).map fun i => (Catalog.localize .de i).1.name).getD id
    { nom := s!"die Reihe „{name}“", acc := s!"die Reihe „{name}“", dat := s!"der Reihe „{name}“",
      gen := s!"der Reihe „{name}“" }

/-- A preposition and a German phrase after it, with the article contracted where German
contracts it: "bei" and "dem ungedeckten Bedarf" give "beim ungedeckten Bedarf". -/
def withPrep (p n : String) : String :=
  let contracted := [("bei dem", "beim"), ("zu dem", "zum"), ("zu der", "zur"), ("von dem", "vom"),
    ("in dem", "im"), ("an dem", "am")]
  match n.splitOn " " with
  | a :: rest =>
    match contracted.lookup s!"{p.toLower} {a}" with
    | some c => " ".intercalate ((if p.toLower == p then c else c.capitalize) :: rest)
    | none => s!"{p} {n}"
  | [] => p

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : String := (tr en de).get l

def spendingId : String := "health-spending-pps"
def treatableId : String := "treatable-mortality"
def lifeId : String := "life-expectancy"

/-- Each country's spending per person and an outcome, in the latest year with both. -/
def points (outcomeId : String) : Calc (Array Point) := do
  let mut pts : Array Point := #[]
  for c in countries do
    let s ← Calc.series? c spendingId
    let o ← Calc.series? c outcomeId
    if let (some s, some o) := (s, o) then
      if let some (year, spending, outcome) := latestCommon s o then
        pts := pts.push { country := c, year, spending, outcome }
  let l ← Calc.locale
  let outcome := ((Catalog.indicator? outcomeId).map (·.name)).getD outcomeId
  Calc.step (tr s!"Took each country's health spending per person, in purchasing power standards, \
    and its {outcome.toLower}, in the latest year with both."
    s!"Für jedes Land die Gesundheitsausgaben je Einwohner in Kaufkraftstandards und \
      {(deName outcomeId).acc} herangezogen, im letzten Jahr mit beiden Angaben.")
  let newest := pts.foldl (fun a p => max a p.year) 0
  let stale := pts.filter (·.year + 3 < newest)
  unless stale.isEmpty do
    Calc.note (tr s!"Left out of the comparison with spending, as more than three years older than \
      the newest figure: {andList (stale.map fun p => s!"{nameOf p.country} ({p.year})")}."
      s!"Nicht mit den Ausgaben verglichen, weil mehr als drei Jahre älter als die neueste Angabe: \
        {andListIn l (stale.map fun p => s!"{proseName l p.country} ({p.year})")}.")
  pts := pts.filter (·.year + 3 ≥ newest)
  let years := pts.map (·.year)
  let lo := years.foldl min (years[0]?.getD 0)
  let hi := years.foldl max 0
  if lo != hi then Calc.note (tr s!"The years differ between countries, from {lo} to {hi}: each \
    country is shown in its latest year."
    s!"Die Jahre unterscheiden sich zwischen den Ländern, von {lo} bis {hi}: Jedes Land wird in \
      seinem letzten Jahr gezeigt.")
  return pts

def nacId : String := "health-spending-nac"
def wageId : String := "average-wage"

/-- How spending is counted: in purchasing power standards, or as a share of the average wage. -/
inductive Lens where
  | pps
  | wages
  deriving BEq, Inhabited

/-- Points with spending counted as a share of the average wage in the same year. -/
def toWages (pts : Array Point) : Calc (Array Point) := do
  let mut out := #[]
  let mut missing := #[]
  for p in pts do
    let nac := (← Calc.series? p.country nacId).bind (·.annualValue? p.year)
    let wage := (← Calc.series? p.country wageId).bind (·.annualValue? p.year)
    match nac, wage with
    | some s, some w => out := out.push { p with spending := wageShare s w }
    | _, _ => missing := missing.push p.country
  let l ← Calc.locale
  Calc.uses Models.spendingInWages (tr "Divided each country's health spending per person by its \
    average annual wage per full-time employee, both in national currency, in the same year."
    "Die Gesundheitsausgaben je Einwohner jedes Landes durch seinen durchschnittlichen Jahreslohn \
      je Vollzeitbeschäftigten geteilt, beide in Landeswährung und im selben Jahr.")
    (some (formulaIn l "spending in wages = health spending per person ÷ average annual wage × 100"
      "Ausgaben in Löhnen = Gesundheitsausgaben je Einwohner ÷ durchschnittlicher Jahreslohn × 100"))
  unless missing.isEmpty do
    Calc.note (tr s!"Left out for want of a wage or of spending in national currency in that year: \
      {", ".intercalate (missing.map nameOf).toList}."
      s!"Weggelassen, weil für dieses Jahr ein Lohn oder Ausgaben in Landeswährung fehlen: \
        {", ".intercalate (missing.map (proseName l)).toList}.")
  return out

/-- The points of `points`, with spending counted as a share of the average wage. -/
def wagePoints (outcomeId : String) : Calc (Array Point) := do
  toWages (← points outcomeId)

def lensPoints : Lens → String → Calc (Array Point)
  | .pps, id => points id
  | .wages, id => wagePoints id

def Lens.unit : Lens → String
  | .pps => "health spending per person, PPS"
  | .wages => "health spending per person, % of the average annual wage"

def Lens.unitIn (lens : Lens) (l : Locale) : String := match l, lens with
  | .en, _ => lens.unit
  | .de, .pps => "Gesundheitsausgaben je Einwohner, KKS"
  | .de, .wages => "Gesundheitsausgaben je Einwohner, % des durchschnittlichen Jahreslohns"

def Lens.decimals : Lens → Nat
  | .pps => 0
  | .wages => 1

def Lens.describe (lens : Lens) (v : Float) : String := match lens with
  | .pps => s!"{formatNumber v 0} PPS per person"
  | .wages => s!"{formatNumber v 1}% of the average wage per person"

def Lens.describeIn (lens : Lens) (l : Locale) (v : Float) : String := match l, lens with
  | .en, _ => lens.describe v
  | .de, .pps => s!"{formatNumberIn .de v 0} KKS je Einwohner"
  | .de, .wages => s!"{formatNumberIn .de v 1} % des Durchschnittslohns je Einwohner"

/-- The regression line of the outcome on the logarithm of spending, as points to draw. -/
def fitLine (f : Stats.LinearFit) (pts : Array Point) (decimals : Nat := 0) (l : Locale := .en) :
    Line :=
  let xs := pts.map (·.spending)
  let lo := xs.foldl min (xs[0]?.getD 1)
  let hi := xs.foldl max 0
  { id := "fit", name := (tr "Least-squares line" "Regressionsgerade").get l, kind := .trend,
    points := (List.range 21).toArray.map fun i =>
      let x := lo + (hi - lo) * i.toFloat / 20
      { t := x, v := f.predict (Float.log x), period := formatNumberIn l x decimals } }

/-- The statistics of a fit, to print with its figure. -/
def fitStats (f : Stats.LinearFit) (unit : String) (l : Locale := .en) : Array Stat :=
  #[{ label := (tr "Change when spending doubles" "Änderung bei doppelten Ausgaben").get l,
      value := f.slope * Float.log 2, decimals := 1, unit := s!" {unit}" },
    { label := (tr "R², share of the spread explained" "R², erklärter Anteil der Streuung").get l,
      value := f.r2, decimals := 2 },
    { label := (tr "p-value of the slope" "p-Wert der Steigung").get l, value := f.slopePValue,
      decimals := 3 },
    { label := (tr "Countries" "Länder").get l, value := f.n.toFloat, decimals := 0 }]

/-- Points of some spending against an outcome as a scatter, with the frontier, the medians and
the regression line: `what` names the spending in the trace, `describe` writes a point's spending. -/
def outcomeScatter (title : String) (pts : Array Point) (outcomeId : String) (lowerIsBetter : Bool)
    (xUnit : String) (xDecimals : Nat) (describe : Float → String) (what : LText := "spending") :
    Calc Figure := do
  let l ← Calc.locale
  let f ← Calc.need "a regression line" (fit? pts)
  let ind ← Calc.need outcomeId (Catalog.indicator? outcomeId)
  let indL := (Catalog.localize l ind).1
  -- the spending as it stands in German: "Ausgaben", "Präventionsausgaben"
  let whatDe := what.get .de
  Calc.uses Models.healthRegression
    (tr s!"Fitted {ind.name.toLower} against the logarithm of {what.en} by least squares."
      s!"Eine Regressionsgerade {(deName outcomeId).gen} auf den Logarithmus der {whatDe} nach \
        der Methode der kleinsten Quadrate angepasst.")
    (some (formulaIn l s!"outcome = a + b · ln({what.en}) + residual"
      s!"Ergebnis = a + b · ln({whatDe}) + Residuum"))
  Calc.uses Models.costFrontier
    (tr s!"Marked the countries no other country beats on both lower {what.en} and \
      {if lowerIsBetter then "lower" else "higher"} {ind.name.toLower}."
      s!"Die Länder markiert, die kein anderes Land zugleich mit niedrigeren {whatDe} und einem \
        {if lowerIsBetter then "niedrigeren" else "höheren"} Wert {withPrep "bei" (deName outcomeId).dat} \
        übertrifft.")
  Calc.uses Models.median (tr "Drew the medians of both measures as dashed lines."
    "Die Mediane beider Maße als gestrichelte Linien eingezeichnet.")
  let sign := if lowerIsBetter then -1.0 else 1.0
  let frontier := Pensions.frontier (pts.map fun p => (p.country, p.spending, sign * p.outcome))
  let unit := indL.unit
  return {
    title, kind := .scatter, decimals := ind.decimals,
    xUnit, yUnit := if l == .en then s!"{ind.name.toLower}, {unit}" else s!"{indL.name}, {unit}",
    points := pts.map fun p =>
      { id := p.country, label := p.country, name := nameIn l p.country, x := p.spending,
        y := p.outcome, emphasis := p.country == focus,
        detail := #[if l == .en then s!"{what.en.capitalize} {describe p.spending} ({p.year})"
            else s!"{whatDe}: {describe p.spending} ({p.year})",
          s!"{indL.name}: {formatNumberIn l p.outcome ind.decimals} {unit}",
          s!"{(tr "Against the line" "Abstand zur Geraden").get l}: \
            {formatNumberIn l (residual f p) 1}"] },
    frontier, lines := #[fitLine f pts xDecimals l],
    xReference := median? (pts.map (·.spending)), yReference := median? (pts.map (·.outcome)),
    stats := fitStats f unit l }

/-- Spending against an outcome, with the frontier, the medians and the regression line. -/
def costOutcome (title : LText) (outcomeId : String) (lowerIsBetter : Bool) (lens : Lens := .pps) :
    Calc Figure := do
  let l ← Calc.locale
  let pts ← lensPoints lens outcomeId
  outcomeScatter (← Calc.text title) pts outcomeId lowerIsBetter (lens.unitIn l) lens.decimals
    (lens.describeIn l) (tr "spending" "Ausgaben")

def costMortality : Calc Figure :=
  costOutcome (tr "Spending and treatable mortality" "Ausgaben und behandelbare Sterblichkeit")
    treatableId true

def costLife : Calc Figure :=
  costOutcome (tr "Spending and life expectancy" "Ausgaben und Lebenserwartung") lifeId false

/-- How far each country's treatable mortality lies from what its spending predicts. -/
def residuals : Calc Figure := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took each country's treatable mortality less the value of the \
    least-squares line at its spending."
    "Für jedes Land die behandelbare Sterblichkeit abzüglich des Werts der Regressionsgeraden bei \
      seinen Ausgaben berechnet.")
    (some (formulaIn l "residual = mortality − (a + b · ln(spending))"
      "Residuum = Sterblichkeit − (a + b · ln(Ausgaben))"))
  let perf := (highPerformers pts true).map (·.country)
  let rows := (pts.map fun p => (p, residual f p)).qsort (·.2 < ·.2)
  return {
    title := (tr "Treatable mortality against what spending predicts"
      "Behandelbare Sterblichkeit gegenüber dem, was die Ausgaben erwarten lassen").get l,
    kind := .bars, decimals := 1,
    xUnit := (tr "deaths per 100,000 more (+) or fewer (−) than the line"
      "Todesfälle je 100.000 mehr (+) oder weniger (−) als die Gerade").get l,
    rows := rows.map fun (p, r) =>
      { id := p.country, label := nameIn l p.country, values := #[r],
        note := some (formatNumberIn l r 1), emphasis := p.country == focus,
        color := some (if p.country == focus then "--series"
          else if perf.contains p.country then "--cat-3" else "--marker") } }

/-- The high performers on treatable mortality. -/
def performers : Calc (Array Point) := do
  let pts ← points treatableId
  let l ← Calc.locale
  Calc.uses Models.highPerformers (tr "Kept the countries that spend less than the median and have \
    lower treatable mortality than the median."
    "Die Länder behalten, die weniger ausgeben als der Median und eine niedrigere behandelbare \
      Sterblichkeit haben als der Median.")
    (some (formulaIn l "spending < median ∧ mortality < median"
      "Ausgaben < Median ∧ Sterblichkeit < Median"))
  let perf := highPerformers pts true
  if perf.isEmpty then throw "no high performers"
  return perf.qsort (·.outcome < ·.outcome)

def performerNames : Calc Quantity := do
  let l ← Calc.locale
  let ps ← performers
  return { value := ps.size.toFloat, text := andListIn l (ps.map (nameIn l ·.country)) "" }

def performerCount : Calc Quantity := do
  let ps ← performers
  return { value := ps.size.toFloat, decimals := 0 }

/-- The high performers' spending per person as a share of Germany's, from the lowest to the
highest: "57–59%". -/
def performerSpendingShare : Calc Quantity := do
  let ps ← performers
  let de ← Calc.need focus ((← points treatableId).find? (·.country == focus))
  let l ← Calc.locale
  Calc.step (tr "Divided each high performer's spending per person by Germany's, each in its year of \
    the comparison."
    "Die Ausgaben je Einwohner jedes leistungsstarken Landes durch die Deutschlands geteilt, jeweils \
      im Jahr des Vergleichs.")
    (some (formulaIn l "share = spending ÷ Germany's spending × 100"
      "Anteil = Ausgaben ÷ Ausgaben Deutschlands × 100"))
  let shares := ps.map (·.spending / de.spending * 100)
  let lo := shares.foldl min (shares[0]?.getD 0)
  let hi := shares.foldl max 0
  let pc := unitIn l "%"
  let text := if formatNumber lo 0 == formatNumber hi 0 then s!"{formatNumberIn l lo 0}{pc}"
    else s!"{formatNumberIn l lo 0}–{formatNumberIn l hi 0}{pc}"
  return { value := hi, decimals := 0, unit := "%", text }

def focusPoint (outcomeId : String) : Calc Point := do
  let pts ← points outcomeId
  Calc.need s!"figures for {focus}" (pts.find? (·.country == focus))

/-- The step of a median over the countries. -/
def medianStep : LText := tr "Took the median over the countries." "Den Median über die Länder gebildet."

def focusSpending : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.spending, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def medianSpending : Calc Quantity := do
  let pts ← points treatableId
  Calc.uses Models.median medianStep
  let m ← Calc.need "median" (median? (pts.map (·.spending)))
  return { value := m, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def focusTreatable : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.outcome, decimals := 0 }

def medianTreatable : Calc Quantity := do
  let pts ← points treatableId
  Calc.uses Models.median medianStep
  return { value := ← Calc.need "median" (median? (pts.map (·.outcome))), decimals := 0 }

/-- A distance from the line of treatable mortality with its side: "39 deaths per 100,000 above
the line". Above means more deaths than the spending predicts. -/
def lineSide (r : Float) (l : Locale := .en) : Quantity :=
  match l with
  | .en =>
    let side := if r > 0 then "above" else if r < 0 then "below" else "on"
    { value := r, decimals := 0,
      text := if formatNumber r.abs 0 == "0" then "on the line"
        else s!"{formatNumber r.abs 0} deaths per 100,000 {side} the line" }
  | .de =>
    let side := if r > 0 then "über" else "unter"
    { value := r, decimals := 0,
      text := if formatNumber r.abs 0 == "0" then "auf der Geraden"
        else s!"{formatNumberIn .de r.abs 0} Todesfälle je 100.000 {side} der Geraden" }

def focusResidual : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took the treatable mortality of Germany less the value of \
    the line at its spending."
    "Die behandelbare Sterblichkeit Deutschlands abzüglich des Werts der Geraden bei seinen \
      Ausgaben berechnet.")
    (some (formulaIn l "residual = mortality − (a + b · ln(spending))"
      "Residuum = Sterblichkeit − (a + b · ln(Ausgaben))"))
  return lineSide (residual f p) l

def slopeDoubling : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression (tr "Took the slope of the line times ln 2: the change in \
    treatable mortality when spending doubles."
    "Die Steigung der Geraden mal ln 2 berechnet: die Änderung der behandelbaren Sterblichkeit, \
      wenn sich die Ausgaben verdoppeln.") (some "b · ln 2")
  return { value := (f.slope * Float.log 2).abs, decimals := 0 }

/-- The countries compared: those with spending and treatable mortality in a recent year, out of the
countries of the catalog that Eurostat covers. Countries left out are named in a note. -/
def countryCount : Calc Quantity := do
  let pts ← points treatableId
  let missing := countries.filter fun c => !pts.any (·.country == c)
  let l ← Calc.locale
  unless missing.isEmpty do
    Calc.note (tr s!"Without health spending and treatable mortality in a recent year: \
      {andList (missing.map nameOf)}."
      s!"Ohne Gesundheitsausgaben und behandelbare Sterblichkeit in einem der letzten Jahre: \
        {andListIn l (missing.map (proseName l))}.")
  Calc.step (tr "Counted the countries compared." "Die verglichenen Länder gezählt.")
    (some (formulaIn l "count of countries with both figures" "Zahl der Länder mit beiden Angaben"))
  return { value := pts.size.toFloat, decimals := 0 }

/-- The countries that spent more per person than Germany, in the year of the comparison, as a
clause: "only Switzerland spent more". -/
def higherSpenders : Calc Quantity := do
  let pts ← points treatableId
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let above := (pts.filter (·.spending > p.spending)).qsort (·.spending > ·.spending)
  let l ← Calc.locale
  Calc.step (tr "Took the countries that spent more per person than Germany."
    "Die Länder ausgewählt, die je Einwohner mehr ausgaben als Deutschland.")
    (some (formulaIn l "spending > Germany's spending" "Ausgaben > Ausgaben Deutschlands"))
  let text := match l, above.size with
    | .en, 0 => "no country compared spent more"
    | .en, 1 | .en, 2 | .en, 3 => s!"only {andList (above.map (nameOf ·.country))} spent more"
    | .en, n => s!"{countWord n} countries spent more"
    | .de, 0 => "kein verglichenes Land gab mehr aus"
    | .de, 1 | .de, 2 | .de, 3 => s!"nur {andListIn l (above.map (proseName l ·.country))} \
      {if above.size == 1 then "gab" else "gaben"} mehr aus"
    | .de, n => s!"{countWordIn l n} Länder gaben mehr aus"
  return { value := above.size.toFloat, text }

/-- Germany's rank in spending per person among the countries compared, as "2nd of 25". -/
def focusSpendingRank : Calc Quantity := do
  let pts ← points treatableId
  let l ← Calc.locale
  Calc.step (tr "Ranked the countries by spending per person, from the highest."
    "Die Länder nach den Ausgaben je Einwohner geordnet, von den höchsten an.")
    (some (formulaIn l "rank = 1 + countries that spent more" "Rang = 1 + Länder mit höheren Ausgaben"))
  let k ← Calc.need "rank" (rank? (pts.map fun p => (p.country, p.spending)) focus)
  return { value := k.toFloat, text := rankText l k pts.size }

/-- The countries further from the line on one side, as a clause: named if there are up to three,
otherwise counted. -/
def furtherText (side : String) (names : Array String) : String :=
  match names.size with
  | 0 => s!"of all the countries, none lies further {side} it"
  | 1 | 2 | 3 => s!"of all the countries, only {andList names} \
    lie{if names.size == 1 then "s" else ""} further {side} it"
  | n => s!"{countWord n} countries lie further {side} it"

/-- `furtherText` in German: `below` says on which side. -/
def furtherTextDe (below : Bool) (names : Array String) : String :=
  let side := if below then "darunter" else "darüber"
  match names.size with
  | 0 => s!"Von allen Ländern liegt keines weiter {side}"
  | 1 => s!"Von allen Ländern liegt nur {wordListIn .de names} weiter {side}"
  | 2 | 3 => s!"Von allen Ländern liegen nur {wordListIn .de names} weiter {side}"
  | n => s!"{(countWordIn .de n).capitalize} Länder liegen weiter {side}"

/-- The countries that lie further from the line of treatable mortality than Germany, on its side,
as a clause: "of all the countries, only Latvia and Lithuania lie further above it". -/
def furtherAbove : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let r := residual f p
  let below := r < 0
  let side := if below then "below" else "above"
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr s!"Took the countries whose treatable mortality lies further \
    {side} the line than Germany's."
    s!"Die Länder ausgewählt, deren behandelbare Sterblichkeit weiter \
      {if below then "unter" else "über"} der Geraden liegt als die Deutschlands.")
    (some (if below then formulaIn l "residual < Germany's residual" "Residuum < Residuum Deutschlands"
      else formulaIn l "residual > Germany's residual" "Residuum > Residuum Deutschlands"))
  let further (q : Point) := if below then residual f q < r else residual f q > r
  let above := (pts.filter further).qsort fun a b =>
    if below then residual f a < residual f b else residual f a > residual f b
  return { value := above.size.toFloat,
           text := if l == .en then furtherText side (above.map (nameOf ·.country))
             else furtherTextDe below (above.map (proseName l ·.country)) }

def rSquared : Calc Quantity := do
  let pts ← points treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression (tr "Took R² of the line." "R² der Geraden berechnet.")
  return { value := f.r2 * 100, decimals := 0, unit := "%" }

/-- The German names of the parts and items of spending, by their English names, which the
computations use as keys: the name as a label, and as it stands in a sentence. -/
def partNamesDe : Array (String × String × String) := #[
  ("Inpatient care", "Stationäre Behandlung", "stationäre Behandlung"),
  ("Day care", "Tagesbehandlung", "Tagesbehandlung"),
  ("Outpatient care", "Ambulante Behandlung", "ambulante Behandlung"),
  ("Home care", "Häusliche Behandlung", "häusliche Behandlung"),
  ("Long-term care", "Langzeitpflege", "Langzeitpflege"),
  ("Ancillary services", "Nebenleistungen", "Nebenleistungen"),
  ("Medicines", "Arzneimittel", "Arzneimittel"),
  ("Appliances", "Hilfsmittel", "Hilfsmittel"),
  ("Prevention", "Prävention", "Prävention"),
  ("Administration", "Verwaltung", "Verwaltung"),
  ("Other", "Sonstiges", "Sonstiges"),
  ("All", "Insgesamt", "insgesamt"),
  ("Hospitals", "Krankenhäuser", "Krankenhäuser"),
  ("Nursing homes", "Pflegeheime", "Pflegeheime"),
  ("Practices and ambulatory care", "Praxen und ambulante Dienste", "Praxen und ambulante Dienste"),
  ("Pharmacies and retailers", "Apotheken und Einzelhandel", "Apotheken und Einzelhandel"),
  ("Insurers and administration", "Versicherungen und Verwaltung", "Versicherungen und Verwaltung"),
  ("General practice", "Allgemeinmedizin", "Allgemeinmedizin"),
  ("Specialists", "Fachärzte", "Fachärzte"),
  ("Dentists", "Zahnärzte", "Zahnärzte"),
  ("Other practitioners and rehabilitation", "Sonstige Gesundheitsberufe und Rehabilitation",
    "sonstige Gesundheitsberufe und Rehabilitation"),
  ("Care at home", "Behandlung zu Hause", "Behandlung zu Hause"),
  ("Laboratory and imaging", "Labor und Bildgebung", "Labor und Bildgebung"),
  ("Patient transport", "Krankentransport", "Krankentransport"),
  ("Prescribed medicines", "Verschriebene Arzneimittel", "verschriebene Arzneimittel"),
  ("Other medicines and consumables", "Sonstige Arzneimittel und Verbrauchsgüter",
    "sonstige Arzneimittel und Verbrauchsgüter"),
  ("All care outside hospital", "Versorgung außerhalb des Krankenhauses insgesamt",
    "Versorgung außerhalb des Krankenhauses insgesamt"),
  ("Medical practices", "Arztpraxen", "Arztpraxen"),
  ("Dental practices", "Zahnarztpraxen", "Zahnarztpraxen"),
  ("Other practitioners", "Sonstige Gesundheitsberufe", "sonstige Gesundheitsberufe"),
  ("Ambulatory centres", "Ambulante Zentren", "ambulante Zentren"),
  ("Home care services", "Ambulante Pflegedienste", "ambulante Pflegedienste"),
  ("Laboratories, imaging and transport", "Labore, Bildgebung und Transport",
    "Labore, Bildgebung und Transport"),
  ("Pharmacies", "Apotheken", "Apotheken"),
  ("Other retailers of medical goods", "Sonstiger Handel mit medizinischen Gütern",
    "sonstiger Handel mit medizinischen Gütern"),
  ("Not split", "Nicht aufgeteilt", "nicht aufgeteilt"),
  ("Information and education", "Information und Aufklärung", "Information und Aufklärung"),
  ("Immunisation", "Impfungen", "Impfungen"),
  ("Early disease detection", "Früherkennung von Krankheiten", "Früherkennung von Krankheiten"),
  ("Healthy condition monitoring", "Überwachung des Gesundheitszustands",
    "Überwachung des Gesundheitszustands"),
  ("Surveillance and disease control", "Epidemiologische Überwachung und Krankheitsbekämpfung",
    "epidemiologische Überwachung und Krankheitsbekämpfung"),
  ("Government", "Staat", "Staat"),
  ("Compulsory insurance", "Pflichtversicherung", "Pflichtversicherung"),
  ("Employers", "Arbeitgeber", "Arbeitgeber"),
  ("Households", "Haushalte", "Haushalte"),
  ("Voluntary insurance, charities and other",
    "Freiwillige Versicherung, gemeinnützige Organisationen und Sonstige",
    "freiwillige Versicherung, gemeinnützige Organisationen und Sonstige")]

/-- A part's name as a label in the language. -/
def partLabel (l : Locale) (n : String) : String :=
  if l == .en then n else ((partNamesDe.find? (·.1 == n)).map (·.2.1)).getD n

/-- A part's name as it stands in a sentence in the language: in lower case in English. -/
def partProse (l : Locale) (n : String) : String :=
  if l == .en then n.toLower else ((partNamesDe.find? (·.1 == n)).map (·.2.2)).getD n

/-- The functions of health spending, with the series of each. -/
def functions : Array (String × String × String) := #[
  ("health-inpatient-pps", "Inpatient care", "--cat-1"),
  ("health-day-care-pps", "Day care", "--seq-1"),
  ("health-outpatient-pps", "Outpatient care", "--cat-2"),
  ("health-home-care-pps", "Home care", "--seq-2"),
  ("health-long-term-care-pps", "Long-term care", "--cat-3"),
  ("health-ancillary-pps", "Ancillary services", "--seq-3"),
  ("health-pharmaceuticals-pps", "Medicines", "--cat-4"),
  ("health-appliances-pps", "Appliances", "--seq-4"),
  ("health-prevention-pps", "Prevention", "--cat-5"),
  ("health-administration-pps", "Administration", "--cat-6")]

def providers : Array (String × String × String) := #[
  ("health-hospitals-pps", "Hospitals", "--cat-1"),
  ("health-residential-pps", "Nursing homes", "--cat-3"),
  ("health-ambulatory-pps", "Practices and ambulatory care", "--cat-2"),
  ("health-retail-pps", "Pharmacies and retailers", "--cat-4"),
  ("health-insurers-pps", "Insurers and administration", "--cat-6")]

/-- "PPS per person" in the language. -/
def ppsUnit (l : Locale) : String := (tr "PPS per person" "KKS je Einwohner").get l

/-- A country's spending split by the parts given, in the latest year of its total, with the
rest as "other": `none` if the total is missing. -/
def split (c : String) (parts : Array (String × String × String)) :
    Calc (Option (Nat × Float × Array Float)) := do
  let some total ← Calc.series? c spendingId | return none
  let some last := total.observations.back? | return none
  let y := last.period.year
  let vals ← parts.mapM fun (id, _, _) => do
    return ((← Calc.series? c id).bind (·.annualValue? y)).getD 0
  let rest := last.value - vals.foldl (· + ·) 0
  return some (y, last.value, vals.push (max rest 0))

/-- Spending per person by the parts given, stacked, for every country. -/
def stacked (title : LText) (parts : Array (String × String × String)) (what : LText) :
    Calc Figure := do
  let l ← Calc.locale
  let rows ← countries.filterMapM fun c => do
    return (← split c parts).map fun s => (c, s)
  Calc.step (tr s!"Split each country's health spending per person by {what.en}, in the latest year of \
    its total; what the parts leave is shown as other."
    s!"Die Gesundheitsausgaben je Einwohner jedes Landes nach {what.get .de} aufgeteilt, im letzten \
      Jahr ihrer Summe; was die Teile übrig lassen, ist als Sonstiges gezeigt.")
    (some (formulaIn l "other = total − Σ parts" "Sonstiges = Summe − Σ Teile"))
  Calc.note (tr "Countries draw the lines between the parts differently: where a part is zero, its \
    spending is counted in another."
    "Die Länder grenzen die Teile verschieden ab: Wo ein Teil null ist, sind seine Ausgaben in \
      einem anderen gezählt.")
  let rows := rows.qsort (·.2.2.1 > ·.2.2.1)
  let hasOther := rows.any fun (_, (_, _, vals)) => (vals.back?.getD 0) ≥ 1
  let rows := if hasOther then rows else rows.map fun (c, (y, t, vals)) => (c, (y, t, vals.pop))
  let segments := parts.map fun (_, n, col) => ({ name := partLabel l n, color := col } : Segment)
  return {
    title := title.get l, kind := .bars, decimals := 0, xUnit := ppsUnit l,
    segments := if hasOther then segments.push { name := partLabel l "Other", color := "--marker" }
      else segments,
    rows := rows.map fun (c, (y, total, vals)) =>
      { id := c, label := nameIn l c, values := vals, emphasis := c == focus,
        note := some s!"{formatNumberIn l total 0} ({y})" } }

def byFunction : Calc Figure :=
  stacked (tr "What the money pays for" "Wofür das Geld ausgegeben wird") functions
    (tr "function" "Funktionen")

def byProvider : Calc Figure :=
  stacked (tr "Who receives the money" "Wer das Geld erhält") providers
    (tr "provider" "Leistungserbringern")

/-- The mean of the high performers' values of each part, and Germany's. -/
def comparison (parts : Array (String × String × String)) :
    Calc (Array (String × Float × Float × Float)) := do
  let perf ← performers
  let some (_, deTotal, de) ← split focus parts | throw s!"no spending of {focus}"
  let others ← perf.filterMapM fun p => split p.country parts
  if others.isEmpty then throw "no spending of the high performers"
  let mean (i : Nat) := others.foldl (· + ·.2.2[i]!) 0 / others.size.toFloat
  let meanTotal := others.foldl (· + ·.2.1) 0 / others.size.toFloat
  Calc.step (tr "Took the mean spending per person of the high performers on each part, and \
    Germany's less that mean."
    "Die mittleren Ausgaben je Einwohner der leistungsstarken Länder für jeden Teil berechnet und \
      die Ausgaben Deutschlands abzüglich dieses Mittelwerts.")
    (some (formulaIn (← Calc.locale) "gap = Germany − mean of the high performers"
      "Abstand = Deutschland − Mittelwert der leistungsstarken Länder"))
  let names := (parts.map (·.2.1)).push "Other"
  return (names.zipIdx.map fun (n, i) => (n, de[i]!, mean i, de[i]! - mean i)).push
    ("All", deTotal, meanTotal, deTotal - meanTotal)

/-- "against" between two amounts in the language. -/
def against (l : Locale) : String := (tr "against" "gegenüber").get l

/-- Where Germany spends more than the high performers, part by part. -/
def gapChart (title : LText) (parts : Array (String × String × String)) : Calc Figure := do
  let l ← Calc.locale
  let rows ← comparison parts
  let parts' := rows.filter fun (n, de, m, _) => n != "All" && (n != "Other" || de + m ≥ 1)
  return {
    title := title.get l, kind := .bars, decimals := 0,
    xUnit := (tr "PPS per person, Germany less the mean of the high performers"
      "KKS je Einwohner, Deutschland abzüglich des Mittelwerts der leistungsstarken Länder").get l,
    rows := (parts'.qsort (·.2.2.2 > ·.2.2.2)).map fun (n, de, m, gap) =>
      { id := n, label := partLabel l n, values := #[gap],
        note := some s!"{formatNumberIn l gap 0} ({formatNumberIn l de 0} {against l} \
          {formatNumberIn l m 0})",
        color := some (if gap > 0 then "--bad" else "--good") } }

def functionGap : Calc Figure :=
  gapChart (tr "Where Germany spends more than the high performers"
    "Wo Deutschland mehr ausgibt als die leistungsstarken Länder") functions

def providerGap : Calc Figure :=
  gapChart (tr "Which providers receive more in Germany"
    "Welche Leistungserbringer in Deutschland mehr erhalten") providers

/-- Germany's gap on one part, in PPS per person. -/
def gapOf (name : String) : Calc Quantity := do
  let rows ← comparison functions
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  return { value := gap, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def totalGap : Calc Quantity := gapOf "All"

/-- The year of Germany's spending in the comparison with the high performers: the latest year of
its total. -/
def gapYear : Calc Quantity := do
  let (y, _, _) ← Calc.need s!"spending of {focus}" (← split focus functions)
  let ys ← (← performers).filterMapM fun p => do return (← split p.country functions).map (·.1)
  unless ys.all (· == y) do
    Calc.note (tr s!"The high performers are compared in their own latest years: \
      {andList (ys.map toString)}."
      s!"Die leistungsstarken Länder werden in ihrem jeweils letzten Jahr verglichen: \
        {andListIn .de (ys.map toString)}.")
  return { value := y.toFloat, text := toString y }
def inpatientGap : Calc Quantity := gapOf "Inpatient care"
def medicinesGap : Calc Quantity := gapOf "Medicines"
def administrationGap : Calc Quantity := gapOf "Administration"
def longTermGap : Calc Quantity := gapOf "Long-term care"
def outpatientGap : Calc Quantity := gapOf "Outpatient care"

/-- The share of the gap a part accounts for. -/
def gapShare (name : String) : Calc Quantity := do
  let rows ← comparison functions
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  let (_, _, _, total) ← Calc.need "All" (rows.find? (·.1 == "All"))
  Calc.step (tr s!"Divided the gap on {name.toLower} by the whole gap."
    s!"Den Abstand bei {partProse .de name} durch den gesamten Abstand geteilt.")
    (some (formulaIn (← Calc.locale) "share = gap ÷ total gap × 100"
      "Anteil = Abstand ÷ gesamter Abstand × 100"))
  return { value := gap / total * 100, decimals := 0, unit := "%" }

def inpatientShare : Calc Quantity := gapShare "Inpatient care"
def medicinesShare : Calc Quantity := gapShare "Medicines"

/-- The latest value of a series, if any. -/
def latest (c id : String) : Calc (Option (Nat × Float)) := do
  let some s ← Calc.series? c id | return none
  return s.observations.back?.map fun o => (o.period.year, o.value)

/-- Germany, the high performers and the median of all, side by side. -/
def sideBySide : Calc Figure := do
  let perf ← performers
  let ids := #[spendingId, "health-out-of-pocket", "health-prevention-pps",
    "health-prevention-share", "physicians", "nurses", "hospital-beds",
    "hospital-stay", treatableId, "preventable-mortality", lifeId, "life-expectancy-65",
    "healthy-life-years-65", "unmet-medical-needs", "unmet-medical-needs-poorest"]
  let cols := #[focus] ++ perf.map (·.country)
  let l ← Calc.locale
  Calc.step (tr "Took the latest value of each series for Germany and each high performer, and the \
    median over all countries compared."
    "Den letzten Wert jeder Reihe für Deutschland und jedes leistungsstarke Land herangezogen und den \
      Median über alle verglichenen Länder gebildet.")
  Calc.uses Models.median (tr "Took the median over all countries compared."
    "Den Median über alle verglichenen Länder gebildet.")
  let rows ← ids.filterMapM fun id => do
    let some ind := Catalog.indicator? id | return none
    let ind := (Catalog.localize l ind).1
    let vals ← cols.mapM fun c => latest c id
    let all ← countries.filterMapM fun c => do return (← latest c id).map (·.2)
    let cell : Option (Nat × Float) → Cell
      | some (y, v) => { text := s!"{formatNumberIn l v ind.decimals} ({y})", value := some v }
      | none => { text := "–" }
    return some (#[{ text := s!"{ind.name} ({ind.unit})" }] ++ vals.map cell ++
      #[{ text := ((median? all).map (formatNumberIn l · ind.decimals)).getD "–",
          value := median? all }])
  return { title := (tr "Germany and the high performers"
             "Deutschland und die leistungsstarken Länder").get l, kind := .table,
           columns := #[""] ++ cols.map (nameIn l) ++ #["Median"], cells := rows }

/-- One series over time for Germany and the high performers. -/
def overTime (title : LText) (id : String) (since : Nat := 2000) : Calc Figure := do
  let l ← Calc.locale
  let perf ← performers
  let cs := #[focus] ++ perf.map (·.country)
  let lines ← cs.zipIdx.filterMapM fun (c, i) => do
    return (← Calc.series? c id).map fun s =>
      Line.ofSeries s (nameIn l c) (id := c) (since := since)
        (color := some (if c == focus then "--series" else s!"--cat-{i + 1}"))
  Calc.step (tr "Drew the series as published for Germany and the high performers."
    "Die Reihen wie veröffentlicht für Deutschland und die leistungsstarken Länder gezeichnet.")
  let ind := (Catalog.indicator? id).map (Catalog.localize l · |>.1)
  return { title := title.get l, kind := .line, decimals := (ind.map (·.decimals)).getD 1,
           yUnit := (ind.map (·.unit)).getD "", lines }

def mortalityOverTime : Calc Figure :=
  overTime (tr "Treatable mortality since 2011" "Behandelbare Sterblichkeit seit 2011") treatableId

/-- How treatable mortality moved since 2011 in Germany and the high performers, as a sentence for
the caption: in how many it fell, where least, and Germany's lowest year. -/
def mortalityTrend : Calc Quantity := do
  let perf ← performers
  let cs := #[focus] ++ perf.map (·.country)
  let changes ← cs.filterMapM fun c => do
    let some s ← Calc.series? c treatableId | return none
    let some a := s.annualValue? 2011 | return none
    let some b := s.observations.back? | return none
    return some (c, b.value - a)
  let l ← Calc.locale
  Calc.step (tr "Took the change of treatable mortality from 2011 to the latest year in Germany and \
    each high performer."
    "Die Veränderung der behandelbaren Sterblichkeit von 2011 bis zum letzten Jahr in Deutschland \
      und jedem leistungsstarken Land berechnet.")
    (some (formulaIn l "change = latest − 2011" "Veränderung = letzter Wert − 2011"))
  let fell := changes.filter (·.2 < 0)
  let least ← Calc.need "a change" (changes.foldl (init := none) fun a x =>
    match a with | some y => if x.2 > y.2 then some x else a | none => some x)
  let de ← Calc.series focus treatableId
  let low ← Calc.need "a value" (de.observations.foldl (init := none) fun a o =>
    match a with | some (b : Observation) => if o.value ≤ b.value then some o else a | none => some o)
  let lastYear := (de.observations.back?.map (·.period.year)).getD 0
  let fellText := if fell.size == changes.size then
      s!"Treatable mortality has fallen in all {countWord changes.size} countries since 2011"
    else s!"Treatable mortality has fallen since 2011 in {countWord fell.size} of the \
      {countWord changes.size} countries"
  let leastText := s!"{if least.2 < 0 then "least" else "not at all"} in {nameOf least.1}"
  let lowText := if least.1 == focus && low.period.year < lastYear then
      s!", where it has not fallen since {low.period.year}"
    else ""
  if l == .de then
    let n := changes.size
    let fellText := if fell.size == n then
        s!"Die behandelbare Sterblichkeit ist seit 2011 in allen {countWordIn l n} Ländern gesunken"
      else s!"Die behandelbare Sterblichkeit ist seit 2011 in {countWordIn l fell.size "einem"} der \
        {countWordIn l n} Länder gesunken"
    let leastText := if least.2 < 0 then s!"am wenigsten in {proseName l least.1 true}"
      else s!"in {proseName l least.1 true} gar nicht"
    let lowText := if least.1 == focus && low.period.year < lastYear then
        s!", wo sie seit {low.period.year} nicht mehr gesunken ist"
      else ""
    return { value := fell.size.toFloat, text := s!"{fellText}, {leastText}{lowText}." }
  return { value := fell.size.toFloat, text := s!"{fellText}, {leastText}{lowText}." }

def spendingOverTime : Calc Figure :=
  overTime (tr "Health spending per person" "Gesundheitsausgaben je Einwohner") spendingId

def bedsOverTime : Calc Figure :=
  overTime (tr "Hospital beds" "Krankenhausbetten") "hospital-beds"

/-- One series for every country, as bars. -/
def ranking (title : LText) (id : String) : Calc Figure := do
  let l ← Calc.locale
  let perf := (← performers).map (·.country)
  let vals ← countries.filterMapM fun c => do
    return (← latest c id).map (c, ·)
  let ind ← Calc.need id (Catalog.indicator? id)
  let ind := (Catalog.localize l ind).1
  Calc.step (tr "Took the latest value of each country." "Den letzten Wert jedes Landes herangezogen.")
  Calc.uses Models.median (tr "Drew the median as a dashed line."
    "Den Median als gestrichelte Linie eingezeichnet.")
  let newest := vals.foldl (fun a (_, (y, _)) => max a y) 0
  let stale := vals.filter (·.2.1 + 3 < newest)
  unless stale.isEmpty do
    Calc.note (tr s!"Left out, as more than three years older than the newest figure: \
      {", ".intercalate (stale.map fun (c, (y, _)) => s!"{nameOf c} ({y})").toList}."
      s!"Weggelassen, weil mehr als drei Jahre älter als die neueste Angabe: \
        {", ".intercalate (stale.map fun (c, (y, _)) => s!"{proseName l c} ({y})").toList}.")
  let vals := (vals.filter (·.2.1 + 3 ≥ newest)).qsort (·.2.2 > ·.2.2)
  return {
    title := title.get l, kind := .bars, decimals := ind.decimals, xUnit := ind.unit,
    xReference := median? (vals.map (·.2.2)),
    rows := vals.map fun (c, (y, v)) =>
      { id := c, label := nameIn l c, values := #[v], emphasis := c == focus,
        note := some s!"{formatNumberIn l v ind.decimals} ({y})",
        color := some (if c == focus then "--series" else if perf.contains c then "--cat-3"
          else "--marker") } }

def beds : Calc Figure :=
  ranking (tr "Hospital beds per 100,000 people" "Krankenhausbetten je 100.000 Einwohner")
    "hospital-beds"

def stay : Calc Figure :=
  ranking (tr "Average stay in hospital" "Durchschnittliche Verweildauer im Krankenhaus")
    "hospital-stay"

def outOfPocket : Calc Figure :=
  ranking (tr "Paid by households directly" "Direkt von den Haushalten gezahlt")
    "health-out-of-pocket"

def unmet : Calc Figure :=
  ranking (tr "Unmet need for medical care" "Ungedeckter Bedarf an ärztlicher Untersuchung")
    "unmet-medical-needs"

/-- The step of a mean over the high performers. -/
def meanStep : LText :=
  tr "Took the mean of the high performers." "Den Mittelwert der leistungsstarken Länder gebildet."

def focusBeds : Calc Quantity := do
  let (_, v) ← Calc.need "hospital beds" (← latest focus "hospital-beds")
  return { value := v, decimals := 0 }

def performerBeds : Calc Quantity := do
  let perf ← performers
  let vs ← perf.filterMapM fun p => do return (← latest p.country "hospital-beds").map (·.2)
  Calc.step meanStep (some (formulaIn (← Calc.locale) "Σ beds ÷ countries" "Σ Betten ÷ Länder"))
  if vs.isEmpty then throw "no beds of the high performers"
  return { value := vs.foldl (· + ·) 0 / vs.size.toFloat, decimals := 0 }

/-- The year in which Germany is compared on spending and treatable mortality. -/
def focusYear : Calc Quantity := do
  let p ← focusPoint treatableId
  return { value := p.year.toFloat, text := toString p.year }

/-- Germany's gap to the high performers on one provider, in PPS per person. -/
def providerGapOf (name : String) : Calc Quantity := do
  let rows ← comparison providers
  let (_, _, _, gap) ← Calc.need name (rows.find? (·.1 == name))
  return { value := gap, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def hospitalGap : Calc Quantity := providerGapOf "Hospitals"
def ambulatoryGap : Calc Quantity := providerGapOf "Practices and ambulatory care"
def residentialGap : Calc Quantity := providerGapOf "Nursing homes"

def longTermShare : Calc Quantity := gapShare "Long-term care"

/-- Germany's spending per person on one function, and the mean of the high performers. -/
def partOf (name : String) (germany : Bool) : Calc Quantity := do
  let rows ← comparison functions
  let (_, de, m, _) ← Calc.need name (rows.find? (·.1 == name))
  return { value := if germany then de else m, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def focusAdministration : Calc Quantity := partOf "Administration" true
def performerAdministration : Calc Quantity := partOf "Administration" false

/-- The latest value of a series for Germany. -/
def focusLatest (id : String) (decimals : Nat := 1) (unit := "") : Calc Quantity := do
  let (_, v) ← Calc.need id (← latest focus id)
  return { value := v, decimals, unit := unitWord (← Calc.locale) unit }

/-- The mean over the high performers of the latest value of a series. -/
def performerMean (id : String) (decimals : Nat := 1) (unit := "") : Calc Quantity := do
  let perf ← performers
  let vs ← perf.filterMapM fun p => do return (← latest p.country id).map (·.2)
  let l ← Calc.locale
  Calc.step meanStep (some (formulaIn l "Σ values ÷ countries" "Σ Werte ÷ Länder"))
  if vs.isEmpty then throw s!"no {id} of the high performers"
  return { value := vs.foldl (· + ·) 0 / vs.size.toFloat, decimals, unit := unitWord l unit }

def focusOutOfPocket : Calc Quantity := focusLatest "health-out-of-pocket" 0 "%"
def performerOutOfPocket : Calc Quantity := performerMean "health-out-of-pocket" 0 "%"
def focusUnmet : Calc Quantity := focusLatest "unmet-medical-needs" 1 "%"
def performerUnmet : Calc Quantity := performerMean "unmet-medical-needs" 1 "%"
def focusNurses : Calc Quantity := focusLatest "nurses" 0
def performerNurses : Calc Quantity := performerMean "nurses" 0
def focusPreventable : Calc Quantity := focusLatest "preventable-mortality" 0
def performerPreventable : Calc Quantity := performerMean "preventable-mortality" 0
def focusStay : Calc Quantity := focusLatest "hospital-stay" 1 " days"
def performerStay : Calc Quantity := performerMean "hospital-stay" 1 " days"

/-! ## Two lenses: purchasing power and wages -/

def costMortalityWages : Calc Figure :=
  costOutcome (tr "Spending in wages and treatable mortality"
    "Ausgaben in Löhnen und behandelbare Sterblichkeit") treatableId true .wages

/-- Each country's spending in both lenses, with its rank in each (1 spends most), for the
countries both cover. -/
def lensRanks : Calc (Array (String × Float × Nat × Float × Nat)) := do
  let pps ← points treatableId
  let wages ← toWages pps
  let pps := pps.filter fun p => wages.any (·.country == p.country)
  let a := pps.map fun p => (p.country, p.spending)
  let b := wages.map fun p => (p.country, p.spending)
  Calc.step (tr "Ranked the countries by spending in each lens, from the highest; a country moves \
    up when it spends more in wages than in purchasing power, against the others."
    "Die Länder in jeder Sichtweise nach den Ausgaben geordnet, von den höchsten an; ein Land \
      steigt auf, wenn es im Vergleich zu den anderen in Löhnen mehr ausgibt als in Kaufkraft.")
    (some (formulaIn (← Calc.locale) "move = rank in PPS − rank in wages"
      "Bewegung = Rang in KKS − Rang in Löhnen"))
  return wages.filterMap fun p => do
    let (_, x) ← a.find? (·.1 == p.country)
    return (p.country, x, ← rank? a p.country, p.spending, ← rank? b p.country)

/-- Both lenses side by side, by spending in wages. -/
def lensTable : Calc Figure := do
  let rows ← lensRanks
  let rows := rows.qsort (·.2.2.2.1 > ·.2.2.2.1)
  let l ← Calc.locale
  let move (r₁ r₂ : Nat) : String :=
    if r₁ == r₂ then "–" else if r₁ > r₂ then (tr s!"up {r₁ - r₂}" s!"{r₁ - r₂} nach oben").get l
    else (tr s!"down {r₂ - r₁}" s!"{r₂ - r₁} nach unten").get l
  return {
    title := (tr "Two ways of counting spending" "Zwei Arten, die Ausgaben zu zählen").get l,
    kind := .table,
    columns := if l == .en then #["", "PPS per person", "Rank", "% of the average wage", "Rank", "Moves"]
      else #["", "KKS je Einwohner", "Rang", "% des Durchschnittslohns", "Rang", "Bewegung"],
    cells := rows.map fun (c, x, r₁, w, r₂) =>
      #[{ text := nameIn l c }, { text := formatNumberIn l x 0, value := some x },
        { text := toString r₁, value := some r₁.toFloat },
        { text := formatNumberIn l w 1, value := some w },
        { text := toString r₂, value := some r₂.toFloat },
        { text := move r₁ r₂, value := some (r₁.toFloat - r₂.toFloat) }] }

/-- Germany's rank in a lens, as "2nd of 24". -/
def focusRank (wages : Bool) : Calc Quantity := do
  let rows ← lensRanks
  let (_, _, r₁, _, r₂) ← Calc.need focus (rows.find? (·.1 == focus))
  let r := if wages then r₂ else r₁
  return { value := r.toFloat, text := rankText (← Calc.locale) r rows.size }

def focusRankPps : Calc Quantity := focusRank false
def focusRankWages : Calc Quantity := focusRank true

/-- The countries that move furthest, up (`up`) or down, between the lenses: the `n` that move
most, and every country that moves as far as the last of them, so that a tie never decides who is
named. Equal moves are listed by name. -/
def moversOf (up : Bool) (n : Nat := 3) : Calc (Array (String × Nat)) := do
  let rows ← lensRanks
  let moves := rows.filterMap fun (c, _, r₁, _, r₂) =>
    if up then (if r₁ > r₂ then some (c, r₁ - r₂) else none)
    else if r₂ > r₁ then some (c, r₂ - r₁) else none
  let sorted := moves.qsort fun a b => a.2 > b.2 || (a.2 == b.2 && nameOf a.1 < nameOf b.1)
  let some (_, last) := sorted[n - 1]? <|> sorted.back? | return #[]
  Calc.step (tr s!"Took the {n} countries that move furthest {if up then "up" else "down"}, and \
    every country tied with the last of them."
    s!"Die {n} Länder ausgewählt, die am weitesten {if up then "aufsteigen" else "absteigen"}, und \
      jedes Land, das gleichauf mit dem letzten von ihnen liegt.")
  return sorted.filter (·.2 ≥ last)

def movers (up : Bool) (n : Nat := 3) : Calc Quantity := do
  let l ← Calc.locale
  let top ← moversOf up n
  let names := top.map fun (c, m) =>
    if l == .en then s!"{nameOf c} ({m} places)"
    else s!"{proseName l c} ({m} {if m == 1 then "Platz" else "Plätze"})"
  return { value := top.size.toFloat, text := andListIn l names }

def moversUp : Calc Quantity := movers true
def moversDown : Calc Quantity := movers false

/-- Luxembourg's average wage counts commuters from across the border, so its place in wages says
less than others'. The sentence follows whether it is among the countries that move furthest down. -/
def commuterNote : Calc Quantity := do
  let down ← moversOf false
  let rows ← lensRanks
  let some (_, _, r₁, _, r₂) := rows.find? (·.1 == "LU")
    | return { value := 0, text := "" }
  if (← Calc.locale) == .de then
    let text := if down.any (·.1 == "LU") then
        "Luxemburgs Durchschnittslohn wird auch an die vielen gezahlt, die über die Grenze \
        einpendeln, und die Gesundheitsausgaben seiner Einwohner werden an ihm gemessen."
      else
        let move := if r₁ == r₂ then "behält seinen Platz" else if r₁ > r₂ then
          s!"steigt um {r₁ - r₂} {if r₁ - r₂ == 1 then "Platz" else "Plätze"} auf"
          else s!"steigt um {r₂ - r₁} {if r₂ - r₁ == 1 then "Platz" else "Plätze"} ab"
        s!"Luxemburg {move}, obwohl sein Durchschnittslohn auch an die vielen gezahlt wird, die \
          über die Grenze einpendeln, und die Gesundheitsausgaben seiner Einwohner an ihm \
          gemessen werden."
    return { value := if r₂ > r₁ then (r₂ - r₁).toFloat else 0, text }
  let text := if down.any (·.1 == "LU") then
      "Luxembourg's average wage is also paid to the many who commute from across the border, \
      and its residents' health spending is set against it."
    else
      let move := if r₁ == r₂ then "keeps its place" else if r₁ > r₂ then s!"moves up {r₁ - r₂}"
        else s!"moves down {r₂ - r₁}"
      s!"Luxembourg {move}, though its average wage is also paid to the many who commute from \
        across the border and its residents' health spending is set against it."
  return { value := if r₂ > r₁ then (r₂ - r₁).toFloat else 0, text }

def focusWageShare : Calc Quantity := do
  let pts ← wagePoints treatableId
  let p ← Calc.need focus (pts.find? (·.country == focus))
  return { value := p.spending, decimals := 1, unit := "%" }

def medianWageShare : Calc Quantity := do
  let pts ← wagePoints treatableId
  Calc.uses Models.median medianStep
  return { value := ← Calc.need "median" (median? (pts.map (·.spending))), decimals := 1,
           unit := "%" }

/-- Germany's distance from the line, with spending counted in wages. -/
def focusResidualWages : Calc Quantity := do
  let pts ← wagePoints treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took the treatable mortality of Germany less the value of \
    the line at its spending in wages."
    "Die behandelbare Sterblichkeit Deutschlands abzüglich des Werts der Geraden bei seinen \
      Ausgaben in Löhnen berechnet.")
    (some (formulaIn l "residual = mortality − (a + b · ln(spending))"
      "Residuum = Sterblichkeit − (a + b · ln(Ausgaben))"))
  return lineSide (residual f p) l

def rSquaredWages : Calc Quantity := do
  let pts ← wagePoints treatableId
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression (tr "Took R² of the line, with spending counted in wages."
    "R² der Geraden berechnet, mit den Ausgaben in Löhnen gezählt.")
  return { value := f.r2 * 100, decimals := 0, unit := "%" }

/-- The high performers with spending counted in wages. -/
def performerNamesWages : Calc Quantity := do
  let l ← Calc.locale
  let pts ← wagePoints treatableId
  Calc.uses Models.highPerformers (tr "Kept the countries that spend less of the average wage than \
    the median and have lower treatable mortality than the median."
    "Die Länder behalten, die einen kleineren Teil des Durchschnittslohns ausgeben als der Median \
      und eine niedrigere behandelbare Sterblichkeit haben als der Median.")
    (some (formulaIn l "spending < median ∧ mortality < median"
      "Ausgaben < Median ∧ Sterblichkeit < Median"))
  let ps := (highPerformers pts true).qsort (·.outcome < ·.outcome)
  return { value := ps.size.toFloat, text := andListIn l (ps.map (proseName l ·.country)) }

/-- How the high performers change between the lenses: who stays, who joins and who drops out. -/
def performersChange : Calc Quantity := do
  let pps := (← performers).map (·.country)
  let wages := ((highPerformers (← wagePoints treatableId) true).qsort
    (·.outcome < ·.outcome)).map (·.country)
  Calc.step (tr "Compared the high performers in purchasing power with those in wages."
    "Die leistungsstarken Länder nach Kaufkraft mit denen nach Löhnen verglichen.")
  let stay := pps.filter wages.contains
  let join := wages.filter (!pps.contains ·)
  let leave := pps.filter (!wages.contains ·)
  if (← Calc.locale) == .de then
    let names (cs : Array String) := andListIn .de (cs.map (proseName .de))
    let verb (cs : Array String) (one many : String) := if cs.size == 1 then one else many
    let parts := #[if stay.isEmpty then none
        else some s!"{names stay} {verb stay "bleibt" "bleiben"}",
      if join.isEmpty then none
        else some s!"{names join} {verb join "kommt" "kommen"} hinzu, weil {verb join "seine" "ihre"} \
          hohen Löhne {verb join "seine" "ihre"} Ausgaben klein erscheinen lassen",
      if leave.isEmpty then none else some s!"{names leave} {verb leave "fällt" "fallen"} heraus"]
    let text := "; ".intercalate (parts.filterMap id).toList
    let text := if text.isEmpty then "Keines bleibt" else text
    return { value := join.size.toFloat, text }
  let names (cs : Array String) := andList (cs.map nameOf)
  let parts := #[if stay.isEmpty then none else some s!"{names stay} stay",
    if join.isEmpty then none else some s!"{names join} join them, because their high wages make their spending look small",
    if leave.isEmpty then none else some s!"{names leave} drop out"]
  let text := "; ".intercalate (parts.filterMap id).toList
  let text := if text.isEmpty then "None stay" else text
  return { value := join.size.toFloat, text }

/-! ## What ambulatory care costs -/

/-- The items of spending on care outside hospital by function: a name, the series summed, and a
colour. -/
def ambulatoryFunctions : Array (String × Array String × String) := #[
  ("General practice", #["health-general-outpatient-pps"], "--cat-1"),
  ("Specialists", #["health-specialised-outpatient-pps"], "--cat-2"),
  ("Dentists", #["health-dental-pps"], "--seq-2"),
  ("Other practitioners and rehabilitation",
    #["health-other-outpatient-pps", "health-outpatient-rehabilitation-pps"], "--cat-5"),
  ("Care at home", #["health-home-care-pps"], "--seq-5"),
  ("Laboratory and imaging", #["health-laboratory-pps", "health-imaging-pps"], "--cat-3"),
  ("Patient transport", #["health-transport-pps"], "--seq-3"),
  ("Prescribed medicines", #["health-prescribed-medicines-pps"], "--cat-4"),
  ("Other medicines and consumables",
    #["health-otc-medicines-pps", "health-medical-nondurables-pps"], "--seq-4"),
  ("Appliances", #["health-appliances-pps"], "--cat-6")]

/-- What care outside hospital adds up to, by function: outpatient care, care at home, ancillary
services and medical goods. The first sets the year. -/
def ambulatoryFunctionTotal : Array String := #["health-outpatient-pps", "health-home-care-pps",
  "health-ancillary-pps", "health-pharmaceuticals-pps", "health-appliances-pps"]

/-- The providers of care outside hospital. -/
def ambulatoryProviders : Array (String × Array String × String) := #[
  ("Medical practices", #["health-medical-practices-pps"], "--cat-2"),
  ("Dental practices", #["health-dental-practices-pps"], "--seq-2"),
  ("Other practitioners", #["health-other-practitioners-pps"], "--cat-5"),
  ("Ambulatory centres", #["health-ambulatory-centres-pps"], "--cat-1"),
  ("Home care services", #["health-home-care-providers-pps"], "--seq-5"),
  ("Laboratories, imaging and transport", #["health-ancillary-providers-pps"], "--cat-3"),
  ("Pharmacies", #["health-pharmacies-pps"], "--cat-4"),
  ("Other retailers of medical goods",
    #["health-appliance-retailers-pps", "health-other-retailers-pps"], "--cat-6")]

/-- What the providers of care outside hospital receive: ambulatory providers, providers of
ancillary services and retailers of medical goods. The first sets the year. -/
def ambulatoryProviderTotal : Array String :=
  #["health-ambulatory-pps", "health-ancillary-providers-pps", "health-retail-pps"]

/-- A country's spending outside hospital split into the items, in the latest year of the first
series of the total: the year, the total, each item (`none` where the country does not report
it, or not all of its parts) and the rest. The parts of the total the country does not report in
that year are returned too: the total leaves them out. -/
def ambulatorySplit (c : String) (items : Array (String × Array String × String))
    (totalIds : Array String) :
    Calc (Option (Nat × Float × Array (Option Float) × Float × Array String)) := do
  let some id₀ := totalIds[0]? | return none
  let some first ← Calc.series? c id₀ | return none
  let some last := first.observations.back? | return none
  let y := last.period.year
  let value (id : String) : Calc (Option Float) := do
    return (← Calc.series? c id).bind (·.annualValue? y)
  let totalParts ← totalIds.mapM fun id => do return (id, ← value id)
  let total := totalParts.foldl (· + ·.2.getD 0) 0
  let missing := totalParts.filterMap fun (id, v) => if v.isNone then some id else none
  let parts ← items.mapM fun (_, ids, _) => ids.mapM value
  let (vals, rest) := breakdown total parts
  return some (y, total, vals, rest, missing)

/-- The name of an indicator, in lower case. -/
def indicatorName (id : String) : String :=
  ((Catalog.indicator? id).map (·.name.toLower)).getD id

/-- "function" or "provider" in German, as the computations name the two splits. -/
def splitDe (what : String) : String :=
  if what == "function" then "Funktionen" else "Leistungserbringern"

/-- Every country's split. -/
def ambulatorySplits (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc (Array (String × Nat × Float × Array (Option Float) × Float)) := do
  let l ← Calc.locale
  let rows ← countries.filterMapM fun c => do
    return (← ambulatorySplit c items totalIds).map fun s => (c, s)
  Calc.step (tr s!"Added up each country's spending per person on care outside hospital by {what}, \
    in the latest year, and split it into the items; what the items leave is spending the \
    country does not split this way."
    s!"Die Ausgaben je Einwohner jedes Landes für die Versorgung außerhalb des Krankenhauses nach \
      {splitDe what} addiert, im letzten Jahr, und auf die Posten aufgeteilt; was die Posten übrig \
      lassen, sind Ausgaben, die das Land nicht so aufteilt.")
    (some (formulaIn l "not split = total − Σ items" "nicht aufgeteilt = Summe − Σ Posten"))
  Calc.note (tr "Countries do not all split their spending as finely: an item a country does not \
    report, or reports only in part, is counted in what is not split, and left out of the median \
    of that item."
    "Nicht alle Länder teilen ihre Ausgaben so fein auf: Ein Posten, den ein Land nicht oder nur \
      teilweise meldet, wird im nicht aufgeteilten Rest gezählt und beim Median dieses Postens \
      weggelassen.")
  for (c, y, _, _, _, missing) in rows do
    unless missing.isEmpty do
      Calc.note (tr s!"{nameOf c} reports no {andList (missing.map indicatorName)} for {y}: its \
        total leaves {if missing.size == 1 then "it" else "them"} out."
        s!"{(proseName l c).capitalize} meldet für {y} keine Angaben {withPrep "zu" (andListIn .de (missing.map (deName · |>.dat)))}: \
          {if missing.size == 1 then "Dieser Teil fehlt" else "Diese Teile fehlen"} in der Summe des Landes.")
  return rows.map fun (c, y, total, vals, rest, _) => (c, y, total, vals, rest)

/-- The countries with a share not split, each with the items it does not report in full and its
year, as a sentence for a caption. -/
def unsplitNote (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc Quantity := do
  let rows ← ambulatorySplits items totalIds what
  let rows := rows.filterMap fun (c, y, _, vals, _) =>
    let gaps := (items.zip vals).filterMap fun ((n, _, _), v) =>
      if v.isNone then some n.toLower else none
    if gaps.isEmpty then none else some (c, y, gaps)
  let rows := rows.qsort fun a b => nameOf a.1 < nameOf b.1
  let l ← Calc.locale
  Calc.step (tr "Listed the countries that do not report every item in full."
    "Die Länder aufgeführt, die nicht jeden Posten vollständig melden.")
  if l == .de then
    let parts := (rows.map fun (c, y, gaps) =>
      let gapsDe := gaps.map fun g => ((items.find? (·.1.toLower == g)).map (partProse .de ·.1)).getD g
      if gaps.size == items.size then s!"{proseName l c} meldet keinen der Posten ({y})"
      else s!"{proseName l c} ({y}): {andListIn l gapsDe}")
    let text := if parts.isEmpty then "Jedes Land meldet jeden Posten."
      else s!"Nicht vollständig gemeldet und daher als nicht aufgeteilt gezeigt: \
        {"; ".intercalate parts.toList}."
    return { value := rows.size.toFloat, text }
  let parts := rows.map fun (c, y, gaps) =>
    if gaps.size == items.size then s!"{nameOf c} reports none of the items ({y})"
    else s!"{nameOf c} ({y}): {andList gaps}"
  let text := if parts.isEmpty then "Every country reports every item."
    else s!"Not reported in full, and so shown as not split: {"; ".intercalate parts.toList}."
  return { value := rows.size.toFloat, text }

def unsplitFunctions : Calc Quantity :=
  unsplitNote ambulatoryFunctions ambulatoryFunctionTotal "function"

def unsplitProviders : Calc Quantity :=
  unsplitNote ambulatoryProviders ambulatoryProviderTotal "provider"

/-- Spending outside hospital by item, stacked, for every country. -/
def ambulatoryStacked (title : LText) (items : Array (String × Array String × String))
    (totalIds : Array String) (what : String) : Calc Figure := do
  let l ← Calc.locale
  let rows ← ambulatorySplits items totalIds what
  let rows := rows.qsort (·.2.2.1 > ·.2.2.1)
  return {
    title := title.get l, kind := .bars, decimals := 0, xUnit := ppsUnit l,
    segments := (items.map fun (n, _, col) => ({ name := partLabel l n, color := col } : Segment)).push
      { name := partLabel l "Not split", color := "--marker" },
    rows := rows.map fun (c, y, total, vals, rest) =>
      { id := c, label := nameIn l c, values := (vals.map (·.getD 0)).push rest,
        emphasis := c == focus, note := some s!"{formatNumberIn l total 0} ({y})" } }

def ambulatoryByFunction : Calc Figure :=
  ambulatoryStacked (tr "What care outside hospital pays for"
    "Wofür außerhalb des Krankenhauses ausgegeben wird") ambulatoryFunctions
    ambulatoryFunctionTotal "function"

def ambulatoryByProvider : Calc Figure :=
  ambulatoryStacked (tr "Who outside hospital receives the money"
    "Wer außerhalb des Krankenhauses das Geld erhält") ambulatoryProviders
    ambulatoryProviderTotal "provider"

/-- One item compared across the countries that report it. -/
structure ItemRow where
  name : String
  focus : Option Float
  median : Float
  /-- Germany's rank among the countries that report the item, 1 the highest. -/
  rank : Option Nat
  count : Nat
  top : String
  topValue : Float
  deriving Inhabited

/-- Germany against the median on each item, and on the whole. -/
def itemRows (items : Array (String × Array String × String)) (totalIds : Array String)
    (what : String) : Calc (Array ItemRow) := do
  let rows ← ambulatorySplits items totalIds what
  Calc.uses Models.median (tr "Took the median of each item over the countries that report it."
    "Den Median jedes Postens über die Länder gebildet, die ihn melden.")
  let row (name : String) (vals : Array (String × Float)) : Option ItemRow := do
    let m ← median? (vals.map (·.2))
    let top ← vals.foldl (fun (a : Option (String × Float)) v =>
      if a.all (·.2 < v.2) then some v else a) none
    return { name, focus := (vals.find? (·.1 == focus)).map (·.2), median := m,
             rank := rank? vals focus, count := vals.size, top := top.1, topValue := top.2 }
  let perItem := items.zipIdx.filterMap fun ((n, _, _), i) =>
    row n (rows.filterMap fun (c, _, _, vals, _) => (vals[i]?.join).map (c, ·))
  let all := row "All care outside hospital" (rows.map fun (c, _, t, _, _) => (c, t))
  return perItem ++ all.toArray

/-- "k of n" in a table cell in the language, "–" for a missing rank. -/
def ofText (l : Locale) (k : String) (n : Nat) : String :=
  (tr s!"{k} of {n}" s!"{k} von {n}").get l

/-- The columns of Germany against the median and its rank, in the language. -/
def rankColumn (l : Locale) : String := (tr "Germany's rank" "Rang Deutschlands").get l

/-- Germany, the median and the highest on each item. -/
def itemTable (title : LText) (items : Array (String × Array String × String))
    (totalIds : Array String) (what : String) : Calc Figure := do
  let l ← Calc.locale
  let rows ← itemRows items totalIds what
  let num (v : Float) : Cell := { text := formatNumberIn l v 0, value := some v }
  return {
    title := title.get l, kind := .table,
    columns := #["", nameIn l focus, "Median", rankColumn l, (tr "Highest" "Höchster Wert").get l],
    cells := rows.map fun r =>
      #[{ text := partLabel l r.name }, (r.focus.map num).getD { text := "–" }, num r.median,
        { text := (r.rank.map fun k => ofText l (toString k) r.count).getD (ofText l "–" r.count),
          value := r.rank.map (·.toFloat) },
        { text := s!"{nameIn l r.top}, {formatNumberIn l r.topValue 0}", value := some r.topValue }] }

def ambulatoryTable : Calc Figure :=
  itemTable (tr "Care outside hospital, item by item"
    "Versorgung außerhalb des Krankenhauses, Posten für Posten") ambulatoryFunctions
    ambulatoryFunctionTotal "function"

def ambulatoryProviderTable : Calc Figure :=
  itemTable (tr "Providers outside hospital, one by one"
    "Leistungserbringer außerhalb des Krankenhauses, einer nach dem anderen") ambulatoryProviders
    ambulatoryProviderTotal "provider"

/-- Where Germany spends more than the median, item by item. -/
def outsideHospitalGap : Calc Figure := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let rows := rows.filterMap fun r => r.focus.map fun v => (r, v - r.median)
  let rows := (rows.filter (·.1.name != "All care outside hospital")).qsort (·.2 > ·.2)
  let l ← Calc.locale
  Calc.step (tr "Took Germany's spending on each item less the median."
    "Die Ausgaben Deutschlands für jeden Posten abzüglich des Medians berechnet.")
    (some (formulaIn l "gap = Germany − median" "Abstand = Deutschland − Median"))
  return {
    title := (tr "Where Germany spends more than the median outside hospital"
      "Wo Deutschland außerhalb des Krankenhauses mehr ausgibt als der Median").get l, kind := .bars,
    decimals := 0, xUnit := (tr "PPS per person, Germany less the median"
      "KKS je Einwohner, Deutschland abzüglich des Medians").get l,
    rows := rows.map fun (r, gap) =>
      { id := r.name, label := partLabel l r.name, values := #[gap],
        note := some s!"{formatNumberIn l gap 0} ({formatNumberIn l (r.focus.getD 0) 0} {against l} \
          {formatNumberIn l r.median 0})",
        color := some (if gap > 0 then "--bad" else "--good") } }

/-- The items on which Germany spends more than the median, the largest gap first, as prose:
"prescribed medicines, then appliances, dentists and transport". -/
def gapItems : Calc Quantity := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let l ← Calc.locale
  let gaps := (rows.filter (·.name != "All care outside hospital")).filterMap fun r =>
    r.focus.bind fun v => if v > r.median then some (partProse l r.name, v - r.median) else none
  let gaps := gaps.qsort (·.2 > ·.2)
  Calc.step (tr "Took the items on which Germany spends more than the median, the largest first."
    "Die Posten ausgewählt, für die Deutschland mehr ausgibt als der Median, den größten zuerst.")
    (some (formulaIn l "gap = Germany − median > 0" "Abstand = Deutschland − Median > 0"))
  if l == .de then
    let text := match gaps.toList with
      | [] => "keinen der Posten"
      | [(a, _)] => a
      | (a, _) :: rest => s!"{a}, dann für {andListIn l (rest.toArray.map (·.1))}"
    return { value := gaps.size.toFloat, text }
  let text := match gaps.toList with
    | [] => "none of the items"
    | [(a, _)] => a
    | (a, _) :: rest => s!"{a}, then to {andList (rest.toArray.map (·.1))}"
  return { value := gaps.size.toFloat, text }

/-- One item's row. -/
def itemRow (name : String) (provider : Bool := false) : Calc ItemRow := do
  let rows ← if provider then itemRows ambulatoryProviders ambulatoryProviderTotal "provider"
    else itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  Calc.need name (rows.find? (·.name == name))

/-- Germany's spending on an item, or the median. -/
def itemValue (name : String) (germany : Bool) (provider : Bool := false) : Calc Quantity := do
  let r ← itemRow name provider
  let v ← if germany then Calc.need s!"{name} in {focus}" r.focus else pure r.median
  return { value := v, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

/-- Germany's rank on an item, as "2nd of 22". -/
def itemRank (name : String) (provider : Bool := false) : Calc Quantity := do
  let r ← itemRow name provider
  let k ← Calc.need s!"{name} in {focus}" r.rank
  return { value := k.toFloat, text := rankText (← Calc.locale) k r.count }

def focusOutsideHospital : Calc Quantity := itemValue "All care outside hospital" true
def focusProviderTotal : Calc Quantity :=
  itemValue "All care outside hospital" true (provider := true)
def medianProviderTotal : Calc Quantity :=
  itemValue "All care outside hospital" false (provider := true)
def rankProviderTotal : Calc Quantity := itemRank "All care outside hospital" (provider := true)
def medianOutsideHospital : Calc Quantity := itemValue "All care outside hospital" false
def rankOutsideHospital : Calc Quantity := itemRank "All care outside hospital"

/-- The share of Germany's health spending that goes to care outside hospital. -/
def outsideHospitalShare : Calc Quantity := do
  let r ← itemRow "All care outside hospital"
  let v ← Calc.need focus r.focus
  let (_, total) ← Calc.need "health spending" (← latest focus spendingId)
  Calc.step (tr "Divided Germany's spending on care outside hospital by its health spending."
    "Die Ausgaben Deutschlands für die Versorgung außerhalb des Krankenhauses durch seine \
      Gesundheitsausgaben geteilt.")
    (some (formulaIn (← Calc.locale) "share = outside hospital ÷ all health spending × 100"
      "Anteil = außerhalb des Krankenhauses ÷ alle Gesundheitsausgaben × 100"))
  return { value := v / total * 100, decimals := 0, unit := "%" }

/-- Germany's largest items, as names with their amounts. -/
def largestItems (n : Nat := 3) : Calc Quantity := do
  let rows ← itemRows ambulatoryFunctions ambulatoryFunctionTotal "function"
  let rows := (rows.filter (·.name != "All care outside hospital")).filterMap fun r =>
    r.focus.map (r.name, ·)
  let top := (rows.qsort (·.2 > ·.2)).extract 0 n
  let l ← Calc.locale
  Calc.step (tr s!"Took Germany's {n} largest items." s!"Die {n} größten Posten Deutschlands ausgewählt.")
  let names := top.map fun (name, v) =>
    if l == .en then s!"{name.toLower} ({formatNumber v 0} PPS)"
    else s!"{partProse l name} ({formatNumberIn l v 0} KKS)"
  return { value := top.size.toFloat, text := andListIn l names }

def gpFocus : Calc Quantity := itemValue "General practice" true
def gpMedian : Calc Quantity := itemValue "General practice" false
def specialistsFocus : Calc Quantity := itemValue "Specialists" true
def specialistsMedian : Calc Quantity := itemValue "Specialists" false
def dentistsFocus : Calc Quantity := itemValue "Dentists" true
def dentistsMedian : Calc Quantity := itemValue "Dentists" false
def dentistsRank : Calc Quantity := itemRank "Dentists"
def prescribedFocus : Calc Quantity := itemValue "Prescribed medicines" true
def prescribedMedian : Calc Quantity := itemValue "Prescribed medicines" false
def prescribedRank : Calc Quantity := itemRank "Prescribed medicines"
def labFocus : Calc Quantity := itemValue "Laboratory and imaging" true
def labMedian : Calc Quantity := itemValue "Laboratory and imaging" false
def transportFocus : Calc Quantity := itemValue "Patient transport" true
def transportMedian : Calc Quantity := itemValue "Patient transport" false
def appliancesFocus : Calc Quantity := itemValue "Appliances" true
def appliancesMedian : Calc Quantity := itemValue "Appliances" false
def homeCareFocus : Calc Quantity := itemValue "Care at home" true
def homeCareMedian : Calc Quantity := itemValue "Care at home" false
def practicesFocus : Calc Quantity := itemValue "Medical practices" true (provider := true)
def practicesMedian : Calc Quantity := itemValue "Medical practices" false (provider := true)
def pharmaciesFocus : Calc Quantity := itemValue "Pharmacies" true (provider := true)
def pharmaciesMedian : Calc Quantity := itemValue "Pharmacies" false (provider := true)
def otherFocus : Calc Quantity := itemValue "Other practitioners and rehabilitation" true
def otherMedian : Calc Quantity := itemValue "Other practitioners and rehabilitation" false
def centresFocus : Calc Quantity := itemValue "Ambulatory centres" true (provider := true)
def centresMedian : Calc Quantity := itemValue "Ambulatory centres" false (provider := true)
def homeServicesFocus : Calc Quantity := itemValue "Home care services" true (provider := true)
def homeServicesMedian : Calc Quantity := itemValue "Home care services" false (provider := true)

/-! ## More measures of performance -/

/-- Whether lower values of an indicator are better. -/
def lowerIsBetter (id : String) : Bool :=
  ((Catalog.indicator? id).map (·.polarity == .lowerIsBetter)).getD false

/-- Whether an indicator points one way. On a neutral one neither more nor less is better: it is
shown as context, without a rank from the best, a distance from the line or a place in the tallies. -/
def directed (id : String) : Bool :=
  ((Catalog.indicator? id).map (·.polarity != .neutral)).getD false

/-- Each country's latest value of a series, leaving out, with a note, values more than three
years older than the newest. -/
def latestAll (id : String) : Calc (Array (String × Nat × Float)) := do
  let l ← Calc.locale
  let vals ← countries.filterMapM fun c => do
    return (← latest c id).map fun (y, v) => (c, y, v)
  Calc.step (tr s!"Took each country's latest {indicatorName id}."
    s!"Für jedes Land den letzten Wert {(deName id).gen} herangezogen.")
  let newest := vals.foldl (fun a (_, y, _) => max a y) 0
  let stale := vals.filter (·.2.1 + 3 < newest)
  unless stale.isEmpty do
    Calc.note (tr s!"Left out of the {indicatorName id}, as more than three years older than the \
      newest figure: {andList (stale.map fun (c, y, _) => s!"{nameOf c} ({y})")}."
      s!"{withPrep "Bei" (deName id).dat} weggelassen, weil mehr als drei Jahre älter als die neueste Angabe: \
        {andListIn l (stale.map fun (c, y, _) => s!"{proseName l c} ({y})")}.")
  return vals.filter (·.2.1 + 3 ≥ newest)

/-- Germany's place in hospital beds per 100,000 people, from the most, as a clause. -/
def bedsRank : Calc Quantity := do
  let vals ← latestAll "hospital-beds"
  let l ← Calc.locale
  Calc.step (tr "Ranked the countries by hospital beds per 100,000 people, from the most."
    "Die Länder nach Krankenhausbetten je 100.000 Einwohner geordnet, von den meisten an.")
    (some (formulaIn l "rank = 1 + countries with more beds" "Rang = 1 + Länder mit mehr Betten"))
  let k ← Calc.need "rank" (rank? (vals.map fun (c, _, v) => (c, v)) focus)
  return { value := k.toFloat,
           text := match l with
             | .en => if k == 1 then s!"more than any other of the {vals.size} countries compared"
               else s!"{ordinal k} of {vals.size} from the most"
             | .de => if k == 1 then s!"mehr als jedes andere der {vals.size} verglichenen Länder"
               else s!"Platz {k} von {vals.size}, von den meisten an gezählt" }

/-- Whether Germany has more beds and longer stays than each high performer, as a clause. -/
def hospitalBeyondPerformers : Calc Quantity := do
  let perf ← performers
  let de (id : String) : Calc Float := do return (← Calc.need id (← latest focus id)).2
  let beds ← de "hospital-beds"
  let stay ← de "hospital-stay"
  let more (id : String) (v : Float) : Calc Nat := do
    let vs ← perf.filterMapM fun p => do return (← latest p.country id).map (·.2)
    return (vs.filter (· < v)).size
  let b ← more "hospital-beds" beds
  let st ← more "hospital-stay" stay
  Calc.step (tr "Counted the high performers with fewer beds per 100,000 people, and with shorter \
    stays, than Germany, each in its latest year."
    "Die leistungsstarken Länder gezählt, die weniger Betten je 100.000 Einwohner und kürzere \
      Verweildauern haben als Deutschland, jeweils im letzten Jahr.")
  let n := perf.size
  if (← Calc.locale) == .de then
    let text := if b == n && st == n then
        "mehr Betten vorhält als jedes von ihnen und die Patienten länger behält"
      else s!"mehr Betten vorhält als {countWordIn .de b "eines"} der {countWordIn .de n} und die \
        Patienten länger behält als {countWordIn .de st "eines"} von ihnen"
    return { value := (min b st).toFloat, text }
  let text := if b == n && st == n then "more beds and keeps patients longer than any of them"
    else s!"more beds than {countWord b} of the {countWord n} and keeps patients longer than \
      {countWord st} of them"
  return { value := (min b st).toFloat, text }

/-- The year before Germany's survey moved into the Mikrozensus, in 2020. -/
def beforeMikrozensus : Nat := 2019

/-- The years since the move of Germany's survey into the Mikrozensus in which its own series of a
measure is marked as broken (flag `b`). Such a break means Germany's latest value was measured
differently from its values before 2020, and from the other countries' values; it does not age, so
the rule does not depend on how long ago the break was. -/
def recentBreaks (id : String) : Calc (Array Nat) := do
  let some s ← Calc.series? focus id | return #[]
  let breaks := s.observations.filter fun o =>
    o.period.year > beforeMikrozensus && (o.flag.map (·.contains 'b')).getD false
  return breaks.map (·.period.year)

/-- A short name of a measure, for prose. -/
def metricLabel (id : String) : String := match id with
  | "unmet-medical-needs" => "unmet need for care"
  | "unmet-medical-cost" => "unmet need for its cost"
  | "unmet-medical-waiting" => "unmet need for the wait"
  | "good-health" => "health as people rate it"
  | "activity-limitation" => "limitation in everyday activities"
  | "life-expectancy" => "life expectancy"
  | id => indicatorName id

/-- Germany on one measure: its latest value and year, the median, its rank from the best (none
for a neutral measure) and the count of countries, how far it lies from the line of the measure
against spending, in PPS and in wages, signed so that positive is better than spending predicts,
the years of breaks in Germany's own series since the move into the Mikrozensus, and, where there
are such breaks, the check with its value of 2019: that value, its rank, the count of countries and
whether it is better than the median. -/
structure MetricRow where
  id : String
  value : Float
  year : Nat
  median : Float
  rank : Option Nat
  count : Nat
  residualPps : Option Float
  residualWages : Option Float
  breaks : Array Nat
  preBreak : Option (Float × Nat × Nat × Bool) := none
  deriving Inhabited

/-- Germany's distance from the line, signed so that positive is better than spending predicts. -/
def betterThanLine (id : String) (lens : Lens) : Calc (Option Float) := do
  let pts ← lensPoints lens id
  let some f := fit? pts | return none
  let some p := pts.find? (·.country == focus) | return none
  let sign := if lowerIsBetter id then -1.0 else 1.0
  Calc.uses Models.healthRegression (tr s!"Took Germany's {indicatorName id} less the value of the \
    line at its spending, {if lens == .pps then "in PPS" else "in wages"}, with the sign turned so \
    that a positive distance is better than spending predicts."
    s!"Den Wert Deutschlands {withPrep "bei" (deName id).dat} abzüglich des Werts der Geraden bei seinen \
      Ausgaben {if lens == .pps then "in KKS" else "in Löhnen"} berechnet, mit umgekehrtem \
      Vorzeichen, wo nötig, sodass ein positiver Abstand besser ist, als die Ausgaben erwarten lassen.")
    (some (formulaIn (← Calc.locale) "distance = ± (outcome − (a + b · ln(spending)))"
      "Abstand = ± (Ergebnis − (a + b · ln(Ausgaben)))"))
  return some (sign * residual f p)

/-- The rank of Germany when the values are sorted from the best: 1 is the best. -/
def rankFromBest (id : String) (vals : Array (String × Nat × Float)) : Option Nat :=
  let sign := if lowerIsBetter id then -1.0 else 1.0
  rank? (vals.map fun (c, _, v) => (c, sign * v)) focus

/-- The value of a series in one year, if reported. -/
def valueIn (c id : String) (year : Nat) : Calc (Option Float) := do
  return (← Calc.series? c id).bind (·.annualValue? year)

/-- Germany's rank on a measure from the best and whether it is better than the median, had its
value of 2019, before the survey moved into the Mikrozensus, stood in for its latest one, the other
countries keeping theirs: a check of how much the breaks move it. -/
def preBreak (id : String) : Calc (Option (Float × Nat × Nat × Bool)) := do
  let vals ← latestAll id
  let some v ← valueIn focus id beforeMikrozensus | return none
  let vals := vals.map fun (c, y, x) => if c == focus then (c, beforeMikrozensus, v) else (c, y, x)
  let some m := median? (vals.map (·.2.2)) | return none
  let some rank := rankFromBest id vals | return none
  Calc.step (tr s!"Put Germany's {indicatorName id} of {beforeMikrozensus}, before the survey moved \
    into the Mikrozensus, in place of its latest value, kept the other countries' latest values, \
    and ranked again from the best."
    s!"Den Wert Deutschlands {withPrep "bei" (deName id).dat} von {beforeMikrozensus}, vor dem Übergang der \
      Erhebung in den Mikrozensus, an die Stelle seines letzten Werts gesetzt, die letzten Werte \
      der anderen Länder behalten und erneut vom besten an geordnet.")
    (some (formulaIn (← Calc.locale) "rank = 1 + countries better than Germany's value of 2019"
      "Rang = 1 + Länder, die besser sind als der Wert Deutschlands von 2019"))
  let better := if lowerIsBetter id then v < m else v > m
  return some (v, rank, vals.size, better)

def metricRow (id : String) : Calc MetricRow := do
  let vals ← latestAll id
  let (_, year, value) ← Calc.need s!"{id} for {focus}" (vals.find? (·.1 == focus))
  let l ← Calc.locale
  let dn := deName id
  Calc.uses Models.median (tr s!"Took the median of the {indicatorName id} over the countries."
    s!"Den Median {dn.gen} über die Länder gebildet.")
  let median ← Calc.need "median" (median? (vals.map (·.2.2)))
  let breaks ← recentBreaks id
  if !directed id then
    Calc.note (tr s!"{(metricLabel id).capitalize} is shown for context: a lower or a higher value is \
      not better in itself, so it is not ranked from the best and not set against the line."
      s!"{dn.nom.capitalize} {if dn.plural then "werden" else "wird"} nur zur Einordnung gezeigt: \
        Ein niedrigerer oder höherer Wert ist an sich nicht besser, daher {if dn.plural then "werden sie" else "wird das Maß"} \
        weder vom besten an geordnet noch der Geraden gegenübergestellt.")
    return { id, value, year, median, rank := none, count := vals.size, residualPps := none,
             residualWages := none, breaks }
  Calc.step (tr s!"Ranked the countries from the best {indicatorName id}."
    s!"Die Länder nach {dn.dat} geordnet, vom besten Wert an.")
    (some (formulaIn l "rank = 1 + countries better than Germany" "Rang = 1 + Länder, die besser sind als Deutschland"))
  let rank ← Calc.need "rank" (rankFromBest id vals)
  let pre ← if breaks.isEmpty then pure none else preBreak id
  unless breaks.isEmpty do
    let better := if lowerIsBetter id then value < median else value > median
    let agrees := pre.any (·.2.2.2 == better)
    let ys := andListIn l (breaks.map toString)
    Calc.step (tr s!"Germany's series of {metricLabel id} breaks in {andList (breaks.map toString)}, \
      after the move into the Mikrozensus: the measure counts only if Germany's value of \
      {beforeMikrozensus} lies on the same side of the median as its latest value."
      s!"Die deutsche Reihe {dn.gen} bricht {ys}, nach dem Übergang in den Mikrozensus: Das Maß \
        zählt nur, wenn der Wert Deutschlands von {beforeMikrozensus} auf derselben Seite des \
        Medians liegt wie sein letzter Wert.")
      (some (formulaIn l "comparable = (latest better than the median) = (value of 2019 better than the median)"
        "vergleichbar = (letzter Wert besser als der Median) = (Wert von 2019 besser als der Median)"))
    Calc.note (if agrees then tr s!"Germany's series of {metricLabel id} has a break in \
        {andList (breaks.map toString)}; its value of {beforeMikrozensus}, before the move into the \
        Mikrozensus, lies on the same side of the median as its latest value, so the measure is \
        compared."
        s!"Die deutsche Reihe {dn.gen} hat einen Bruch {ys}; ihr Wert von {beforeMikrozensus}, vor \
          dem Übergang in den Mikrozensus, liegt auf derselben Seite des Medians wie ihr letzter \
          Wert, daher wird das Maß verglichen."
      else tr s!"Germany's series of {metricLabel id} has a break in \
        {andList (breaks.map toString)}, and its value of {beforeMikrozensus}, before the move into \
        the Mikrozensus, lies on the other side of the median from its latest value: the measure is \
        not compared for Germany."
        s!"Die deutsche Reihe {dn.gen} hat einen Bruch {ys}, und ihr Wert von {beforeMikrozensus}, \
          vor dem Übergang in den Mikrozensus, liegt nicht auf derselben Seite des Medians wie ihr \
          letzter Wert: Das Maß wird für Deutschland nicht verglichen.")
  return { id, value, year, median, rank := some rank, count := vals.size,
           residualPps := ← betterThanLine id .pps, residualWages := ← betterThanLine id .wages,
           breaks, preBreak := pre }

/-- Whether Germany does better than the median on a measure; none for a neutral one. -/
def MetricRow.better (r : MetricRow) : Option Bool :=
  if !directed r.id then none
  else some (if lowerIsBetter r.id then r.value < r.median else r.value > r.median)

/-- Whether a measure can be compared for Germany: it points one way, and either Germany's series
does not break after the move into the Mikrozensus, or its value of 2019, from before the move,
lies on the same side of the median as its latest value, so that the break cannot decide whether
Germany does better or worse. -/
def MetricRow.comparable (r : MetricRow) : Bool :=
  directed r.id && (r.breaks.isEmpty || (r.preBreak.map (some ·.2.2.2)) == some r.better)

/-- The measures of performance compared, in order. -/
def metrics : Array String := #[treatableId, "preventable-mortality", lifeId,
  "healthy-life-years", "healthy-life-years-65", "activity-limitation", "good-health",
  "unmet-medical-needs", "unmet-medical-cost", "unmet-medical-waiting", "sick-leave"]

/-- The measures of access: unmet need for care, and the parts of it for cost and for the wait.
They overlap, because the overall share contains the other two. -/
def isAccess (id : String) : Bool := id.startsWith "unmet-medical"

/-- Measures as prose, the measures of access taken together as one result and named one by one
if `listAccess`. Inside parentheses they are not named, so that no parentheses nest. -/
def metricsProse (rows : Array MetricRow) (listAccess := true) : String :=
  let access := rows.filter (isAccess ·.id)
  let others := (rows.filter (!isAccess ·.id)).map (metricLabel ·.id)
  let accessText := match access.size with
    | 0 => #[]
    | 1 => #[metricLabel access[0]!.id]
    | n => #[s!"the {countWord n} measures of access, which overlap" ++
      if listAccess then s!" ({andList (access.map (metricLabel ·.id))})" else ""]
  andList (others ++ accessText)

/-- `metricsProse` in German, the measures in the dative (`dat`, after "bei") or the nominative. -/
def metricsProseDe (rows : Array MetricRow) (dat : Bool) (listAccess := true) : String :=
  let form (id : String) := if dat then (deName id).dat else (deName id).nom
  let access := rows.filter (isAccess ·.id)
  let others := (rows.filter (!isAccess ·.id)).map (form ·.id)
  let accessText := match access.size with
    | 0 => #[]
    | 1 => #[form access[0]!.id]
    | n => #[s!"{if dat then "den" else "die"} {countWordIn .de n} \
      {if dat then "Maßen" else "Maße"} des Zugangs, die sich überschneiden" ++
      if listAccess then s!" ({andListIn .de (access.map (form ·.id))})" else ""]
  andListIn .de (others ++ accessText) ""

/-- The number of separate results among measures: the measures of access count once. -/
def resultCount (rows : Array MetricRow) : Nat :=
  (rows.filter (!isAccess ·.id)).size + (if rows.any (isAccess ·.id) then 1 else 0)

/-- The rows of the measures for which Germany has a value. -/
def metricRows : Calc (Array MetricRow) :=
  metrics.filterMapM fun id => do
    if (Catalog.indicator? id).isNone || (← latest focus id).isNone then return none
    return some (← metricRow id)

/-- Germany on every measure: its value, the median, its rank from the best, how far it lies from
what its spending predicts, and whether it can be compared. -/
def scorecard : Calc Figure := do
  let rows ← metricRows
  let l ← Calc.locale
  let line (v : Option Float) (d : Nat) : Cell := match v with
    | some v =>
      let t := formatNumberIn l v d
      { text := if v > 0 && t.any (· ∉ ['0', '.', ',']) then s!"+{t}" else t, value := some v }
    | none => { text := "–" }
  return {
    title := (tr "Germany on each measure" "Deutschland bei jedem Maß").get l, kind := .table,
    columns := if l == .en then #["", "Germany", "Median", "Germany's rank from the best",
        "Against spending in PPS", "Against spending in wages", "Comparable for Germany"]
      else #["", "Deutschland", "Median", "Rang Deutschlands vom besten an",
        "Gegenüber den Ausgaben in KKS", "Gegenüber den Ausgaben in Löhnen",
        "Für Deutschland vergleichbar"],
    cells := rows.map fun r =>
      let ind := (Catalog.localize l (Catalog.indicator? r.id).get!).1
      let remark := if l == .de then
          if !directed r.id then "Nur zur Einordnung: Ein niedriger Wert ist an sich nicht besser"
          else if r.breaks.isEmpty then "Ja"
          else
            let preText := match r.preBreak with
              | some (v, rank, n, better) =>
                s!"mit seinem Wert von {beforeMikrozensus}, {formatNumberIn l v ind.decimals}, \
                  stünde es auf Platz {rank} von {n}, {if better then "besser" else "schlechter"} \
                  als der Median"
              | none => s!"kein Wert von {beforeMikrozensus}"
            s!"{if r.comparable then "Ja" else "Nein"}: Bruch {andListIn l (r.breaks.map toString)}; \
              {preText}"
        else if !directed r.id then "Context only: a low figure is not better in itself"
        else if r.breaks.isEmpty then "Yes"
        else
          let preText := match r.preBreak with
            | some (v, rank, n, better) =>
              s!"with its value of {beforeMikrozensus}, {formatNumber v ind.decimals}, it would \
                rank {ordinal rank} of {n}, {if better then "better" else "worse"} than the median"
            | none => s!"no value of {beforeMikrozensus}"
          s!"{if r.comparable then "Yes" else "No"}: break in {andList (r.breaks.map toString)}; \
            {preText}"
      #[{ text := s!"{ind.name} ({ind.unit})" },
        { text := s!"{formatNumberIn l r.value ind.decimals} ({r.year})", value := some r.value },
        { text := formatNumberIn l r.median ind.decimals, value := some r.median },
        match r.rank with
          | some k => { text := ofText l (toString k) r.count, value := some k.toFloat }
          | none => { text := "–" },
        line r.residualPps ind.decimals, line r.residualWages ind.decimals,
        { text := remark }] }

/-- Germany's value on a measure. -/
def metricValue (id : String) (unit := "") : Calc Quantity := do
  let r ← metricRow id
  let l ← Calc.locale
  let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
  let unit := unitWord l unit
  return { value := r.value, decimals := d, unit, text := formatNumberIn l r.value d ++ unit }

/-- The median of a measure. -/
def metricMedian (id : String) (unit := "") : Calc Quantity := do
  let r ← metricRow id
  let l ← Calc.locale
  let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
  let unit := unitWord l unit
  return { value := r.median, decimals := d, unit, text := formatNumberIn l r.median d ++ unit }

/-- Germany's rank on a measure from the best, as "17th of 25". -/
def metricRank (id : String) : Calc Quantity := do
  let r ← metricRow id
  let k ← Calc.need s!"a rank of {id}" r.rank
  return { value := k.toFloat, text := rankText (← Calc.locale) k r.count }

/-- Germany's rank on a measure from the lowest value, as "17th of 25", for a neutral measure:
where it stands, not how well it does. -/
def metricRankFromLowest (id : String) : Calc Quantity := do
  let vals ← latestAll id
  let l ← Calc.locale
  Calc.step (tr s!"Ranked the countries from the lowest {indicatorName id}."
    s!"Die Länder nach {(deName id).dat} geordnet, vom niedrigsten Wert an.")
    (some (formulaIn l "rank = 1 + countries with a lower value than Germany"
      "Rang = 1 + Länder mit einem niedrigeren Wert als Deutschland"))
  let k ← Calc.need "rank" (rank? (vals.map fun (c, _, v) => (c, -v)) focus)
  return { value := k.toFloat, text := rankText l k vals.size }

/-- How Germany's own series of a measure moved over the move of the survey into the Mikrozensus:
from 2019 to its latest value, and at its largest break, the year of it and the jump from the
year before. -/
def breakText (id : String) : Calc Quantity := do
  let s ← Calc.series focus id
  let d := ((Catalog.indicator? id).map (·.decimals)).getD 1
  let unit := ((Catalog.indicator? id).map (·.unit)).getD ""
  let unit := if unit == "%" then "%" else s!" {unit}"
  let v0 ← Calc.need "value of 2019" (s.annualValue? beforeMikrozensus)
  let last ← Calc.need "latest value" s.observations.back?
  let jumps := s.observations.filterMap fun o => do
    guard (o.period.year > beforeMikrozensus && (o.flag.map (·.contains 'b')).getD false)
    let prev ← s.annualValue? (o.period.year - 1)
    return (o.period.year, prev, o.value)
  let (y, a, b) ← Calc.need "a break" (jumps.foldl (init := none) fun best j =>
    match best with
    | some (_, a, b) => if (j.2.2 - j.2.1).abs > (b - a).abs then some j else best
    | none => some j)
  let l ← Calc.locale
  Calc.step (tr s!"Took Germany's {indicatorName id} in {beforeMikrozensus}, before the survey moved \
    into the Mikrozensus, and its latest value; and of the years since that Eurostat marks as \
    breaks, the one with the largest change from the year before."
    s!"Den Wert Deutschlands {withPrep "bei" (deName id).dat} im Jahr {beforeMikrozensus}, vor dem Übergang \
      der Erhebung in den Mikrozensus, und seinen letzten Wert herangezogen; und von den Jahren seither, \
      die Eurostat als Brüche kennzeichnet, das mit der größten Veränderung gegenüber dem Vorjahr \
      ausgewählt.")
    (some (formulaIn l "jump = value in the year of the break − value the year before"
      "Sprung = Wert im Jahr des Bruchs − Wert des Vorjahrs"))
  let jumpUnit := if unit == "%" then " points" else unit
  if l == .de then
    let u := if unit == "%" then " %" else unitWord .de unit
    let ju := if unit == "%" then " Prozentpunkte" else u
    -- After "von" the unit is in the dative: "von 66,3 Jahren".
    let u₀ := match u with | " Jahre" => " Jahren" | " Tage" => " Tagen" | u => u
    let f (v : Float) := formatNumberIn .de v d
    return { value := b - a,
             text := s!"{f v0}{u₀} im Jahr {beforeMikrozensus} auf {f last.value}{u} im Jahr \
               {last.period.year}, und {if b > a then "stieg" else "fiel"} allein beim Bruch von \
               {y} um {f (b - a).abs}{ju}, von {f a} auf {f b}" }
  return { value := b - a,
           text := s!"{formatNumber v0 d}{unit} in {beforeMikrozensus} to \
             {formatNumber last.value d}{unit} in {last.period.year}, and \
             {if b > a then "rose" else "fell"} by {formatNumber (b - a).abs d}{jumpUnit} at the \
             break of {y} alone, from {formatNumber a d} to {formatNumber b d}" }

/-- Germany's rank had its value of 2019 stood in for its latest one, as prose. -/
def preBreakText (id : String) : Calc Quantity := do
  let (_, rank, n, better) ← Calc.need s!"a value of {id} for 2019" (← preBreak id)
  return { value := rank.toFloat,
           text := if (← Calc.locale) == .de then
               s!"auf Platz {rank} von {n}, {if better then "besser" else "schlechter"} als der Median"
             else s!"{ordinal rank} of {n}, {if better then "better" else "worse"} than the median" }

/-- The measures on which Germany does better, or worse, than the median, among those that can be
compared for it, as prose; the value counts the measures of access once. -/
def metricsWhere (better : Bool) : Calc Quantity := do
  let rows ← metricRows
  let l ← Calc.locale
  Calc.step (tr s!"Took the measures that can be compared for Germany on which it does \
    {if better then "better" else "worse"} than the median, counting the measures of access, which \
    overlap, as one."
    s!"Die für Deutschland vergleichbaren Maße ausgewählt, bei denen es \
      {if better then "besser" else "schlechter"} abschneidet als der Median, die sich \
      überschneidenden Maße des Zugangs als eines gezählt.")
  let sel := rows.filter fun r => r.comparable && r.better == some better
  return { value := (resultCount sel).toFloat,
           text := if l == .en then metricsProse sel else metricsProseDe sel true }

/-- The measures left out of the tallies: neutral ones, or those Germany's series breaks on. -/
def metricsSetAside (neutral : Bool) : Calc Quantity := do
  let rows ← metricRows
  Calc.step (if neutral then tr "Took the measures shown for context, on which neither more nor less \
    is better." "Die nur zur Einordnung gezeigten Maße ausgewählt, bei denen weder mehr noch weniger \
      besser ist." else tr "Took the measures on which Germany's own series breaks after the move into \
    the Mikrozensus and its value of 2019 lies on the other side of the median from its latest \
    value." "Die Maße ausgewählt, bei denen die deutsche Reihe nach dem Übergang in den Mikrozensus \
      bricht und ihr Wert von 2019 nicht auf derselben Seite des Medians liegt wie ihr letzter Wert.")
  let sel := rows.filter fun r => if neutral then !directed r.id else directed r.id && !r.comparable
  let l ← Calc.locale
  return { value := sel.size.toFloat,
           text := if l == .en then andList (sel.map (metricLabel ·.id))
             else andListIn l (sel.map (deName ·.id |>.nom)) "" }

/-- The measures whose series breaks after the move into the Mikrozensus but which are compared,
because Germany's value of 2019 lies on the same side of the median as its latest value. -/
def metricsBreakKept : Calc Quantity := do
  let rows ← metricRows
  Calc.step (tr "Took the measures on which Germany's own series breaks after the move into the \
    Mikrozensus and its value of 2019 lies on the same side of the median as its latest value, \
    counting the measures of access, which overlap, as one."
    "Die Maße ausgewählt, bei denen die deutsche Reihe nach dem Übergang in den Mikrozensus bricht \
      und ihr Wert von 2019 auf derselben Seite des Medians liegt wie ihr letzter Wert, die sich \
      überschneidenden Maße des Zugangs als eines gezählt.")
  let sel := rows.filter fun r => r.comparable && !r.breaks.isEmpty
  return { value := (resultCount sel).toFloat,
           text := if (← Calc.locale) == .en then metricsProse sel else metricsProseDe sel false }

/-- On which of the comparable measures Germany beats the line of a lens, and on how many it can
be placed. -/
def metricsAboveLine (lens : Lens) : Calc Quantity := do
  let rows ← metricRows
  let ds := (rows.filter (·.comparable)).filterMap fun r =>
    (if lens == Lens.pps then r.residualPps else r.residualWages).map (r, ·)
  let l ← Calc.locale
  Calc.step (tr "Counted the comparable measures on which Germany does better than its spending \
    predicts." "Die vergleichbaren Maße gezählt, bei denen Deutschland besser abschneidet, als seine \
      Ausgaben erwarten lassen.")
    (some (formulaIn l "count of distance > 0" "Zahl der Abstände > 0"))
  Calc.step (tr "Counted the measures of access, which overlap, as one result."
    "Die sich überschneidenden Maße des Zugangs als ein Ergebnis gezählt.")
  let above := (ds.filter (·.2 > 0)).map (·.1)
  let n := resultCount above
  if l == .de then
    let m := resultCount (ds.map (·.1))
    return { value := n.toFloat,
             text := s!"{if n == 0 then "keinem" else countWordIn .de n "einem"} von \
               {countWordIn .de m "einem"} ({metricsProseDe above false (listAccess := false)})" }
  return { value := n.toFloat,
           text := s!"{countWord n} of {countWord (resultCount (ds.map (·.1)))} \
             ({metricsProse above (listAccess := false)})" }

/-- Germany's distance from the line of a measure, in its unit, signed so that positive is better. -/
def lineDistance (id : String) (lens : Lens) (unit := "") : Calc Quantity := do
  let r ← metricRow id
  let v ← Calc.need s!"a line for {id}" (if lens == .pps then r.residualPps else r.residualWages)
  let l ← Calc.locale
  return { value := v, decimals := 2,
           text := s!"{if v > 0 then "+" else ""}{formatNumberIn l v 2}{unitWord l unit}" }

def costHealthyYears : Calc Figure :=
  costOutcome (tr "Spending and healthy life years at 65" "Ausgaben und gesunde Lebensjahre mit 65")
    "healthy-life-years-65" false

def costHealthyYearsWages : Calc Figure :=
  costOutcome (tr "Spending in wages and healthy life years at 65"
    "Ausgaben in Löhnen und gesunde Lebensjahre mit 65") "healthy-life-years-65" false .wages

def costLimitation : Calc Figure :=
  costOutcome (tr "Spending and limitation in everyday activities"
    "Ausgaben und Einschränkung im Alltag") "activity-limitation" true

def costPreventable : Calc Figure :=
  costOutcome (tr "Spending and preventable mortality"
    "Ausgaben und durch Prävention vermeidbare Sterblichkeit") "preventable-mortality" true

def healthyYearsRanking : Calc Figure :=
  ranking (tr "Healthy life years at 65" "Gesunde Lebensjahre mit 65") "healthy-life-years-65"

def limitationRanking : Calc Figure :=
  ranking (tr "Limited in everyday activities by health"
    "Gesundheitlich im Alltag eingeschränkt") "activity-limitation"

def sickLeaveRanking : Calc Figure :=
  ranking (tr "Sick leave per full-time employee"
    "Krankheitsbedingte Fehlzeiten je Vollzeitbeschäftigten") "sick-leave"

def sickLeaveOverTime : Calc Figure :=
  overTime (tr "Sick leave since 2010" "Krankheitsbedingte Fehlzeiten seit 2010") "sick-leave" 2010

/-- The reasons people go without an examination, stacked, for every country. -/
def unmetReasons : Calc Figure := do
  let l ← Calc.locale
  let parts := #[("unmet-medical-cost", (tr "Too expensive" "Zu teuer").get l, "--cat-4"),
    ("unmet-medical-waiting", (tr "Waiting list" "Wartezeit").get l, "--cat-2"),
    ("unmet-medical-distance", (tr "Too far" "Zu weit").get l, "--cat-5")]
  let rows ← countries.filterMapM fun c => do
    let vals ← parts.mapM fun (id, _, _) => latest c id
    if vals.any Option.isNone then return none
    return some (c, vals.map fun v => (v.map (·.2)).getD 0, (vals[0]!.map (·.1)).getD 0)
  Calc.step (tr "Took each country's latest share of people who went without an examination they \
    needed, by the reason they gave."
    "Für jedes Land den letzten Anteil der Menschen herangezogen, die eine benötigte Untersuchung nicht \
      erhielten, nach dem angegebenen Grund.")
  Calc.note (tr "The survey asks for the main reason only, so the three shares add up to the share \
    with unmet need for any of them."
    "Die Erhebung fragt nur nach dem Hauptgrund, daher ergeben die drei Anteile zusammen den Anteil \
      mit ungedecktem Bedarf aus einem dieser Gründe.")
  let rows := rows.qsort fun a b => a.2.1.foldl (· + ·) 0 > b.2.1.foldl (· + ·) 0
  return {
    title := (tr "Why people go without an examination"
      "Warum Menschen auf eine Untersuchung verzichten").get l, kind := .bars, decimals := 1,
    xUnit := (tr "% of people of 16 and over" "% der Personen ab 16 Jahren").get l,
    segments := parts.map fun (_, n, col) => ({ name := n, color := col } : Segment),
    rows := rows.map fun (c, vals, y) =>
      { id := c, label := nameIn l c, values := vals, emphasis := c == focus,
        note := some s!"{formatNumberIn l (vals.foldl (· + ·) 0) 1} ({y})" } }

/-- Years as prose, runs of consecutive years joined: "2017 to 2024", "2021". -/
def yearRuns (years : Array Nat) : String := Id.run do
  let mut runs : Array (Nat × Nat) := #[]
  for y in years do
    match runs.back? with
    | some (a, b) => if y == b + 1 then runs := runs.pop.push (a, y) else runs := runs.push (y, y)
    | none => runs := runs.push (y, y)
  return andList (runs.map fun (a, b) => if a == b then toString a else s!"{a} to {b}")

/-- `yearRuns` in the language: "2017 bis 2024" in German. -/
def yearRunsIn (l : Locale) (years : Array Nat) : String := Id.run do
  if l == .en then return yearRuns years
  let mut runs : Array (Nat × Nat) := #[]
  for y in years do
    match runs.back? with
    | some (a, b) => if y == b + 1 then runs := runs.pop.push (a, y) else runs := runs.push (y, y)
    | none => runs := runs.push (y, y)
  return andListIn l (runs.map fun (a, b) => if a == b then toString a else s!"{a} bis {b}") ""

/-- The years in which Eurostat marks Germany's figures for a reason of unmet need as unreliable
(flag `n`), reason by reason, as prose. -/
def unreliableYears : Calc Quantity := do
  let l ← Calc.locale
  let parts := #[("unmet-medical-needs", tr "for any reason" "beim Verzicht aus irgendeinem Grund"),
    ("unmet-medical-cost", tr "for cost" "beim Verzicht aus Kostengründen"),
    ("unmet-medical-waiting", tr "for the wait" "beim Verzicht wegen der Wartezeit"),
    ("unmet-medical-distance", tr "for distance" "beim Verzicht wegen der Entfernung")]
  let found : Array (LText × Array Nat) ← parts.filterMapM fun (id, what) => do
    let some s ← Calc.series? focus id | return none
    let ys := (s.observations.filter (·.flag == some "n")).map (·.period.year)
    return if ys.isEmpty then none else some (what, ys)
  Calc.step (tr "Took the years in which Eurostat marks Germany's shares of unmet need as of low \
    reliability (flag n)."
    "Die Jahre ausgewählt, in denen Eurostat die deutschen Anteile des ungedeckten Bedarfs als wenig \
      verlässlich kennzeichnet (Kennzeichen n).")
  return { value := (found.foldl (fun a (x : LText × Array Nat) => a + x.2.size) 0).toFloat,
           text := if l == .en then andList (found.map fun (w, ys) => s!"{w.en} in {yearRuns ys}")
             else andListIn l (found.map fun (w, ys) => s!"{w.get l} {yearRunsIn l ys}") "" }

/-- How Germany's share of unmet need moved in the last two years of its series. -/
def recentOf (id : String) : Calc Quantity := do
  let s ← Calc.series focus id
  let last ← Calc.need "latest value" s.observations.back?
  let y := last.period.year - 2
  let a ← Calc.need "value two years before" (s.annualValue? y)
  let l ← Calc.locale
  Calc.step (tr s!"Took Germany's {metricLabel id} two years before its latest value, and the latest \
    value."
    s!"Den Wert Deutschlands {withPrep "bei" (deName id).dat} zwei Jahre vor seinem letzten Wert herangezogen, und \
      den letzten Wert.")
  return { value := last.value - a,
           text := if l == .en then s!"{formatNumber a 1}% in {y} to {formatNumber last.value 1}% in \
             {last.period.year}"
             else s!"{formatNumberIn l a 1} % im Jahr {y} auf {formatNumberIn l last.value 1} % im \
               Jahr {last.period.year}" }

def waitingRecent : Calc Quantity := recentOf "unmet-medical-waiting"
def unmetRecent : Calc Quantity := recentOf "unmet-medical-needs"

def hly65Focus : Calc Quantity := metricValue "healthy-life-years-65" " years"
def hly65Median : Calc Quantity := metricMedian "healthy-life-years-65" " years"
def hly65Rank : Calc Quantity := metricRank "healthy-life-years-65"
def hly65Break : Calc Quantity := breakText "healthy-life-years-65"
def hly65PreBreak : Calc Quantity := preBreakText "healthy-life-years-65"
def hlyFocus : Calc Quantity := metricValue "healthy-life-years" " years"
def hlyMedian : Calc Quantity := metricMedian "healthy-life-years" " years"
def hlyRank : Calc Quantity := metricRank "healthy-life-years"
def hlyBreak : Calc Quantity := breakText "healthy-life-years"
def hlyPreBreak : Calc Quantity := preBreakText "healthy-life-years"
def preventableRank : Calc Quantity := metricRank "preventable-mortality"
def preventableMedian : Calc Quantity := metricMedian "preventable-mortality"
def treatableRank : Calc Quantity := metricRank treatableId
def lifeFocus : Calc Quantity := metricValue lifeId " years"
def lifeMedian : Calc Quantity := metricMedian lifeId " years"
def lifeRank : Calc Quantity := metricRank lifeId
def limitationFocus : Calc Quantity := metricValue "activity-limitation" "%"
def limitationMedian : Calc Quantity := metricMedian "activity-limitation" "%"
def limitationRank : Calc Quantity := metricRank "activity-limitation"
def limitationBreak : Calc Quantity := breakText "activity-limitation"
def limitationPreBreak : Calc Quantity := preBreakText "activity-limitation"
def goodHealthFocus : Calc Quantity := metricValue "good-health" "%"
def goodHealthMedian : Calc Quantity := metricMedian "good-health" "%"
def goodHealthRank : Calc Quantity := metricRank "good-health"
def unmetRank : Calc Quantity := metricRank "unmet-medical-needs"
def unmetCostFocus : Calc Quantity := metricValue "unmet-medical-cost" "%"
def unmetCostMedian : Calc Quantity := metricMedian "unmet-medical-cost" "%"
def unmetWaitingFocus : Calc Quantity := metricValue "unmet-medical-waiting" "%"
def unmetWaitingMedian : Calc Quantity := metricMedian "unmet-medical-waiting" "%"
def unmetWaitingRank : Calc Quantity := metricRank "unmet-medical-waiting"
def unmetDistanceFocus : Calc Quantity := do
  let (y, v) ← Calc.need "unmet need for distance" (← latest focus "unmet-medical-distance")
  let l ← Calc.locale
  return { value := v, decimals := 1, unit := "%",
           text := if l == .en then s!"{formatNumber v 1}% in {y}"
             else s!"{formatNumberIn l v 1} % im Jahr {y}" }
def unmetCostLinePps : Calc Quantity := lineDistance "unmet-medical-cost" .pps " points"
def unmetCostLineWages : Calc Quantity := lineDistance "unmet-medical-cost" .wages " points"
def sickLeaveFocus : Calc Quantity := metricValue "sick-leave" " weeks"
def sickLeaveMedian : Calc Quantity := metricMedian "sick-leave" " weeks"
def sickLeavePlace : Calc Quantity := metricRankFromLowest "sick-leave"

/-- Germany's sick leave in working days: five a week. -/
def sickLeaveDays : Calc Quantity := do
  let r ← metricRow "sick-leave"
  let l ← Calc.locale
  Calc.step (tr "Counted a week of sick leave as five working days."
    "Eine Woche Fehlzeit als fünf Arbeitstage gezählt.")
    (some (formulaIn l "days = weeks × 5" "Tage = Wochen × 5"))
  return { value := r.value * 5, decimals := 0, unit := unitWord l " working days" }

/-- Germany's sick leave around the gap in its series: the last year before it, the first after,
and the years missing between. -/
def sickLeaveGap : Calc Quantity := do
  let s ← Calc.series focus "sick-leave"
  let obs := s.observations
  let gaps := (obs.zip (obs.extract 1 obs.size)).filter fun (a, b) => b.period.year > a.period.year + 1
  let (a, b) ← Calc.need "a gap in the series" gaps.back?
  Calc.step (tr "Took the years around the latest gap in Germany's series of sick leave."
    "Die Jahre um die letzte Lücke in der deutschen Reihe der Fehlzeiten ausgewählt.")
  let missing := (List.range (b.period.year - a.period.year - 1)).toArray.map (a.period.year + 1 + ·)
  if (← Calc.locale) == .de then
    return { value := b.value - a.value,
             text := s!"für {yearRunsIn .de missing} gibt es keinen Wert, und die Reihe geht von \
               {formatNumberIn .de a.value 1} Wochen im Jahr {a.period.year} auf \
               {formatNumberIn .de b.value 1} im Jahr {b.period.year}" }
  return { value := b.value - a.value,
           text := s!"no figure for {yearRuns missing}, and the series goes from \
             {formatNumber a.value 1} weeks in {a.period.year} to {formatNumber b.value 1} in \
             {b.period.year}" }

/-- Germany's sick leave in a year and the year before, as prose. -/
def sickLeaveStep (year : Nat) : Calc Quantity := do
  let a ← Calc.need "the year before" (← valueIn focus "sick-leave" (year - 1))
  let b ← Calc.need "the year" (← valueIn focus "sick-leave" year)
  let l ← Calc.locale
  Calc.step (tr s!"Took Germany's sick leave in {year - 1} and {year}."
    s!"Die Fehlzeiten Deutschlands in den Jahren {year - 1} und {year} herangezogen.")
  return { value := b - a, text := if l == .en then s!"{formatNumber a 1} weeks in {year - 1} to \
    {formatNumber b 1} in {year}"
    else s!"{formatNumberIn l a 1} Wochen im Jahr {year - 1} auf {formatNumberIn l b 1} im Jahr {year}" }

def sickLeave2023 : Calc Quantity := sickLeaveStep 2023

/-- How sick leave moved from 2022 to 2023 in the other countries with figures for both years: how
many fell, and the median change. -/
def sickLeaveOthers2023 : Calc Quantity := do
  let changes ← (countries.filter (· != focus)).filterMapM fun c => do
    let some a ← valueIn c "sick-leave" 2022 | return none
    let some b ← valueIn c "sick-leave" 2023 | return none
    return some (b - a)
  let l ← Calc.locale
  Calc.step (tr "Took the change of sick leave from 2022 to 2023 in every other country with figures \
    for both years, and counted those in which it fell."
    "Die Veränderung der Fehlzeiten von 2022 bis 2023 in jedem anderen Land mit Werten für beide \
      Jahre berechnet und die Länder gezählt, in denen sie sanken.")
    (some (formulaIn l "change = 2023 − 2022" "Veränderung = 2023 − 2022"))
  Calc.uses Models.median (tr "Took the median of the changes." "Den Median der Veränderungen gebildet.")
  let fell := (changes.filter (· < 0)).size
  let m ← Calc.need "median" (median? changes)
  if l == .de then
    return { value := fell.toFloat,
             text := s!"{fell} der {changes.size} anderen Länder mit Werten für beide Jahre; die \
               mittlere Veränderung betrug {if m < 0 then "−" else if m > 0 then "+" else ""}\
               {formatNumberIn l m.abs 2} Wochen" }
  return { value := fell.toFloat,
           text := s!"{fell} of the {changes.size} other countries with figures for both years; \
             the median change was {if m < 0 then "−" else if m > 0 then "+" else ""}\
             {formatNumber m.abs 2} weeks" }

/-- Germany's sick leave before the gap in its series, from 2015, and from 2023 on, as ranges. -/
def sickLeaveLevels : Calc Quantity := do
  let s ← Calc.series focus "sick-leave"
  let range (sel : Nat → Bool) : Option (Nat × Nat × Float × Float) := do
    let os := s.observations.filter (sel ·.period.year)
    let a ← os[0]?
    let b ← os.back?
    let vs := os.map (·.value)
    return (a.period.year, b.period.year, vs.foldl min a.value, vs.foldl max a.value)
  let (y₁, y₂, lo₁, hi₁) ← Calc.need "values of 2015 to 2019"
    (range fun y => 2015 ≤ y && y ≤ beforeMikrozensus)
  let (y₃, y₄, lo₂, hi₂) ← Calc.need "values since 2023" (range (· ≥ 2023))
  Calc.step (tr "Took the lowest and the highest of Germany's sick leave in 2015 to 2019, before the \
    gap in its series, and since 2023."
    "Den niedrigsten und den höchsten Wert der deutschen Fehlzeiten in den Jahren 2015 bis 2019, \
      vor der Lücke in der Reihe, und seit 2023 herangezogen.")
  let r (lo hi : Float) := if formatNumber lo 1 == formatNumber hi 1 then formatNumber lo 1
    else s!"{formatNumber lo 1} to {formatNumber hi 1}"
  if (← Calc.locale) == .de then
    let f (v : Float) := formatNumberIn .de v 1
    let r (lo hi : Float) := if f lo == f hi then f lo else s!"{f lo} bis {f hi}"
    return { value := hi₂ - hi₁,
             text := s!"{r lo₂ hi₂} Wochen in den Jahren {y₃} bis {y₄}, gegenüber {r lo₁ hi₁} in den \
               Jahren {y₁} bis {y₂}" }
  return { value := hi₂ - hi₁,
           text := s!"{r lo₂ hi₂} weeks in {y₃} to {y₄}, against {r lo₁ hi₁} in {y₁} to {y₂}" }

def metricsBetter : Calc Quantity := metricsWhere true
def metricsWorse : Calc Quantity := metricsWhere false
def metricsContext : Calc Quantity := metricsSetAside true
def metricsBroken : Calc Quantity := metricsSetAside false
def metricsAboveLinePps : Calc Quantity := metricsAboveLine .pps
def metricsAboveLineWages : Calc Quantity := metricsAboveLine .wages

/-! ## Psychotherapy within other practitioners -/

def otherNacId : String := "health-other-practitioners-nac"
def otherPpsId : String := "health-other-practitioners-pps"
def psychotherapyId : String := "psychotherapy-public"
def remediesId : String := "remedies-public"

/-- Record a published source with its label in German. -/
def citeIn (link : Link) (de : String) : Calc Unit := Calc.citeText (tr link.label de) link.url

/-- The share of the fees for psychotherapy that Germany's statutory insurance pays to
psychological and child psychotherapists, rather than to doctors, in 2018. -/
def nonPhysicianShare : Float := 2.08 / (2.08 + 0.45)

def nonPhysicianSource : Link :=
  { label := "Deutsche PsychotherapeutenVereinigung, Report Psychotherapie 2021, p. 48, from the \
      KBV's fee report: 2.08 billion euros to psychological and child psychotherapists, 0.45 \
      billion to doctors, 2018",
    url := "https://www.dptv.de/fileadmin/Redaktion/Bilder_und_Dokumente/Wissensdatenbank_oeffentlich/Report_Psychotherapie/DPtV_Report_Psychotherapie_2021.pdf" }

def nonPhysicianSourceDe : String := "Deutsche PsychotherapeutenVereinigung, Report Psychotherapie 2021, S. 48, nach dem Honorarbericht der KBV: 2,08 Mrd. Euro an psychologische Psychotherapeuten und Kinder- und Jugendlichenpsychotherapeuten, 0,45 Mrd. an Ärzte, 2018"

/-- Destatis's description of its health accounts, edition 2020: since the revision with the
reporting year 2018 it splits the account 04003 by who gave the care (p. 11 and p. 39). -/
def destatisMethods : Link :=
  { label := "Statistisches Bundesamt, Gesundheitsausgabenrechnung: Methoden und Grundlagen, \
      Ausgabe 2020, section 2.2 (p. 11) and the account KV04003 (p. 39)",
    url := "https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/DEHeft_derivate_00090581/Gesundheitsausgabenrechnung-methoden-grundlagen-2008_Ausgabe%202020.pdf" }

/-- The Obsan report's table T 7.4: the shares of the amount billed under the tariff for
psychological psychotherapy in 2024 by who billed it. -/
def obsanBillers : Link :=
  { label := "Obsan, Monitoring zur Neuregelung der psychologischen Psychotherapie, 2. Bericht \
      (Obsan Bericht 07/2025), table T 7.4 (p. 27): in 2024 77% of the amount billed by \
      psychotherapists in their own practice, 17% by hospitals, 5% by others",
    url := "https://www.obsan.admin.ch/sites/default/files/2025-08/obsan_07_2025_bericht.pdf" }

def obsanBillersDe : String := "Obsan, Monitoring zur Neuregelung der psychologischen Psychotherapie, 2. Bericht (Obsan Bericht 07/2025), Tabelle T 7.4 (S. 27): 2024 77 % des von Psychotherapeuten in eigener Praxis abgerechneten Betrags, 17 % von Spitälern, 5 % von anderen"

/-- The share of Switzerland's psychological psychotherapy billed by psychotherapists in their own
practice, 2024 (Obsan T 7.4). -/
def swissPracticeShare : Float := 0.77

/-- A country's psychotherapy paid by public insurance against its spending on other
practitioners, in the latest year with both: the year, the share in percent, and the spending
per person in PPS it amounts to. -/
def psychotherapyShare (c : String) : Calc (Option (Nat × Float × Float)) := do
  let some psy ← Calc.series? c psychotherapyId | return none
  let some other ← Calc.series? c otherNacId | return none
  let some (y, p, o) := latestCommon psy other | return none
  let some pps := (← Calc.series? c otherPpsId).bind (·.annualValue? y) | return none
  Calc.step (tr "Divided what public insurance pays for psychotherapy by all spending on the \
    practices of other health practitioners, both in millions of the national currency, in the \
    latest year with both; and multiplied the share by the spending on other practitioners per \
    person in PPS."
    "Was die öffentliche Versicherung für Psychotherapie zahlt, durch alle Ausgaben für die Praxen \
      sonstiger Gesundheitsberufe geteilt, beide in Millionen der Landeswährung, im letzten Jahr \
      mit beiden Angaben; und den Anteil mit den Ausgaben für sonstige Gesundheitsberufe je \
      Einwohner in KKS multipliziert.")
    (some (formulaIn (← Calc.locale) "share = psychotherapy ÷ other practitioners × 100; \
      PPS per person = share ÷ 100 × other practitioners per person in PPS"
      "Anteil = Psychotherapie ÷ sonstige Gesundheitsberufe × 100; KKS je Einwohner = Anteil ÷ 100 × \
      sonstige Gesundheitsberufe je Einwohner in KKS"))
  return some (y, p / o * 100, p / o * pps)

/-- The countries with figures for psychotherapy. -/
def psychotherapyCountries : Array String := #[focus, "CH", "AT"]

def psychotherapyScope (c : String) : String := match c with
  | "DE" => "Statutory insurance, outside the doctors' budgets; psychological and child psychotherapists and doctors"
  | "CH" => "Compulsory insurance, the amount billed with the patients' cost-sharing; \
      psychologists on a doctor's order, in practices and hospitals"
  | "AT" => "Social insurance; in kind and subsidies, scope unclear (*)"
  | _ => ""

def psychotherapyScopeDe (c : String) : String := match c with
  | "DE" => "Gesetzliche Krankenversicherung, außerhalb der ärztlichen Budgets; psychologische \
      Psychotherapeuten, Kinder- und Jugendlichenpsychotherapeuten und Ärzte"
  | "CH" => "Obligatorische Krankenpflegeversicherung, abgerechneter Betrag mit der \
      Kostenbeteiligung der Patienten; Psychologen auf ärztliche Anordnung, in Praxen und Spitälern"
  | "AT" => "Sozialversicherung; Sachleistungen und Zuschüsse, Umfang unklar (*)"
  | _ => ""

/-- Psychotherapy against other practitioners, country by country. -/
def psychotherapyTable : Calc Figure := do
  let rows ← psychotherapyCountries.filterMapM fun c => do
    return (← psychotherapyShare c).map (c, ·)
  let l ← Calc.locale
  Calc.note (tr "The figures count different things: who is paid (psychologists, doctors or both), \
    where (practices or also hospitals), and by whom (only public insurance; what private \
    insurers pay is left out, and so is what patients pay, but for their cost-sharing in \
    Switzerland). Other practitioners include all payers."
    "Die Zahlen zählen Verschiedenes: wer bezahlt wird (Psychologen, Ärzte oder beide), wo (in \
      Praxen oder auch in Krankenhäusern) und von wem (nur von der öffentlichen Versicherung; was \
      private Versicherungen zahlen, fehlt, ebenso was Patienten zahlen, außer ihrer \
      Kostenbeteiligung in der Schweiz). Bei den sonstigen Gesundheitsberufen zählen alle Zahler.")
  if rows.any (·.1 == "AT") then
    Calc.note (tr "(*) Austria: a single figure, of what the social insurers 'provided' for \
      psychotherapy in 2022, from the psychotherapists' association, not from the insurers' \
      accounts; whether it includes the psychotherapy of hospitals and of doctors is not said."
      "(*) Österreich: eine einzelne Zahl dessen, was die Sozialversicherungsträger 2022 für \
        Psychotherapie „aufgewendet“ haben, vom Berufsverband der Psychotherapeuten, nicht aus den \
        Rechnungsabschlüssen der Versicherungsträger; ob sie die Psychotherapie in Krankenhäusern \
        und durch Ärzte einschließt, ist nicht angegeben.")
  return {
    title := (tr "Psychotherapy and other practitioners"
      "Psychotherapie und sonstige Gesundheitsberufe").get l, kind := .table,
    columns := if l == .en then #["", "Year", "Psychotherapy, PPS per person",
        "Share of other practitioners", "What is counted"]
      else #["", "Jahr", "Psychotherapie, KKS je Einwohner", "Anteil an sonstigen Gesundheitsberufen",
        "Was gezählt wird"],
    cells := rows.map fun (c, y, share, pps) =>
      #[{ text := nameIn l c }, { text := toString y, value := some y.toFloat },
        { text := formatNumberIn l pps 0, value := some pps },
        { text := s!"{formatNumberIn l share 0}{unitIn l "%"}", value := some share },
        { text := if l == .en then psychotherapyScope c else psychotherapyScopeDe c }] }

/-- The first reporting year of Destatis's revised accounts, which split the account 04003 by who
gave the care. -/
def splitRevisionYear : Nat := 2018

/-- Germany's spending on other practitioners split, year by year, into psychotherapy and remedies
paid by statutory insurance and the rest, as shares. -/
def psychotherapySplit : Calc Figure := do
  let l ← Calc.locale
  citeIn destatisMethods "Statistisches Bundesamt, Gesundheitsausgabenrechnung: Methoden und \
    Grundlagen, Ausgabe 2020, Abschnitt 2.2 (S. 11) und das Konto KV04003 (S. 39)"
  let some other ← Calc.series? focus otherNacId | throw "no spending on other practitioners"
  let psy ← Calc.series focus psychotherapyId
  let rem ← Calc.series focus remediesId
  let rows := other.observations.filterMap fun o => do
    let y := o.period.year
    guard (y ≥ splitRevisionYear)
    let p ← psy.annualValue? y
    let r ← rem.annualValue? y
    return (y, o.value, p / o.value * 100, r / o.value * 100)
  if other.observations.any (·.period.year < splitRevisionYear) then
    Calc.note (tr s!"Shown from {splitRevisionYear}, the first year Destatis splits the account 04003 \
      by who gave the care: whether the years before were revised back is not said, so in them \
      psychotherapy might be set against spending at other practitioners that did not contain it."
      s!"Gezeigt ab {splitRevisionYear}, dem ersten Jahr, in dem Destatis das Konto 04003 nach den \
        Leistungserbringern aufteilt: Ob die Jahre davor zurückgerechnet wurden, ist nicht \
        angegeben, sodass die Psychotherapie in ihnen Ausgaben für sonstige Gesundheitsberufe \
        gegenübergestellt sein könnte, die sie nicht enthielten.")
  Calc.step (tr "Divided what statutory insurance pays for psychotherapy and for remedies by Germany's \
    spending on the practices of other health practitioners, year by year; the rest is what \
    other payers spend there and what statutory insurance pays midwives and other practitioners."
    "Was die gesetzliche Krankenversicherung für Psychotherapie und für Heilmittel zahlt, durch \
      die Ausgaben Deutschlands für die Praxen sonstiger Gesundheitsberufe geteilt, Jahr für Jahr; \
      der Rest ist, was andere Zahler dort ausgeben und was die gesetzliche Krankenversicherung \
      Hebammen und anderen Gesundheitsberufen zahlt.")
    (some (formulaIn l "rest = 100 − psychotherapy − remedies"
      "Rest = 100 − Psychotherapie − Heilmittel"))
  return {
    title := (tr "What Germany's other practitioners are paid for"
      "Wofür die sonstigen Gesundheitsberufe in Deutschland bezahlt werden").get l, kind := .bars,
    decimals := 0,
    xUnit := (tr "% of spending on other health practitioners"
      "% der Ausgaben für sonstige Gesundheitsberufe").get l,
    segments := #[{ name := (tr "Psychotherapy, statutory insurance"
        "Psychotherapie, gesetzliche Krankenversicherung").get l, color := "--cat-5" },
      { name := (tr "Physiotherapy and other remedies, statutory insurance"
          "Physiotherapie und andere Heilmittel, gesetzliche Krankenversicherung").get l,
        color := "--cat-2" },
      { name := (tr "Other practitioners paid by statutory insurance, and other payers"
          "Sonstige Gesundheitsberufe, von der gesetzlichen Krankenversicherung bezahlt, und andere \
          Zahler").get l,
        color := "--marker" }],
    rows := rows.reverse.map fun (y, total, p, r) =>
      { id := toString y, label := toString y, values := #[p, r, max 0 (100 - p - r)],
        emphasis := y == (rows.back?.map (·.1)).getD 0,
        note := some s!"{formatNumberIn l total 0} {(tr "million euros" "Mio. Euro").get l}" } }

def psychotherapyOverTime : Calc Figure := do
  let l ← Calc.locale
  let some s ← Calc.series? focus psychotherapyId | throw "no psychotherapy"
  let some r ← Calc.series? focus remediesId | throw "no remedies"
  Calc.step (tr "Drew what Germany's statutory insurance pays for psychotherapy and for remedies."
    "Gezeichnet, was die gesetzliche Krankenversicherung in Deutschland für Psychotherapie und für \
      Heilmittel zahlt.")
  let lines := #[Line.ofSeries s ((tr "Psychotherapy" "Psychotherapie").get l) (id := "psychotherapy")
      (color := some "--cat-5"),
    Line.ofSeries r ((tr "Physiotherapy and other remedies" "Physiotherapie und andere Heilmittel").get l)
      (id := "remedies") (color := some "--cat-2")]
  return { title := (tr "What statutory insurance pays for psychotherapy and remedies"
             "Was die gesetzliche Krankenversicherung für Psychotherapie und Heilmittel zahlt").get l,
           kind := .line, decimals := 0, yUnit := (tr "million euros" "Mio. Euro").get l, lines }

def psyShareOf (c : String) : Calc (Nat × Float × Float) := do
  Calc.need s!"psychotherapy in {c}" (← psychotherapyShare c)

def psyFocusShare : Calc Quantity := do
  let (_, share, _) ← psyShareOf focus
  return { value := share, decimals := 0, unit := "%" }

def psyFocusPps : Calc Quantity := do
  let (_, _, pps) ← psyShareOf focus
  return { value := pps, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def psyFocusYear : Calc Quantity := do
  let (y, _, _) ← psyShareOf focus
  return { value := y.toFloat, text := toString y }

/-- Germany's share, counting only what psychological and child psychotherapists are paid. -/
def psyFocusShareNonPhysician : Calc Quantity := do
  let (_, share, _) ← psyShareOf focus
  let l ← Calc.locale
  citeIn nonPhysicianSource nonPhysicianSourceDe
  Calc.step (tr "Kept the part of the fees for psychotherapy that goes to psychological and child \
    psychotherapists, as in 2018: the doctors' practices are counted with the doctors."
    "Den Teil der Honorare für Psychotherapie behalten, der an psychologische Psychotherapeuten und \
      Kinder- und Jugendlichenpsychotherapeuten geht, wie 2018: Die Praxen der Ärzte zählen bei \
      den Ärzten.")
    (some (formulaIn l "share × 2.08 ÷ (2.08 + 0.45)" "Anteil × 2,08 ÷ (2,08 + 0,45)"))
  return { value := share * nonPhysicianShare, decimals := 0, unit := "%" }

def nonPhysicianPercent : Calc Quantity := do
  let l ← Calc.locale
  citeIn nonPhysicianSource nonPhysicianSourceDe
  Calc.step (tr "Divided the fees of psychological and child psychotherapists by all fees for \
    psychotherapy, 2018."
    "Die Honorare der psychologischen Psychotherapeuten und Kinder- und \
      Jugendlichenpsychotherapeuten durch alle Honorare für Psychotherapie geteilt, 2018.")
    (some (formulaIn l "2.08 ÷ (2.08 + 0.45) × 100" "2,08 ÷ (2,08 + 0,45) × 100"))
  return { value := nonPhysicianShare * 100, decimals := 0, unit := "%" }

def psyShareIn (c : String) : Calc Quantity := do
  let (_, share, _) ← psyShareOf c
  return { value := share, decimals := 0, unit := "%" }

def psyPpsIn (c : String) : Calc Quantity := do
  let (_, _, pps) ← psyShareOf c
  return { value := pps, decimals := 0, unit := unitWord (← Calc.locale) " PPS" }

def psySwissShare : Calc Quantity := psyShareIn "CH"
def psySwissPps : Calc Quantity := psyPpsIn "CH"
/-- Switzerland's share counting only what psychotherapists bill from their own practices. -/
def psySwissSharePractices : Calc Quantity := do
  let (_, share, _) ← psyShareOf "CH"
  citeIn obsanBillers obsanBillersDe
  Calc.step (tr "Kept the part of the amount that psychotherapists bill from their own practices, as \
    in 2024 for the tariff of psychological psychotherapy, taking the amounts billed under other \
    tariffs to be split alike."
    "Den Teil des Betrags behalten, den Psychotherapeuten aus eigener Praxis abrechnen, wie 2024 \
      beim Tarif der psychologischen Psychotherapie, und angenommen, dass die unter anderen \
      Tarifen abgerechneten Beträge sich ebenso aufteilen.")
    (some (formulaIn (← Calc.locale) "share × 0.77" "Anteil × 0,77"))
  return { value := share * swissPracticeShare, decimals := 0, unit := "%" }

def swissHospitalPercent : Calc Quantity := do
  citeIn obsanBillers obsanBillersDe
  Calc.step (tr "Took the share of the amount billed by hospitals, 2024, from table T 7.4."
    "Den Anteil des von Spitälern abgerechneten Betrags herangezogen, 2024, aus Tabelle T 7.4.")
  return { value := 17, decimals := 0, unit := "%" }

def psyAustriaShare : Calc Quantity := psyShareIn "AT"
def psyAustriaPps : Calc Quantity := psyPpsIn "AT"

/-- Germany's remedies as a share of other practitioners, in the year of psychotherapy. -/
def remediesShare : Calc Quantity := do
  let (y, _, _) ← psyShareOf focus
  let r ← Calc.need "remedies" ((← Calc.series focus remediesId).annualValue? y)
  let o ← Calc.need "other practitioners" ((← Calc.series focus otherNacId).annualValue? y)
  Calc.step (tr "Divided what statutory insurance pays for remedies by the spending on other \
    practitioners."
    "Was die gesetzliche Krankenversicherung für Heilmittel zahlt, durch die Ausgaben für sonstige \
      Gesundheitsberufe geteilt.")
    (some (formulaIn (← Calc.locale) "remedies ÷ other practitioners × 100"
      "Heilmittel ÷ sonstige Gesundheitsberufe × 100"))
  return { value := r / o * 100, decimals := 0, unit := "%" }

/-- How many times what Germany's statutory insurance pays for psychotherapy grew from the first
year to the last. -/
def psyGrowth : Calc Quantity := do
  let s ← Calc.series focus psychotherapyId
  let a ← Calc.need "first year" s.observations[0]?
  let b ← Calc.need "last year" s.observations.back?
  let l ← Calc.locale
  Calc.step (tr s!"Divided the amount of {b.period.year} by that of {a.period.year}."
    s!"Den Betrag von {b.period.year} durch den von {a.period.year} geteilt.")
    (some (formulaIn l "growth = last ÷ first" "Wachstum = letzter ÷ erster Wert"))
  return { value := b.value / a.value, decimals := 1,
           text := if l == .en then s!"{formatNumber a.value 0} million euros in {a.period.year} to \
             {formatNumber b.value 0} million in {b.period.year}"
             else s!"{formatNumberIn l a.value 0} Mio. Euro im Jahr {a.period.year} auf \
               {formatNumberIn l b.value 0} Mio. Euro im Jahr {b.period.year}" }

/-! ## Functioning: the GAF -/

/-- One group of patients in a study that rated their functioning on the GAF (Global Assessment of
Functioning, 1 to 100) at the start and at the end of outpatient psychotherapy, with the share
able to work at both. The study reports the two for different numbers of patients. -/
structure GafGroup where
  name : String
  /-- Patients rated on the GAF at the start and at the end. -/
  patients : Nat
  /-- Patients whose ability to work was recorded at the start and at the end. -/
  ablePatients : Nat
  before : Float
  after : Float
  ableBefore : Float
  ableAfter : Float

/-- The Techniker Krankenkasse's study of outpatient psychotherapy in Germany, 2005–2009: the
patients whose therapists rated them both at the start and at the end. -/
def gafSource : Link :=
  { label := "Techniker Krankenkasse, Qualitätsmonitoring in der ambulanten Psychotherapie, \
      Abschlussbericht 2011, tables 87 and 88 (p. 95)",
    url := "https://api.bptk.de/uploads/TK_Abschlussbericht_Qualitaetsmonitoring_in_der_ambulanten_Psychotherapie_474b2bbc7e.pdf" }

/-- `gafSource` with its label in German. -/
def citeGaf : Calc Unit := citeIn gafSource "Techniker Krankenkasse, Qualitätsmonitoring in der ambulanten Psychotherapie, Abschlussbericht 2011, Tabellen 87 und 88 (S. 95)"

/-- The groups' names in German. -/
def gafNameDe (n : String) : String :=
  if n == "Therapists given feedback" then "Therapeuten mit Rückmeldung"
  else if n == "Therapists without feedback" then "Therapeuten ohne Rückmeldung" else n

def gafGroups : Array GafGroup := #[
  { name := "Therapists given feedback", patients := 504, ablePatients := 552, before := 56.2,
    after := 73.5, ableBefore := 0.76, ableAfter := 0.78 },
  { name := "Therapists without feedback", patients := 332, ablePatients := 360, before := 56.8,
    after := 76.1, ableBefore := 0.78, ableAfter := 0.83 }]

/-- The GAF before and after psychotherapy, group by group. -/
def gafTable : Calc Figure := do
  let l ← Calc.locale
  citeGaf
  Calc.step (tr "Took the mean GAF at the start and at the end of therapy, and the share of patients \
    able to work, as the study reports them for the patients rated at both."
    "Den mittleren GAF-Wert zu Beginn und am Ende der Therapie und den Anteil der arbeitsfähigen \
      Patienten herangezogen, wie die Studie sie für die zu beiden Zeitpunkten eingeschätzten Patienten \
      angibt.")
  Calc.step (tr "Took the end less the start." "Das Ende abzüglich des Beginns berechnet.")
    (some (formulaIn l "change = GAF at the end − GAF at the start"
      "Veränderung = GAF am Ende − GAF zu Beginn"))
  let num (v : Float) (d : Nat) (u := "") : Cell :=
    { text := s!"{formatNumberIn l v d}{unitIn l u}", value := some v }
  return {
    title := (tr "Functioning before and after outpatient psychotherapy"
      "Funktionsniveau vor und nach ambulanter Psychotherapie").get l, kind := .table,
    columns := if l == .en then #["", "Patients rated on the GAF", "GAF at the start", "GAF at the end",
        "Change", "Patients asked about work", "Able to work at the start", "at the end"]
      else #["", "Patienten mit GAF-Einschätzung", "GAF zu Beginn", "GAF am Ende", "Veränderung",
        "Zur Arbeit befragte Patienten", "Arbeitsfähig zu Beginn", "am Ende"],
    cells := gafGroups.map fun g =>
      #[{ text := if l == .en then g.name else gafNameDe g.name }, num g.patients.toFloat 0,
        num g.before 1, num g.after 1,
        num (g.after - g.before) 1, num g.ablePatients.toFloat 0, num (g.ableBefore * 100) 0 "%",
        num (g.ableAfter * 100) 0 "%"] }

/-- The mean over the patients of both groups, weighted by their number: `count` says which
patients a value is reported for. -/
def gafMean (f : GafGroup → Float) (what : LText) (decimals : Nat := 1) (unit := "")
    (count : GafGroup → Nat := (·.patients)) : Calc Quantity := do
  let l ← Calc.locale
  citeGaf
  let n := gafGroups.foldl (fun a g => a + (count g).toFloat) 0
  Calc.step (tr s!"Took the mean {what.en} over the patients of both groups for whom it is reported."
    s!"Den Mittelwert {what.get .de} über die Patienten beider Gruppen gebildet, für die er \
      angegeben ist.")
    (some (formulaIn l "Σ (patients × value) ÷ Σ patients" "Σ (Patienten × Wert) ÷ Σ Patienten"))
  return { value := gafGroups.foldl (fun a g => a + (count g).toFloat * f g) 0 / n, decimals,
           unit := if l == .de && unit == " points" then " Punkte" else unitWord l unit }

def gafCount (count : GafGroup → Nat) : Calc Quantity := do
  citeGaf
  Calc.step (tr "Added up the patients of both groups." "Die Patienten beider Gruppen addiert.")
  return { value := gafGroups.foldl (fun a g => a + (count g).toFloat) 0, decimals := 0 }

def gafPatients : Calc Quantity := gafCount (·.patients)
def ablePatients : Calc Quantity := gafCount (·.ablePatients)
def gafBefore : Calc Quantity := gafMean (·.before) (tr "GAF at the start" "des GAF-Werts zu Beginn")
def gafAfter : Calc Quantity := gafMean (·.after) (tr "GAF at the end" "des GAF-Werts am Ende")
def gafChange : Calc Quantity :=
  gafMean (fun g => g.after - g.before) (tr "change of the GAF" "der Veränderung des GAF-Werts") 1
    " points"
def ableBefore : Calc Quantity :=
  gafMean (·.ableBefore * 100) (tr "share able to work at the start"
    "des Anteils der Arbeitsfähigen zu Beginn") 0 "%" (·.ablePatients)
def ableAfter : Calc Quantity :=
  gafMean (·.ableAfter * 100) (tr "share able to work at the end"
    "des Anteils der Arbeitsfähigen am Ende") 0 "%" (·.ablePatients)

/-- The two groups at the end of therapy: which ended higher on the GAF, and by how much. -/
def gafEndGap : Calc Quantity := do
  citeGaf
  let g ← Calc.need "two groups" gafGroups[0]?
  let h ← Calc.need "two groups" gafGroups[1]?
  let (hi, lo) := if g.after ≥ h.after then (g, h) else (h, g)
  let l ← Calc.locale
  Calc.step (tr "Compared the mean GAF of the two groups at the end of therapy."
    "Den mittleren GAF-Wert der beiden Gruppen am Ende der Therapie verglichen.")
    (some (formulaIn l "gap = higher mean − lower mean"
      "Abstand = höherer Mittelwert − niedrigerer Mittelwert"))
  if l == .de then
    return { value := hi.after - lo.after,
             text := s!"Die Gruppe der {gafNameDe hi.name} lag am Ende höher, bei \
               {formatNumberIn l hi.after 1} gegenüber {formatNumberIn l lo.after 1}" }
  return { value := hi.after - lo.after,
           text := s!"the group of the {hi.name.toLower} ended higher, at {formatNumber hi.after 1} \
             against {formatNumber lo.after 1}" }

/-- The p-value the study reports for the difference between the groups at the end (table 88). -/
def gafEndP : Calc Quantity := do
  citeGaf
  Calc.step (tr "Took the p-value of the difference between the groups at the end, from table 88."
    "Den p-Wert des Unterschieds zwischen den Gruppen am Ende herangezogen, aus Tabelle 88.")
  return { value := 0.010, decimals := 3 }

/-! ## Prevention -/

def preventionId : String := "health-prevention-pps"
def preventionShareId : String := "health-prevention-share"
def preventionNacId : String := "health-prevention-nac"

/-- The OECD's working paper on what its members spend on prevention, and how they count it. -/
def gmeinder : Link :=
  { label := "Gmeinder, M., D. Morgan and M. Mueller (2017), How much do OECD countries spend on \
      prevention?, OECD Health Working Papers No. 101: box 2 (p. 17) on reporting, paragraph 40 \
      (p. 28) on employers and occupational health care",
    url := "https://doi.org/10.1787/f19e803c-en" }

/-- `gmeinder` with its label in German. -/
def citeGmeinder : Calc Unit := citeIn gmeinder "Gmeinder, M., D. Morgan und M. Mueller (2017), How much do OECD countries spend on prevention?, OECD Health Working Papers Nr. 101: Kasten 2 (S. 17) zur Berichterstattung, Ziffer 40 (S. 28) zu Arbeitgebern und arbeitsmedizinischer Betreuung"

/-- The last year before the pandemic. From 2020, the cost of testing and vaccinating against
COVID-19 swells spending on prevention, and COVID-19 deaths enter mortality. -/
def beforePandemic : Nat := 2019

/-- Germany's latest year of spending on prevention. -/
def preventionYear : Calc Nat := do
  let s ← Calc.series focus preventionId
  Calc.need "a year of prevention" (s.observations.back?.map (·.period.year))

/-- Each country's value of a series in one year, for the countries that report it. -/
def valuesIn (id : String) (year : Nat) : Calc (Array (String × Float)) :=
  countries.filterMapM fun c => do return (← valueIn c id year).map (c, ·)

/-- Germany against the other countries on a series in one year: its value, the median, its rank
from the highest, the number of countries that report it, and those that do not. -/
structure YearComparison where
  year : Nat
  focus : Option Float
  median : Float
  rank : Option Nat
  count : Nat
  missing : Array String
  deriving Inhabited

/-- Compares Germany with the other countries on a series in one year. -/
def compareIn (id : String) (year : Nat) : Calc YearComparison := do
  let vals ← valuesIn id year
  Calc.uses Models.median (tr s!"Took the median of the {indicatorName id} over the countries that \
    report it for {year}, and ranked them from the highest."
    s!"Den Median {(deName id).gen} über die Länder gebildet, die Angaben für {year} melden, und \
      sie vom höchsten Wert an geordnet.")
    (some (formulaIn (← Calc.locale) "rank = 1 + countries with more" "Rang = 1 + Länder mit mehr"))
  let m ← Calc.need s!"a median of {id} in {year}" (median? (vals.map (·.2)))
  return { year, focus := (vals.find? (·.1 == focus)).map (·.2), median := m,
           rank := rank? vals focus, count := vals.size,
           missing := countries.filter fun c => !vals.any (·.1 == c) }

/-- The first year from which every country that reports spending on prevention for 2019 reports
it every year: the start of the comparison over time. -/
def preventionSince : Calc Nat := do
  let ys ← countries.filterMapM fun c => do
    let some s ← Calc.series? c preventionId | return none
    unless (s.annualValue? beforePandemic).isSome do return none
    -- the first year of the unbroken run of years that reaches 2019
    let mut y := beforePandemic
    while y > 0 && (s.annualValue? (y - 1)).isSome do y := y - 1
    return some y
  Calc.step (tr s!"Took the first year from which every country with spending on prevention for \
    {beforePandemic} reports it every year."
    s!"Das erste Jahr ausgewählt, ab dem jedes Land mit Präventionsausgaben für {beforePandemic} sie \
      in jedem Jahr meldet.")
    (some (formulaIn (← Calc.locale) "start = latest of the countries' first years"
      "Beginn = spätestes der ersten Jahre der Länder"))
  return ys.foldl max 0

/-- The years of the comparison over time, from `preventionSince` to Germany's latest year. -/
def preventionYears : Calc (Array Nat) := do
  let a ← preventionSince
  let b ← preventionYear
  return (List.range (b + 1 - a)).toArray.map (a + ·)

/-- The countries that do not report a series in some of the years given, with those years, as a
note. -/
def missingNote (id : String) (rows : Array YearComparison) : Calc Unit := do
  let gaps := countries.filterMap fun c =>
    let ys := (rows.filter (·.missing.contains c)).map (·.year)
    if ys.isEmpty then none else some (c, ys)
  let l ← Calc.locale
  unless gaps.isEmpty do
    Calc.note (tr s!"Without {indicatorName id} in some years, and left out of those years' medians \
      and ranks: {andList (gaps.map fun (c, ys) => s!"{nameOf c} ({yearRuns ys})")}."
      s!"In einigen Jahren ohne Angaben {withPrep "zu" (deName id).dat} und bei Median und Rang dieser Jahre \
        weggelassen: {andListIn l (gaps.map fun (c, ys) => s!"{proseName l c} ({yearRunsIn l ys})")}.")

/-- A country's name as it stands in a sentence: "the Netherlands". -/
def theName (c : String) : String := if c == "NL" then s!"the {nameOf c}" else nameOf c

/-- `theName` in the language; German writes "die Niederlande" only where the case asks, so the
name alone. -/
def theNameIn (l : Locale) (c : String) : String := if l == .en then theName c else nameIn l c

/-- The years Eurostat flags as a break in a series (flag `b`) from `lo` to `hi`, by country. -/
def seriesBreaks (id : String) (lo hi : Nat) : Calc (Array (String × Array Nat)) :=
  countries.filterMapM fun c => do
    let some s ← Calc.series? c id | return none
    let ys := (s.observations.filter fun o =>
      lo ≤ o.period.year && o.period.year ≤ hi && o.flag.any (·.contains 'b')).map (·.period.year)
    return if ys.isEmpty then none else some (c, ys)

/-- The breaks in a series from `lo` to `hi`, as a note. -/
def breakNote (id : String) (lo hi : Nat) : Calc Unit := do
  let bs ← seriesBreaks id lo hi
  let l ← Calc.locale
  Calc.step (tr s!"Listed the years Eurostat flags as a break in the series of {indicatorName id} \
    (flag b)."
    s!"Die Jahre aufgeführt, die Eurostat in der Reihe {(deName id).gen} als Bruch kennzeichnet \
      (Kennzeichen b).")
  unless bs.isEmpty do
    Calc.note (tr s!"Eurostat flags a break in the series of {indicatorName id}, where the way it is \
      counted changed, for {andList (bs.map fun (c, ys) => s!"{theName c} ({yearRuns ys})")}: \
      the years before and after are not counted alike."
      s!"Eurostat kennzeichnet einen Bruch in der Reihe {(deName id).gen}, wo sich die Zählweise \
        geändert hat, für {andListIn l (bs.map fun (c, ys) => s!"{proseName l c} ({yearRunsIn l ys})")}: \
        Die Jahre davor und danach sind nicht gleich gezählt.")

/-- Germany, the median and Germany's rank, year by year, in PPS per person and as a share of
health spending. -/
def preventionTable : Calc Figure := do
  let years ← preventionYears
  let pps ← years.mapM (compareIn preventionId)
  let share ← years.mapM (compareIn preventionShareId)
  missingNote preventionId pps
  breakNote preventionId (years[0]?.getD 0) (years.back?.getD 0)
  breakNote preventionShareId (years[0]?.getD 0) (years.back?.getD 0)
  citeGmeinder
  let l ← Calc.locale
  let num (v : Option Float) (d : Nat) : Cell := match v with
    | some v => { text := formatNumberIn l v d, value := some v }
    | none => { text := "–" }
  let rank (r : YearComparison) : Cell := match r.rank with
    | some k => { text := ofText l (toString k) r.count, value := some k.toFloat }
    | none => { text := ofText l "–" r.count }
  return {
    title := (tr "Germany's spending on prevention, year by year"
      "Die Präventionsausgaben Deutschlands, Jahr für Jahr").get l, kind := .table,
    columns := #["", ppsUnit l, "Median", rankColumn l,
      (tr "% of health spending" "% der Gesundheitsausgaben").get l, "Median", rankColumn l],
    cells := (pps.zip share).reverse.map fun (a, b) =>
      #[{ text := toString a.year, value := some a.year.toFloat }, num a.focus 0,
        num (some a.median) 0, rank a, num b.focus 2, num (some b.median) 2, rank b] }

/-- One of Germany's figures on prevention in a year: in PPS per person (`share` false) or as a
share of health spending, Germany's value, the median or its rank. -/
def preventionFigure (share : Bool) (year : Option Nat) (what : String) : Calc Quantity := do
  let y ← match year with | some y => pure y | none => preventionYear
  let id := if share then preventionShareId else preventionId
  let r ← compareIn id y
  breakNote id (← preventionSince) y
  let l ← Calc.locale
  let (d, unit) := if share then (1, "%") else (0, unitWord l " PPS")
  match what with
  | "focus" => return { value := ← Calc.need s!"{id} for {focus} in {y}" r.focus, decimals := d, unit }
  | "median" => return { value := r.median, decimals := d, unit }
  | _ =>
    let k ← Calc.need s!"a rank of {id} in {y}" r.rank
    return { value := k.toFloat, text := rankText l k r.count }

def beforePandemicText : Calc Quantity := do
  Calc.step (tr s!"Took {beforePandemic}, the last year before the pandemic."
    s!"{beforePandemic} ausgewählt, das letzte Jahr vor der Pandemie.")
  return { value := beforePandemic.toFloat, text := toString beforePandemic }

def preventionYearText : Calc Quantity := do
  let y ← preventionYear
  return { value := y.toFloat, text := toString y }

def prevFocus : Calc Quantity := preventionFigure false none "focus"
def prevMedian : Calc Quantity := preventionFigure false none "median"
def prevRank : Calc Quantity := preventionFigure false none "rank"
def prevShare : Calc Quantity := preventionFigure true none "focus"
def prevShareMedian : Calc Quantity := preventionFigure true none "median"
def prevShareRank : Calc Quantity := preventionFigure true none "rank"
def prevFocus2019 : Calc Quantity := preventionFigure false (some beforePandemic) "focus"
def prevMedian2019 : Calc Quantity := preventionFigure false (some beforePandemic) "median"
def prevRank2019 : Calc Quantity := preventionFigure false (some beforePandemic) "rank"
def prevShare2019 : Calc Quantity := preventionFigure true (some beforePandemic) "focus"
def prevShareMedian2019 : Calc Quantity := preventionFigure true (some beforePandemic) "median"
def prevShareRank2019 : Calc Quantity := preventionFigure true (some beforePandemic) "rank"

/-- The countries that spent more per person on prevention than Germany in a year, as a clause. -/
def preventionAbove (year : Option Nat) : Calc Quantity := do
  let y ← match year with | some y => pure y | none => preventionYear
  let vals ← valuesIn preventionId y
  let de ← Calc.need s!"prevention in {focus}" ((vals.find? (·.1 == focus)).map (·.2))
  let above := (vals.filter (·.2 > de)).qsort (·.2 > ·.2)
  let l ← Calc.locale
  Calc.step (tr s!"Took the countries that spent more per person on prevention than Germany in {y}."
    s!"Die Länder ausgewählt, die {y} je Einwohner mehr für Prävention ausgaben als Deutschland.")
    (some (formulaIn l "spending > Germany's spending" "Ausgaben > Ausgaben Deutschlands"))
  if l == .de then
    let text := match above.size with
      | 0 => s!"mehr als jedes andere der {vals.size} Länder"
      | 1 | 2 | 3 => s!"nur hinter {andListIn l (above.map (fun x => proseName l x.1 true))}"
      | n => s!"weniger als {countWordIn l n} Länder"
    return { value := above.size.toFloat, text }
  let text := match above.size with
    | 0 => s!"more than any other of the {vals.size} countries"
    | 1 | 2 | 3 => s!"behind only {andList (above.map (theName ·.1))}"
    | n => s!"less than {countWord n} countries"
  return { value := above.size.toFloat, text }

def prevAbove : Calc Quantity := preventionAbove none
def prevAbove2019 : Calc Quantity := preventionAbove (some beforePandemic)

/-- The countries whose series of spending on prevention per person Eurostat flags as broken in
the years of the comparison over time, as a sentence. -/
def prevBreaks : Calc Quantity := do
  let since ← preventionSince
  let bs ← seriesBreaks preventionId since (← preventionYear)
  let l ← Calc.locale
  Calc.step (tr s!"Listed the years from {since} that Eurostat flags as a break in the series of \
    spending on prevention per person (flag b)."
    s!"Die Jahre ab {since} aufgeführt, die Eurostat in der Reihe der Präventionsausgaben je \
      Einwohner als Bruch kennzeichnet (Kennzeichen b).")
  if l == .de then
    if bs.isEmpty then return { value := 0, text := s!"Seit {since} kennzeichnet Eurostat keinen \
      Bruch in diesen Reihen" }
    return { value := bs.size.toFloat, text := s!"Seit {since} kennzeichnet Eurostat einen Bruch in \
      der Reihe, wo sich die Zählweise geändert hat, für \
      {andListIn l (bs.map fun (c, ys) => s!"{proseName l c} ({yearRunsIn l ys})")}; die Jahre \
      davor und danach sind nicht gleich gezählt" }
  if bs.isEmpty then return { value := 0, text := s!"Since {since}, Eurostat flags no break in \
    these series" }
  return { value := bs.size.toFloat, text := s!"Since {since}, Eurostat flags a break in the \
    series, where the way it is counted changed, for {andList (bs.map fun (c, ys) => s!"{theName c} ({yearRuns ys})")}; \
    the years on either side are not counted alike" }

/-- Germany's rank in health spending per person in 2019, among the countries that report it. -/
def spendingRank2019 : Calc Quantity := do
  let r ← compareIn spendingId beforePandemic
  let k ← Calc.need s!"a rank in {beforePandemic}" r.rank
  return { value := k.toFloat, text := rankText (← Calc.locale) k r.count }

/-- The countries without spending on prevention in Germany's latest year, as a clause. -/
def prevMissing : Calc Quantity := do
  let y ← preventionYear
  let r ← compareIn preventionId y
  if (← Calc.locale) == .de then
    let text := if r.missing.isEmpty then s!"Jedes Land meldet {y}"
      else s!"{andListIn .de (r.missing.map (proseName .de))} {if r.missing.size == 1 then "hat" else "haben"} \
        noch keinen Wert für {y}"
    return { value := r.missing.size.toFloat, text }
  let text := if r.missing.isEmpty then s!"Every country reports {y}"
    else s!"{andList (r.missing.map fun c => nameOf c)} {if r.missing.size == 1 then "has" else "have"} \
      no figure for {y} yet"
  return { value := r.missing.size.toFloat, text }

/-- Germany's highest year of spending on prevention, with the amount and its share of health
spending. -/
def preventionPeakOf : Calc (Nat × Float × Float) := do
  let s ← Calc.series focus preventionId
  let o ← Calc.need "a peak" (s.observations.foldl (init := none) fun a o =>
    match a with | some (b : Observation) => if o.value > b.value then some o else a | none => some o)
  let y := o.period.year
  let sh ← Calc.need "a share" (← valueIn focus preventionShareId y)
  Calc.step (tr "Took the year of Germany's highest spending per person on prevention."
    "Das Jahr der höchsten Präventionsausgaben je Einwohner in Deutschland ausgewählt.")
  return (y, o.value, sh)

def prevPeak : Calc Quantity := do
  let (y, v, sh) ← preventionPeakOf
  if (← Calc.locale) == .de then
    return { value := v, text := s!"{formatNumberIn .de v 0} KKS je Einwohner im Jahr {y}, \
      {formatNumberIn .de sh 1} % der Gesundheitsausgaben" }
  return { value := v, text := s!"{formatNumber v 0} PPS per person in {y}, \
    {formatNumber sh 1}% of its health spending" }

/-- What Eurostat's memorandum items count for COVID-19 testing and vaccination in Germany in its
year of highest spending on prevention, against the rise of prevention since 2019. -/
def covidPart : Calc Quantity := do
  let (y, v, _) ← preventionPeakOf
  let t ← Calc.need "testing" (← valueIn focus "health-covid-testing-pps" y)
  let vac ← Calc.need "vaccination" (← valueIn focus "health-covid-vaccination-pps" y)
  let v0 ← Calc.need "prevention in 2019" (← valueIn focus preventionId beforePandemic)
  let l ← Calc.locale
  Calc.step (tr s!"Took Eurostat's memorandum items for COVID-19 testing and contact tracing and for \
    vaccination in Germany in {y}, and the rise of spending on prevention from {beforePandemic}."
    s!"Die nachrichtlichen Positionen von Eurostat für COVID-19-Tests und Kontaktnachverfolgung und \
      für Impfungen in Deutschland im Jahr {y} herangezogen und den Anstieg der Präventionsausgaben \
      seit {beforePandemic} berechnet.")
    (some (formulaIn l "rise = prevention − prevention in 2019"
      "Anstieg = Prävention − Prävention 2019"))
  if l == .de then
    let f (v : Float) := formatNumberIn .de v 0
    return { value := t + vac, text := s!"{f t} KKS je Einwohner für Tests und \
      Kontaktnachverfolgung und {f vac} für Impfungen, zusammen {f (t + vac)}, gegenüber einem \
      Anstieg der Präventionsausgaben um {f (v - v0)} seit {beforePandemic}" }
  return { value := t + vac, text := s!"{formatNumber t 0} PPS per person for testing and contact \
    tracing and {formatNumber vac 0} for vaccination, together {formatNumber (t + vac) 0}, against \
    a rise of spending on prevention by {formatNumber (v - v0) 0} since {beforePandemic}" }

/-- The real change of a series of Germany's from 2019 to its latest year, in percent: deflated by
consumer prices. -/
def realChange (id : String) : Calc Quantity := do
  let (_, t) ← Calc.need s!"{id} in real terms" (← Models.transformed focus id "real")
  let a ← Calc.need "2019" ((t.observations.find? (·.period.year == beforePandemic)).map (·.value))
  let b ← Calc.need "latest" t.observations.back?
  let l ← Calc.locale
  Calc.step (tr s!"Took the change from {beforePandemic} to {b.period.year} in real terms."
    s!"Die reale Veränderung von {beforePandemic} bis {b.period.year} berechnet.")
    (some (formulaIn l "change = (latest ÷ value of 2019 − 1) × 100"
      "Veränderung = (letzter Wert ÷ Wert von 2019 − 1) × 100"))
  let c := (b.value / a - 1) * 100
  return { value := c, decimals := 0, unit := "%",
           text := s!"{if c ≥ 0 then "+" else "−"}{formatNumberIn l c.abs 0}{unitIn l "%"}" }

def prevRealChange : Calc Quantity := realChange preventionNacId
def healthRealChange : Calc Quantity := realChange nacId

/-- The year of Germany's highest spending on prevention per person. -/
def prevPeakYear : Calc Quantity := do
  let (y, _, _) ← preventionPeakOf
  return { value := y.toFloat, text := toString y }

/-- Spending on prevention as a share of health spending since the start of the comparison over
time, for Germany, the high performers and the median. -/
def preventionOverTime : Calc Figure := do
  let years ← preventionYears
  let since ← preventionSince
  -- the high performers are chosen on each country's latest year; that note is not this figure's
  let notes := (← get).notes
  let perf ← performers
  modify fun t => { t with notes }
  let pys := perf.map (·.year)
  let (lo, hi) := (pys.foldl min (pys[0]?.getD 0), pys.foldl max 0)
  let l ← Calc.locale
  Calc.note (tr s!"The high performers are chosen on health spending and treatable mortality in each \
    country's latest year with both ({if lo == hi then toString lo else s!"{lo} to {hi}"}), and \
    shown here in every year."
    s!"Die leistungsstarken Länder werden nach Gesundheitsausgaben und behandelbarer Sterblichkeit \
      im letzten Jahr jedes Landes mit beiden Angaben ausgewählt \
      ({if lo == hi then toString lo else s!"{lo} bis {hi}"}) und hier in jedem Jahr gezeigt.")
  let cs := #[focus] ++ perf.map (·.country)
  let lines ← cs.zipIdx.filterMapM fun (c, i) => do
    return (← Calc.series? c preventionShareId).map fun s =>
      Line.ofSeries s (nameIn l c) (id := c) (since := since)
        (color := some (if c == focus then "--series" else s!"--cat-{i + 1}"))
  let rows ← years.mapM (compareIn preventionShareId)
  missingNote preventionShareId rows
  breakNote preventionShareId since (years.back?.getD 0)
  Calc.step (tr "Drew the share for Germany and the high performers as published, and the median of \
    the countries that report it, year by year."
    "Den Anteil für Deutschland und die leistungsstarken Länder wie veröffentlicht gezeichnet, und \
      den Median der Länder, die ihn melden, Jahr für Jahr.")
  let medianPoints : Array LinePoint := rows.map fun r =>
    { t := r.year.toFloat + 0.5, v := r.median, period := toString r.year }
  let median : Line :=
    { id := "median", name := "Median", kind := .trend, points := medianPoints }
  return { title := (tr "Prevention as a share of health spending"
             "Prävention als Anteil an den Gesundheitsausgaben").get l, kind := .line, decimals := 2,
           yUnit := (tr "% of health spending" "% der Gesundheitsausgaben").get l,
           lines := lines.push median }

/-- The sub-functions of prevention, with the series of each and a colour. The sixth, preparing
for disasters and emergencies (HC.6.6), is not reported by Germany and is left in what is not
split. -/
def preventionParts : Array (String × Array String × String) := #[
  ("Information and education", #["health-prevention-information-pps"], "--cat-1"),
  ("Immunisation", #["health-prevention-immunisation-pps"], "--cat-2"),
  ("Early disease detection", #["health-prevention-detection-pps"], "--cat-3"),
  ("Healthy condition monitoring", #["health-prevention-monitoring-pps"], "--cat-4"),
  ("Surveillance and disease control", #["health-prevention-surveillance-pps"], "--cat-5")]

/-- Who pays for prevention: the financing schemes, with the series of each and a colour. -/
def preventionPayers : Array (String × Array String × String) := #[
  ("Government", #["health-prevention-government-pps"], "--cat-1"),
  ("Compulsory insurance", #["health-prevention-insurance-pps"], "--cat-2"),
  ("Employers", #["health-prevention-enterprises-pps"], "--cat-3"),
  ("Households", #["health-prevention-households-pps"], "--cat-4")]

/-- Each country's spending on prevention in a year, split into the parts: the total, each part
(`none` where not reported) and the rest. -/
def preventionSplits (parts : Array (String × Array String × String)) (year : Nat) (what : String) :
    Calc (Array (String × Float × Array (Option Float) × Float)) := do
  let rows ← countries.filterMapM fun c => do
    let some total ← valueIn c preventionId year | return none
    let vals ← parts.mapM fun (_, ids, _) => ids.mapM (valueIn c · year)
    let (items, rest) := breakdown total vals
    return some (c, total, items, rest)
  Calc.step (tr s!"Split each country's spending per person on prevention in {year} by {what}; what \
    the parts leave is shown as not split."
    s!"Die Präventionsausgaben je Einwohner jedes Landes im Jahr {year} nach \
      {if what == "programme" then "Art des Programms" else "Finanzierungssystem"} aufgeteilt; \
      was die Teile übrig lassen, ist als nicht aufgeteilt gezeigt.")
    (some (formulaIn (← Calc.locale) "not split = total − Σ parts" "nicht aufgeteilt = Summe − Σ Teile"))
  return rows

/-- Spending on prevention by the parts given, stacked, in a year. -/
def preventionStacked (title : LText) (parts : Array (String × Array String × String))
    (year : Nat) (what restName : String) : Calc Figure := do
  let l ← Calc.locale
  let rows ← preventionSplits parts year what
  citeGmeinder
  let none' := rows.filter fun (_, _, items, _) => items.all Option.isNone
  let absent := countries.filter fun c => !rows.any (·.1 == c)
  unless absent.isEmpty do
    Calc.note (tr s!"Without spending on prevention for {year}: {andList (absent.map nameOf)}."
      s!"Ohne Präventionsausgaben für {year}: {andListIn l (absent.map (proseName l))}.")
  unless none'.isEmpty do
    Calc.note (tr s!"Reporting no split by {what} for {year}, and so shown as not split: \
      {andList (none'.map (nameOf ·.1))}."
      s!"Ohne Aufteilung nach {if what == "programme" then "Art des Programms" else "Finanzierungssystem"} \
        für {year} und daher als nicht aufgeteilt gezeigt: {andListIn l (none'.map (proseName l ·.1))}.")
  let rows := rows.qsort (·.2.1 > ·.2.1)
  return {
    title := title.get l, kind := .bars, decimals := 0, xUnit := ppsUnit l,
    segments := (parts.map fun (n, _, col) => ({ name := partLabel l n, color := col } : Segment)).push
      { name := partLabel l restName, color := "--marker" },
    rows := rows.map fun (c, total, items, rest) =>
      { id := c, label := nameIn l c, values := (items.map (·.getD 0)).push rest,
        emphasis := c == focus, note := some s!"{formatNumberIn l total 0} ({year})" } }

def preventionByPart : Calc Figure := do
  preventionStacked (tr "What prevention pays for, before the pandemic"
    "Wofür die Präventionsausgaben verwendet werden, vor der Pandemie") preventionParts
    beforePandemic "programme" "Not split"

def preventionByPartLatest : Calc Figure := do
  preventionStacked (tr "What prevention pays for, latest year"
    "Wofür die Präventionsausgaben verwendet werden, im letzten Jahr") preventionParts
    (← preventionYear) "programme" "Not split"

def preventionByPayer : Calc Figure := do
  preventionStacked (tr "Who pays for prevention" "Wer die Prävention bezahlt") preventionPayers
    (← preventionYear) "financing scheme" "Voluntary insurance, charities and other"

/-- Germany and the median of one part of prevention in a year, over the countries that report
it; and Germany's rank among them. -/
def partIn (parts : Array (String × Array String × String)) (name : String) (year : Nat)
    (what : String) : Calc (Option Float × Float × Option Nat × Nat) := do
  let rows ← preventionSplits parts year what
  let some i := parts.findIdx? (·.1 == name) | throw s!"no part {name}"
  let vals := rows.filterMap fun (c, _, items, _) => (items[i]?.join).map (c, ·)
  Calc.uses Models.median (tr s!"Took the median of {name.toLower} over the countries that report it."
    s!"Den Median für {partProse .de name} über die Länder gebildet, die Angaben dazu melden.")
  let m ← Calc.need s!"a median of {name}" (median? (vals.map (·.2)))
  return ((vals.find? (·.1 == focus)).map (·.2), m, rank? vals focus, vals.size)

/-- Germany against the median on each part of prevention, in 2019 and the latest year. -/
def preventionPartTable : Calc Figure := do
  let y ← preventionYear
  let rows ← preventionParts.mapM fun (n, _, _) => do
    return (n, ← partIn preventionParts n beforePandemic "programme",
      ← partIn preventionParts n y "programme")
  let l ← Calc.locale
  let num (v : Option Float) : Cell := match v with
    | some v => { text := formatNumberIn l v 1, value := some v }
    | none => { text := "–" }
  let rank (k : Option Nat) (n : Nat) : Cell := match k with
    | some k => { text := ofText l (toString k) n, value := some k.toFloat }
    | none => { text := ofText l "–" n }
  return {
    title := (tr "Germany and the median on each kind of prevention"
      "Deutschland und der Median bei jeder Art der Prävention").get l, kind := .table,
    columns := #["", s!"{nameIn l focus}, {beforePandemic}", "Median", rankColumn l,
      s!"{nameIn l focus}, {y}", "Median", rankColumn l],
    cells := rows.map fun (n, (a, m, k, c), (b, m', k', c')) =>
      #[{ text := partLabel l n }, num a, num (some m), rank k c, num b, num (some m'), rank k' c'] }

/-- The parts of prevention on which Germany spent more than the median in 2019, the largest gap
first, as prose with the amounts. -/
def partsAboveMedian : Calc Quantity := do
  let rows ← preventionParts.filterMapM fun (n, _, _) => do
    let (v, m, _, _) ← partIn preventionParts n beforePandemic "programme"
    return v.bind fun v => if v > m then some (n, v, m) else none
  let l ← Calc.locale
  Calc.step (tr "Took the kinds of prevention on which Germany spent more than the median, the largest \
    gap first." "Die Arten der Prävention ausgewählt, für die Deutschland mehr ausgab als der Median, \
      den größten Abstand zuerst.")
    (some (formulaIn l "gap = Germany − median > 0" "Abstand = Deutschland − Median > 0"))
  let rows := rows.qsort fun a b => a.2.1 - a.2.2 > b.2.1 - b.2.2
  return { value := rows.size.toFloat,
           text := if l == .en then andList (rows.map fun (n, v, m) =>
               s!"{n.toLower} ({formatNumber v 0} PPS against {formatNumber m 0})")
             else andListIn l (rows.map fun (n, v, m) =>
               s!"{partProse l n} ({formatNumberIn l v 0} KKS gegenüber {formatNumberIn l m 0})") "" }

/-- The kinds of prevention that grew most in Germany from 2019 to a year, the `n` largest rises
first, as prose with the amounts. -/
def partGrowthTo (y : Nat) (n : Nat) : Calc Quantity := do
  let rows ← preventionParts.filterMapM fun (name, ids, _) => do
    let some id := ids[0]? | return none
    let some a ← valueIn focus id beforePandemic | return none
    let some b ← valueIn focus id y | return none
    return some (name, a, b)
  let l ← Calc.locale
  Calc.step (tr s!"Took the change of each kind of prevention in Germany from {beforePandemic} to {y}, \
    and the largest."
    s!"Die Veränderung jeder Art der Prävention in Deutschland von {beforePandemic} bis {y} \
      berechnet und die größte ausgewählt.")
    (some (formulaIn l "change = value in the year − value of 2019"
      "Veränderung = Wert im Jahr − Wert von 2019"))
  let top := (rows.qsort fun a b => a.2.2 - a.2.1 > b.2.2 - b.2.1).extract 0 n
  if top.isEmpty then throw "no kinds of prevention"
  if l == .de then
    return { value := top.size.toFloat,
             text := andListIn l (top.map fun (name, a, b) => s!"{partProse l name} (von \
               {formatNumberIn l a 0} auf {formatNumberIn l b 0} KKS je Einwohner)") "" }
  return { value := top.size.toFloat,
           text := andList (top.map fun (name, a, b) => s!"{name.toLower} (from \
             {formatNumber a 0} to {formatNumber b 0} PPS per person)") }

def partGrowth : Calc Quantity := do partGrowthTo (← preventionYear) 1
def partGrowthPeak : Calc Quantity := do partGrowthTo (← preventionPeakOf).1 2

/-- A payer's share of Germany's spending on prevention in a year, in percent. -/
def payerShare (name : String) (year : Option Nat) : Calc Quantity := do
  let y ← match year with | some y => pure y | none => preventionYear
  let rows ← preventionSplits preventionPayers y "financing scheme"
  let some i := preventionPayers.findIdx? (·.1 == name) | throw s!"no payer {name}"
  let (_, total, items, _) ← Calc.need focus (rows.find? (·.1 == focus))
  let v ← Calc.need s!"{name} in {focus}" (items[i]?.join)
  let (payerDe, paidDe) := match name with
    | "Government" => ("der Staat", "zahlte")
    | "Compulsory insurance" => ("die Pflichtversicherung", "zahlte")
    | "Employers" => ("die Arbeitgeber", "zahlten")
    | _ => ("die Haushalte", "zahlten")
  Calc.step (tr s!"Divided what {name.toLower} paid for prevention in Germany by all its spending on \
    prevention, {y}."
    s!"Was {payerDe} in Deutschland für Prävention {paidDe}, durch alle Präventionsausgaben \
      Deutschlands geteilt, {y}.")
    (some (formulaIn (← Calc.locale) "share = payer ÷ prevention × 100"
      "Anteil = Zahler ÷ Prävention × 100"))
  return { value := v / total * 100, decimals := 0, unit := "%" }

def insuranceShare : Calc Quantity := payerShare "Compulsory insurance" none
def insuranceShare2019 : Calc Quantity := payerShare "Compulsory insurance" (some beforePandemic)
def governmentShare : Calc Quantity := payerShare "Government" none
def governmentShare2019 : Calc Quantity := payerShare "Government" (some beforePandemic)
def employerShare : Calc Quantity := payerShare "Employers" none

/-- Below this share of spending on prevention, in percent, employers count as paying (almost)
nothing. -/
def nearZeroShare : Float := 1

/-- The median share of employers in spending on prevention, over the countries that report it,
and the countries where it is highest. -/
def employerShareMedian : Calc Quantity := do
  let y ← preventionYear
  let rows ← preventionSplits preventionPayers y "financing scheme"
  let some i := preventionPayers.findIdx? (·.1 == "Employers") | throw "no employers"
  let shares := rows.filterMap fun (c, total, items, _) =>
    (items[i]?.join).map fun v => (c, v / total * 100)
  let l ← Calc.locale
  Calc.uses Models.median (tr "Took the median of employers' share of spending on prevention over the \
    countries that report it."
    "Den Median des Anteils der Arbeitgeber an den Präventionsausgaben über die Länder gebildet, \
      die ihn melden.")
    (some (formulaIn l "share = employers ÷ prevention × 100" "Anteil = Arbeitgeber ÷ Prävention × 100"))
  let m ← Calc.need "a median" (median? (shares.map (·.2)))
  let top := ((shares.qsort (·.2 > ·.2)).extract 0 3).map fun (c, v) =>
    s!"{nameOf c} ({formatNumber v 0}%)"
  -- countries that report (almost) nothing from employers probably lack the data (Gmeinder et al.,
  -- paragraph 40), so the median is also given without them
  let (few, rest) := shares.partition (·.2 < nearZeroShare)
  Calc.uses Models.median (tr s!"Took the median again without the countries where employers paid \
    less than {formatNumber nearZeroShare 0}% of spending on prevention."
    s!"Den Median noch einmal ohne die Länder gebildet, in denen die Arbeitgeber weniger als \
      {formatNumberIn .de nearZeroShare 0} % der Präventionsausgaben zahlten.")
  if l == .de then
    let top := ((shares.qsort (·.2 > ·.2)).extract 0 3).map fun (c, v) =>
      s!"{proseName l c} ({formatNumberIn l v 0} %)"
    let none' := if few.all (·.2 == 0) then "keine" else "fast keine"
    let without := if few.isEmpty || rest.isEmpty then "" else
      s!" ({formatNumberIn l ((median? (rest.map (·.2))).getD m) 0} % ohne \
        {andListIn l (few.map (proseName l ·.1))}, die {none'} melden)"
    return { value := m, decimals := 0, unit := "%",
             text := s!"{formatNumberIn l m 0} %{without}, am höchsten in {andListIn l top}" }
  let none' := if few.all (·.2 == 0) then "none" else "almost none"
  let without := if few.isEmpty || rest.isEmpty then "" else
    s!" ({formatNumber ((median? (rest.map (·.2))).getD m) 0}% without \
      {andList (few.map (nameOf ·.1))}, which report {none'})"
  return { value := m, decimals := 0, unit := "%",
           text := s!"{formatNumber m 0}%{without}, and most in {andList top}" }

/-- Germany's government's share of spending on prevention in its year of highest spending. -/
def governmentSharePeak : Calc Quantity := do
  let (y, _, _) ← preventionPeakOf
  let q ← payerShare "Government" (some y)
  if (← Calc.locale) == .de then return { q with text := s!"{formatNumberIn .de q.value 0} % im Jahr {y}" }
  return { q with text := s!"{formatNumber q.value 0}% in {y}" }

/-! ### Prevention and outcomes -/

/-- Each country's spending on prevention and an outcome in 2019, in PPS per person, as a share
of the average wage, or as a share of health spending (`share`). -/
def preventionPoints (outcomeId : String) (lens : Lens) (share := false) :
    Calc (Array Point) := do
  let y := beforePandemic
  let mut pts : Array Point := #[]
  let mut missing : Array String := #[]
  for c in countries do
    let o ← valueIn c outcomeId y
    let s ← if share then valueIn c preventionShareId y else match lens with
      | .pps => valueIn c preventionId y
      | .wages => do
        let nac ← valueIn c preventionNacId y
        let wage ← valueIn c wageId y
        pure (match nac, wage with | some n, some w => some (wageShare n w) | _, _ => none)
    match s, o with
    | some s, some o =>
      if s > 0 then
        pts := pts.push { country := c, year := y, spending := s, outcome := o }
      else missing := missing.push c
    | _, _ => missing := missing.push c
  let outcome := indicatorName outcomeId
  let l ← Calc.locale
  Calc.step (tr s!"Took each country's spending on prevention {if share then "as a share of its health \
    spending" else if lens == .pps then "per person, in purchasing power standards" else "per \
    person as a share of the average annual wage, both in national currency"}, and its \
    {outcome}, both in {y}, the last year before the pandemic."
    s!"Für jedes Land die Präventionsausgaben {if share then "als Anteil an seinen \
      Gesundheitsausgaben" else if lens == .pps then "je Einwohner in Kaufkraftstandards" else "je \
      Einwohner als Anteil am durchschnittlichen Jahreslohn, beide in Landeswährung,"} und \
      {(deName outcomeId).acc} herangezogen, beide im Jahr {y}, dem letzten Jahr vor der Pandemie.")
  if lens == .wages && !share then
    Calc.uses Models.spendingInWages (tr "Divided spending on prevention per person by the average \
      annual wage per full-time employee, both in national currency, in the same year."
      "Die Präventionsausgaben je Einwohner durch den durchschnittlichen Jahreslohn je \
        Vollzeitbeschäftigten geteilt, beide in Landeswährung und im selben Jahr.")
      (some (formulaIn l "prevention in wages = prevention per person ÷ average annual wage × 100"
        "Prävention in Löhnen = Prävention je Einwohner ÷ durchschnittlicher Jahreslohn × 100"))
  unless missing.isEmpty do
    Calc.note (tr s!"Without both figures for {y}: {andList (missing.map nameOf)}."
      s!"Ohne beide Angaben für {y}: {andListIn l (missing.map (proseName l))}.")
  breakNote (if share then preventionShareId else if lens == .pps then preventionId
    else preventionNacId) (← preventionSince) y
  return pts

def preventionScatter (title : LText) (outcomeId : String) (lowerIsBetter : Bool) (lens : Lens) :
    Calc Figure := do
  let l ← Calc.locale
  let pts ← preventionPoints outcomeId lens
  let (unit, d) := if lens == .pps then
      ((tr "spending on prevention per person, PPS" "Präventionsausgaben je Einwohner, KKS").get l, 0)
    else ((tr "spending on prevention per person, % of the average annual wage"
      "Präventionsausgaben je Einwohner, % des durchschnittlichen Jahreslohns").get l, 2)
  let describe (v : Float) := match l with
    | .en => if lens == .pps then s!"{formatNumber v 0} PPS per person"
      else s!"{formatNumber v 2}% of the average wage per person"
    | .de => if lens == .pps then s!"{formatNumberIn l v 0} KKS je Einwohner"
      else s!"{formatNumberIn l v 2} % des Durchschnittslohns je Einwohner"
  outcomeScatter (title.get l) pts outcomeId lowerIsBetter unit d describe
    (tr "spending on prevention" "Präventionsausgaben")

def preventionMortality : Calc Figure :=
  preventionScatter (tr "Prevention and preventable mortality, 2019"
    "Prävention und durch Prävention vermeidbare Sterblichkeit, 2019") "preventable-mortality" true .pps

def preventionMortalityWages : Calc Figure :=
  preventionScatter (tr "Prevention in wages and preventable mortality, 2019"
    "Prävention in Löhnen und durch Prävention vermeidbare Sterblichkeit, 2019")
    "preventable-mortality" true .wages

def preventionHealthyYears : Calc Figure :=
  preventionScatter (tr "Prevention and healthy life years at birth, 2019"
    "Prävention und gesunde Lebensjahre bei Geburt, 2019") "healthy-life-years" false .pps

/-- The fit of preventable mortality on spending on prevention in 2019. -/
def preventionFit (lens : Lens) (share := false) : Calc (Array Point × Stats.LinearFit) := do
  let pts ← preventionPoints "preventable-mortality" lens share
  let f ← Calc.need "a regression line" (fit? pts)
  Calc.uses Models.healthRegression (tr "Fitted preventable mortality against the logarithm of spending \
    on prevention by least squares."
    "Eine Regressionsgerade der durch Prävention vermeidbaren Sterblichkeit auf den Logarithmus der \
      Präventionsausgaben nach der Methode der kleinsten Quadrate angepasst.")
    (some (formulaIn (← Calc.locale) "mortality = a + b · ln(prevention) + residual"
      "Sterblichkeit = a + b · ln(Prävention) + Residuum"))
  return (pts, f)

/-- R², the p-value and the number of countries of a fit, as prose. -/
def fitText (f : Stats.LinearFit) (l : Locale := .en) : String :=
  let p := f.slopePValue
  match l with
  | .en => s!"R² = {formatNumber f.r2 2}, {if p < 0.001 then "p < 0.001" else s!"p = {formatNumber p 3}"}, \
    {f.n} countries"
  | .de => s!"R² = {formatNumberIn l f.r2 2}, \
    {if p < 0.001 then "p < 0,001" else s!"p = {formatNumberIn l p 3}"}, {f.n} Länder"

def prevFitPps : Calc Quantity := do
  let (_, f) ← preventionFit .pps
  return { value := f.r2, text := fitText f (← Calc.locale) }

/-- The line in wages against the line in PPS: weaker or stronger, with both fits. -/
def prevFitWages : Calc Quantity := do
  let (_, f) ← preventionFit .wages
  let (_, g) ← preventionFit .pps
  let l ← Calc.locale
  Calc.step (tr "Compared R² of the line in wages with that of the line in PPS."
    "R² der Geraden in Löhnen mit dem der Geraden in KKS verglichen.")
  if l == .de then
    return { value := f.r2, text := s!"{if f.r2 < g.r2 then "schwächer" else "stärker"} \
      ({fitText f l}, gegenüber R² = {formatNumberIn l g.r2 2} in KKS)" }
  return { value := f.r2, text := s!"{if f.r2 < g.r2 then "weaker" else "stronger"} \
    ({fitText f}, against R² = {formatNumber g.r2 2} in PPS)" }

/-- The line of preventable mortality on spending on prevention as a share of health spending, as
a clause on how much of the spread it explains. -/
def prevFitShare : Calc Quantity := do
  let (_, f) ← preventionFit .pps (share := true)
  let l ← Calc.locale
  Calc.step (tr "Described R² below 0.05 as almost none of the spread, below 0.25 as little."
    "R² unter 0,05 als fast nichts von der Streuung beschrieben, unter 0,25 als wenig.")
  if l == .de then
    let how := if f.r2 < 0.05 then "fast nichts" else if f.r2 < 0.25 then "wenig" else "viel"
    return { value := f.r2, text := s!"erklärt {how} von der Streuung ({fitText f l})" }
  let how := if f.r2 < 0.05 then "almost none" else if f.r2 < 0.25 then "little" else "much"
  return { value := f.r2, text := s!"explains {how} of the spread ({fitText f})" }

/-- The sign of the slope of a fit: whether more spending goes with lower mortality. -/
def slopeWord (f : Stats.LinearFit) : String :=
  if f.slope < 0 then "lower" else "higher"

def prevSlopePps : Calc Quantity := do
  let (_, f) ← preventionFit .pps
  Calc.uses Models.healthRegression (tr "Took the slope of the line times ln 2: the change in \
    preventable mortality when spending on prevention doubles."
    "Die Steigung der Geraden mal ln 2 berechnet: die Änderung der durch Prävention vermeidbaren \
      Sterblichkeit, wenn sich die Präventionsausgaben verdoppeln.") (some "b · ln 2")
  if (← Calc.locale) == .de then
    return { value := f.slope * Float.log 2, text := s!"einer \
      {if f.slope < 0 then "niedrigeren" else "höheren"} durch Prävention vermeidbaren \
      Sterblichkeit einher, um {formatNumberIn .de (f.slope * Float.log 2).abs 0} Todesfälle je \
      100.000" }
  return { value := f.slope * Float.log 2, text := s!"{slopeWord f} preventable mortality, by \
    {formatNumber (f.slope * Float.log 2).abs 0} deaths per 100,000" }

def prevSlopeShare : Calc Quantity := do
  let (_, f) ← preventionFit .pps (share := true)
  if (← Calc.locale) == .de then
    return { value := f.slope, text := if f.slope < 0 then "niedrigerer" else "höherer" }
  return { value := f.slope, text := slopeWord f }

/-- The share of the spread in preventable mortality in 2019 that health spending as a whole
explains, among the same countries as spending on prevention. -/
def totalSpendingFit : Calc Quantity := do
  let (pts, _) ← preventionFit .pps
  let tot ← pts.filterMapM fun p => do
    return (← valueIn p.country spendingId beforePandemic).map fun s => { p with spending := s }
  let f ← Calc.need "a regression line" (fit? tot)
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Fitted preventable mortality in 2019 against the logarithm of \
    all health spending per person in PPS, for the same countries."
    "Eine Regressionsgerade der durch Prävention vermeidbaren Sterblichkeit 2019 auf den Logarithmus \
      aller Gesundheitsausgaben je Einwohner in KKS angepasst, für dieselben Länder.")
    (some (formulaIn l "mortality = a + b · ln(health spending) + residual"
      "Sterblichkeit = a + b · ln(Gesundheitsausgaben) + Residuum"))
  let (_, g) ← preventionFit .pps
  if l == .de then
    return { value := f.r2, text := s!"{if f.r2 > g.r2 then "mehr" else "weniger"} von der Streuung \
      der durch Prävention vermeidbaren Sterblichkeit als die Präventionsausgaben: {fitText f l}, \
      gegenüber R² = {formatNumberIn l g.r2 2}" }
  return { value := f.r2, text := s!"{if f.r2 > g.r2 then "more" else "less"} of the spread of \
    preventable mortality than spending on prevention does: {fitText f}, against R² = \
    {formatNumber g.r2 2}" }

/-- How closely spending on prevention follows health spending as a whole across countries in
2019: R² of the logarithms. -/
def preventionWithTotal : Calc Quantity := do
  let (pts, _) ← preventionFit .pps
  let xy ← pts.filterMapM fun p => do
    return (← valueIn p.country spendingId beforePandemic).map fun s =>
      (Float.log s, Float.log p.spending)
  let f ← Calc.need "a regression line" (Stats.ols? xy)
  Calc.step (tr "Fitted the logarithm of spending on prevention against the logarithm of all health \
    spending per person, both in PPS, in 2019."
    "Eine Regressionsgerade des Logarithmus der Präventionsausgaben auf den Logarithmus aller \
      Gesundheitsausgaben je Einwohner angepasst, beide in KKS, 2019.")
    (some (formulaIn (← Calc.locale) "ln(prevention) = a + b · ln(health spending)"
      "ln(Prävention) = a + b · ln(Gesundheitsausgaben)"))
  return { value := f.r2 * 100, decimals := 0, unit := "%" }

/-- Preventable mortality in 2019 against the logarithms of health spending as a whole and of
spending on prevention, both per person in PPS in `year`: the fit on both, and the lines of each
alone, for the countries with all three. -/
def preventionWithinTotal (year : Nat) :
    Calc (Stats.PlaneFit × Stats.LinearFit × Stats.LinearFit) := do
  let mut rows : Array (Float × Float × Float) := #[]
  for c in countries do
    let o ← valueIn c "preventable-mortality" beforePandemic
    let t ← valueIn c spendingId year
    let v ← valueIn c preventionId year
    if let (some o, some t, some v) := (o, t, v) then
      if t > 0 && v > 0 then rows := rows.push (Float.log t, Float.log v, o)
  breakNote preventionId (← preventionSince) year
  Calc.uses Models.healthRegression (tr s!"Fitted preventable mortality in {beforePandemic} against \
    the logarithms of health spending as a whole and of spending on prevention, both per person \
    in PPS in {year}, by least squares, for the countries with all three; and against each alone."
    s!"Die durch Prävention vermeidbare Sterblichkeit {beforePandemic} nach der Methode der \
      kleinsten Quadrate auf die Logarithmen der gesamten Gesundheitsausgaben und der \
      Präventionsausgaben regressiert, beide je Einwohner in KKS im Jahr {year}, für die Länder \
      mit allen drei Angaben; und auf jede allein.")
    (some (formulaIn (← Calc.locale)
      "mortality = a + b₁ · ln(health spending) + b₂ · ln(prevention) + residual"
      "Sterblichkeit = a + b₁ · ln(Gesundheitsausgaben) + b₂ · ln(Prävention) + Residuum"))
  let f ← Calc.need "a fit on both" (Stats.ols2? rows)
  let total ← Calc.need "a line" (Stats.ols? (rows.map fun (t, _, o) => (t, o)))
  let prev ← Calc.need "a line" (Stats.ols? (rows.map fun (_, v, o) => (v, o)))
  return (f, total, prev)

/-- The slope of spending on prevention, health spending held fixed, as a clause: the change in
preventable mortality when it doubles, and its p-value. -/
def heldFixedText (f : Stats.PlaneFit) (l : Locale := .en) : String :=
  let p := f.pValue2
  match l with
  | .en => s!"{if f.slope2 < 0 then "lower" else "higher"} preventable mortality, by \
    {formatNumber (f.slope2 * Float.log 2).abs 0} deaths per 100,000 when it doubles \
    ({if p < 0.001 then "p < 0.001" else s!"p = {formatNumber p 2}"}, {f.n} countries)"
  | .de => s!"einer {if f.slope2 < 0 then "niedrigeren" else "höheren"} durch Prävention \
    vermeidbaren Sterblichkeit einher, um {formatNumberIn l (f.slope2 * Float.log 2).abs 0} \
    Todesfälle je 100.000 bei einer Verdopplung \
    ({if p < 0.001 then "p < 0,001" else s!"p = {formatNumberIn l p 2}"}, {f.n} Länder)"

/-- Whether the association of spending on prevention with preventable mortality in 2019 is that
of health spending as a whole: the slope of prevention with health spending held fixed. -/
def prevPartialFit : Calc Quantity := do
  let (f, total, _) ← preventionWithinTotal beforePandemic
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took the slope of prevention times ln 2, health spending held \
    fixed; described the association as largely that of health spending as a whole if its \
    p-value is 0.05 or more."
    "Die Steigung der Prävention mal ln 2 berechnet, bei festgehaltenen Gesundheitsausgaben; den \
      Zusammenhang als weitgehend den der gesamten Gesundheitsausgaben beschrieben, wenn ihr \
      p-Wert 0,05 oder mehr beträgt.") (some "b₂ · ln 2")
  if l == .de then
    let how := if f.pValue2 ≥ 0.05 then "weitgehend" else "nur zum Teil"
    return { value := f.slope2 * Float.log 2, text := s!"{how} derjenige der gesamten \
      Gesundheitsausgaben: Bei festgehaltenen Gesundheitsausgaben gehen höhere Präventionsausgaben \
      mit {heldFixedText f l}, und beide zusammen erklären R² = {formatNumberIn l f.r2 2} der \
      Streuung der durch Prävention vermeidbaren Sterblichkeit, gegenüber \
      {formatNumberIn l total.r2 2} für die Gesundheitsausgaben allein" }
  let how := if f.pValue2 ≥ 0.05 then "largely" else "only in part"
  return { value := f.slope2 * Float.log 2, text := s!"{how} that of health spending as a whole: with health spending held fixed, more \
    spending on prevention goes with {heldFixedText f}, and the two together explain R² = \
    {formatNumber f.r2 2} of the spread of preventable mortality, against \
    {formatNumber total.r2 2} for health spending alone" }

/-- The years between spending on prevention and the mortality it is set against, in the check
of the lag. -/
def lagYears : Nat := 5

/-- Spending on prevention `lagYears` before 2019 against preventable mortality in 2019: the line,
and the slope with health spending of that year held fixed, as a clause. -/
def prevLagFit : Calc Quantity := do
  let y := beforePandemic - lagYears
  let (f, _, prev) ← preventionWithinTotal y
  let (_, same) ← preventionFit .pps
  let l ← Calc.locale
  Calc.step (tr s!"Compared R² of the line on spending of {y} with that on spending of \
    {beforePandemic}."
    s!"R² der Geraden auf die Ausgaben von {y} mit dem der Geraden auf die Ausgaben von \
      {beforePandemic} verglichen.")
  if l == .de then
    return { value := prev.r2, text := s!"Den Präventionsausgaben von {y} gegenübergestellt, \
      {countWordIn l lagYears} Jahre früher, folgt die durch Prävention vermeidbare Sterblichkeit \
      von {beforePandemic} der Geraden {if prev.r2 > same.r2 then "enger" else "weniger eng"} \
      ({fitText prev l}, gegenüber R² = {formatNumberIn l same.r2 2} für dasselbe Jahr); doch bei \
      festgehaltenen Gesundheitsausgaben von {y} gehen höhere Präventionsausgaben mit \
      {heldFixedText f l}" }
  return { value := prev.r2, text := s!"set against spending on prevention in {y}, \
    {countWord lagYears} years earlier, preventable mortality in {beforePandemic} follows the \
    line {if prev.r2 > same.r2 then "more" else "less"} closely ({fitText prev}, against \
    R² = {formatNumber same.r2 2} for the same year); but with health spending of {y} held \
    fixed, more spending on prevention goes with {heldFixedText f}" }

def prevFocusResidual : Calc Quantity := do
  let (pts, f) ← preventionFit .pps
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took Germany's preventable mortality less the value of the \
    line at its spending on prevention."
    "Die durch Prävention vermeidbare Sterblichkeit Deutschlands abzüglich des Werts der Geraden bei \
      seinen Präventionsausgaben berechnet.")
    (some (formulaIn l "residual = mortality − (a + b · ln(prevention))"
      "Residuum = Sterblichkeit − (a + b · ln(Prävention))"))
  return lineSide (residual f p) l

def prevFocusResidualWages : Calc Quantity := do
  let (pts, f) ← preventionFit .wages
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took Germany's preventable mortality less the value of the \
    line at its spending on prevention in wages."
    "Die durch Prävention vermeidbare Sterblichkeit Deutschlands abzüglich des Werts der Geraden bei \
      seinen Präventionsausgaben in Löhnen berechnet.")
    (some (formulaIn l "residual = mortality − (a + b · ln(prevention))"
      "Residuum = Sterblichkeit − (a + b · ln(Prävention))"))
  return lineSide (residual f p) l

/-- Germany's preventable mortality in 2019, the median and its rank from the best, among the
countries of the comparison with spending on prevention. -/
def prevMortality (what : String) : Calc Quantity := do
  let (pts, _) ← preventionFit .pps
  Calc.uses Models.median (tr "Took the median of preventable mortality in 2019 over the countries \
    compared, and ranked them from the lowest."
    "Den Median der durch Prävention vermeidbaren Sterblichkeit 2019 über die verglichenen Länder \
      gebildet und sie vom niedrigsten Wert an geordnet.")
    (some (formulaIn (← Calc.locale) "rank = 1 + countries with lower mortality"
      "Rang = 1 + Länder mit niedrigerer Sterblichkeit"))
  let p ← Calc.need focus (pts.find? (·.country == focus))
  match what with
  | "focus" => return { value := p.outcome, decimals := 0 }
  | "median" => return { value := ← Calc.need "a median" (median? (pts.map (·.outcome))), decimals := 0 }
  | _ =>
    let k ← Calc.need "a rank" (rank? (pts.map fun q => (q.country, -q.outcome)) focus)
    return { value := k.toFloat, text := rankText (← Calc.locale) k pts.size }

def prevMortalityFocus : Calc Quantity := prevMortality "focus"
def prevMortalityMedian : Calc Quantity := prevMortality "median"
def prevMortalityRank : Calc Quantity := prevMortality "rank"

/-- Healthy life years at birth against spending on prevention in 2019: the direction of the line
and its fit, as a clause. -/
def prevHlyFit : Calc Quantity := do
  let pts ← preventionPoints "healthy-life-years" .pps
  let f ← Calc.need "a regression line" (fit? pts)
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Fitted healthy life years at birth against the logarithm of \
    spending on prevention by least squares."
    "Eine Regressionsgerade der gesunden Lebensjahre bei Geburt auf den Logarithmus der \
      Präventionsausgaben nach der Methode der kleinsten Quadrate angepasst.")
    (some (formulaIn l "years = a + b · ln(prevention) + residual"
      "Jahre = a + b · ln(Prävention) + Residuum"))
  if l == .de then
    return { value := f.slope, text := s!"{if f.slope > 0 then "mehr" else "weniger"} gesunden \
      Lebensjahren einher ({fitText f l})" }
  return { value := f.slope, text := s!"{if f.slope > 0 then "more" else "fewer"} healthy years \
    ({fitText f})" }

/-- Germany's distance from the line of healthy life years at birth on spending on prevention,
2019. -/
def prevHlyResidual : Calc Quantity := do
  let pts ← preventionPoints "healthy-life-years" .pps
  let f ← Calc.need "a regression line" (fit? pts)
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let l ← Calc.locale
  Calc.uses Models.healthRegression (tr "Took Germany's healthy life years at birth less the value of \
    the line at its spending on prevention."
    "Die gesunden Lebensjahre bei Geburt in Deutschland abzüglich des Werts der Geraden bei seinen \
      Präventionsausgaben berechnet.")
    (some (formulaIn l "residual = years − (a + b · ln(prevention))"
      "Residuum = Jahre − (a + b · ln(Prävention))"))
  let r := residual f p
  if l == .de then
    return { value := r, text := s!"{formatNumberIn l r.abs 1} Jahre \
      {if r > 0 then "über" else "unter"} der Geraden" }
  return { value := r, text := s!"{formatNumber r.abs 1} years \
    {if r > 0 then "above" else "below"} the line" }

/-- The countries on the frontier of spending on prevention and preventable mortality, 2019. -/
def prevFrontier : Calc Quantity := do
  let (pts, _) ← preventionFit .pps
  Calc.uses Models.costFrontier (tr "Took the countries no other country beats on both lower spending \
    on prevention and lower preventable mortality."
    "Die Länder ausgewählt, die kein anderes Land zugleich mit niedrigeren Präventionsausgaben und \
      niedrigerer durch Prävention vermeidbarer Sterblichkeit übertrifft.")
  let ids := Pensions.frontier (pts.map fun p => (p.country, p.spending, -p.outcome))
  let l ← Calc.locale
  return { value := ids.size.toFloat, text := andListIn l (ids.map (proseName l)) }

/-- The countries that spent less on prevention than Germany in 2019 and had lower preventable
mortality, as a clause. -/
def prevCheaperBetter : Calc Quantity := do
  let (pts, _) ← preventionFit .pps
  let p ← Calc.need focus (pts.find? (·.country == focus))
  let sel := (pts.filter fun q => q.spending < p.spending && q.outcome < p.outcome).qsort
    (·.outcome < ·.outcome)
  let l ← Calc.locale
  Calc.step (tr "Took the countries that spent less per person on prevention than Germany and had lower \
    preventable mortality, in 2019."
    "Die Länder ausgewählt, die 2019 je Einwohner weniger für Prävention ausgaben als Deutschland und \
      eine niedrigere durch Prävention vermeidbare Sterblichkeit hatten.")
    (some (formulaIn l "prevention < Germany's ∧ mortality < Germany's"
      "Prävention < Deutschland ∧ Sterblichkeit < Deutschland"))
  if l == .de then
    let text := match sel.size with
      | 0 => "kein Land"
      | 1 | 2 | 3 | 4 => andListIn l (sel.map (proseName l ·.country))
      | n => s!"{countWordIn l n} der {countWordIn l (pts.size - 1)} anderen Länder"
    return { value := sel.size.toFloat, text }
  let text := match sel.size with
    | 0 => "no country"
    | 1 | 2 | 3 | 4 => andList (sel.map (nameOf ·.country))
    | n => s!"{countWord n} of the {countWord (pts.size - 1)} other countries"
  return { value := sel.size.toFloat, text }

end Polity.Analyses.Health

open Polity Polity.Doc Polity.Analyses.Health

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.Health.docDe "Gesundheitssysteme in Europa" :=
:::::::
%%%
slug := "health"
date := "2026-12-26"
summary := "Was Europas Gesundheitssysteme kosten, in Kaufkraft und in Löhnen, und was sie erreichen, gemessen an Sterblichkeit, gesunden Lebensjahren, Zugang und Fehlzeiten; wohin das Geld in Deutschland fließt, im Krankenhaus und außerhalb, wie viel davon Psychotherapie ist, was Deutschland für Prävention ausgibt, gemessen an den durch Prävention vermeidbaren Todesfällen, und was die Länder anders machen, die mit weniger Geld gut abschneiden."
tags := #["Gesundheit", "Deutschland", "Europa"]
%%%

Im Jahr {value focusYear}[], dem letzten Jahr mit beiden Angaben, gab Deutschland je Einwohner {value focusSpending}[] für Gesundheit aus, gerechnet in Kaufkraftstandards (KKS), sodass eine Einheit in jedem Land etwa gleich viel kauft. Der Median der verglichenen europäischen Länder lag bei {value medianSpending}[]; {value higherSpenders}[]. Für dieses Geld starben in Deutschland vor dem Alter von 75 Jahren {value focusTreatable}[] von 100.000 Menschen an behandelbaren Ursachen; der Median lag bei {value medianTreatable}[].

Diese Analyse fragt, was Deutschland im Vergleich mit den anderen europäischen Ländern für seine Gesundheitsausgaben erhält und wohin das Geld fließt. Sie vergleicht {value countryCount}[] Länder: jedes Land des Katalogs, das die Gesundheitsausgabenrechnung von Eurostat erfasst, jeweils im letzten Jahr mit Angaben sowohl zu den Ausgaben als auch zur behandelbaren Sterblichkeit.

Die behandelbare Sterblichkeit zählt Todesfälle, die eine rechtzeitige und wirksame Versorgung hätte vermeiden können: an einer Blinddarmentzündung, an Krebs, der früh genug entdeckt wird, an einem Herzinfarkt, der rechtzeitig behandelt wird. Sie ist das Ergebnis, das dem, was ein Gesundheitssystem tut, am nächsten kommt, und Eurostat zählt sie in jedem Land auf dieselbe Weise.

# Kosten und Ergebnis
%%%
anchor := "cost-and-outcome"
%%%

:::figure costMortality
Jeder Punkt ist ein Land. Die gestrichelte Kurve ist die {model "health-regression"}[Regressionsgerade] der Sterblichkeit auf den Logarithmus der Ausgaben; die gestrichelten geraden Linien sind die Mediane. Die Stufenlinie verbindet die Länder, die kein anderes Land zugleich bei den Ausgaben und bei der Sterblichkeit übertrifft.
:::

Über die Länder hinweg erklären die Ausgaben {value rSquared}[] der Streuung der behandelbaren Sterblichkeit, und doppelt so hohe Ausgaben gehen mit {value slopeDoubling}[] Todesfällen je 100.000 weniger einher. Vieles davon ist Wohlstand: Reiche Länder geben mehr aus, und ihre Menschen leben gesünder. Deutschland liegt {value focusResidual}[]: {value furtherAbove}[].

:::figure costLife
Dasselbe für die Lebenserwartung bei Geburt, die von weit mehr abhängt als von der Versorgung: vom Rauchen, von Ernährung, Alkohol und Einkommen.
:::

:::figure residuals
Die behandelbare Sterblichkeit abzüglich dessen, was die Gerade für die Ausgaben jedes Landes erwarten lässt. Deutschland ist blau, die leistungsstarken Länder sind grün.
:::

# In Löhnen gerechnet
%%%
anchor := "counted-in-wages"
%%%

Kaufkraftstandards bereinigen die Ausgaben um das allgemeine Preisniveau: Ein KKS kauft in jedem Land etwa denselben Korb an Waren und Dienstleistungen. Sie beantworten die Frage, wie viel von dem, was die Menschen sonst kaufen könnten, in die Gesundheit fließt, und sie bleiben hier das wichtigste Maß. Versorgung ist aber vor allem die Arbeit von Menschen, und die Löhne unterscheiden sich zwischen den Ländern stärker als die Preise von Waren. Wo die Löhne gemessen an den Preisen niedrig sind, bezahlt ein für Versorgung ausgegebener KKS mehr Stunden von Ärzten und Pflegekräften als dort, wo die Löhne hoch sind. Ökonomen nennen das die Baumolsche Kostenkrankheit: Dienstleistungen, deren Produktivität langsam wächst, kosten dort mehr, wo die Löhne hoch sind.

Eine zweite Sichtweise zählt daher die {model "spending-in-wages"}[Ausgaben in Löhnen]: die Gesundheitsausgaben je Einwohner als Anteil am durchschnittlichen Jahreslohn je Vollzeitbeschäftigten, beide in Landeswährung und im selben Jahr, sodass weder ein Wechselkurs noch eine Kaufkraftparität eingeht. Deutschland gab für die Gesundheit jedes Einwohners {value focusWageShare}[] eines Durchschnittslohns aus; der Median lag bei {value medianWageShare}[].

:::figure costMortalityWages
Dasselbe wie in der ersten Abbildung, mit den Ausgaben als Anteil am durchschnittlichen Jahreslohn je Vollzeitbeschäftigten.
:::

Nach den Ausgaben je Einwohner geordnet, von den höchsten an, steht Deutschland in Kaufkraft auf {value focusRankPps}[] und in Löhnen auf {value focusRankWages}[]. Sein Platz ändert sich kaum, und es liegt weiterhin {value focusResidualWages}[]. Andere Länder verschieben sich weit. Ein Land rückt nach oben, wo die Löhne gemessen an seinen allgemeinen Preisen niedrig sind, und nach unten, wo sie hoch sind: am weitesten nach oben rücken {value moversUp}[], am weitesten nach unten {value moversDown}[]. {value commuterNote}[]

Die Ausgaben in Löhnen erklären weniger von der Streuung der behandelbaren Sterblichkeit, {value rSquaredWages}[] statt {value rSquared}[]: Vieles von dem, was die Ausgaben in KKS mit der Sterblichkeit gemeinsam haben, ist Wohlstand, und die Division durch den Lohn nimmt einen Teil des Wohlstands heraus. Nach derselben Regel wie zuvor sind die leistungsstarken Länder in Löhnen: {value performerNamesWages}[]. {value performersChange}[].

:::figure lensTable
Die Ausgaben je Einwohner jedes Landes in beiden Sichtweisen, im selben Jahr, und sein Rang in jeder, von den höchsten an. Ein Land rückt nach oben, wenn sein Geld im Vergleich zu den anderen mehr Arbeit als Waren kauft.
:::

Welche Sichtweise die richtige ist, hängt von der Frage ab. Wer fragt, wie viel seiner Mittel ein Land für Gesundheit aufgibt, was seine Menschen sonst hätten kaufen können, für den sind die KKS das richtige Maß, oder der Anteil am BIP. Wer fragt, ob ein Land für sein Geld weniger Versorgung erhält als andere, kommt der Antwort mit der Lohnsicht näher, weil das Geld vor allem Arbeit kauft. Keine der beiden erfasst drei Dinge. Arzneimittel und Medizinprodukte werden auf Weltmärkten zu Preisen gekauft, die nicht den heimischen Löhnen folgen; für sie sind KKS oder sogar Wechselkurse der bessere Maßstab. Die Zusammensetzung der Qualifikationen unterscheidet sich: Was ein Arzt im Verhältnis zum Durchschnittslohn verdient, ist von Land zu Land verschieden, und das eine Land überlässt Pflegekräften, was das andere Ärzten überträgt. Und nur ein Teil der Gesundheitsausgaben bezahlt Löhne, ein Teil, der sich zwischen den Ländern unterscheidet, sodass die richtige Bereinigung irgendwo zwischen den beiden Sichtweisen liegt. Kaufkraftparitäten allein für Gesundheit würden die Frage klären, doch für die Versorgung, die Staat und Versicherungen bezahlen, werden sie größtenteils aus der Bezahlung des Personals abgeleitet, und Eurostat veröffentlicht sie nicht für die Gesundheitsausgaben insgesamt. Die Lohnsicht ist der Ersatz, den ein Leser nachprüfen kann.

# Die leistungsstarken Länder
%%%
anchor := "the-high-performers"
%%%

Die {model "high-performers"}[leistungsstarken Länder] sind die Länder, die weniger ausgeben als der Median und eine niedrigere behandelbare Sterblichkeit haben als der Median. Die Regel findet {value performerCount}[]: {value performerNames}[]. Jedes gibt {value performerSpendingShare}[] dessen aus, was Deutschland ausgibt, und verliert weniger Menschen an behandelbare Ursachen.

:::figure sideBySide
Der letzte Wert jeder Reihe mit seinem Jahr und der Median aller verglichenen Länder. Der ungedeckte Bedarf zählt Menschen, die eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, weil sie zu teuer war, der Weg zu weit oder die Wartezeit zu lang.
:::

:::figure mortalityOverTime
{value mortalityTrend}[]
:::

:::figure spendingOverTime
Ausgaben je Einwohner in Kaufkraftstandards, in jeweiligen Preisen: Der Anstieg enthält die Inflation.
:::

# Wohin das Geld in Deutschland fließt
%%%
anchor := "where-germany-s-money-goes"
%%%

:::figure byFunction
Ausgaben je Einwohner nach dem, wofür sie ausgegeben werden, im letzten Jahr jedes Landes.
:::

Im Jahr {value gapYear}[] gab Deutschland je Einwohner {value totalGap}[] mehr aus als der Mittelwert der leistungsstarken Länder. Der größte Teil des Unterschieds, {value longTermGap}[] oder {value longTermShare}[], ist Langzeitpflege: die Pflege alter und chronisch kranker Menschen. Dieser Teil ist mit Vorsicht zu lesen. Eurostat weist darauf hin, dass die Länder ihn unterschiedlich erfassen, und in Spanien und Italien leisten Familien einen großen Teil dieser Pflege, unbezahlt und ungezählt.

Die stationäre Behandlung, die Behandlung von Patienten, die über Nacht im Krankenhaus bleiben, macht {value inpatientGap}[] aus, oder {value inpatientShare}[] des Unterschieds. Arzneimittel, die außerhalb des Krankenhauses gekauft werden, machen {value medicinesGap}[] aus, oder {value medicinesShare}[]. Die Verwaltung kostet Deutschland {value focusAdministration}[] je Einwohner gegenüber {value performerAdministration}[]: Das deutsche Geld fließt über viele gesetzliche Krankenkassen, die um Mitglieder konkurrieren (der [GKV-Spitzenverband führt sie auf](https://www.gkv-spitzenverband.de/service/krankenkassenliste/krankenkassen.jsp)), das von {value performerNames}[] meist über je ein nationales System.

:::figure functionGap
Die Ausgaben Deutschlands je Einwohner für jede Funktion abzüglich des Mittelwerts der leistungsstarken Länder.
:::

Nach den Empfängern des Geldes aufgeteilt, sieht der Unterschied anders aus. Deutschlands Krankenhäuser erhalten je Einwohner nur {value hospitalGap}[] mehr als die der leistungsstarken Länder, obwohl Deutschland viel mehr für stationäre Behandlung ausgibt: In Spanien und Italien leisten die Krankenhäuser auch einen großen Teil der ambulanten Versorgung, die in Deutschland niedergelassene Ärzte in eigenen Praxen erbringen. Diese Praxen erhalten zusammen mit den ambulanten Pflegediensten {value ambulatoryGap}[] mehr, die Pflegeheime {value residentialGap}[] mehr.

:::figure byProvider
Dasselbe Geld, nach seinen Empfängern aufgeteilt.
:::

:::figure providerGap
Die Ausgaben Deutschlands je Einwohner bei jeder Art von Leistungserbringer abzüglich des Mittelwerts der leistungsstarken Länder.
:::

# Krankenhäuser
%%%
anchor := "hospitals"
%%%

Deutschland hat {value focusBeds}[] Krankenhausbetten je 100.000 Einwohner, {value bedsRank}[]; die leistungsstarken Länder haben im Mittel {value performerBeds}[]. Ein Patient bleibt in Deutschland im Durchschnitt {value focusStay}[] im Krankenhaus, gegenüber {value performerStay}[]. Deutschland beschäftigt außerdem {value focusNurses}[] Pflegekräfte je 100.000 Einwohner gegenüber {value performerNurses}[], verteilt aber auf viel mehr Betten und Patienten.

:::figure beds
Krankenhausbetten je 100.000 Einwohner. Die gestrichelte Linie ist der Median.
:::

:::figure stay
Die durchschnittliche Dauer eines Krankenhausaufenthalts zur kurativen Behandlung.
:::

:::figure bedsOverTime
Deutschland hat seit 2000 Betten abgebaut, wie die anderen auch, aber es begann auf hohem Niveau und ist dort geblieben.
:::

# Was die Versorgung außerhalb des Krankenhauses kostet
%%%
anchor := "what-care-outside-hospital-costs"
%%%

Die Versorgung außerhalb des Krankenhauses ist, was Ärzte, Zahnärzte und andere Gesundheitsberufe in ihren Praxen leisten, was Labore und Rettungsdienste leisten, und die Arzneimittel und Hilfsmittel, die in Apotheken und Geschäften gekauft werden. Sie kostete Deutschland {value focusOutsideHospital}[] je Einwohner, {value outsideHospitalShare}[] aller seiner Gesundheitsausgaben, {value rankOutsideHospital}[], von den höchsten an gezählt; der Median der verglichenen Länder lag bei {value medianOutsideHospital}[]. Die größten Posten Deutschlands sind {value largestItems}[].

:::figure ambulatoryByFunction
Ausgaben je Einwohner für die Versorgung außerhalb des Krankenhauses nach Funktion, im letzten Jahr jedes Landes: ambulante Behandlung, häusliche Behandlung, Nebenleistungen und medizinische Güter. Die häusliche Pflege fehlt: Sie ist Langzeitpflege und oben gezählt. {value unsplitFunctions}[]
:::

Wo Deutschland mehr ausgibt als der Median, ist es weniger bei den Ärzten als bei dem, was sie umgibt. Verschriebene Arzneimittel kosten {value prescribedFocus}[] je Einwohner gegenüber einem Median von {value prescribedMedian}[], {value prescribedRank}[], von den höchsten an gezählt, unter den Ländern, die sie melden. Zahnärzte kosten {value dentistsFocus}[] gegenüber {value dentistsMedian}[], {value dentistsRank}[], von den höchsten an gezählt. Physiotherapeuten, Psychotherapeuten und andere Gesundheitsberufe mit der ambulanten Rehabilitation kosten {value otherFocus}[] gegenüber {value otherMedian}[]; Hörgeräte, Brillen, Rollstühle und andere Hilfsmittel {value appliancesFocus}[] gegenüber {value appliancesMedian}[]; Rettungswagen und andere Krankentransporte {value transportFocus}[] gegenüber {value transportMedian}[]; Labore und Bildgebung {value labFocus}[] gegenüber {value labMedian}[]. Die ärztliche Versorgung selbst kostet weniger als der Median, soweit die Länder sie gleich einordnen: die Allgemeinmedizin {value gpFocus}[] gegenüber {value gpMedian}[], die Fachärzte {value specialistsFocus}[] gegenüber {value specialistsMedian}[].

:::figure outsideHospitalGap
Die Ausgaben Deutschlands je Einwohner für jeden Posten abzüglich des Medians der Länder, die ihn melden.
:::

:::figure ambulatoryTable
Jeder Posten für Deutschland, sein Median und der Rang Deutschlands unter den Ländern, die ihn melden, und das Land, das am meisten dafür ausgibt.
:::

Über den größten Posten sagt die Lohnsicht am wenigsten. Arzneimittelpreise folgen nicht den heimischen Löhnen: Sie werden vom Hersteller und in den Verhandlungen jedes Landes festgelegt und unterscheiden sich stark zwischen den Ländern. In Deutschland wird ein neues Arzneimittel in den ersten Monaten zu dem Preis verkauft, den sein Hersteller verlangt, bevor der mit den Krankenkassen verhandelte Preis gilt.

Nach den Empfängern des Geldes aufgeteilt, kehrt sich das Bild der Ärzte um. Deutschlands Arztpraxen erhalten {value practicesFocus}[] je Einwohner gegenüber einem Median von {value practicesMedian}[], weil in Deutschland Fachärzte ambulante Patienten in eigenen Praxen behandeln, während sie in den meisten anderen Ländern in den Ambulanzen der Krankenhäuser oder in ambulanten Zentren arbeiten. Deutschlands ambulante Zentren erhalten {value centresFocus}[] je Einwohner, gegenüber einem Median von {value centresMedian}[]. Die Apotheken erhalten {value pharmaciesFocus}[] gegenüber {value pharmaciesMedian}[]. Die ambulanten Pflegedienste erhalten {value homeServicesFocus}[] gegenüber {value homeServicesMedian}[], vor allem für die Pflege Pflegebedürftiger, die die Aufteilung nach Funktionen zur Langzeitpflege zählt.

Nach Leistungserbringern gezählt, kostet die Versorgung außerhalb des Krankenhauses Deutschland {value focusProviderTotal}[] je Einwohner gegenüber einem Median von {value medianProviderTotal}[]: {value rankProviderTotal}[], von den höchsten an gezählt, gegenüber {value rankOutsideHospital}[] nach Funktionen. Die beiden Summen zählen Verschiedenes. Nach Leistungserbringern enthält das Geld der ambulanten Pflegedienste ihre Pflege Pflegebedürftiger, die die Aufteilung nach Funktionen als Langzeitpflege weglässt; und die ambulante Versorgung, die Krankenhäuser leisten, wird bei den Krankenhäusern gezählt, nicht hier. Deutschland pflegt viele Menschen zu Hause und überlässt die ambulante Versorgung eher den Praxen als den Krankenhäusern, sodass beide Unterschiede seinen Platz anheben.

:::figure ambulatoryByProvider
Dieselbe Versorgung, nach den Empfängern des Geldes aufgeteilt: Praxen, ambulante Zentren, ambulante Pflegedienste, Erbringer von Nebenleistungen und Einzelhandel. Die Ambulanzen der Krankenhäuser werden bei den Krankenhäusern gezählt, oben. {value unsplitProviders}[]
:::

:::figure ambulatoryProviderTable
Jeder Leistungserbringer für Deutschland, sein Median und der Rang Deutschlands, und das Land, dessen Leistungserbringer dieser Art am meisten erhalten.
:::

# Psychotherapie unter den sonstigen Gesundheitsberufen
%%%
anchor := "psychotherapy-among-the-other-practitioners"
%%%

Die Gesundheitsausgabenrechnung zählt die Praxen von Psychotherapeuten, Physiotherapeuten, Hebammen und anderen Gesundheitsberufen, die keine Ärzte sind, als einen Leistungserbringer und die ambulante Versorgung, die sie leisten, als eine Funktion: Die Rechnung keines Landes sagt, wie viel davon Psychotherapie ist. Nationale Quellen füllen einen Teil der Lücke, die deutschen am besten. Die gesetzliche Krankenversicherung bezahlt die Psychotherapie aus einem eigenen Konto, außerhalb der ärztlichen Budgets, und der Betrag stieg in jeweiligen Preisen von {value psyGrowth}[]. Im Jahr {value psyFocusYear}[] machte er {value psyFocusShare}[] von allem aus, was Deutschland in den Praxen sonstiger Gesundheitsberufe ausgab, oder {value psyFocusPps}[] je Einwohner.

Aus dem Konto werden auch Ärzte bezahlt, die Psychotherapie geben, und ihre Praxen werden bei den Ärzten gezählt. Im Jahr 2018 gingen {value nonPhysicianPercent}[] der Honorare an psychologische Psychotherapeuten und an Kinder- und Jugendlichenpsychotherapeuten, sodass die Psychotherapie eher {value psyFocusShareNonPhysician}[] der Ausgaben bei den sonstigen Gesundheitsberufen ausmacht. Physiotherapie, Ergotherapie und Logopädie und die anderen Heilmittel, die Ärzte verordnen und die gesetzliche Krankenversicherung bezahlt, nehmen {value remediesShare}[] ein. Der Rest ist, was die gesetzliche Krankenversicherung Hebammen und den anderen Gesundheitsberufen zahlt, und was private Versicherungen, Patienten und andere Zahler in all diesen Praxen ausgeben. Das Konto zählt nur die Psychotherapie, die außerhalb der ärztlichen Budgets bezahlt wird; was innerhalb dieser Budgets bezahlt wird, fehlt. Der Anteil ist daher insofern zu hoch, als das Konto Ärzte enthält, deren Praxen nicht zu den sonstigen Gesundheitsberufen gehören, und insofern zu niedrig, als er weglässt, was private Versicherungen und Patienten für Psychotherapie zahlen und was innerhalb der ärztlichen Budgets bezahlt wird. Psychiater sind Ärzte: Ihre Versorgung und die Psychotherapie, die sie geben, werden bei den Arztpraxen gezählt.

:::figure psychotherapySplit
Die Ausgaben Deutschlands in den Praxen sonstiger Gesundheitsberufe, aus der Gesundheitsausgabenrechnung, und was die gesetzliche Krankenversicherung davon für Psychotherapie (ihr Konto 04003) und für Physiotherapie und andere Heilmittel zahlt, Jahr für Jahr. Destatis, das die deutsche Rechnung erstellt, teilt das Konto 04003 seit der Revision seiner Rechnung mit dem Berichtsjahr 2018 nach den Leistungserbringern auf, und die Abbildung beginnt in diesem Jahr: Die Psychotherapie psychologischer Psychotherapeuten wird bei den sonstigen Gesundheitsberufen gezählt, die von Ärzten bei den Arztpraxen (seine Methodenbeschreibung, 2020).
:::

:::figure psychotherapyOverTime
Was die gesetzliche Krankenversicherung in Deutschland für ambulante Psychotherapie und für Heilmittel zahlt, in Millionen Euro in jeweiligen Preisen, aus ihren endgültigen Rechnungsergebnissen (KJ1).
:::

Andere Länder veröffentlichen weniger, und was sie veröffentlichen, zählt Verschiedenes. In der Schweiz rechnen Psychologinnen und Psychologen seit 2022 auf ärztliche Anordnung selbst mit der obligatorischen Krankenpflegeversicherung ab, nicht mehr als Angestellte eines Arztes; die Umstellung war 2023 abgeschlossen, als die Schweizer Ausgaben bei den sonstigen Gesundheitsberufen sprunghaft stiegen. Die Psychotherapie machte 2024 {value psySwissShare}[] davon aus, {value psySwissPps}[] je Einwohner. Der Betrag ist das, was unter der obligatorischen Versicherung abgerechnet wurde, einschließlich dessen, was die Patienten als Kostenbeteiligung selbst zahlen; der Betrag für 2024 ist geschätzt; und er enthält die Psychotherapie der Spitalambulatorien, die {value swissHospitalPercent}[] davon abrechneten und die die Rechnung bei den Krankenhäusern zählt. Zählt man nur, was Psychotherapeuten aus eigener Praxis abrechneten, beträgt der Anteil etwa {value psySwissSharePractices}[]. Die österreichischen Sozialversicherungsträger gaben nach einer einzelnen Zahl des Psychotherapeutenverbands, deren Umfang nicht klar ist, 2022 {value psyAustriaShare}[] dessen für Psychotherapie aus, was Österreich bei den sonstigen Gesundheitsberufen ausgab, {value psyAustriaPps}[] je Einwohner; Österreicher bezahlen einen großen Teil ihrer Psychotherapie selbst, mit einem Zuschuss ihrer Versicherung. Für die anderen gibt es keine vergleichbare Reihe. In den Niederlanden wird die psychologische Grundversorgung durch Psychologen seit 2022, als sich ihre Vergütung änderte, nicht mehr gesondert gezählt; das französische Programm erstatteter Sitzungen bei Psychologen meldet seit 2022 nur seine Summen; die englischen Talking Therapies sind Dienste des National Health Service, keine Praxen; und für die nordischen Länder wurden keine solchen Zahlen gefunden. Die Tabelle ist daher ein grober Anhaltspunkt, keine Rangfolge.

:::figure psychotherapyTable
Die von der öffentlichen Versicherung bezahlte Psychotherapie, als Anteil an den Ausgaben jedes Landes in den Praxen sonstiger Gesundheitsberufe und in KKS je Einwohner, im letzten Jahr mit beiden Angaben. Gezählt wird nur die öffentliche Versicherung, während die Ausgaben bei den sonstigen Gesundheitsberufen alle Zahler umfassen.
:::

# Wer zahlt, und wer verzichtet
%%%
anchor := "who-pays-and-who-goes-without"
%%%

Was Deutschland für sein Geld erhält, ist ein leichter Zugang. Nur {value focusUnmet}[] der Menschen in Deutschland verzichteten auf eine ärztliche Untersuchung, die sie brauchten, gegenüber {value performerUnmet}[] in den leistungsstarken Ländern, und die Haushalte zahlen {value focusOutOfPocket}[] der Kosten selbst, gegenüber {value performerOutOfPocket}[]. Einen Teil dessen, was die leistungsstarken Länder sparen, zahlen ihre Patienten aus eigener Tasche oder mit Wartezeit.

:::figure outOfPocket
Der Anteil der Gesundheitsausgaben, den die Haushalte bei der Behandlung selbst zahlen.
:::

:::figure unmet
Personen ab 16 Jahren, die eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben.
:::

:::figure unmetReasons
Der Anteil der Menschen, die eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, nach dem Hauptgrund, den sie angaben, im letzten Jahr jedes Landes.
:::

Aus keinem der beiden Gründe verzichten Menschen in Deutschland oft: {value unmetCostFocus}[] wegen der Kosten, gegenüber einem Median von {value unmetCostMedian}[], und {value unmetWaitingFocus}[] wegen der Wartezeit, gegenüber {value unmetWaitingMedian}[] ({value unmetWaitingRank}[] vom besten Wert an). Der dritte Grund, die Entfernung, spielt in Deutschland fast keine Rolle: {value unmetDistanceFocus}[]. Die Anteile sind klein, und ebenso die Stichproben dahinter: Eurostat kennzeichnet die deutschen Werte als wenig verlässlich, und zwar {value unreliableYears}[]. Der ungedeckte Bedarf wegen Wartezeiten veränderte sich von {value waitingRecent}[]. Die Erhebung zählt nur den Bedarf, den die Menschen empfanden und der nicht gedeckt wurde; über die Qualität der Versorgung, die sie erhielten, sagt sie nichts.

# Jenseits der behandelbaren Sterblichkeit
%%%
anchor := "beyond-treatable-mortality"
%%%

Die behandelbare Sterblichkeit misst eines von dem, was ein Gesundheitssystem tut. Andere Maße betrachten, wie lange die Menschen in guter Gesundheit leben, wie viele durch ihre Gesundheit eingeschränkt sind und wie viel Arbeit Krankheit kostet. Jedes stammt aus einer eigenen Quelle und hat eigene Schwächen, und keines ist für sich ein Urteil. Zwei Schwächen wiegen für Deutschland am schwersten. Die Erhebung hinter den gesunden Lebensjahren, der Einschränkung, der selbst eingeschätzten Gesundheit und dem ungedeckten Bedarf ging 2020 im Mikrozensus auf, und Eurostat kennzeichnet seither Brüche in den deutschen Reihen. Ein solcher Bruch wächst sich nicht aus; ein Maß mit einem Bruch wird daher nur verglichen, wo der Wert Deutschlands von 2019, vor dem Übergang, auf derselben Seite des Medians liegt wie sein letzter Wert, sodass der Bruch nicht entscheiden kann, ob Deutschland besser oder schlechter abschneidet. Diese Prüfung bestehen: {value metricsBreakKept}[]; nicht bestehen: {value metricsBroken}[]. Und Fehlzeiten sind nicht besser, weil sie niedrig sind.

:::figure scorecard
Der letzte Wert Deutschlands bei jedem Maß, der Median der verglichenen Länder und sein Rang vom besten Wert an. Die nächsten beiden Spalten geben an, wie weit Deutschland von der Regressionsgeraden des Maßes auf die Ausgaben je Einwohner liegt, in KKS und in Löhnen, mit umgekehrtem Vorzeichen, wo nötig, sodass eine positive Zahl besser ist, als die Ausgaben erwarten lassen. Die letzte Spalte sagt, ob das Maß für Deutschland vergleichbar ist. Wo die deutsche Reihe nach dem Übergang der Erhebung in den Mikrozensus 2020 bricht, ist zur Prüfung der Rang angegeben, den Deutschland mit seinem Wert von 2019, vor dem Übergang, hätte; das Maß wird nur verglichen, wenn dieser Wert auf derselben Seite des Medians liegt wie der letzte. Die Fehlzeiten sind nur zur Einordnung gezeigt.
:::

Die Lebenserwartung bei Geburt beträgt in Deutschland {value lifeFocus}[], gegenüber einem Median von {value lifeMedian}[] ({value lifeRank}[]). Bei der durch Prävention vermeidbaren Sterblichkeit, den Todesfällen, die öffentliche Gesundheit und Prävention hätten vermeiden können, steht Deutschland auf {value preventableRank}[] vom besten Wert an; bei der behandelbaren Sterblichkeit auf {value treatableRank}[]. Diese drei werden aus den Sterberegistern berechnet, in jedem Land nach denselben Regeln.

Für die gesunden Lebensjahre gilt das nicht. Sie verbinden die Sterberaten mit den Antworten auf die Frage nach der Einschränkung, unten, und erben deren Schwächen, in Deutschland vor allem den Übergang der Erhebung in den Mikrozensus. Die letzten deutschen Werte sind {value hlyFocus}[] bei Geburt, gegenüber einem Median von {value hlyMedian}[] ({value hlyRank}[]), und {value hly65Focus}[] mit 65, gegenüber {value hly65Median}[] ({value hly65Rank}[]). Doch ihre eigene Reihe bei Geburt ging von {value hlyBreak}[]; mit 65 von {value hly65Break}[]. Eine so große Veränderung binnen eines Jahres, in einem Jahr, das Eurostat als Bruch kennzeichnet, sagt mehr über die Erhebung als über die Gesundheit. Mit seinen Werten von 2019 stünde Deutschland bei Geburt {value hlyPreBreak}[], und mit 65 {value hly65PreBreak}[]. Weder sein letzter Rang noch der von 2019 lässt sich für bare Münze nehmen, und der Vergleich unten zählt keinen von beiden.

:::figure costHealthyYears
Die Ausgaben je Einwohner jedes Landes und die Jahre, die eine Person mit 65 noch ohne Einschränkung erwarten kann, mit der Regressionsgeraden, den Medianen und der Grenze. Der Wert Deutschlands ist wegen der Brüche in seiner Reihe nicht mit den anderen vergleichbar.
:::

:::figure costHealthyYearsWages
Dasselbe, mit den Ausgaben als Anteil am Durchschnittslohn.
:::

:::figure healthyYearsRanking
Gesunde Lebensjahre mit 65, im letzten Jahr jedes Landes. Der Wert Deutschlands ist wegen der Brüche in seiner Reihe nicht mit den anderen vergleichbar.
:::

:::figure costPreventable
Ausgaben und durch Prävention vermeidbare Sterblichkeit: Todesfälle, die Prävention und öffentliche Gesundheit hätten vermeiden können.
:::

# Einschränkung und Gesundheit, wie die Menschen sie sehen
%%%
anchor := "limitation-and-health-as-people-see-it"
%%%

Die EU-SILC fragt alle ab 16 Jahren, ob ein gesundheitliches Problem sie seit mindestens sechs Monaten bei den Tätigkeiten eingeschränkt hat, die Menschen üblicherweise ausüben. {value limitationFocus}[] der Menschen in Deutschland bejahen das, gegenüber einem Median von {value limitationMedian}[] ({value limitationRank}[] vom besten Wert an). Der deutsche Anteil ging von {value limitationBreak}[]; mit seinem Wert von 2019 stünde Deutschland {value limitationPreBreak}[]. {value goodHealthFocus}[] bezeichnen ihre Gesundheit als gut oder sehr gut, gegenüber {value goodHealthMedian}[] ({value goodHealthRank}[]). Beides sind Antworten auf eine Frage, keine Diagnosen. Der Wortlaut der Frage unterscheidet sich zwischen den Sprachen, und ebenso, was die Menschen als Einschränkung zählen: Finnland, Norwegen, die Niederlande und die Schweiz melden viele Einschränkungen, und doch leben Norweger und Schweizer mit am längsten. Auch wie die Erhebung durchgeführt wird, spielt eine Rolle. In Deutschland ist sie seit 2020 Teil des Mikrozensus, meist auf Papier oder online beantwortet, und Eurostat kennzeichnet Brüche in den deutschen Reihen.

:::figure limitationRanking
Personen ab 16 Jahren, die seit mindestens sechs Monaten durch ein gesundheitliches Problem im Alltag eingeschränkt oder stark eingeschränkt sind. Der Wert Deutschlands ist wegen der Brüche in seiner Reihe nicht mit den anderen vergleichbar.
:::

:::figure costLimitation
Ausgaben und Einschränkung im Alltag.
:::

# Krankheitsbedingte Fehlzeiten
%%%
anchor := "sick-leave"
%%%

Die OECD zählt die Wochen krankheitsbedingter Fehlzeit je Vollzeitbeschäftigten aus den Arbeitskräfteerhebungen: was Beschäftigte über ihre Abwesenheit in der Woche angeben, nach der die Erhebung fragt, ganze und angebrochene Wochen zusammen. Es sind nicht die Aufzeichnungen dessen, was Versicherungen oder Arbeitgeber zahlen. Beschäftigte in Deutschland fehlten {value sickLeaveFocus}[] im Jahr, etwa {value sickLeaveDays}[], gegenüber einem Median von {value sickLeaveMedian}[]: {value sickLeavePlace}[], von den wenigsten an gezählt. Die deutsche Reihe hat eine Lücke, wo die Arbeitskräfteerhebung in den Mikrozensus überging: {value sickLeaveGap}[], ein Rückgang, den die Änderung der Erhebung besser erklärt als eine Änderung der Gesundheit. Danach ging sie von {value sickLeave2023}[]. Von 2022 auf 2023 sanken die Fehlzeiten in {value sickLeaveOthers2023}[]. Seither liegen die deutschen Fehlzeiten bei {value sickLeaveLevels}[], den letzten Jahren vor der Lücke. Ob die niedrigen Werte von 2021 und 2022 eher zu den ersten Jahren des Mikrozensus als zur Gesundheit gehören, lässt sich der Reihe nicht entnehmen. Die elektronische Arbeitsunfähigkeitsbescheinigung von 2023 erklärt den Anstieg nicht, da eine Antwort in der Erhebung nicht von ihr abhängt.

Fehlzeiten messen die Regeln und Gepflogenheiten des Arbeitsmarkts ebenso wie die Gesundheit. In Deutschland zahlen die Arbeitgeber bei einer Krankheit bis zu sechs Wochen den vollen Lohn, ohne Karenztage, sobald das Arbeitsverhältnis vier Wochen besteht ([§ 3](https://www.gesetze-im-internet.de/entgfg/__3.html) und [§ 4](https://www.gesetze-im-internet.de/entgfg/__4.html) des Entgeltfortzahlungsgesetzes); wo das Krankengeld erst nach Karenztagen einsetzt oder weniger zahlt, gehen mehr Menschen krank zur Arbeit. Das ändert, wie viel Fehlzeit sie nehmen, nicht, wie die Erhebung sie zählt. Ein niedriger Wert ist an sich nicht besser: Wer krank arbeitet, ist dadurch nicht gesünder. Die Fehlzeiten sind daher nur zur Einordnung gezeigt: Sie werden von den wenigsten an eingeordnet, nicht vom besten Wert an, nicht den Ausgaben gegenübergestellt und zählen nicht zu den Maßen, bei denen Deutschland besser oder schlechter abschneidet.

:::figure sickLeaveRanking
Wochen krankheitsbedingter Fehlzeit je Vollzeitbeschäftigten und Jahr, aus Arbeitskräfteerhebungen.
:::

:::figure sickLeaveOverTime
Fehlzeiten in Deutschland und den leistungsstarken Ländern seit 2010. Die deutsche Reihe hat eine Lücke, wo ihre Erhebung in den Mikrozensus überging.
:::

# Funktionsniveau
%%%
anchor := "functioning"
%%%

Eine Skala des Funktionsniveaus von 1 bis 100, auf der 100 bedeutet, ohne Schwierigkeiten arbeiten und unter anderen leben zu können, gibt es: die Global Assessment of Functioning (GAF), Achse V der vierten Auflage des amerikanischen Handbuchs psychischer Störungen, DSM-IV, die in der deutschen Psychiatrie, Psychosomatik und Rehabilitation noch verwendet wird. Ihr Nachfolger im DSM-5 ist der Fragebogen der WHO zur Behinderung, WHODAS 2.0. Der Barthel-Index reicht von 0 bis 100, misst aber nur die Selbständigkeit im Alltag; der Grad der Behinderung (GdB) des deutschen Rechts reicht von 20 bis 100, in umgekehrter Richtung. Den GAF-Wert schätzt ein Kliniker bei Patienten ein; es gibt daher keine Zahlen für ganze Bevölkerungen und keine, nach denen sich Länder vergleichen ließen; das nächste Maß für Bevölkerungen ist der Anteil der im Alltag Eingeschränkten, oben.

Es gibt Studien an Patienten. Eine deutsche Studie mit der GAF-Skala begleitete Versicherte der Techniker Krankenkasse, einer großen Krankenkasse, von 2005 bis 2009 durch eine ambulante Psychotherapie. Bei den {value gafPatients}[] Patienten, die von ihren Therapeuten zu Beginn und am Ende eingeschätzt wurden, stieg der GAF-Wert von {value gafBefore}[] auf {value gafAfter}[], um {value gafChange}[]. Der Anteil der Arbeitsfähigen, zu beiden Zeitpunkten für {value ablePatients}[] Patienten erfasst, ging von {value ableBefore}[] auf {value ableAfter}[]. Gezählt werden nur Patienten, die zu beiden Zeitpunkten eingeschätzt wurden: Wer die Therapie abbrach oder an ihrem Ende nicht eingeschätzt wurde, fehlt, und da es diesen Patienten wahrscheinlich schlechter erging, ist die Veränderung nach oben verzerrt. Es ist ein Vorher-nachher-Vergleich, kein Vergleich mit unbehandelten Patienten, und die Therapeuten schätzten ihre eigenen Patienten ein. Die Studie prüfte die Wirkung von Rückmeldungen: Die Therapeuten der einen Gruppe erhielten Berichte über den Fortschritt ihrer Patienten; den GAF-Wert hob das nicht: {value gafEndGap}[] (p = {value gafEndP}[] in der Studie). Die Evaluationen der Psychotherapiereform von 2017, vom Innovationsfonds des Gemeinsamen Bundesausschusses finanziert, weisen den GAF-Wert nicht aus.

:::figure gafTable
Das Funktionsniveau vor und nach ambulanter Psychotherapie, von den Therapeuten auf der GAF-Skala von 1 bis 100 eingeschätzt, und der Anteil der arbeitsfähigen Patienten, für die zu beiden Zeitpunkten eingeschätzten Patienten; die Studie erfasst beides für unterschiedlich viele Patienten. In einer Gruppe erhielten die Therapeuten während der Studie Rückmeldungen über den Fortschritt ihrer Patienten.
:::

# Prävention
%%%
anchor := "prevention"
%%%

Die durch Prävention vermeidbare Sterblichkeit, oben, zählt Todesfälle, die Prävention und öffentliche Gesundheit hätten vermeiden können. Was geben die Länder für Prävention aus, und gehen höhere Ausgaben mit weniger solchen Todesfällen einher? Die Gesundheitsausgabenrechnung zählt sie als eine Funktion, die Prävention: Programme, deren Hauptzweck es ist, Menschen vor Krankheit zu bewahren oder eine Krankheit früh zu erkennen. Sie teilt sie in sechs Arten von Programmen auf: Information, Aufklärung und Beratung; Impfungen; Früherkennung von Krankheiten, etwa Krebsfrüherkennung; Überwachung des Gesundheitszustands gesunder Menschen, etwa Gesundheitsuntersuchungen und arbeitsmedizinische Betreuung; epidemiologische Überwachung und Krankheitsbekämpfung; und Vorbereitung auf Katastrophen und Notfälle.

Die Rechnung zählt weniger Prävention, als stattfindet, und sie zählt sie nicht überall gleich. Eine Umfrage unter den Korrespondenten der OECD ergab ([OECD Health Working Paper 101](https://doi.org/10.1787/f19e803c-en), Kasten 2), dass die Prävention in den meisten Ländern unterschätzt wird: Beratung und Routineuntersuchungen in einer gewöhnlichen Sprechstunde werden meist als kurative Behandlung gezählt, Impfungen außerhalb eines organisierten Programms ebenso, und manche Länder zählen die Laborarbeit der Früherkennung als Nebenleistung. Vorbeugende Arzneimittel, etwa gegen Bluthochdruck, werden als medizinische Güter gezählt, und die Arbeit der öffentlichen Gesundheit jenseits der Versorgung, etwa Lebensmittelsicherheit, Umweltschutz oder die Gesetze gegen das Rauchen, liegt außerhalb der Rechnung oder wird als Verwaltung gezählt. Die arbeitsmedizinische Betreuung wird als Überwachung des Gesundheitszustands gezählt und vor allem von den Arbeitgebern bezahlt, und mehrere Länder melden nichts von dem, was Arbeitgeber für Prävention zahlen, eher mangels Daten als mangels solcher Betreuung (Ziffer 40). Wie groß die Unterschiede der Verbuchung sind, ist nicht bekannt; sie können daher einen Teil des deutschen Vorsprungs unten erklären, namentlich bei der epidemiologischen Überwachung und Krankheitsbekämpfung und bei der Überwachung des Gesundheitszustands, zu der die arbeitsmedizinische Betreuung gehört.

Im Jahr {value preventionYearText}[] gab Deutschland je Einwohner {value prevFocus}[] für Prävention aus, gegenüber einem Median von {value prevMedian}[]: {value prevRank}[], von den höchsten an gezählt, {value prevAbove}[]. {value prevBreaks}[]. Das waren {value prevShare}[] seiner Gesundheitsausgaben, gegenüber einem Median von {value prevShareMedian}[] ({value prevShareRank}[]). Seit 2020 enthalten die Zahlen die Kosten der Pandemie, da Tests und Impfungen gegen COVID-19 großenteils als Prävention gezählt werden. Die deutschen Präventionsausgaben erreichten ihren Höchststand mit {value prevPeak}[]. Für dieses Jahr zählen die nachrichtlichen Positionen von Eurostat {value covidPart}[]; die Positionen zählen die Kosten der Pandemie, wo immer sie verbucht sind; nicht alles davon ist also Prävention. Am stärksten wuchsen in Deutschland bis zu diesem Jahr die Arten {value partGrowthPeak}[]: Deutschland scheint die Tests als Früherkennung von Krankheiten zu verbuchen. {value prevMissing}[].

Vor der Pandemie, im Jahr {value beforePandemicText}[], gab Deutschland je Einwohner {value prevFocus2019}[] für Prävention aus, gegenüber einem Median von {value prevMedian2019}[]: {value prevRank2019}[], von den höchsten an gezählt, {value prevAbove2019}[]. Sein Anteil an den Gesundheitsausgaben betrug {value prevShare2019}[], gegenüber {value prevShareMedian2019}[] ({value prevShareRank2019}[]). Deutschland gibt je Einwohner viel für Prävention aus, wie es viel für Gesundheit ausgibt: Bei den Gesundheitsausgaben je Einwohner stand es in diesem Jahr auf {value spendingRank2019}[]. In Landeswährung gerechnet und mit den Verbraucherpreisen bereinigt, veränderten sich seine Präventionsausgaben je Einwohner von {value beforePandemicText}[] bis {value preventionYearText}[] um {value prevRealChange}[], seine Gesundheitsausgaben insgesamt um {value healthRealChange}[].

:::figure preventionTable
Die Präventionsausgaben Deutschlands je Einwohner in KKS und als Anteil an seinen Gesundheitsausgaben, der Median der Länder, die sie für das Jahr melden, und der Rang Deutschlands von den höchsten an. Die Jahre ab 2020 enthalten die Kosten der Tests und Impfungen gegen COVID-19.
:::

:::figure preventionOverTime
Die Präventionsausgaben als Anteil an den Gesundheitsausgaben, für Deutschland, die leistungsstarken Länder und den Median der Länder, die sie für das jeweilige Jahr melden. Der Anstieg von 2020 bis {value prevPeakYear}[] geht vor allem auf die Kosten der Pandemie zurück.
:::

## Wofür das Geld ausgegeben wird
%%%
anchor := "what-the-money-pays-for"
%%%

:::figure preventionByPart
Präventionsausgaben je Einwohner nach Art des Programms, im Jahr {value beforePandemicText}[], vor der Pandemie. Wo ein Land die Arten nicht oder nicht alle meldet, ist der Rest als nicht aufgeteilt gezeigt, ebenso die sechste Art, die Vorbereitung auf Katastrophen und Notfälle, die Deutschland nicht meldet; die Länder verbuchen zudem dasselbe Programm unter verschiedenen Arten.
:::

:::figure preventionPartTable
Die Ausgaben Deutschlands je Einwohner für jede Art der Prävention in KKS, der Median der Länder, die die Art melden, und der Rang Deutschlands von den höchsten an, vor der Pandemie und im letzten Jahr.
:::

Vor der Pandemie gab Deutschland mehr aus als der Median für {value partsAboveMedian}[]. Von {value beforePandemicText}[] bis {value preventionYearText}[] wuchs in Deutschland am stärksten die Art {value partGrowth}[].

:::figure preventionByPartLatest
Dasselbe im letzten Jahr.
:::

## Wer sie bezahlt
%%%
anchor := "who-pays-for-it"
%%%

Im Jahr {value preventionYearText}[] zahlte die Pflichtversicherung, in Deutschland vor allem die gesetzliche Krankenversicherung, {value insuranceShare}[] der deutschen Präventionsausgaben ({value insuranceShare2019}[] im Jahr {value beforePandemicText}[]) und Bund, Länder und Gemeinden {value governmentShare}[] ({value governmentShare2019}[] im Jahr {value beforePandemicText}[], {value governmentSharePeak}[]). Die Arbeitgeber zahlten {value employerShare}[], vor allem für die arbeitsmedizinische Betreuung. Über die Länder, die ihn melden, betrug der Median des Arbeitgeberanteils {value employerShareMedian}[]. Wo ein Land zählt, was die Arbeitgeber zahlen, und ein anderes nicht, sind die beiden nicht vergleichbar.

:::figure preventionByPayer
Präventionsausgaben je Einwohner nach Zahler, im Jahr {value preventionYearText}[]: staatliche Systeme, Pflichtkrankenversicherung, Arbeitgeber und die Haushalte direkt; der Rest sind freiwillige Versicherungen, gemeinnützige Organisationen, die übrige Welt (System HF.4, etwa aus dem Ausland bezahlte Versorgung) und unbekannte Zahler.
:::

## Prävention und vermeidbare Todesfälle
%%%
anchor := "prevention-and-preventable-deaths"
%%%

Der Vergleich mit den Ergebnissen wird im Jahr {value beforePandemicText}[] angestellt, vor der Pandemie, als weder die Präventionsausgaben noch die Sterblichkeit die Kosten und die Todesfälle von COVID-19 enthielten. In diesem Jahr verlor Deutschland vor dem Alter von 75 Jahren {value prevMortalityFocus}[] von 100.000 Menschen an durch Prävention vermeidbare Ursachen, gegenüber einem Median von {value prevMortalityMedian}[]: {value prevMortalityRank}[], vom niedrigsten Wert an gezählt.

:::figure preventionMortality
Jeder Punkt ist ein Land, im Jahr {value beforePandemicText}[]. Die gestrichelte Kurve ist die {model "health-regression"}[Regressionsgerade] der durch Prävention vermeidbaren Sterblichkeit auf den Logarithmus der Präventionsausgaben je Einwohner; die gestrichelten geraden Linien sind die Mediane; die Stufenlinie verbindet die Länder, die kein anderes Land zugleich mit niedrigeren Präventionsausgaben und niedrigerer durch Prävention vermeidbarer Sterblichkeit übertrifft.
:::

Über die Länder hinweg gehen höhere Präventionsausgaben je Einwohner bei einer Verdopplung mit {value prevSlopePps}[] ({value prevFitPps}[]). Deutschland liegt {value prevFocusResidual}[]. Die Länder, die kein anderes zugleich bei beidem übertrifft, sind {value prevFrontier}[]. Weniger als Deutschland für Prävention ausgegeben und weniger Menschen an durch Prävention vermeidbare Ursachen verloren haben: {value prevCheaperBetter}[].

:::figure preventionMortalityWages
Dasselbe, mit den Präventionsausgaben als Anteil am durchschnittlichen Jahreslohn je Vollzeitbeschäftigten, beide in Landeswährung.
:::

{model "spending-in-wages"}[In Löhnen] gezählt, ist die Gerade {value prevFitWages}[], und Deutschland liegt {value prevFocusResidualWages}[]. Der Zusammenhang in KKS ist {value prevPartialFit}[]. Länder, die mehr für Gesundheit ausgeben, geben auch mehr für Prävention aus: Die Gesundheitsausgaben insgesamt erklären {value preventionWithTotal}[] der Streuung der Präventionsausgaben über die Länder, und sie erklären {value totalSpendingFit}[]. Als Anteil an den Gesundheitsausgaben gezählt, also das, was ein Land lieber der Prävention als anderer Versorgung gibt, geht mehr Prävention mit {value prevSlopeShare}[] durch Prävention vermeidbarer Sterblichkeit einher, aber die Gerade {value prevFitShare}[].

:::figure preventionHealthyYears
Präventionsausgaben je Einwohner und gesunde Lebensjahre bei Geburt, im Jahr {value beforePandemicText}[], bevor die deutsche Erhebung in den Mikrozensus überging.
:::

Die gesunden Lebensjahre bei Geburt, die {value beforePandemicText}[] vom Bruch der deutschen Erhebung noch nicht berührt sind, lassen sich ebenfalls vergleichen: Höhere Präventionsausgaben gehen mit {value prevHlyFit}[], und Deutschland liegt {value prevHlyResidual}[].

Nichts davon zeigt, was Prävention bewirkt. Ein Vergleich von Ländern in einem Jahr kann die Wirkung der Prävention nicht von dem trennen, was sich sonst zwischen ihnen unterscheidet. Die durch Prävention vermeidbare Sterblichkeit ist vor allem eine Folge der Lebensweise: des Rauchens, des Trinkens, der Ernährung und Bewegung, der Verkehrssicherheit und der Arbeit, die Tabak- und Alkoholsteuern, Vorschriften zu Werbung und Rauchen sowie Einkommen und Bildung weit stärker prägen als die Programme des Gesundheitssystems. Prävention wirkt zudem verzögert: Ein Früherkennungsprogramm oder eine Kampagne gegen das Rauchen rettet Leben Jahre oder Jahrzehnte später, und die Todesfälle von {value beforePandemicText}[] spiegeln die Gewohnheiten und die Versorgung der Jahre davor wider. Innerhalb der Jahre, die die Rechnung abdeckt, lässt sich die Verzögerung prüfen: {value prevLagFit}[]. Und was ein Land als Prävention zählt, zählt ein anderes als kurative Behandlung, sodass die verglichenen Ausgaben nicht ganz dasselbe sind. Dass Deutschland {value beforePandemicText}[] bei den Präventionsausgaben je Einwohner auf {value prevRank2019}[] und bei der durch Prävention vermeidbaren Sterblichkeit auf {value prevMortalityRank}[] stand, sagt ebenso viel darüber, was die Rechnung zählt und wie die Menschen in Deutschland leben, wie über das Geld.

# Kauft das Geld Ergebnisse?
%%%
anchor := "does-the-money-buy-results"
%%%

Von den verglichenen Maßen werden {value metricsContext}[] nur zur Einordnung gezeigt. Bei den folgenden liegt der Wert Deutschlands von 2019, bevor seine Erhebung in den Mikrozensus überging, nicht auf derselben Seite des Medians wie sein letzter Wert: {value metricsBroken}[]. Sie bleiben bei der Zählung außen vor. Bei den übrigen schneidet Deutschland besser ab als der Median bei {value metricsBetter}[] und schlechter bei {value metricsWorse}[]. Gemessen an dem, was seine Ausgaben erwarten lassen, schneidet es in KKS bei {value metricsAboveLinePps}[] besser ab und in Löhnen bei {value metricsAboveLineWages}[].

Dies ist ein Vergleich zwischen Ländern, jedes in einem Jahr, und er zeigt, was miteinander einhergeht, nicht, was das deutsche Geld bewirkt. Die Sterblichkeit folgt der Lebensweise ebenso wie der Versorgung: Rauchen, Trinken und Ernährung unterscheiden sich zwischen den Ländern, und die durch Prävention vermeidbare Sterblichkeit ist schon ihrer Definition nach vor allem eine Frage der Prävention und der Lebensweise, nicht der Ausgaben für Behandlung. Der Vorteil beim Zugang ist echt, aber klein und weniger sicher, als sein Rang nahelegt. {value unmetCostFocus}[] der Menschen in Deutschland verzichteten aus Kostengründen auf ärztliche Versorgung, gegenüber einem Median von {value unmetCostMedian}[]: ein Bruchteil eines Prozentpunkts. Gemessen an den Ausgaben in KKS liegt der deutsche ungedeckte Bedarf aus Kostengründen {value unmetCostLinePps}[] von der Geraden entfernt, fast auf ihr, und in Löhnen {value unmetCostLineWages}[]. Die Anteile sind so klein, dass Eurostat einige der deutschen als wenig verlässlich kennzeichnet; der ungedeckte Bedarf wegen Wartezeiten veränderte sich von {value waitingRecent}[], der ungedeckte Bedarf aus irgendeinem Grund von {value unmetRecent}[]. Was der Vergleich stützt, ist enger und beruht auf den Sterberegistern: Deutschland steht bei den Ausgaben je Einwohner auf {value focusSpendingRank}[], die Lebenserwartung beträgt {value lifeFocus}[] gegenüber einem Median von {value lifeMedian}[], und bei der behandelbaren Sterblichkeit steht es auf {value treatableRank}[], bei der durch Prävention vermeidbaren auf {value preventableRank}[].

# Was dies zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Deutschland steht bei den Gesundheitsausgaben je Einwohner auf {value focusSpendingRank}[], und seine Menschen sterben häufiger an behandelbaren Ursachen als in {value performerNames}[], die {value performerSpendingShare}[] davon ausgeben. Vom Unterschied im Geld sind die größten Teile die Langzeitpflege, die uneinheitlich gezählt wird, und die Versorgung im Krankenhaus, wo Deutschland {value hospitalBeyondPerformers}[]. Arzneimittel und Verwaltung tragen je einen kleineren Teil bei. Dafür warten die Menschen in Deutschland weniger und zahlen bei der Behandlung weniger selbst. In Löhnen statt in Kaufkraft gerechnet, behält das Bild seine Gestalt: Deutschland steht bei den Ausgaben auf {value focusRankWages}[] und liegt weiterhin {value focusResidualWages}[]. Außerhalb des Krankenhauses wird, was Deutschland über den Median hinaus ausgibt, vor allem für {value gapItems}[] ausgegeben, nicht für die ärztliche Versorgung.

Deutschland gibt auch viel für Prävention aus: Vor der Pandemie stand es bei den Präventionsausgaben je Einwohner auf {value prevRank2019}[] und gab {value prevShare2019}[] seiner Gesundheitsausgaben dafür aus, gegenüber einem Median von {value prevShareMedian2019}[]. Über die Länder hinweg gehen höhere Präventionsausgaben je Einwohner bei einer Verdopplung mit {value prevSlopePps}[], doch Länder, die mehr für Gesundheit ausgeben, geben auch mehr für Prävention aus, und für die Anteile an den Gesundheitsausgaben gilt: Die Gerade {value prevFitShare}[]. Ein Vergleich eines Jahres kann nicht sagen, ob Prävention die Sterblichkeit senkt, was sie verzögert und gegen das Gewicht von Rauchen, Trinken und Ernährung täte, noch ob die deutsche Prävention zu gering ist oder für die falschen Dinge ausgegeben wird; und er zählt nur, was die Gesundheitsausgabenrechnung Prävention nennt, was die Prävention in gewöhnlichen Sprechstunden und die Arbeit der öffentlichen Gesundheit jenseits der Versorgung weglässt.

Der Vergleich zeigt nicht, dass ein Abbau von Krankenhäusern Leben retten würde. Die behandelbare Sterblichkeit hängt von mehr ab als von der Versorgung: davon, wie früh die Menschen sie suchen, und von der Gesundheit, die sie mitbringen. Die durch Prävention vermeidbare Sterblichkeit, die Todesfälle, die Prävention und öffentliche Gesundheit hätten vermeiden können, beträgt in Deutschland {value focusPreventable}[] je 100.000 gegenüber {value performerPreventable}[] in den leistungsstarken Ländern. Dieser Abstand verweist darauf, wie die Menschen leben, nicht nur darauf, wie sie behandelt werden. Was der Vergleich zeigt, ist, dass eine niedrigere behandelbare Sterblichkeit als die deutsche anderswo mit {value performerSpendingShare}[] seiner Ausgaben erreicht wird, anders ausgegeben, obwohl über alle Länder höhere Ausgaben mit niedrigerer Sterblichkeit einhergehen.

Die weiteren Maße lassen dieses Bild, wie es war. Bei den für Deutschland vergleichbaren schneidet es schlechter ab als der Median bei {value metricsWorse}[]. Ob die Menschen in Deutschland auch mehr Jahre durch ihre Gesundheit eingeschränkt verbringen, lässt sich nicht sagen, solange die deutsche Reihe der Erhebung bricht; und die Fehlzeiten sagen mehr über die Regeln der Entgeltfortzahlung als über die Gesundheit. Besser schneidet Deutschland bei {value metricsBetter}[] ab, mit knappem Vorsprung. Wie viel der Ausgaben außerhalb des Krankenhauses auf Psychotherapie entfällt, sagt die Gesundheitsausgabenrechnung nicht; in Deutschland sind es etwa {value psyFocusShareNonPhysician}[] dessen, was in den Praxen sonstiger Gesundheitsberufe ausgegeben wird. Die einzige deutsche Studie zum Funktionsniveau fand die Patienten am Ende der Therapie besser als zu ihrem Beginn, ohne einen Vergleich, der sagen würde, wie viel davon die Therapie bewirkte.
:::::::

def Polity.Analyses.Health.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Health systems in Europe" =>
%%%
slug := "health"
date := "2026-12-25"
summary := "What Europe's health systems cost, in purchasing power and in wages, and what they achieve, by mortality, healthy years, access and sick leave; where Germany's money goes, in hospital and outside it, how much of it is psychotherapy, what it spends on prevention against preventable deaths, and what the countries that do well for less do differently."
tags := #["health", "Germany", "Europe"]
%%%

In {value focusYear}[], the latest year with both figures, Germany spent {value focusSpending}[] per person on health, counted in purchasing power standards (PPS) so that a unit buys about the same in every country. The median of the European countries compared was {value medianSpending}[]; {value higherSpenders}[]. For the money, Germans died of treatable causes at a rate of {value focusTreatable}[] per 100,000 before the age of 75; the median was {value medianTreatable}[].

This analysis asks what Germany gets for its health spending, compared with the other European countries, and where the money goes. It compares {value countryCount}[] countries: every country of the catalog that Eurostat's health accounts cover, each in its latest year with figures for both spending and treatable mortality.

Treatable mortality counts deaths that timely and effective care could have avoided: from appendicitis, from cancers found early enough, from heart attacks treated in time. It is the outcome closest to what a health system does, and Eurostat counts it the same way in every country.

# Cost and outcome

:::figure costMortality
Each dot is a country. The dashed curve is the {model "health-regression"}[least-squares line] of mortality against the logarithm of spending; the dashed straight lines are the medians. The step line joins the countries no other country beats on both spending and mortality.
:::

Across countries, spending accounts for {value rSquared}[] of the spread in treatable mortality, and doubling it goes with {value slopeDoubling}[] fewer deaths per 100,000. Much of that is wealth: rich countries spend more and their people live healthier lives. Germany lies {value focusResidual}[]: {value furtherAbove}[].

:::figure costLife
The same for life expectancy at birth, which depends on far more than care: on smoking, diet, drink and income.
:::

:::figure residuals
Treatable mortality less what the line predicts for each country's spending. Germany is in blue, the high performers in green.
:::

# Counted in wages

Purchasing power standards correct spending for the general price level: a PPS buys about the same basket of goods and services in every country. They answer the question how much of what people could otherwise buy goes into health, and they stay the main measure here. But care is mostly the work of people, and wages differ between countries more than the prices of goods do. Where wages are low against prices, a PPS spent on care pays for more hours of doctors and nurses than where wages are high. Economists call this Baumol's cost disease: services whose productivity grows slowly cost more where wages are high.

A second lens therefore counts {model "spending-in-wages"}[spending in wages]: health spending per person as a share of the average annual wage per full-time employee, both in national currency and in the same year, so that no exchange rate or parity enters. Germany spent {value focusWageShare}[] of an average wage on each inhabitant's health; the median was {value medianWageShare}[].

:::figure costMortalityWages
The same as the first figure, with spending counted as a share of the average annual wage per full-time employee.
:::

Ranked by spending per person from the highest, Germany is {value focusRankPps}[] in purchasing power and {value focusRankWages}[] in wages. Its place hardly changes, and it still lies {value focusResidualWages}[]. Other countries move far. A country moves up where wages are low against its general prices and down where they are high: furthest up move {value moversUp}[], furthest down {value moversDown}[]. {value commuterNote}[]

Spending in wages explains less of the spread in treatable mortality, {value rSquaredWages}[] instead of {value rSquared}[]: much of what spending in PPS has in common with mortality is wealth, and dividing by the wage takes part of the wealth out. By the same rule as before, the high performers in wages are {value performerNamesWages}[]. {value performersChange}[].

:::figure lensTable
Each country's spending per person in both lenses, in the same year, and its rank in each from the highest. A country moves up when its money buys more work than goods, against the others.
:::

Which lens is right depends on the question. To ask how much of its means a country gives up for health, what else its people could have bought, PPS is the right one, or the share of GDP. To ask whether a country gets less care for its money than others, the wage lens comes closer, because most of what the money buys is work. Neither captures three things. Medicines and medical devices are bought on world markets at prices that do not follow local wages; for them PPS, or even exchange rates, are the better yardstick. The mix of skills differs: what a doctor earns against the average wage varies between countries, and one country leaves to nurses what another does with doctors. And only part of health spending pays wages, a part that differs between countries, so the true correction lies somewhere between the two lenses. Purchasing power parities for health alone would settle it, but for the care that governments and insurers pay for they are mostly derived from what the staff are paid, and Eurostat does not publish them for health spending as a whole. The wage lens is the stand-in that a reader can check.

# The high performers

The {model "high-performers"}[high performers] are the countries that spend less than the median and have lower treatable mortality than the median. The rule finds {value performerCount}[]: {value performerNames}[]. Each spends {value performerSpendingShare}[] of what Germany spends, and loses fewer people to treatable causes.

:::figure sideBySide
The latest value of each series, with its year, and the median of all countries compared. Unmet need counts people who needed a medical examination but did not get one because it cost too much, was too far, or the wait was too long.
:::

:::figure mortalityOverTime
{value mortalityTrend}[]
:::

:::figure spendingOverTime
Spending per person in purchasing power standards, at current prices: the rise includes inflation.
:::

# Where Germany's money goes

:::figure byFunction
Spending per person by what it pays for, in each country's latest year.
:::

In {value gapYear}[], Germany spent {value totalGap}[] more per person than the mean of the high performers. The largest part of the difference, {value longTermGap}[] or {value longTermShare}[], is long-term care: nursing for the old and the chronically ill. That part must be read with care. Eurostat warns that countries record it differently, and in Spain and Italy much of such care is given by families, unpaid and uncounted.

Inpatient care, the treatment of patients who stay in hospital overnight, accounts for {value inpatientGap}[], or {value inpatientShare}[] of the difference. Medicines bought outside hospital account for {value medicinesGap}[], or {value medicinesShare}[]. Administration costs Germany {value focusAdministration}[] per person against {value performerAdministration}[]: Germany's money passes through many statutory health insurers that compete for members (the [GKV-Spitzenverband lists them](https://www.gkv-spitzenverband.de/service/krankenkassenliste/krankenkassen.jsp)), that of {value performerNames}[] mostly through one national system each.

:::figure functionGap
Germany's spending per person on each function less the mean of the high performers.
:::

Split by who receives the money, the difference looks different. Germany's hospitals receive only {value hospitalGap}[] more per person than those of the high performers, though Germany spends much more on inpatient care: in Spain and Italy hospitals also run much of the outpatient care that in Germany doctors in their own practices provide. Those practices, with the services that nurse people at home, receive {value ambulatoryGap}[] more; nursing homes {value residentialGap}[] more.

:::figure byProvider
The same money split by who receives it.
:::

:::figure providerGap
Germany's spending per person at each kind of provider less the mean of the high performers.
:::

# Hospitals

Germany has {value focusBeds}[] hospital beds per 100,000 people, {value bedsRank}[]; the high performers have {value performerBeds}[] on average. A German patient stays {value focusStay}[] on average, against {value performerStay}[]. Germany also employs {value focusNurses}[] nurses per 100,000 people against {value performerNurses}[], but spread over many more beds and patients.

:::figure beds
Beds in hospitals per 100,000 people. The dashed line is the median.
:::

:::figure stay
The average length of a stay in hospital for curative care.
:::

:::figure bedsOverTime
Germany has cut beds since 2000, as the others have, but it started high and is still there.
:::

# What care outside hospital costs

Care outside hospital is what doctors, dentists and other practitioners do in their practices, what laboratories and ambulances do, and the medicines and appliances bought at pharmacies and shops. It cost Germany {value focusOutsideHospital}[] per person, {value outsideHospitalShare}[] of all its health spending and {value rankOutsideHospital}[] from the highest; the median of the countries compared was {value medianOutsideHospital}[]. Germany's largest items are {value largestItems}[].

:::figure ambulatoryByFunction
Spending per person on care outside hospital by function, in each country's latest year: outpatient care, care at home, ancillary services and medical goods. Nursing at home is left out: it is long-term care, counted above. {value unsplitFunctions}[]
:::

Where Germany spends more than the median, it is less on doctors than on what surrounds them. Prescribed medicines cost {value prescribedFocus}[] per person against a median of {value prescribedMedian}[], {value prescribedRank}[] from the highest of the countries that report them. Dentists cost {value dentistsFocus}[] against {value dentistsMedian}[], {value dentistsRank}[] from the highest. Physiotherapists, psychotherapists and other practitioners with outpatient rehabilitation cost {value otherFocus}[] against {value otherMedian}[]; hearing aids, glasses, wheelchairs and other appliances {value appliancesFocus}[] against {value appliancesMedian}[]; ambulances and other patient transport {value transportFocus}[] against {value transportMedian}[]; laboratories and imaging {value labFocus}[] against {value labMedian}[]. The care of doctors itself costs less than the median, as far as countries classify it alike: general practice {value gpFocus}[] against {value gpMedian}[], specialists {value specialistsFocus}[] against {value specialistsMedian}[].

:::figure outsideHospitalGap
Germany's spending per person on each item less the median of the countries that report it.
:::

:::figure ambulatoryTable
Each item for Germany, its median and Germany's rank among the countries that report it, and the country that spends most on it.
:::

The largest item is the one the wage lens says least about. Medicine prices do not follow local wages: they are set by the maker and by each country's negotiations, and they differ a lot between countries. In Germany a new medicine is sold for its first months at the price its maker asks, before the price negotiated with the health insurers applies.

Split by who receives the money, the picture of the doctors turns round. Germany's medical practices receive {value practicesFocus}[] per person against a median of {value practicesMedian}[], because in Germany specialists treat outpatients in practices of their own, where in most other countries they work in the outpatient departments of hospitals or in ambulatory centres. Germany's ambulatory centres receive {value centresFocus}[] per person, against a median of {value centresMedian}[]. Pharmacies receive {value pharmaciesFocus}[] against {value pharmaciesMedian}[]. Services that nurse people at home receive {value homeServicesFocus}[] against {value homeServicesMedian}[], mostly for nursing people who depend on help, which the split by function counts as long-term care.

Counted by provider, care outside hospital costs Germany {value focusProviderTotal}[] per person against a median of {value medianProviderTotal}[]: {value rankProviderTotal}[] from the highest, against {value rankOutsideHospital}[] by function. The two totals count different things. By provider, the money of the home care services includes their nursing of people who depend on help, which the split by function leaves out as long-term care; and the outpatient care that hospitals give is counted with the hospitals, not here. Germany nurses many people at home and leaves outpatient care to practices rather than hospitals, so both differences raise its place.

:::figure ambulatoryByProvider
The same care split by who receives the money: practices, ambulatory centres, home care services, providers of ancillary services and retailers. The outpatient departments of hospitals are counted with the hospitals, above. {value unsplitProviders}[]
:::

:::figure ambulatoryProviderTable
Each provider for Germany, its median and Germany's rank, and the country whose providers of the kind receive most.
:::

# Psychotherapy among the other practitioners

The health accounts count the practices of psychotherapists, physiotherapists, midwives and other practitioners who are not doctors as one provider, and the outpatient care they give as one function: no country's accounts say how much of it is psychotherapy. National sources fill part of the gap, Germany's best. Its statutory health insurance pays psychotherapy from an account of its own, outside the doctors' budgets, and the amount, in current prices, grew from {value psyGrowth}[]. In {value psyFocusYear}[] it came to {value psyFocusShare}[] of all that Germany spent at the practices of other practitioners, or {value psyFocusPps}[] per person.

The account also pays doctors who give psychotherapy, and their practices are counted with the doctors. In 2018 {value nonPhysicianPercent}[] of the fees went to psychological and child psychotherapists, so psychotherapy is nearer {value psyFocusShareNonPhysician}[] of the spending at other practitioners. Physiotherapy, occupational and speech therapy and the other remedies that doctors prescribe and statutory insurance pays take {value remediesShare}[]. The rest is what statutory insurance pays midwives and the other practitioners, and what private insurers, patients and other payers spend at all of these practices. The account counts only the psychotherapy paid outside the doctors' budgets; what is paid within them is missing. The share is therefore too high in that the account includes doctors, whose practices are not among the other practitioners, and too low in that it leaves out what private insurers and patients pay for psychotherapy and what is paid within the doctors' budgets. Psychiatrists are doctors: their care, and the psychotherapy they give, is counted with the medical practices.

:::figure psychotherapySplit
Germany's spending at the practices of other health practitioners, from the health accounts, and what statutory health insurance pays out of it for psychotherapy (its account 04003) and for physiotherapy and other remedies, year by year. Destatis, which compiles Germany's accounts, splits the account 04003 by who gives the care since the revision of its accounts with the reporting year 2018, and the figure starts in that year: the psychotherapy of psychological psychotherapists is counted with the other practitioners, that of doctors with the medical practices (its description of methods, 2020).
:::

:::figure psychotherapyOverTime
What Germany's statutory health insurance pays for outpatient psychotherapy and for remedies, in millions of euros at current prices, from its final accounts (KJ1).
:::

Other countries publish less, and what they publish counts different things. In Switzerland psychologists have billed compulsory health insurance themselves, on a doctor's order, since 2022, and no longer as employees of a doctor; the change was complete in 2023, when the Swiss spending at other practitioners jumped. Psychotherapy made up {value psySwissShare}[] of it in 2024, {value psySwissPps}[] per person. The amount is what was billed under compulsory insurance, including what patients pay themselves as cost-sharing; the amount for 2024 is estimated; and it includes the psychotherapy of hospitals' outpatient departments, which billed {value swissHospitalPercent}[] of it and which the accounts count with the hospitals. Counting only what psychotherapists billed from their own practices, the share is about {value psySwissSharePractices}[]. Austria's social insurers spent, by a single figure of the psychotherapists' association whose scope is not clear, {value psyAustriaShare}[] of what Austria spent at other practitioners on psychotherapy in 2022, {value psyAustriaPps}[] per person; Austrians pay much of their psychotherapy themselves, with a subsidy from their insurer. For the others no comparable series exists. In the Netherlands the basic mental health care of psychologists ceased to be counted apart in 2022, when the way care is paid for changed; France's scheme of reimbursed sessions with psychologists reports only its totals since 2022; England's talking therapies are services of the National Health Service, not practices; and for the Nordic countries no such figures were found. The table is therefore a rough guide, not a ranking.

:::figure psychotherapyTable
Psychotherapy paid by public insurance, as a share of each country's spending at the practices of other health practitioners and in PPS per person, in the latest year with both. Only public insurance is counted, while spending at other practitioners includes every payer.
:::

# Who pays, and who goes without

What Germany gets for its money is easy access. Only {value focusUnmet}[] of Germans went without an examination they needed, against {value performerUnmet}[] in the high performers, and households pay {value focusOutOfPocket}[] of the cost themselves, against {value performerOutOfPocket}[]. Part of what the high performers save, their patients pay at the counter or in waiting.

:::figure outOfPocket
The share of health spending households pay themselves, at the point of care.
:::

:::figure unmet
People of 16 and over who needed an examination but did not get one.
:::

:::figure unmetReasons
The share of people who needed an examination but did not get one, by the main reason they gave, in each country's latest year.
:::

Germans rarely go without for either reason: {value unmetCostFocus}[] for the cost, against a median of {value unmetCostMedian}[], and {value unmetWaitingFocus}[] for the wait, against {value unmetWaitingMedian}[] ({value unmetWaitingRank}[] from the best). The third reason, distance, plays almost no part in Germany: {value unmetDistanceFocus}[]. The shares are small, and so are the samples behind them: Eurostat marks Germany's figures as of low reliability {value unreliableYears}[]. Unmet need for the wait went from {value waitingRecent}[]. The survey counts only the need that people felt and did not meet; it says nothing about the quality of the care they got.

# Beyond treatable mortality

Treatable mortality measures one thing a health system does. Other measures look at how long people live in good health, at how many are limited by their health, and at how much work illness costs. Each comes from a source of its own and has weaknesses of its own, and none is a verdict alone. Two weaknesses matter most for Germany. The survey behind healthy life years, limitation, health as people rate it and unmet need moved into the Mikrozensus in 2020, and Eurostat marks breaks in Germany's series since then. Such a break does not age, so a measure with one is compared only where Germany's value of 2019, before the move, lies on the same side of the median as its latest value, and the break cannot decide whether Germany does better or worse: {value metricsBreakKept}[] pass this check, {value metricsBroken}[] do not. And sick leave is not better for being low.

:::figure scorecard
Germany's latest value of each measure, the median of the countries compared, and its rank from the best. The next two columns give how far Germany lies from the least-squares line of the measure against spending per person, in PPS and in wages, with the sign turned so that a positive number is better than spending predicts. The last column says whether the measure can be compared for Germany. Where Germany's own series breaks after the move of the survey into the Mikrozensus in 2020, the rank Germany would have with its value of 2019, before the move, is given as a check; the measure is compared only if that value lies on the same side of the median as the latest one. Sick leave is shown for context only.
:::

Germans live {value lifeFocus}[] at birth, against a median of {value lifeMedian}[] ({value lifeRank}[]). Preventable mortality, the deaths that public health and prevention could have avoided, puts Germany {value preventableRank}[] from the best; treatable mortality puts it {value treatableRank}[]. These three are computed from the registers of deaths, by the same rules in every country.

Healthy life years do not. They combine the death rates with the answers to the survey question on limitation below, and inherit its weaknesses, in Germany above all the move of the survey into the Mikrozensus. Germany's latest figures are {value hlyFocus}[] at birth, against a median of {value hlyMedian}[] ({value hlyRank}[]), and {value hly65Focus}[] at 65, against {value hly65Median}[] ({value hly65Rank}[]). But its own series at birth went from {value hlyBreak}[]; at 65, from {value hly65Break}[]. A change of that size in one year, in a year that Eurostat marks as a break, says more about the survey than about health. With its values of 2019, Germany would rank {value hlyPreBreak}[] at birth and {value hly65PreBreak}[] at 65. Neither its latest rank nor the one of 2019 can be taken at face value, and the comparison below counts neither.

:::figure costHealthyYears
Each country's spending per person and the years a person of 65 can expect to live without limitation, with the least-squares line, the medians and the frontier. Germany's value is not comparable with the others because of the breaks in its series.
:::

:::figure costHealthyYearsWages
The same, with spending counted as a share of the average wage.
:::

:::figure healthyYearsRanking
Healthy life years at 65, in each country's latest year. Germany's value is not comparable with the others because of the breaks in its series.
:::

:::figure costPreventable
Spending and preventable mortality: deaths that prevention and public health could have avoided.
:::

# Limitation and health as people see it

EU-SILC asks everyone of 16 and over whether a health problem has limited them, for at least six months, in the activities people usually do. {value limitationFocus}[] of Germans say so, against a median of {value limitationMedian}[] ({value limitationRank}[] from the best). Germany's share went from {value limitationBreak}[]; with its value of 2019 it would rank {value limitationPreBreak}[]. {value goodHealthFocus}[] call their health good or very good, against {value goodHealthMedian}[] ({value goodHealthRank}[]). Both are answers to a question, not diagnoses. The words of the question differ between languages, and so does what people count as limited: Finland, Norway, the Netherlands and Switzerland report many limitations, yet Norwegians and the Swiss live among the longest. How the survey is held matters too. In Germany it has been part of the Mikrozensus since 2020, answered mostly on paper or online, and Eurostat marks breaks in the German series.

:::figure limitationRanking
People of 16 and over limited somewhat or severely in everyday activities by a health problem for at least six months. Germany's value is not comparable with the others because of the breaks in its series.
:::

:::figure costLimitation
Spending and limitation in everyday activities.
:::

# Sick leave

The OECD counts the weeks of sick leave per full-time employee from labour force surveys: what employees say about their absence in the week the survey asks about, full and part weeks together. It is not the record of what insurers or employers pay. German employees took {value sickLeaveFocus}[] a year, about {value sickLeaveDays}[], against a median of {value sickLeaveMedian}[]: {value sickLeavePlace}[] from the fewest. Germany's series has a gap where its labour force survey moved into the Mikrozensus: {value sickLeaveGap}[], a drop that the change of the survey explains better than a change in health. It then went from {value sickLeave2023}[]. From 2022 to 2023, sick leave fell in {value sickLeaveOthers2023}[]. Germany's has since come to {value sickLeaveLevels}[], the last years before the gap. Whether the low values of 2021 and 2022 belong to the first years of the Mikrozensus rather than to health cannot be told from the series. The electronic certificate of incapacity of 2023 does not explain the rise, as an answer to the survey does not depend on it.

Sick leave measures the rules of the labour market and its customs as much as health. In Germany employers pay full wages for up to six weeks of an illness, without waiting days, once a job has lasted four weeks ([§ 3](https://www.gesetze-im-internet.de/entgfg/__3.html) and [§ 4](https://www.gesetze-im-internet.de/entgfg/__4.html) of the Entgeltfortzahlungsgesetz); where sick pay starts only after waiting days, or pays less, more people go to work while ill. That changes how much leave they take, not how the survey counts it. A low figure is not better in itself: people who work while ill are not healthier for it. Sick leave is therefore shown for context: it is placed from the fewest, not ranked from the best, it is not set against spending, and it does not count among the measures on which Germany does better or worse.

:::figure sickLeaveRanking
Weeks of sick leave per full-time employee and year, from labour force surveys.
:::

:::figure sickLeaveOverTime
Sick leave in Germany and the high performers since 2010. Germany's series has a gap where its survey moved into the Mikrozensus.
:::

# Functioning

A score of functioning from 1 to 100, on which 100 means able to work and to live among others without trouble, exists: the Global Assessment of Functioning (GAF), axis V of the fourth edition of the American manual of mental disorders, DSM-IV, still used in German psychiatry, psychosomatic medicine and rehabilitation. Its successor in DSM-5 is the WHO's disability schedule, WHODAS 2.0. The Barthel index runs from 0 to 100, but measures only independence in daily living; the degree of disability (GdB) of German law runs from 20 to 100 the other way round. The GAF is rated by a clinician on patients, so there are no figures for whole populations and none to compare countries by; the closest measure for populations is the share limited in everyday activities, above.

What exists are studies of patients. One German study with the GAF followed patients of the Techniker Krankenkasse, a large health insurer, through outpatient psychotherapy from 2005 to 2009. For the {value gafPatients}[] patients whose therapists rated them at the start and at the end, the GAF rose from {value gafBefore}[] to {value gafAfter}[], by {value gafChange}[]. The share able to work, recorded at both times for {value ablePatients}[] patients, went from {value ableBefore}[] to {value ableAfter}[]. Only patients rated at both times are counted: those who broke off therapy, or were not rated at its end, are left out, and as they are likely to have fared worse, the change is biased upwards. It is a before and after, not a comparison with patients left untreated, and the therapists rated their own patients. The study was a trial of feedback, in which the therapists of one group received reports of their patients' progress; it did not raise the GAF: {value gafEndGap}[] (p = {value gafEndP}[] in the study). The evaluations of the reform of psychotherapy in 2017, paid by the Innovation Fund of the Federal Joint Committee, do not report the GAF.

:::figure gafTable
Functioning before and after outpatient psychotherapy, rated by the therapists on the GAF from 1 to 100, and the share of patients able to work, for the patients rated at both times; the study records the two for different numbers of patients. In one group the therapists received feedback on their patients' progress during the study.
:::

# Prevention

Preventable mortality, above, counts deaths that prevention and public health could have avoided. What do countries spend on prevention, and does more of it go with fewer such deaths? The health accounts count it as one function, preventive care: programmes whose main purpose is to keep people from falling ill or to find an illness early. They split it into six kinds of programme: information, education and counselling; immunisation; early detection of disease, such as screening for cancer; monitoring of healthy people, such as check-ups and occupational health care; epidemiological surveillance and the control of disease; and preparing for disasters and emergencies.

The accounts count less prevention than happens, and they do not count it the same way everywhere. A survey of the OECD's correspondents found ([OECD Health Working Paper 101](https://doi.org/10.1787/f19e803c-en), box 2) that prevention is underestimated in most countries: advice and routine check-ups given in an ordinary consultation are mostly counted as curative care, vaccinations outside an organised programme too, and some countries count the laboratory work of screening as ancillary services. Preventive medicines, such as those against high blood pressure, are counted as medical goods, and public health work beyond care, such as food safety, environmental protection or the laws against smoking, lies outside the accounts or is counted as administration. Occupational health care is counted as monitoring of healthy people and paid mostly by employers, and several countries report nothing that employers pay for prevention, more for want of data than of such care (paragraph 40). How large the differences of booking are is not known, so they may account for part of Germany's lead below, notably in surveillance and the control of disease and in the monitoring of healthy people, which holds occupational health care.

In {value preventionYearText}[], Germany spent {value prevFocus}[] per person on prevention, against a median of {value prevMedian}[]: {value prevRank}[] from the highest, {value prevAbove}[]. {value prevBreaks}[]. That was {value prevShare}[] of its health spending, against a median of {value prevShareMedian}[] ({value prevShareRank}[]). Since 2020 the figures hold the cost of the pandemic, as testing and vaccination against COVID-19 are counted largely as prevention. Germany's spending on prevention peaked at {value prevPeak}[]. For that year Eurostat's memorandum items count {value covidPart}[]; the items count the cost of the pandemic wherever it is booked, so not all of it is prevention. In Germany the kinds of prevention that grew most to that year were {value partGrowthPeak}[]: Germany appears to book the tests as early detection of disease. {value prevMissing}[].

Before the pandemic, in {value beforePandemicText}[], Germany spent {value prevFocus2019}[] per person on prevention, against a median of {value prevMedian2019}[]: {value prevRank2019}[] from the highest, {value prevAbove2019}[]. Its share of health spending was {value prevShare2019}[], against {value prevShareMedian2019}[] ({value prevShareRank2019}[]). Germany spends much on prevention per person, as it spends much on health: it ranked {value spendingRank2019}[] in health spending per person that year. Counted in national currency and deflated by consumer prices, its spending on prevention per person changed by {value prevRealChange}[] from {value beforePandemicText}[] to {value preventionYearText}[], its health spending as a whole by {value healthRealChange}[].

:::figure preventionTable
Germany's spending on prevention per person in PPS and as a share of its health spending, the median of the countries that report it for the year, and Germany's rank from the highest. The years from 2020 contain the cost of testing and vaccination against COVID-19.
:::

:::figure preventionOverTime
Spending on prevention as a share of health spending, for Germany, the high performers and the median of the countries that report it for each year. The rise from 2020 to {value prevPeakYear}[] is mostly the cost of the pandemic.
:::

## What the money pays for

:::figure preventionByPart
Spending on prevention per person by kind of programme, in {value beforePandemicText}[], before the pandemic. Where a country does not report the kinds, or not all of them, the rest is shown as not split, and so is the sixth kind, preparing for disasters and emergencies, which Germany does not report; countries also book the same programme under different kinds.
:::

:::figure preventionPartTable
Germany's spending per person on each kind of prevention in PPS, the median of the countries that report the kind, and Germany's rank from the highest, before the pandemic and in the latest year.
:::

Before the pandemic, Germany spent more than the median on {value partsAboveMedian}[]. From {value beforePandemicText}[] to {value preventionYearText}[] the kind that grew most in Germany was {value partGrowth}[].

:::figure preventionByPartLatest
The same in the latest year.
:::

## Who pays for it

In {value preventionYearText}[], compulsory insurance, in Germany chiefly the statutory health insurance, paid {value insuranceShare}[] of Germany's spending on prevention ({value insuranceShare2019}[] in {value beforePandemicText}[]), and the federal, regional and local governments {value governmentShare}[] ({value governmentShare2019}[] in {value beforePandemicText}[], {value governmentSharePeak}[]). Employers paid {value employerShare}[], mostly for occupational health care. Across the countries that report it, employers' median share was {value employerShareMedian}[]. Where a country counts what employers pay and another does not, the two are not alike.

:::figure preventionByPayer
Spending on prevention per person by who pays it, in {value preventionYearText}[]: government schemes, compulsory health insurance, employers and households directly; the rest is voluntary insurance, charities, the rest of the world (scheme HF.4, such as care paid from abroad) and payers not known.
:::

## Prevention and preventable deaths

The comparison with outcomes is made in {value beforePandemicText}[], before the pandemic, when neither spending on prevention nor mortality held the cost and the deaths of COVID-19. In that year Germany lost {value prevMortalityFocus}[] people per 100,000 to preventable causes before the age of 75, against a median of {value prevMortalityMedian}[]: {value prevMortalityRank}[] from the lowest.

:::figure preventionMortality
Each dot is a country, in {value beforePandemicText}[]. The dashed curve is the {model "health-regression"}[least-squares line] of preventable mortality against the logarithm of spending on prevention per person; the dashed straight lines are the medians; the step line joins the countries no other country beats on both lower spending on prevention and lower preventable mortality.
:::

Across countries, more spending on prevention per person goes with {value prevSlopePps}[] when spending doubles ({value prevFitPps}[]). Germany lies {value prevFocusResidual}[]. The countries no other beats on both are {value prevFrontier}[]; {value prevCheaperBetter}[] spent less on prevention than Germany and lost fewer people to preventable causes.

:::figure preventionMortalityWages
The same, with spending on prevention counted as a share of the average annual wage per full-time employee, both in national currency.
:::

Counted {model "spending-in-wages"}[in wages], the line is {value prevFitWages}[], and Germany lies {value prevFocusResidualWages}[]. The association in PPS is {value prevPartialFit}[]. Countries that spend more on health spend more on prevention too: health spending as a whole explains {value preventionWithTotal}[] of the spread of spending on prevention across countries, and it explains {value totalSpendingFit}[]. Counted as a share of health spending, what a country chooses to give to prevention rather than to other care, more prevention goes with {value prevSlopeShare}[] preventable mortality, but the line {value prevFitShare}[].

:::figure preventionHealthyYears
Spending on prevention per person and healthy life years at birth, in {value beforePandemicText}[], before Germany's survey moved into the Mikrozensus.
:::

Healthy life years at birth, which in {value beforePandemicText}[] are not yet touched by the break in Germany's survey, can be compared too: more spending on prevention goes with {value prevHlyFit}[], and Germany lies {value prevHlyResidual}[].

None of this shows what prevention does. A comparison of countries in one year cannot separate the effect of prevention from what else differs between them. Preventable mortality is above all the result of how people live: of smoking, drinking, diet and exercise, of road safety and of work, which taxes on tobacco and alcohol, rules on advertising and smoking, and income and education shape far more than programmes of the health system. Prevention also works with a lag: a screening programme or a campaign against smoking saves lives years or decades later, and the deaths of {value beforePandemicText}[] reflect the habits and the care of the years before. Within the years the accounts cover, the lag can be checked: {value prevLagFit}[]. And what one country counts as prevention another counts as curative care, so the spending compared is not quite the same thing. That Germany ranked {value prevRank2019}[] in spending on prevention per person in {value beforePandemicText}[] and {value prevMortalityRank}[] in preventable mortality says as much about what the accounts count, and about how people live in Germany, as about the money.

# Does the money buy results?

Of the measures compared, {value metricsContext}[] is shown for context, and on {value metricsBroken}[] Germany's value of 2019, before its survey moved into the Mikrozensus, lies on the other side of the median from its latest value; these are left out of the count. On the rest, Germany does better than the median on {value metricsBetter}[], and worse on {value metricsWorse}[]. Set against what its spending predicts, it does better on {value metricsAboveLinePps}[] counted in PPS and {value metricsAboveLineWages}[] counted in wages.

This is a comparison across countries, each in one year, and it shows what goes together, not what Germany's money does. Mortality follows how people live as much as their care: smoking, drinking and diet differ between countries, and preventable mortality is by its definition mostly a matter of prevention and of how people live, not of what is spent on treatment. The advantage in access is real but small, and less certain than its rank suggests. {value unmetCostFocus}[] of Germans went without care for its cost, against a median of {value unmetCostMedian}[]: a fraction of a percentage point. Set against spending in PPS, Germany's unmet need for cost lies {value unmetCostLinePps}[] from the line, almost on it, and {value unmetCostLineWages}[] in wages. The shares are so small that Eurostat marks some of Germany's as of low reliability; unmet need for the wait went from {value waitingRecent}[], and unmet need for any reason from {value unmetRecent}[]. What the comparison does support is narrower, and rests on the registers of deaths: Germany ranks {value focusSpendingRank}[] in spending per person, its people live {value lifeFocus}[] against a median of {value lifeMedian}[], and it ranks {value treatableRank}[] on treatable and {value preventableRank}[] on preventable mortality.

# What this shows, and what it does not

Germany ranks {value focusSpendingRank}[] in health spending per person, and its people die of treatable causes more often than in {value performerNames}[], which spend {value performerSpendingShare}[] as much. Of the difference in money, the largest parts are long-term care, which is counted unevenly, and care in hospital, where Germany keeps {value hospitalBeyondPerformers}[]. Medicines and administration add a smaller part each. In return Germans wait less and pay less at the point of care. Counted in wages rather than in purchasing power, the picture keeps its shape: Germany ranks {value focusRankWages}[] in spending and still lies {value focusResidualWages}[]. Outside hospital, what Germany spends beyond the median goes above all to {value gapItems}[], not to the care of doctors.

Germany also spends much on prevention: before the pandemic it ranked {value prevRank2019}[] in spending on prevention per person, and gave {value prevShare2019}[] of its health spending to it, against a median of {value prevShareMedian2019}[]. Across countries, more spending on prevention per person goes with {value prevSlopePps}[] when it doubles, but countries that spend more on health spend more on prevention too, and counted as a share of health spending, the line {value prevFitShare}[]. A comparison of one year cannot say whether prevention lowers mortality, which it would do with a lag and against the weight of smoking, drinking and diet, nor whether Germany's prevention is too little or spent on the wrong things; and it counts only what the health accounts call prevention, which leaves out the prevention done in ordinary consultations and the public health work beyond care.

The comparison does not show that cutting hospitals would save lives. Treatable mortality depends on more than care: on how early people seek it, and on the health they bring. Preventable mortality, the deaths that prevention and public health could have avoided, is {value focusPreventable}[] per 100,000 in Germany against {value performerPreventable}[] in the high performers. That gap points to how people live, not only to how they are treated. What the comparison does show is that lower treatable mortality than Germany's is reached elsewhere with {value performerSpendingShare}[] of its spending, spent differently, although across all countries more spending goes with lower mortality.

The further measures leave this picture as it was. Of those that can be compared for Germany, it does worse than the median on {value metricsWorse}[]. Whether Germans also spend more years limited by their health cannot be told while Germany's series of the survey breaks; and sick leave says more about the rules of sick pay than about health. Germany does better on {value metricsBetter}[], by a small margin. How much of the spending outside hospital goes to psychotherapy the health accounts do not say; in Germany it is about {value psyFocusShareNonPhysician}[] of what is spent at the practices of other practitioners. The one German study of functioning found patients better at the end of therapy than at its start, without a comparison that would say how much of that the therapy did.
