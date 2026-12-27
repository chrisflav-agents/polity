import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Agenda 2010 and what followed

The labour-market and welfare reforms of 2003 to 2006, what followed for work, wages and poverty,
and how much of it a comparison with other countries can attribute to them: a synthetic control
(`Polity.SyntheticControl`) fitted to the years before, read with placebos and other choices of
donors and years. The figures and numbers first, then the text.
-/

namespace Polity.Analyses.Agenda2010

open Polity SyntheticControl

def focus : String := "DE"

def countryName (code : String) : String := ((Catalog.country? code).map (·.name)).getD code

/-- A country's name as it is written inside a sentence: "the Netherlands". -/
def countryInSentence (code : String) : String :=
  let n := countryName code
  if #["Netherlands", "United Kingdom", "United States"].contains n then "the " ++ n else n

def indicatorName (id : String) : String := ((Catalog.indicator? id).map (·.name)).getD id

/-- A country's name in the language. -/
def countryNameIn (l : Locale) (code : String) : String :=
  ((Catalog.country? code).map fun c => (Catalog.localizeCountry l c).name).getD code

/-- A country's name as German writes it inside a sentence, with its article where it takes one:
"die Niederlande", "dem Vereinigten Königreich". -/
def countryDe (code : String) (dative := false) : String :=
  match code with
  | "NL" => if dative then "den Niederlanden" else "die Niederlande"
  | "GB" => if dative then "dem Vereinigten Königreich" else "das Vereinigte Königreich"
  | "US" => if dative then "den Vereinigten Staaten" else "die Vereinigten Staaten"
  | "CH" | "SK" => (if dative then "der " else "die ") ++ countryNameIn .de code
  | _ => countryNameIn .de code

/-- A country's name inside a sentence, in the language. -/
def countryInSentenceIn (l : Locale) (code : String) (dative := false) : String :=
  if l == Locale.de then countryDe code dative else countryInSentence code

/-- An indicator's name in the language. -/
def indicatorNameIn (l : Locale) (id : String) : String :=
  ((Catalog.indicator? id).map fun i => (Catalog.localize l i).1.name).getD id

/-- An indicator's name in a German sentence, quoted: „Exporte“. -/
def seriesDe (id : String) : String := s!"„{indicatorNameIn .de id}“"

/-- A number as German writes it. -/
def fmtDe (v : Float) (decimals : Nat := 1) : String := formatNumberIn .de v decimals

/-- Years in a German sentence: "im Jahr 2020", "in den Jahren 2020 und 2021". -/
def inYearsDe (ys : Array String) : String :=
  if ys.size == 1 then s!"im Jahr {ys[0]!}" else s!"in den Jahren {wordListIn .de ys}"

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : Option String :=
  some (if l == Locale.de then de else en)

/-- A unit of a number of the text, in the language. -/
def unitText (l : Locale) (unit : String) : String :=
  match l with
  | .en => unit
  | .de => match unit with
    | " percentage points" | " points" => " Prozentpunkte"
    | " thousand" => " Tausend"
    | " hours" => " Stunden"
    | u => u

/-- A result that is a text, not a number. -/
def textQuantity (text : String) : Quantity := { value := 0, text }

/-- The members of the EU before 2004 besides Germany: the countries most like Germany in
institutions and income when the reforms began. -/
def eu15 : Array String := #["AT", "BE", "DK", "ES", "FI", "FR", "GB", "GR", "IE", "IT", "LU",
  "NL", "PT", "SE"]

/-- Every other country of polity's catalog. -/
def oecd : Array String := (Catalog.countries.map (·.code)).filter (· != focus)

/-- The euro-area countries that received financial assistance from the EU in the euro crisis
(Cyprus, which is not in the catalog, besides). -/
def programmeCountries : Array String := #["GR", "IE", "PT", "ES"]

def euroAssistance : Link :=
  { label := "European Commission, Financial assistance to euro area countries",
    url := "https://economy-finance.ec.europa.eu/eu-financial-assistance/euro-area-countries_en" }

/-- The German labels of the publications whose labels have English words, by address. The pages
of the Federal Law Gazette are "S." in German (`labelIn`). -/
def labelsDe : Array (String × String) := #[
  (euroAssistance.url, "Europäische Kommission, Finanzhilfe für Länder des Euroraums"),
  ("https://dserver.bundestag.de/btp/15/15032.pdf", "Deutscher Bundestag, Plenarprotokoll 15/32, \
    14. März 2003 (Regierungserklärung „Mut zum Frieden und Mut zur Veränderung“)")]

/-- The authors of a citation as German writes them: "Krause und Uhlig (2012), …". -/
def authorsDe (label : String) : String :=
  match label.splitOn " (" with
  | a :: rest => " (".intercalate ((a.replace " and " " und ") :: rest)
  | [] => label

/-- A publication's label in the language. -/
def labelIn (l : Locale) (link : Link) : String :=
  if l == Locale.en then link.label else
  match labelsDe.find? (·.1 == link.url) with
  | some (_, d) => d
  | none => authorsDe (link.label.replace ", p. " ", S. ")

/-- Record a publication, labelled in the computation's language. -/
def citeIn (link : Link) : Calc Unit := do
  Calc.cite { link with label := labelIn (← Calc.locale) link }

def withoutProgrammes (pool : Array String) : Array String :=
  pool.filter (!programmeCountries.contains ·)

/-- The first year with data for the whole of Germany, the last before the reforms, the first of
the financial crisis and the last before the pandemic. -/
def preFrom : Nat := 1991
def preTo : Nat := 2002
def postFrom : Nat := 2003
def crisisYear : Nat := 2009
def longTo : Nat := 2019

/-- The two outcomes compared across countries. -/
def employmentId : String := "employment-rate-lfs"
def unemploymentId : String := "unemployment-rate-lfs"

/-! ## Reading series -/

/-- The value of a series in a year. -/
def yearValue (c id : String) (y : Nat) : Calc Float := do
  let s ← Calc.series c id
  Calc.need s!"{id} of {c} in {y}" (s.annualValue? y)

/-- The value of a series of the focus country in a year, as a number of the text. -/
def valueAt (id : String) (y : Nat) (decimals : Nat := 1) (unit : String := "%")
    (c : String := focus) : Calc Quantity := do
  let v ← yearValue c id y
  Calc.step (tr s!"Took {indicatorName id} in {countryName c} in {y}."
    s!"Den Wert der Reihe {seriesDe id} für {countryDe c} im Jahr {y} abgelesen.")
  return { value := v, decimals, unit := unitText (← Calc.locale) unit }

/-- The latest year of a series of the focus country. -/
def latestYearOf (id : String) (c : String := focus) : Calc Nat := do
  let s ← Calc.series c id
  Calc.need s!"observations of {id}" (s.observations.back?.map (·.period.year))

def latestValue (id : String) (decimals : Nat := 1) (unit : String := "%") : Calc Quantity := do
  valueAt id (← latestYearOf id) decimals unit

def latestYear (id : String) : Calc Quantity := do
  let y ← latestYearOf id
  Calc.step (tr s!"Took the latest year of {indicatorName id} in {countryName focus}."
    s!"Das letzte Jahr der Reihe {seriesDe id} für {countryDe focus} abgelesen.")
  return textQuantity (toString y)

/-- The change of a series of the focus country from one year to another. -/
def changeBetween (id : String) (a b : Nat) (decimals : Nat := 1)
    (unit : String := " percentage points") : Calc Quantity := do
  let x ← yearValue focus id a
  let y ← yearValue focus id b
  let l ← Calc.locale
  Calc.step (tr s!"Subtracted {indicatorName id} in {a} from that in {b}."
    s!"Den Wert der Reihe {seriesDe id} von {a} von dem von {b} abgezogen.")
    (formulaIn l "change = b − a" "Veränderung = b − a")
  return { value := y - x, decimals, unit := unitText l unit }

/-- The change in percent of a series of the focus country from one year to another. -/
def growthBetween (id : String) (a b : Nat) (c : String := focus) : Calc Quantity := do
  let x ← yearValue c id a
  let y ← yearValue c id b
  Calc.step (tr s!"Divided {indicatorName id} of {countryName c} in {b} by that in {a}."
    s!"Den Wert der Reihe {seriesDe id} für {countryDe c} von {b} durch den von {a} geteilt.")
    (formulaIn (← Calc.locale) "change = (b ÷ a − 1) × 100" "Veränderung = (b ÷ a − 1) × 100")
  return { value := (y / x - 1) * 100, decimals := 0, unit := "%" }

/-- The year in which a series of the focus country was highest between two years, and its
value. -/
def peak (id : String) (a b : Nat) : Calc (Nat × Float) := do
  let s ← Calc.series focus id
  let vs := (years a b).filterMap fun y => (s.annualValue? y).map (y, ·)
  Calc.step (tr s!"Took the year in which {indicatorName id} was highest from {a} to {b}."
    s!"Das Jahr abgelesen, in dem die Reihe {seriesDe id} von {a} bis {b} am höchsten war.")
  Calc.need s!"values of {id}" (vs.foldl (init := none) fun acc p =>
    match acc with
    | some q => if p.2 > q.2 then some p else some q
    | none => some p)

def peakYear (id : String) (a b : Nat) : Calc Quantity := do
  return textQuantity (toString (← peak id a b).1)

def peakValue (id : String) (a b : Nat) (decimals : Nat := 1) (unit : String := "%") :
    Calc Quantity := do
  return { value := (← peak id a b).2, decimals, unit := unitText (← Calc.locale) unit }

/-- The median over the countries with a value in a year, at least `least` of them. -/
def medianIn (id : String) (cs : Array String) (y : Nat) (least : Nat := 10) :
    Calc (Option Float) := do
  let vs ← cs.filterMapM fun c => do
    return (← Calc.series? c id).bind (·.annualValue? y)
  return if vs.size < least then none else Health.median? vs

def medianAt (id : String) (y : Nat) (decimals : Nat := 1) (unit : String := "%") :
    Calc Quantity := do
  let some m ← medianIn id eu15 y | throw s!"too few countries with {id} in {y}"
  Calc.uses Models.median (tr s!"Took the median of {indicatorName id} in {y} over the countries \
    of the EU-15 besides Germany with a value, at least ten of the fourteen."
    s!"Den Median der Reihe {seriesDe id} im Jahr {y} über die Länder der EU-15 außer \
    Deutschland mit einem Wert gebildet, mindestens zehn der vierzehn.")
  return { value := m, decimals, unit := unitText (← Calc.locale) unit }

/-- A line of the EU-15 median by year, for the years with at least ten countries. -/
def medianLine (id : String) (a b : Nat) : Calc Line := do
  let pts ← (years a b).filterMapM fun y => do
    return (← medianIn id eu15 y).map fun v =>
      ({ t := y.toFloat + 0.5, v, period := toString y } : LinePoint)
  Calc.uses Models.median (tr s!"Drew the median of {indicatorName id} over the countries of the \
    EU-15 besides Germany, in the years in which at least ten of the fourteen have a value."
    s!"Den Median der Reihe {seriesDe id} über die Länder der EU-15 außer Deutschland \
    gezeichnet, in den Jahren, in denen mindestens zehn der vierzehn einen Wert haben.")
  let late ← eu15.filterMapM fun c => do
    let s? ← Calc.series? c id
    let first := s?.bind fun s => (s.observations.find? (·.period.year ≥ a)).map (·.period.year)
    return match first with
      | none => some (s!"{countryName c} (none)", s!"{countryDe c} (keine Werte)")
      | some y => if y > a then some (s!"{countryName c} (from {y})",
          s!"{countryDe c} (ab {y})") else none
  unless late.isEmpty do
    Calc.note (tr s!"{indicatorName id}: the median is of fewer countries where some have no value: \
      {wordList (late.map (·.1))}."
      s!"{indicatorNameIn .de id}: Wo einige Länder keinen Wert haben, ist der Median über weniger \
      Länder gebildet: {wordListIn .de (late.map (·.2))}.")
  return { id := "eu15", name := (tr "EU-15 median, without Germany"
             "Median der EU-15 ohne Deutschland").get (← Calc.locale), color := some "--muted",
           points := pts, breaks := gapsOf pts }

/-- The line of a series of the focus country from a year on, broken where years are missing. -/
def focusLine (id : String) (name : LText) (since : Nat) (color : Option String := none) :
    Calc Line := do
  let s ← Calc.series focus id
  return Line.ofSeries s (name.get (← Calc.locale)) (since := since) (color := color) (gaps := true)

/-- The breaks the catalogue records for the focus country's series, cited and noted. -/
def breakNotes (ids : Array String) : Calc Unit := do
  for b in Catalog.seriesBreaks do
    if b.country == focus && ids.contains b.indicator then
      Calc.note (tr s!"{indicatorName b.indicator}: a break in the series in {b.period}, when \
        {b.reason}; the years before and after are not comparable."
        (if b.reasonDe.isEmpty then "" else s!"{indicatorNameIn .de b.indicator}: {b.period} ein \
          Bruch in der Reihe, als {b.reasonDe}; die Jahre davor und danach sind nicht \
          vergleichbar."))
      Calc.cite (b.sourceIn (← Calc.locale))

/-- A marker of a date. -/
def marker (id date title : String) (emphasis := false) : Marker :=
  { id, t := (fractionalYearOfDate? date).getD 0, title, emphasis }

def reformMarkers (l : Locale := .en) : Array Marker := #[
  marker "hartz-i" "2003-01-01" ((tr "Hartz I and II, 2003" "Hartz I und II, 2003").get l) true,
  marker "hartz-iv" "2005-01-01" "Hartz IV, 2005" true,
  marker "crisis" "2008-09-15" ((tr "Financial crisis, 2008" "Finanzkrise, 2008").get l)]

/-- A line figure of the focus country with the reforms marked. -/
def lineFigure (title yUnit : LText) (lines : Array Line) (decimals : Nat := 1)
    (since : Nat := preFrom) (extra : Array Marker := #[]) : Calc Figure := do
  let loc ← Calc.locale
  Calc.step (tr "Drew the series as published, broken where years are missing, with the reforms \
    marked." "Die Reihen wie veröffentlicht gezeichnet, unterbrochen, wo Jahre fehlen, und die \
    Reformen markiert.")
  return { title := title.get loc, kind := .line, decimals, yUnit := yUnit.get loc,
           lines := lines.zipIdx.map fun (l, i) =>
             if l.color.isSome then l else { l with color := some s!"--cat-{i + 1}" },
           markers := reformMarkers loc ++ extra,
           xDomain := some (since.toFloat, ((← latestYearOf employmentId) + 1).toFloat) }

/-- The years from `a` to `b` in which the provider flags a break in a series of the focus
country. -/
def flaggedBreaks (id : String) (a b : Nat) : Calc (Array Nat) := do
  let s ← Calc.series focus id
  Calc.step (tr s!"Took the years from {a} to {b} in which the provider flags a break in \
    {indicatorName id}." s!"Die Jahre von {a} bis {b} abgelesen, in denen der Datenanbieter einen \
    Bruch in der Reihe {seriesDe id} kennzeichnet.")
  return (s.observations.filter fun o =>
    o.period.year ≥ a && o.period.year ≤ b && o.flag.any (·.contains 'b')).map (·.period.year)

def breakMarker (id : String) (y : Nat) (l : Locale := .en) : Marker :=
  { id := s!"break-{id}", t := y.toFloat,
    title := (tr s!"Break in {indicatorName id}, {y}" s!"Bruch in der Reihe {seriesDe id}, {y}").get l }

/-! ## What the reforms changed -/

def bgbl (label year page : String) : Link :=
  { label, url := s!"https://www.bgbl.de/xaver/bgbl/start.xav?startbk=Bundesanzeiger_BGBl&\
      jumpTo=bgbl1{year}s{page}.pdf" }

def agendaSpeech : Link :=
  { label := "Deutscher Bundestag, Plenarprotokoll 15/32, 14 March 2003 (government statement \
      \"Mut zum Frieden und Mut zur Veränderung\")",
    url := "https://dserver.bundestag.de/btp/15/15032.pdf" }

/-- One measure of the Agenda 2010. -/
structure Measure where
  date : String
  title : LText
  nativeTitle : String
  what : LText
  source : Link

def measures : Array Measure := #[
  { date := "2003-01-01", title := "Hartz I", nativeTitle := "Erstes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := tr "Personnel service agencies at every job centre to place the unemployed as agency \
      workers; from 2004 the limits on temporary agency work (its longest duration, the bans on \
      re-hiring and on matching a contract to one assignment) were lifted, with equal pay unless \
      a collective agreement says otherwise."
      "Personal-Service-Agenturen bei jedem Arbeitsamt, die Arbeitslose als Leiharbeitnehmer \
      vermitteln; ab 2004 fielen die Beschränkungen der Leiharbeit (die Höchstdauer der \
      Überlassung, das Wiedereinstellungsverbot und das Synchronisationsverbot), mit gleichem \
      Lohn, soweit kein Tarifvertrag etwas anderes bestimmt.",
    source := bgbl "BGBl. I 2002, p. 4607" "02" "4607" },
  { date := "2003-04-01", title := "Hartz II", nativeTitle := "Zweites Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := tr "Mini-jobs: the earnings limit without the employee's social contributions rose from \
      €325 to €400 a month, and a mini-job beside a main job became free of them too; midi-jobs \
      from €400 to €800 with reduced contributions; the start-up subsidy for the unemployed \
      (Ich-AG) from January."
      "Minijobs: Die Verdienstgrenze ohne eigene Sozialbeiträge der Beschäftigten stieg von 325 € \
      auf 400 € im Monat, und auch ein Minijob neben einer Hauptbeschäftigung wurde von ihnen \
      frei; Midijobs von 400 € bis 800 € mit verminderten Beiträgen; ab Januar der \
      Existenzgründungszuschuss für Arbeitslose (Ich-AG).",
    source := bgbl "BGBl. I 2002, p. 4621" "02" "4621" },
  { date := "2004-01-01", title := "Hartz III", nativeTitle := "Drittes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := tr "The Federal Employment Service became the Federal Employment Agency \
      (Bundesagentur für Arbeit), with job centres organised around placement."
      "Aus der Bundesanstalt für Arbeit wurde die Bundesagentur für Arbeit, mit Arbeitsagenturen, \
      die auf die Vermittlung ausgerichtet sind.",
    source := bgbl "BGBl. I 2003, p. 2848" "03" "2848" },
  { date := "2004-01-01",
    title := tr "Dismissal protection and unemployment benefit" "Kündigungsschutz und Arbeitslosengeld",
    nativeTitle := "Gesetz zu Reformen am Arbeitsmarkt",
    what := tr "Dismissal protection no longer applies to firms of up to ten employees for those \
      hired from 2004 (five before); unemployment benefit (Arbeitslosengeld I) is paid for at \
      most twelve months, eighteen from 55, for claims from February 2006 (up to 32 months \
      before)."
      "Der Kündigungsschutz gilt für ab 2004 Eingestellte nicht mehr in Betrieben mit bis zu zehn \
      Beschäftigten (zuvor fünf); das Arbeitslosengeld (Arbeitslosengeld I) wird für Ansprüche \
      ab Februar 2006 höchstens zwölf Monate gezahlt, ab 55 Jahren achtzehn (zuvor bis zu \
      32 Monate).",
    source := bgbl "BGBl. I 2003, p. 3002" "03" "3002" },
  { date := "2004-01-01", title := tr "Crafts code" "Handwerksordnung", nativeTitle := "Drittes Gesetz zur Änderung der \
      Handwerksordnung",
    what := tr "A master craftsman's diploma is no longer needed to open a business in 53 of the 94 \
      licensed crafts."
      "In 53 der 94 zulassungspflichtigen Handwerke ist für die Gründung eines Betriebs kein \
      Meisterbrief mehr nötig.",
    source := bgbl "BGBl. I 2003, p. 2934" "03" "2934" },
  { date := "2004-01-01", title := tr "Health reform" "Gesundheitsreform", nativeTitle := "GKV-Modernisierungsgesetz \
      (GMG)",
    what := tr "A practice fee of €10 per quarter for visits to a doctor (Praxisgebühr, abolished \
      in 2013), higher co-payments, and some benefits no longer paid by statutory insurance."
      "Eine Praxisgebühr von 10 € je Quartal für Arztbesuche (2013 abgeschafft), höhere \
      Zuzahlungen, und einige Leistungen zahlt die gesetzliche Krankenversicherung nicht mehr.",
    source := bgbl "BGBl. I 2003, p. 2190" "03" "2190" },
  { date := "2004-01-01", title := tr "Income tax, second step" "Einkommensteuer, zweite Stufe",
    nativeTitle := "Steuersenkungsgesetz; Haushaltsbegleitgesetz 2004",
    what := tr "The step of the income tax reform of 2000 put off from 2003, with part of the step \
      of 2005 brought forward: the entry rate fell from 19.9% to 16% and the top rate from 48.5% \
      to 45%."
      "Die von 2003 verschobene Stufe der Einkommensteuerreform von 2000, mit einem vorgezogenen \
      Teil der Stufe von 2005: Der Eingangssteuersatz sank von 19,9 % auf 16 % und der \
      Spitzensteuersatz von 48,5 % auf 45 %.",
    source := bgbl "BGBl. I 2003, p. 3076" "03" "3076" },
  { date := "2005-01-01", title := "Hartz IV", nativeTitle := "Viertes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := tr "Unemployment assistance, which had paid a share of the last wage without a time \
      limit, and social assistance for those able to work merged into one benefit for those in \
      need (Arbeitslosengeld II), set by need, not by the last wage, with stricter duties to \
      accept work."
      "Die Arbeitslosenhilfe, die zeitlich unbegrenzt einen Teil des letzten Lohns gezahlt hatte, \
      und die Sozialhilfe für Erwerbsfähige wurden zu einer Leistung für Bedürftige \
      zusammengelegt (Arbeitslosengeld II), bemessen nach dem Bedarf, nicht nach dem letzten \
      Lohn, mit strengeren Zumutbarkeitsregeln.",
    source := bgbl "BGBl. I 2003, p. 2954" "03" "2954" },
  { date := "2005-01-01", title := tr "Income tax, last step" "Einkommensteuer, letzte Stufe",
    nativeTitle := "Steuersenkungsgesetz",
    what := tr "The entry rate fell to 15% and the top rate to 42%."
      "Der Eingangssteuersatz sank auf 15 % und der Spitzensteuersatz auf 42 %.",
    source := bgbl "BGBl. I 2000, p. 1433" "00" "1433" },
  { date := "2005-07-01", title := tr "Pension sustainability factor" "Nachhaltigkeitsfaktor",
    nativeTitle := "RV-Nachhaltigkeitsgesetz",
    what := tr "Pensions rise more slowly when the number of pensioners grows faster than the number \
      of contributors; first applied to the adjustment of July 2005. From 2006 the earliest age \
      for the pension after unemployment or partial retirement rose step by step from 60 to 63 \
      (§ 237 SGB VI)."
      "Die Renten steigen langsamer, wenn die Zahl der Rentner schneller wächst als die der \
      Beitragszahler; zuerst bei der Anpassung zum Juli 2005 angewandt. Ab 2006 stieg das \
      früheste Alter für die Altersrente wegen Arbeitslosigkeit oder nach Altersteilzeit \
      schrittweise von 60 auf 63 Jahre (§ 237 SGB VI).",
    source := bgbl "BGBl. I 2004, p. 1791" "04" "1791" },
  { date := "2006-02-01", title := tr "Shorter unemployment benefit" "Kürzeres Arbeitslosengeld",
    nativeTitle := "Gesetz zu Reformen am Arbeitsmarkt",
    what := tr "The shorter duration of unemployment benefit took effect for new claims."
      "Die kürzere Bezugsdauer des Arbeitslosengelds galt nun für neue Ansprüche.",
    source := bgbl "BGBl. I 2003, p. 3002" "03" "3002" }]

/-- The first and the last year in which a measure of the table took effect. -/
def reformYears : Option (String × String) :=
  let years := measures.map fun m => (m.date.splitOn "-").headD ""
  match years.toList.mergeSort (· ≤ ·) with
  | [] => none
  | ys => some (ys.head!, ys.getLast!)

/-- The columns of a table in the language, each given in English and German. -/
def columnsIn (l : Locale) (cs : Array (String × String)) : Array String :=
  cs.map fun (en, de) => (tr en de).get l

/-- A date as the language writes it in a table: `2003-01-01`, `01.01.2003`. -/
def dateIn (l : Locale) (date : String) : String :=
  match l, date.splitOn "-" with
  | .de, [y, m, d] => s!"{d}.{m}.{y}"
  | _, _ => date

def timeline : Calc Figure := do
  let l ← Calc.locale
  Calc.step (tr "Listed the measures of the Agenda 2010 by the date they took effect, each with the \
    law that made it, as published in the Federal Law Gazette."
    "Die Maßnahmen der Agenda 2010 nach dem Tag ihres Inkrafttretens aufgeführt, jede mit dem \
    Gesetz, das sie einführte, wie im Bundesgesetzblatt verkündet.")
  citeIn agendaSpeech
  for m in measures do citeIn m.source
  return { title := (tr "The measures of the Agenda 2010" "Die Maßnahmen der Agenda 2010").get l,
           kind := .table,
           columns := columnsIn l #[("In force from", "In Kraft ab"), ("Measure", "Maßnahme"),
             ("Law", "Gesetz"), ("What it changed", "Was sie änderte")],
           cells := measures.map fun m =>
             #[{ text := dateIn l m.date }, { text := m.title.get l },
               { text := m.nativeTitle, href := m.source.url }, ({ text := m.what.get l } : Cell)] }

def measureCount : Calc Quantity := do
  Calc.step (tr "Counted the measures of the table." "Die Maßnahmen der Tabelle gezählt.")
  return { value := measures.size.toFloat, decimals := 0 }

/-! ## Unemployment and employment -/

/-- The line of Germany. -/
def germany : LText := tr "Germany" "Deutschland"

/-- The unit of the employment rate. -/
def employmentUnit : LText := tr "% of people 15–64" "% der 15- bis 64-Jährigen"

def unemploymentFigure : Calc Figure := do
  let lfs ← focusLine unemploymentId (tr "By the labour force survey (ILO)"
    "Nach der Arbeitskräfteerhebung (ILO)") preFrom
  let reg ← focusLine "unemployment-rate-long" (tr "Registered (Bundesagentur für Arbeit)"
    "Registriert (Bundesagentur für Arbeit)") preFrom
  breakNotes #[unemploymentId, "unemployment-rate-long"]
  Calc.note (tr "The registered rate counts those registered with the employment agency, from 2005 \
    with the recipients of Arbeitslosengeld II able to work; the survey counts those without \
    work who looked for it and could start, whether registered or not."
    "Die registrierte Quote zählt die bei der Arbeitsagentur arbeitslos Gemeldeten, ab 2005 mit \
    den erwerbsfähigen Beziehern von Arbeitslosengeld II; die Erhebung zählt alle, die ohne \
    Arbeit waren, Arbeit suchten und sie aufnehmen konnten, ob gemeldet oder nicht.")
  lineFigure (tr "Unemployment in Germany" "Arbeitslosigkeit in Deutschland") "%" #[lfs, reg]
    (extra := #[breakMarker unemploymentId 2005 (← Calc.locale)])

def unemploymentPeakYear : Calc Quantity := peakYear unemploymentId preFrom longTo
def unemploymentPeak : Calc Quantity := peakValue unemploymentId preFrom longTo
def unemploymentBefore : Calc Quantity := valueAt unemploymentId preTo
def unemploymentPreCrisis : Calc Quantity := valueAt unemploymentId 2008
def unemploymentLong : Calc Quantity := valueAt unemploymentId longTo
def unemploymentLatest : Calc Quantity := latestValue unemploymentId
def latestLfsYear : Calc Quantity := latestYear unemploymentId

/-- The rise of the registered count in the year it began to count ALG II recipients. -/
def registeredJump : Calc Quantity := do
  breakNotes #["registered-unemployed"]
  changeBetween "registered-unemployed" 2004 2005 0 " thousand"

def registeredPeak : Calc Quantity := peakValue "registered-unemployed" preFrom longTo 0 " thousand"
def registeredPeakYear : Calc Quantity := peakYear "registered-unemployed" preFrom longTo

def longTermFigure : Calc Figure := do
  let de ← focusLine "long-term-unemployment-share" germany preFrom
  let m ← medianLine "long-term-unemployment-share" preFrom (← latestYearOf
    "long-term-unemployment-share")
  breakNotes #["long-term-unemployment-share"]
  lineFigure (tr "Unemployed for a year or more" "Ein Jahr oder länger arbeitslos")
    (tr "% of the unemployed" "% der Arbeitslosen") #[de, m]

def longTermBefore : Calc Quantity := valueAt "long-term-unemployment-share" preTo
def longTermPeakYear : Calc Quantity := peakYear "long-term-unemployment-share" postFrom longTo
def longTermPeak : Calc Quantity := peakValue "long-term-unemployment-share" postFrom longTo
def longTermLong : Calc Quantity := valueAt "long-term-unemployment-share" longTo
def longTermMedianLong : Calc Quantity := medianAt "long-term-unemployment-share" longTo

def employmentFigure : Calc Figure := do
  let de ← focusLine employmentId germany preFrom
  let m ← medianLine employmentId preFrom (← latestYearOf employmentId)
  breakNotes #[employmentId]
  lineFigure (tr "People of 15 to 64 in work" "Erwerbstätige im Alter von 15 bis 64 Jahren")
    employmentUnit #[de, m] (extra := #[breakMarker employmentId 2005 (← Calc.locale)])

def employmentBefore : Calc Quantity := valueAt employmentId preTo
def employmentPreCrisis : Calc Quantity := valueAt employmentId 2008
def employmentLong : Calc Quantity := valueAt employmentId longTo
def employmentMedianBefore : Calc Quantity := medianAt employmentId preTo
def employmentMedianLong : Calc Quantity := medianAt employmentId longTo
def hoursBefore : Calc Quantity := valueAt "hours-per-worker" preTo 0 " hours"
def hoursLong : Calc Quantity := valueAt "hours-per-worker" longTo 0 " hours"

def jobsFigure : Calc Figure := do
  let mini ← focusLine "minijobs" (tr "Mini-jobs only" "Ausschließlich Minijob") preFrom
  let agency ← focusLine "agency-workers" (tr "Agency workers" "Leiharbeitnehmer") preFrom
  breakNotes #["agency-workers"]
  Calc.note (tr "The table of mini-jobs begins in June 2003, after the mini-job reform of April 2003."
    "Die Tabelle der Minijobs beginnt im Juni 2003, nach der Minijob-Reform vom April 2003.")
  lineFigure (tr "Mini-jobs and agency work in Germany" "Minijobs und Leiharbeit in Deutschland")
    (tr "thousands, end of June" "Tausend, Ende Juni") #[mini, agency] 0
    (extra := #[breakMarker "agency-workers" 2013 (← Calc.locale)])

def minijobsFirst : Calc Quantity := valueAt "minijobs" 2003 0 " thousand"
def minijobsNext : Calc Quantity := valueAt "minijobs" 2004 0 " thousand"
def minijobsLong : Calc Quantity := valueAt "minijobs" longTo 0 " thousand"
def agencyBefore : Calc Quantity := valueAt "agency-workers" preTo 0 " thousand"
def agencyPreCrisis : Calc Quantity := valueAt "agency-workers" 2008 0 " thousand"
def agencyShare2008 : Calc Quantity := do
  let a ← yearValue focus "agency-workers" 2008
  let j ← yearValue focus "jobs-social-insurance" 2008
  Calc.step (tr "Divided the agency workers of June 2008 by the jobs with social insurance of the \
    same date." "Die Leiharbeitnehmer vom Juni 2008 durch die sozialversicherungspflichtig \
    Beschäftigten desselben Stichtags geteilt.")
    (formulaIn (← Calc.locale) "share = agency workers ÷ jobs with social insurance × 100"
      "Anteil = Leiharbeitnehmer ÷ sozialversicherungspflichtig Beschäftigte × 100")
  return { value := a / j * 100, unit := "%" }
def socialJobsLow : Calc Quantity := valueAt "jobs-social-insurance" 2005 0 " thousand"
def socialJobsBefore : Calc Quantity := valueAt "jobs-social-insurance" preTo 0 " thousand"
def socialJobsLong : Calc Quantity := valueAt "jobs-social-insurance" longTo 0 " thousand"

/-- Registered unemployment against registered vacancies, year by year. -/
def beveridgeFigure : Calc Figure := do
  let u ← Calc.series focus "registered-unemployed"
  let v ← Calc.series focus "registered-vacancies"
  breakNotes #["registered-unemployed"]
  let l ← Calc.locale
  Calc.note (tr "Firms report only part of their vacancies to the employment agency, and the share \
    they report changes over time." "Die Betriebe melden der Arbeitsagentur nur einen Teil ihrer \
    offenen Stellen, und der gemeldete Anteil ändert sich mit der Zeit.")
  Calc.step (tr s!"Took registered unemployment and registered vacancies, the yearly averages, from \
    {preFrom} to {longTo}." s!"Die Jahresdurchschnitte der registrierten Arbeitslosen und der \
    gemeldeten Arbeitsstellen von {preFrom} bis {longTo} abgelesen.")
  let pts := (years preFrom longTo).filterMap fun y => do
    let x ← u.annualValue? y
    let w ← v.annualValue? y
    return ({ id := toString y, label := toString y, name := toString y, x, y := w,
              emphasis := y ≥ 2005,
              detail := #[(tr s!"{formatNumber x 0} thousand unemployed, {formatNumber w 0} thousand \
                vacancies" s!"{fmtDe x 0} Tausend Arbeitslose, {fmtDe w 0} Tausend offene \
                Stellen").get l] } : ScatterPoint)
  return { title := (tr "Unemployment and vacancies in Germany (Beveridge curve)"
             "Arbeitslose und offene Stellen in Deutschland (Beveridge-Kurve)").get l,
           kind := .scatter, decimals := 0,
           xUnit := (tr "registered unemployed, thousands" "registrierte Arbeitslose, Tausend").get l,
           yUnit := (tr "registered vacancies, thousands" "gemeldete Arbeitsstellen, Tausend").get l,
           points := pts }

/-- Registered vacancies per hundred registered unemployed in a year. -/
def vacanciesPer100 (y : Nat) : Calc Quantity := do
  let u ← yearValue focus "registered-unemployed" y
  let v ← yearValue focus "registered-vacancies" y
  Calc.step (tr s!"Divided registered vacancies by registered unemployment in {y}."
    s!"Die gemeldeten Arbeitsstellen durch die registrierten Arbeitslosen im Jahr {y} geteilt.")
    (formulaIn (← Calc.locale) "vacancies ÷ unemployed × 100" "offene Stellen ÷ Arbeitslose × 100")
  return { value := v / u * 100, decimals := 0 }

def unemployedIn2000 : Calc Quantity := valueAt "registered-unemployed" 2000 0 " thousand"
def vacanciesIn2000 : Calc Quantity := valueAt "registered-vacancies" 2000 0 " thousand"
def unemployedIn2012 : Calc Quantity := valueAt "registered-unemployed" 2012 0 " thousand"
def vacanciesIn2012 : Calc Quantity := valueAt "registered-vacancies" 2012 0 " thousand"

def vacanciesBefore : Calc Quantity := vacanciesPer100 2004
def vacanciesPreCrisis : Calc Quantity := vacanciesPer100 2008
def vacanciesLong : Calc Quantity := vacanciesPer100 longTo

/-! ## Wages and inequality -/

def wageDistributionFigure : Calc Figure := do
  let a ← focusLine "earnings-p90-p10" (tr "90th over 10th percentile" "90. zu 10. Perzentil")
    preFrom
  let b ← focusLine "earnings-p50-p10" (tr "Median over 10th percentile" "Median zu 10. Perzentil")
    preFrom
  let c ← focusLine "earnings-p90-p50" (tr "90th percentile over median" "90. Perzentil zu Median")
    preFrom
  Calc.note (tr "Full-time employees only: the earnings of part-time workers and of mini-jobs are not \
    in these ratios." "Nur Vollzeitbeschäftigte: Die Verdienste von Teilzeitbeschäftigten und aus \
    Minijobs gehen in diese Verhältnisse nicht ein.")
  lineFigure (tr "How far apart the earnings of full-time employees in Germany are"
    "Wie weit die Verdienste der Vollzeitbeschäftigten in Deutschland auseinanderliegen")
    (tr "ratio" "Verhältnis") #[a, b, c] 2

def p9010Before : Calc Quantity := valueAt "earnings-p90-p10" 1995 2 ""
def p9010Pre : Calc Quantity := valueAt "earnings-p90-p10" preTo 2 ""
def p9010Mid : Calc Quantity := valueAt "earnings-p90-p10" 2005 2 ""
def p9010Long : Calc Quantity := valueAt "earnings-p90-p10" longTo 2 ""
def p5010Before : Calc Quantity := valueAt "earnings-p50-p10" 1995 2 ""
def p5010Mid : Calc Quantity := valueAt "earnings-p50-p10" 2005 2 ""
def p5010Long : Calc Quantity := valueAt "earnings-p50-p10" longTo 2 ""
def p9050Before : Calc Quantity := valueAt "earnings-p90-p50" 1995 2 ""
def p9050Long : Calc Quantity := valueAt "earnings-p90-p50" longTo 2 ""

def lowPayFigure : Calc Figure := do
  let de ← focusLine "low-pay-incidence" (tr "Full-time employees (OECD)"
    "Vollzeitbeschäftigte (OECD)") preFrom
  let ses ← focusLine "low-wage-share" (tr "All employees, hourly (Structure of Earnings Survey)"
    "Alle Beschäftigten, je Stunde (Verdienststrukturerhebung)") preFrom
  let m ← medianLine "low-pay-incidence" preFrom (← latestYearOf "low-pay-incidence")
  Calc.note (tr "The two German series measure differently: the OECD's counts full-time employees \
    below two thirds of the median monthly earnings of full-time employees; the Structure of \
    Earnings Survey counts all employees below two thirds of the median hourly wage, every four \
    years from 2006." "Die beiden deutschen Reihen messen unterschiedlich: Die der OECD zählt \
    Vollzeitbeschäftigte unter zwei Dritteln des Medians der Monatsverdienste der \
    Vollzeitbeschäftigten; die Verdienststrukturerhebung zählt alle Beschäftigten unter zwei \
    Dritteln des Medians der Stundenverdienste, alle vier Jahre ab 2006.")
  lineFigure (tr "Low pay in Germany" "Niedriglohn in Deutschland")
    (tr "% of employees" "% der Beschäftigten") #[de, ses, m]

def lowPayBefore : Calc Quantity := valueAt "low-pay-incidence" 1995
def lowPayMid : Calc Quantity := valueAt "low-pay-incidence" 2006
/-- The latest year up to `longTo` in which Germany has a value of low pay and at least ten of
the other countries of the EU-15 have one for the median. Read from the store without recording
it, so that the values of that year show only their own steps. -/
def lowPayYear : Calc Nat := do
  let store := (← read).store
  let id := "low-pay-incidence"
  let has (c : String) (y : Nat) : Bool := ((store.find? c id).bind (·.annualValue? y)).isSome
  let ys := (years postFrom longTo).filter fun y => has focus y && (eu15.filter (has · y)).size ≥ 10
  Calc.need s!"year with {id} for Germany and the EU-15" ys.back?

def lowPayLong : Calc Quantity := do valueAt "low-pay-incidence" (← lowPayYear)
def lowPayMedianLong : Calc Quantity := do medianAt "low-pay-incidence" (← lowPayYear)
def lowPayLongYear : Calc Quantity := do
  let y ← lowPayYear
  let _ ← Calc.series focus "low-pay-incidence"
  Calc.step (tr s!"Took the latest year up to {longTo} in which {indicatorName "low-pay-incidence"} \
    has a value for {countryName focus} and for at least ten of the other countries of the EU-15."
    s!"Als Jahr das letzte bis {longTo} bestimmt, in dem die Reihe {seriesDe "low-pay-incidence"} \
    für {countryDe focus} und für mindestens zehn der anderen Länder der EU-15 einen Wert hat.")
  return textQuantity (toString y)

/-- The real average wage of each country as an index of 1995, and the EU-15 median of the index. -/
def realWageFigure : Calc Figure := do
  let s ← Calc.series focus "real-average-wage"
  let base ← Calc.need "real wage of 1995" (s.annualValue? 1995)
  let de := (years 1995 (← latestYearOf "real-average-wage")).filterMap fun y =>
    (s.annualValue? y).map fun v =>
      ({ t := y.toFloat + 0.5, v := v / base * 100, period := toString y } : LinePoint)
  let pts ← (years 1995 (← latestYearOf "real-average-wage")).filterMapM fun y => do
    let vs ← eu15.filterMapM fun c => do
      let some t ← Calc.series? c "real-average-wage" | return none
      return do
        let b ← t.annualValue? 1995
        let v ← t.annualValue? y
        return v / b * 100
    return if vs.size < 10 then none else (Health.median? vs).map fun v =>
      ({ t := y.toFloat + 0.5, v, period := toString y } : LinePoint)
  let l ← Calc.locale
  Calc.uses Models.indexNumbers (tr "Divided each country's real average wage by its own of 1995."
    "Den realen Durchschnittslohn jedes Landes durch seinen eigenen von 1995 geteilt.")
    (formulaIn l "index(t) = wage(t) ÷ wage(1995) × 100" "Index(t) = Lohn(t) ÷ Lohn(1995) × 100")
  Calc.uses Models.median (tr "Took the median of the index over the countries of the EU-15 besides \
    Germany, in the years in which at least ten of the fourteen have a value."
    "Den Median des Index über die Länder der EU-15 außer Deutschland gebildet, in den Jahren, in \
    denen mindestens zehn der vierzehn einen Wert haben.")
  lineFigure (tr "The real average wage since 1995" "Der reale Durchschnittslohn seit 1995")
    (tr "index, 1995 = 100" "Index, 1995 = 100")
    #[{ id := "de", name := germany.get l, points := de },
      { id := "eu15", name := (tr "EU-15 median, without Germany"
          "Median der EU-15 ohne Deutschland").get l, color := some "--muted",
        points := pts }] 0 (since := 1995)

/-- The growth of the real average wage from one year to another, for Germany or the EU-15
median. -/
def realWageGrowth (a b : Nat) (median := false) : Calc Quantity := do
  if !median then return ← growthBetween "real-average-wage" a b
  let gs ← eu15.filterMapM fun c => do
    let some t ← Calc.series? c "real-average-wage" | return none
    return do return ((← t.annualValue? b) / (← t.annualValue? a) - 1) * 100
  Calc.uses Models.median (tr s!"Took the median, over the countries of the EU-15 besides Germany, \
    of the growth of the real average wage from {a} to {b}." s!"Den Median des Wachstums des \
    realen Durchschnittslohns von {a} bis {b} über die Länder der EU-15 außer Deutschland \
    gebildet.")
    (formulaIn (← Calc.locale) "growth = (b ÷ a − 1) × 100" "Wachstum = (b ÷ a − 1) × 100")
  return { value := ← Calc.need "median growth" (Health.median? gs), decimals := 0, unit := "%" }

def realWageEarly : Calc Quantity := realWageGrowth 1995 2005
def realWageEarlyMedian : Calc Quantity := realWageGrowth 1995 2005 true
def realWageLate : Calc Quantity := realWageGrowth 2005 longTo
def realWageLateMedian : Calc Quantity := realWageGrowth 2005 longTo true

def coverageBefore : Calc Quantity := valueAt "bargaining-coverage" 1995 0
def coverageMid : Calc Quantity := valueAt "bargaining-coverage" 2005 0
def coverageLong : Calc Quantity := valueAt "bargaining-coverage" longTo 0

/-! ## Poverty -/

def povertyFigure : Calc Figure := do
  let l ← Calc.locale
  let all ← focusLine "poverty-risk-rate" (tr "Everyone" "Alle") 1995
  let une ← focusLine "poverty-rate-unemployed" (tr "The unemployed (16 and over)"
    "Arbeitslose (ab 16 Jahren)") 1995
  breakNotes #["poverty-risk-rate", "poverty-rate-unemployed"]
  Calc.note (tr "Eurostat publishes the poverty rate of the unemployed in Germany for 1995–2001, 2009 \
    and from 2015 only." "Eurostat veröffentlicht die Armutsgefährdungsquote der Arbeitslosen in \
    Deutschland nur für 1995–2001, 2009 und ab 2015.")
  let later ← flaggedBreaks "poverty-risk-rate" 2006 (← latestYearOf "poverty-risk-rate")
  let laterUne ← flaggedBreaks "poverty-rate-unemployed" 2010
    (← latestYearOf "poverty-rate-unemployed")
  let both := (later ++ laterUne).foldl (init := #[]) fun acc y =>
    if acc.contains y then acc else acc.push y
  unless both.isEmpty do
    Calc.note (tr s!"Eurostat flags a later break in both series, in {wordList (both.map toString)}, \
      when EU-SILC in Germany became part of the Mikrozensus; the years before and after are not \
      comparable either." s!"Eurostat kennzeichnet einen späteren Bruch in beiden Reihen \
      {inYearsDe (both.map toString)}, als EU-SILC in Deutschland in den Mikrozensus integriert \
      wurde; auch die Jahre davor und danach sind nicht vergleichbar.")
  lineFigure (tr "At risk of poverty in Germany" "Armutsgefährdung in Deutschland") "%" #[all, une]
    (since := 1995)
    (extra := #[breakMarker "poverty-risk-rate" 2005 l] ++
      later.map fun y => { breakMarker "poverty-risk-rate" y l with
        id := s!"break-poverty-{y}", title := (tr s!"Break in both poverty rates, {y}"
          s!"Bruch in beiden Armutsgefährdungsquoten, {y}").get l })

def povertyUnemployedEchp : Calc Quantity := valueAt "poverty-rate-unemployed" 2001
def povertyAllEchp : Calc Quantity := valueAt "poverty-risk-rate" 2001
def povertyUnemployedSilc : Calc Quantity := valueAt "poverty-rate-unemployed" 2009
def povertyAllSilc : Calc Quantity := valueAt "poverty-risk-rate" 2009
def povertyUnemployedLong : Calc Quantity := valueAt "poverty-rate-unemployed" longTo
def povertyAllLong : Calc Quantity := valueAt "poverty-risk-rate" longTo
def povertyUnemployedMedianLong : Calc Quantity := do
  let some m ← medianIn "poverty-rate-unemployed" eu15 longTo | throw "too few countries"
  Calc.uses Models.median (tr s!"Took the median of the poverty rate of the unemployed in {longTo} \
    over the countries of the EU-15 besides Germany with a value, at least ten."
    s!"Den Median der Armutsgefährdungsquote der Arbeitslosen im Jahr {longTo} über die Länder \
    der EU-15 außer Deutschland mit einem Wert gebildet, mindestens zehn.")
  return { value := m, unit := "%" }

/-- How many of the EU-15 countries with a value had a higher poverty rate of the unemployed than
Germany in a year. -/
def povertyUnemployedHigher : Calc Quantity := do
  let mine ← yearValue focus "poverty-rate-unemployed" longTo
  let vs ← eu15.filterMapM fun c => do
    return (← Calc.series? c "poverty-rate-unemployed").bind (·.annualValue? longTo)
  Calc.step (tr s!"Counted the countries of the EU-15 besides Germany whose poverty rate of the \
    unemployed in {longTo} is higher than Germany's, of the {vs.size} with a value."
    s!"Die Länder der EU-15 außer Deutschland gezählt, deren Armutsgefährdungsquote der \
    Arbeitslosen im Jahr {longTo} höher ist als die Deutschlands, von den {vs.size} mit einem \
    Wert.")
  let n := (vs.filter (· > mine)).size
  -- In German the sentence begins with it: "In keinem der 13 anderen Länder … war die Quote …".
  return { value := n.toFloat, decimals := 0,
           text := (tr (if n == 0 then s!"none of the {vs.size} others with a value"
             else s!"{n} of the {vs.size} others with a value")
             (if n == 0 then s!"In keinem der {vs.size} anderen Länder mit einem Wert"
             else s!"In {n} der {vs.size} anderen Länder mit einem Wert")).get (← Calc.locale) }

def involuntaryFigure : Calc Figure := do
  let de ← focusLine "involuntary-part-time" germany preFrom
  let m ← medianLine "involuntary-part-time" preFrom (← latestYearOf "involuntary-part-time")
  lineFigure (tr "Part-time workers who wanted a full-time job"
    "Teilzeitbeschäftigte, die eine Vollzeitstelle wollten")
    (tr "% of part-time workers" "% der Teilzeitbeschäftigten") #[de, m]

def involuntaryBefore : Calc Quantity := valueAt "involuntary-part-time" preTo
def involuntaryPeakYear : Calc Quantity := peakYear "involuntary-part-time" postFrom longTo
def involuntaryPeak : Calc Quantity := peakValue "involuntary-part-time" postFrom longTo
def involuntaryLong : Calc Quantity := valueAt "involuntary-part-time" longTo

/-! ## Attribution: a synthetic Germany -/

/-- A choice of donors and years for the synthetic control. -/
structure Variant where
  label : LText := ""
  pool : Array String
  preFrom : Nat := Agenda2010.preFrom
  preTo : Nat := Agenda2010.preTo
  postFrom : Nat := Agenda2010.postFrom
  postTo : Nat := Agenda2010.longTo
  deriving Inhabited

def Variant.spec (v : Variant) : Spec :=
  { treated := focus, pool := v.pool, preYears := years v.preFrom v.preTo,
    postYears := years v.postFrom v.postTo }

def main : Variant :=
  { label := tr "EU-15, fitted 1991–2002" "EU-15, angepasst an 1991–2002", pool := eu15 }

def variants : Array Variant := #[
  main,
  { main with label := tr "EU-15, up to 2008 only" "EU-15, nur bis 2008", postTo := 2008 },
  { main with
    label := tr "EU-15, fitted 1995–2002" "EU-15, angepasst an 1995–2002", preFrom := 1995 },
  { main with
    label := tr "EU-15 without the euro-crisis programme countries"
      "EU-15 ohne die Programmländer der Eurokrise"
    pool := withoutProgrammes eu15 },
  { main with label := tr "All countries of the catalog" "Alle Länder des Katalogs", pool := oecd },
  { main with
    label := tr "All countries without the programme countries" "Alle Länder ohne die Programmländer"
    pool := withoutProgrammes oecd }]

/-- The placebo in time: a reform pretended for 1999, read up to 2002. -/
def inTime : Variant :=
  { label := tr "Placebo in time: reform pretended for 1999"
      "Zeitliches Placebo: Reform für 1999 unterstellt", pool := eu15, preTo := 1998,
    postFrom := 1999, postTo := 2002 }

/-- The outcome of every country of `cs` by year, each series recorded. -/
def outcomes (id : String) (cs : Array String) : Calc (Array Outcome) :=
  cs.filterMapM fun c => do
    let some s ← Calc.series? c id | return none
    let ys := s.observations.foldl (init := #[]) fun acc o =>
      if acc.contains o.period.year then acc else acc.push o.period.year
    return some { id := c, values := ys.filterMap fun y => (s.annualValue? y).map (y, ·) }

/-- The most steps of the descent that fits the weights; it stops earlier when they settle. -/
def maxIterations : Nat := 100000

/-- The synthetic control of an outcome for a variant. -/
def synth (id : String) (v : Variant) : Calc Result := do
  let units ← outcomes id (#[focus] ++ v.pool)
  let some r := fit units v.spec maxIterations
    | throw s!"no synthetic control of {id} for {v.label.en}"
  Calc.uses Models.syntheticControl (tr s!"Fitted weights on the donors ({v.label.en}) so that their \
    weighted average follows {indicatorName id} in Germany as closely as possible from \
    {v.preFrom} to {v.preTo}, and carried the weighted average on to {v.postTo}."
    s!"Gewichte der Vergleichsländer ({v.label.de}) so angepasst, dass ihr gewichteter \
    Durchschnitt der Reihe {seriesDe id} in Deutschland von {v.preFrom} bis {v.preTo} so genau \
    wie möglich folgt, und den gewichteten Durchschnitt bis {v.postTo} fortgeschrieben.")
    (some "w = argmin Σₜ (yₜ − Σⱼ wⱼ xⱼₜ)², wⱼ ≥ 0, Σ wⱼ = 1")
  unless r.missing.isEmpty do
    Calc.note (tr s!"Left out of the donors for want of data in some year from {v.preFrom} to \
      {v.postTo}: {wordList (r.missing.map countryName)}."
      s!"Mangels Daten in einzelnen Jahren von {v.preFrom} bis {v.postTo} nicht unter den \
      Vergleichsländern: {wordListIn .de (r.missing.map (countryDe ·))}.")
  breakNotes #[id]
  return r

def synthPlacebos (id : String) (v : Variant) : Calc (Result × Array Placebo) := do
  let r ← synth id v
  let units ← outcomes id (#[focus] ++ v.pool)
  Calc.uses Models.syntheticControl (tr "Fitted a synthetic control for every donor in turn, as if \
    it had had the reform, from the other donors; and ranked Germany's ratio of the root mean \
    squared gap after the reform to that before among all of them."
    "Für jedes Vergleichsland der Reihe nach eine synthetische Kontrolle aus den übrigen \
    Vergleichsländern angepasst, als hätte es die Reform gehabt, und Deutschlands Verhältnis der \
    Wurzel der mittleren quadratischen Abweichung nach der Reform zu der davor unter allen \
    eingeordnet.")
    (formulaIn (← Calc.locale) "p = rank ÷ number of countries" "p = Rang ÷ Zahl der Länder")
  return (r, placebos units r maxIterations)

/-- The weights of the donors that carry weight, in words. -/
def weightsText (r : Result) : String :=
  wordList ((r.mainDonors 0.01).map fun (d, w) => s!"{countryName d} ({formatNumber (w * 100) 0}%)")

/-- The same in the language; in German in the dative ("aus Frankreich (56 %), …") if asked,
else as in a table. -/
def weightsTextIn (l : Locale) (r : Result) (dative := false) : String :=
  if l == Locale.en then weightsText r else
  wordListIn .de ((r.mainDonors 0.01).map fun (d, w) =>
    s!"{if dative then countryDe d true else countryNameIn .de d} ({fmtDe (w * 100) 0} %)")

def synthFigure (id : String) (title yUnit : LText) : Calc Figure := do
  let r ← synth id main
  let l ← Calc.locale
  let pt (p : Nat × Float) : LinePoint := { t := p.1.toFloat + 0.5, v := p.2, period := toString p.1 }
  Calc.step (tr "Drew Germany and its synthetic twin."
    "Deutschland und seinen synthetischen Zwilling gezeichnet.")
  let points := unitText l " points"
  return { title := title.get l, kind := .line, decimals := 1, yUnit := yUnit.get l,
           lines := #[{ id := "de", name := germany.get l, points := r.actual.map pt },
             { id := "synthetic", name := (tr "Synthetic Germany" "Synthetisches Deutschland").get l,
               kind := .trend, points := r.synthetic.map pt }],
           markers := reformMarkers l ++ #[breakMarker id 2005 l],
           xDomain := some (preFrom.toFloat, (longTo + 1).toFloat),
           stats := #[{ label := (tr s!"Misfit before, {preFrom}–{preTo}"
                          s!"Anpassungsfehler vorher, {preFrom}–{preTo}").get l,
                        value := r.preRmspe, decimals := 2, unit := points,
                        note := some ((tr "root mean squared gap"
                          "Wurzel der mittleren quadratischen Abweichung").get l) },
             { label := (tr s!"Mean gap, {postFrom}–2008" s!"Mittlerer Abstand, {postFrom}–2008").get l,
               value := (meanGap r postFrom 2008), decimals := 1, unit := points },
             { label := (tr s!"Mean gap, {crisisYear}–{longTo}"
                 s!"Mittlerer Abstand, {crisisYear}–{longTo}").get l,
               value := (meanGap r crisisYear longTo), decimals := 1, unit := points }] }
where
  meanGap (r : Result) (a b : Nat) : Float :=
    let gs := (years a b).filterMap r.gap?
    if gs.isEmpty then 0 else gs.foldl (· + ·) 0 / gs.size.toFloat

def synthEmployment : Calc Figure :=
  synthFigure employmentId (tr "Employment rate: Germany and its synthetic twin"
    "Erwerbstätigenquote: Deutschland und sein synthetischer Zwilling") employmentUnit

def synthUnemployment : Calc Figure :=
  synthFigure unemploymentId (tr "Unemployment rate: Germany and its synthetic twin"
    "Erwerbslosenquote: Deutschland und sein synthetischer Zwilling")
    (tr "% of the labour force" "% der Erwerbspersonen")

/-- The mean gap of the main synthetic control between two years. -/
def meanGapOf (id : String) (a b : Nat) (v : Variant := main) : Calc Quantity := do
  let r ← synth id v
  let gs := (years a b).filterMap r.gap?
  let l ← Calc.locale
  Calc.step (tr s!"Took the mean gap, Germany less its twin, from {a} to {b}."
    s!"Den mittleren Abstand, Deutschland abzüglich seines Zwillings, von {a} bis {b} berechnet.")
    (formulaIn l "mean of y(t) − synthetic(t)" "Mittelwert von y(t) − synthetisch(t)")
  return { value := gs.foldl (· + ·) 0 / gs.size.toFloat, unit := unitText l " percentage points" }

def employmentGapEarly : Calc Quantity := meanGapOf employmentId postFrom 2008
def employmentGapLate : Calc Quantity := meanGapOf employmentId crisisYear longTo
def unemploymentGapEarly : Calc Quantity := meanGapOf unemploymentId postFrom 2008
def unemploymentGapLate : Calc Quantity := meanGapOf unemploymentId crisisYear longTo
def unemploymentGapPeak : Calc Quantity := meanGapOf unemploymentId 2005 2005

/-- The step that lists the donors of weight. -/
def listWeights : LText := tr "Listed the donors with a weight of at least 1%."
  "Die Vergleichsländer mit einem Gewicht von mindestens 1 % aufgeführt."

/-- The step that takes the misfit before. -/
def misfitStep : LText := tr "Took the root mean squared gap of the years the weights are fitted to."
  "Die Wurzel der mittleren quadratischen Abweichung in den Jahren berechnet, an die die Gewichte \
  angepasst sind."

/-- The donors of weight, in the words of the text: the German text says the twin is built
"aus" them. -/
def weightsQuantity (r : Result) : Calc Quantity := do
  Calc.step listWeights
  return textQuantity (weightsTextIn (← Calc.locale) r (dative := true))

def employmentWeights : Calc Quantity := do
  weightsQuantity (← synth employmentId main)

def unemploymentWeights : Calc Quantity := do
  weightsQuantity (← synth unemploymentId main)

def misfit (id : String) : Calc Quantity := do
  let r ← synth id main
  Calc.step misfitStep
  return { value := r.preRmspe, decimals := 2, unit := unitText (← Calc.locale) " percentage points" }

def employmentMisfit : Calc Quantity := misfit employmentId
def unemploymentMisfit : Calc Quantity := misfit unemploymentId

/-- The weight the main synthetic control of unemployment puts on the programme countries. -/
def unemploymentProgrammeWeight : Calc Quantity := do
  let r ← synth unemploymentId main
  citeIn euroAssistance
  Calc.step (tr "Added up the weights of the countries that received financial assistance in the \
    euro crisis." "Die Gewichte der Länder addiert, die in der Eurokrise Finanzhilfen erhielten.")
  return { value := (programmeCountries.foldl (fun s c => s + r.weightOf c) 0) * 100,
           decimals := 0, unit := "%" }

def rankOf (id : String) (v : Variant := main) : Calc (Nat × Nat × Float) := do
  let (r, ps) ← synthPlacebos id v
  let (k, p) := rank r ps
  return (k, ps.size + 1, p)

/-- A rank among `n`, in the language: `3 of 14`, `3 von 14`. -/
def ofIn (l : Locale) (k n : Nat) : String := (tr s!"{k} of {n}" s!"{k} von {n}").get l

def rankText (id : String) (v : Variant := main) : Calc Quantity := do
  let (k, n, _) ← rankOf id v
  return { value := k.toFloat, decimals := 0, text := ofIn (← Calc.locale) k n }

def pValue (id : String) (v : Variant := main) : Calc Quantity := do
  let (_, _, p) ← rankOf id v
  return { value := p, decimals := 2 }

def employmentRank : Calc Quantity := rankText employmentId
def employmentP : Calc Quantity := pValue employmentId
def unemploymentRank : Calc Quantity := rankText unemploymentId
def unemploymentP : Calc Quantity := pValue unemploymentId
def employmentRankAll : Calc Quantity := rankText employmentId variants[4]!
def employmentPAll : Calc Quantity := pValue employmentId variants[4]!
def employmentTimePlaceboRank : Calc Quantity := rankText employmentId inTime
def placeboCountries : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step (tr "Counted Germany and its donors." "Deutschland und seine Vergleichsländer gezählt.")
  return { value := (r.donors.size + 1).toFloat, decimals := 0 }

def smallestP : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step (tr "The smallest p-value the placebos can give: one over the number of countries."
    "Der kleinste p-Wert, den die Placebos ergeben können: eins durch die Zahl der Länder.")
    (formulaIn (← Calc.locale) "1 ÷ (donors + 1)" "1 ÷ (Vergleichsländer + 1)")
  return { value := 1 / (r.donors.size + 1).toFloat, decimals := 2 }

def employmentRankEarly : Calc Quantity := rankText employmentId variants[1]!

/-- The pool of all countries of the catalog. -/
def allPool : Variant := variants[4]!

def employmentWeightsAll : Calc Quantity := do
  weightsQuantity (← synth employmentId allPool)

def employmentMisfitAll : Calc Quantity := do
  let r ← synth employmentId allPool
  Calc.step misfitStep
  return { value := r.preRmspe, decimals := 2, unit := unitText (← Calc.locale) " percentage points" }

def donorCountAll : Calc Quantity := do
  let r ← synth employmentId allPool
  Calc.step (tr "Counted the donors of the synthetic control over all countries of the catalog."
    "Die Vergleichsländer der synthetischen Kontrolle über alle Länder des Katalogs gezählt.")
  return { value := r.donors.size.toFloat, decimals := 0 }

def preYearCount : Calc Quantity := do
  Calc.step (tr "Counted the years the weights are fitted to."
    "Die Jahre gezählt, an die die Gewichte angepasst sind.")
  return { value := (years preFrom preTo).size.toFloat, decimals := 0 }

/-- Germany's rank among the placebos whose misfit before is at most `factor` times its own. -/
def screenedRank (id : String) (v : Variant) (factor : Float) : Calc (Nat × Nat × Float) := do
  let (r, ps) ← synthPlacebos id v
  Calc.uses Models.syntheticControl (tr s!"Kept the placebos whose misfit before is at most \
    {formatNumber factor 0} times Germany's, and ranked Germany's ratio among them."
    s!"Nur die Placebos behalten, deren Anpassungsfehler vorher höchstens das {fmtDe factor 0}-Fache \
    des deutschen beträgt, und Deutschlands Verhältnis unter ihnen eingeordnet.")
    (formulaIn (← Calc.locale) "screened p = rank ÷ number of countries kept"
      "gefiltertes p = Rang ÷ Zahl der behaltenen Länder")
  return rankScreened r ps factor

def screenedRankText (factor : Float) : Calc Quantity := do
  let (k, n, _) ← screenedRank employmentId allPool factor
  return { value := k.toFloat, decimals := 0, text := ofIn (← Calc.locale) k n }

def screenedP (factor : Float) : Calc Quantity := do
  let (_, _, p) ← screenedRank employmentId allPool factor
  return { value := p, decimals := 2 }

def employmentRankAll5 : Calc Quantity := screenedRankText 5
def employmentPAll5 : Calc Quantity := screenedP 5
def employmentRankAll2 : Calc Quantity := screenedRankText 2
def employmentPAll2 : Calc Quantity := screenedP 2

/-- A placebo in words: the country, its ratio, its misfit before and its mean gap after. -/
def placeboText (p : Placebo) : String :=
  s!"{countryInSentence p.unit} (a ratio of {formatNumber p.ratio 1}, from a misfit before of \
    {formatNumber p.preRmspe 2} and a mean gap after of {signed p.meanPostGap} points)"
where
  signed (x : Float) : String := (if x > 0 then "+" else "") ++ formatNumber x 1

/-- A placebo in German words, in the nominative: "die Niederlande (ein Verhältnis von 8,8, …)". -/
def placeboTextDe (p : Placebo) : String :=
  s!"{countryDe p.unit} (ein Verhältnis von {fmtDe p.ratio 1}, aus einem Anpassungsfehler vorher \
    von {fmtDe p.preRmspe 2} und einem mittleren Abstand nachher von {signedDe p.meanPostGap} \
    Prozentpunkten)"
where
  signedDe (x : Float) : String := (if x > 0 then "+" else "") ++ fmtDe x 1

/-- The verb before placebos in a German sentence ("Darüber liegen …"), in their number: a
country such as die Niederlande is plural. -/
def verbDe (singular plural : String) (ps : Array Placebo) : String :=
  if ps.size == 1 && !#["NL", "US"].contains ps[0]!.unit then singular else plural

/-- The placebos of the main synthetic control of employment whose ratio is at least Germany's.
The German text carries its verb: "Darüber liegen …". -/
def employmentAbove : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step (tr "Listed the placebos whose ratio is at least Germany's, largest first, with the \
    misfit before and the mean gap after that make it." "Die Placebos aufgeführt, deren \
    Verhältnis mindestens so groß ist wie das Deutschlands, das größte zuerst, mit dem \
    Anpassungsfehler vorher und dem mittleren Abstand nachher, aus denen es sich ergibt.")
  let above := (ps.filter (·.ratio ≥ r.ratio)).qsort (·.ratio > ·.ratio)
  return { value := above.size.toFloat, decimals := 0,
           text := (tr (if above.isEmpty then "no placebo" else wordList (above.map placeboText))
             (if above.isEmpty then "liegt kein Placebo"
              else s!"{verbDe "liegt" "liegen" above} {wordListIn .de (above.map placeboTextDe)}")).get
             (← Calc.locale) }

/-- The three placebos of the main synthetic control of employment ranked next below Germany, and
how many of them have a gap downward. -/
def employmentBelow : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step (tr "Listed the three placebos whose ratio comes next below Germany's, and counted those \
    whose mean gap after is negative." "Die drei Placebos aufgeführt, deren Verhältnis direkt \
    unter dem Deutschlands folgt, und die gezählt, deren mittlerer Abstand nachher negativ ist.")
  let below := ((ps.filter (·.ratio < r.ratio)).qsort (·.ratio > ·.ratio)).extract 0 3
  let down := (below.filter (·.meanPostGap < 0)).size
  let tail := match down with
    | 0 => ""
    | 1 => ", one of them with employment below its twin"
    | 2 => ", two of them with employment below their twins"
    | _ => ", all of them with employment below their twins"
  -- The German text carries its verb: "direkt unter Deutschland folgen …".
  let tailDe := match down with
    | 0 => ""
    | 1 => ", eines davon mit einer Erwerbstätigenquote unter der seines Zwillings"
    | 2 => ", zwei davon mit einer Erwerbstätigenquote unter der ihres Zwillings"
    | _ => ", alle mit einer Erwerbstätigenquote unter der ihres Zwillings"
  return textQuantity ((tr (wordList (below.map placeboText) ++ tail)
    (s!"{verbDe "folgt" "folgen" below} {wordListIn .de (below.map placeboTextDe)}" ++ tailDe)).get
    (← Calc.locale))

/-- Germany's own ratio, misfit before and mean gap after in the main synthetic control of
employment, in the words of `placeboText`. -/
def employmentOwn : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step (tr "Took Germany's ratio, its misfit before and its mean gap from 2003 to 2019."
    "Deutschlands Verhältnis, seinen Anpassungsfehler vorher und seinen mittleren Abstand von \
    2003 bis 2019 abgelesen.")
  return { value := r.ratio, decimals := 1,
           text := (tr s!"a ratio of {formatNumber r.ratio 1}, from a misfit before of \
             {formatNumber r.preRmspe 2} and a mean gap after of \
             {placeboText.signed r.meanPostGap} points"
             s!"einem Verhältnis von {fmtDe r.ratio 1}, aus einem Anpassungsfehler vorher von \
             {fmtDe r.preRmspe 2} und einem mittleren Abstand nachher von \
             {placeboTextDe.signedDe r.meanPostGap} Prozentpunkten").get (← Calc.locale) }

/-- Germany's rank by the mean gap after itself, signed, among the EU-15 placebos. -/
def employmentGapRank : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step (tr "Ranked Germany's mean gap from 2003 to 2019, largest first, among its own and the \
    placebos'." "Deutschlands mittleren Abstand von 2003 bis 2019 unter dem eigenen und denen der \
    Placebos eingeordnet, den größten zuerst.")
  let k := rankByGap r ps
  return { value := k.toFloat, decimals := 0, text := ofIn (← Calc.locale) k (ps.size + 1) }

/-- The smallest and largest p-value of employment over the choices of the table that read the
EU-15, or part of it, up to 2019. -/
def employmentPRangeEu15 : Calc Quantity := do
  let vs := variants.filter fun v => v.postTo == longTo && v.pool.all eu15.contains
  let ps ← vs.mapM fun v => do return (← rankOf employmentId v).2.2
  Calc.step (tr "Took the smallest and largest p-value of employment over the choices of donors and \
    years within the EU-15 read up to 2019." "Den kleinsten und den größten p-Wert der \
    Erwerbstätigenquote über die Varianten von Vergleichsländern und Jahren innerhalb der EU-15 \
    abgelesen, die bis 2019 ausgewertet werden.")
  let lo := ps.foldl min (ps[0]?.getD 0)
  let hi := ps.foldl max (ps[0]?.getD 0)
  return textQuantity ((tr s!"{formatNumber lo 2} to {formatNumber hi 2}"
    s!"{fmtDe lo 2} bis {fmtDe hi 2}").get (← Calc.locale))

def unemploymentSilcYear : Calc Quantity := valueAt unemploymentId 2009
def unemploymentRankEarly : Calc Quantity := rankText unemploymentId variants[1]!

/-- The placebo ratios of the main synthetic control of employment, Germany highlighted. -/
def placeboFigure (id : String) (title : LText) : Calc Figure := do
  let (r, ps) ← synthPlacebos id main
  let l ← Calc.locale
  let rows := (#[(focus, r.ratio)] ++ ps.map fun p => (p.unit, p.ratio)).qsort (·.2 > ·.2)
  return { title := title.get l, kind := .bars, decimals := 1,
           xUnit := (tr s!"root mean squared gap {postFrom}–{longTo} ÷ that of {preFrom}–{preTo}"
             s!"Wurzel der mittleren quadratischen Abweichung {postFrom}–{longTo} ÷ die von \
             {preFrom}–{preTo}").get l,
           rows := rows.map fun (c, x) =>
             { id := c, label := countryNameIn l c, values := #[x], emphasis := c == focus } }

def placeboEmployment : Calc Figure :=
  placeboFigure employmentId (tr "Employment rate: Germany among the placebos"
    "Erwerbstätigenquote: Deutschland unter den Placebos")

def placeboUnemployment : Calc Figure :=
  placeboFigure unemploymentId (tr "Unemployment rate: Germany among the placebos"
    "Erwerbslosenquote: Deutschland unter den Placebos")

/-- Every variant, for both outcomes: the main weights, the misfit, the gaps and the rank. -/
def robustness : Calc Figure := do
  citeIn euroAssistance
  let l ← Calc.locale
  let rows ← (variants.push inTime).flatMapM fun v => #[employmentId, unemploymentId].mapM fun id => do
    let (r, ps) ← synthPlacebos id v
    let (k, p) := rank r ps
    let cell (x : Float) (d : Nat := 1) : Cell := { text := formatNumberIn l x d, value := some x }
    return #[{ text := v.label.get l }, { text := indicatorNameIn l id },
      { text := s!"{v.preFrom}–{v.preTo}" }, { text := s!"{v.postFrom}–{v.postTo}" },
      { text := weightsTextIn l r }, cell r.preRmspe 2, cell r.meanPostGap,
      { text := ofIn l k (ps.size + 1), value := some k.toFloat }, cell p 2]
  return { title := (tr "The synthetic control under other choices"
             "Die synthetische Kontrolle in anderen Varianten").get l, kind := .table,
           columns := columnsIn l #[("Donors and years", "Vergleichsländer und Jahre"),
             ("Outcome", "Zielgröße"), ("Fitted", "Angepasst an"), ("Read", "Ausgewertet"),
             ("Weights", "Gewichte"), ("Misfit before (points)", "Anpassungsfehler vorher (Prozentpunkte)"),
             ("Mean gap after (points)", "Mittlerer Abstand nachher (Prozentpunkte)"),
             ("Rank among placebos", "Rang unter den Placebos"), ("p-value", "p-Wert")],
           cells := rows }

/-- The time placebo: the mean gap of 1999–2002 for a reform pretended for 1999. -/
def timePlaceboGap (id : String) : Calc Quantity := do
  let r ← synth id inTime
  Calc.step (tr "Took the mean gap from 1999 to 2002, before the reforms, of a twin fitted to \
    1991–1998." "Den mittleren Abstand von 1999 bis 2002, vor den Reformen, zu einem an \
    1991–1998 angepassten Zwilling berechnet.")
  return { value := r.meanPostGap, unit := unitText (← Calc.locale) " percentage points" }

def employmentTimePlacebo : Calc Quantity := timePlaceboGap employmentId
def unemploymentTimePlacebo : Calc Quantity := timePlaceboGap unemploymentId

/-- The long-run mean gap under a variant. -/
def variantGap (id : String) (i : Nat) : Calc Quantity := do
  let v ← Calc.need "variant" variants[i]?
  let r ← synth id v
  Calc.step (tr s!"Took the mean gap from {v.postFrom} to {v.postTo}."
    s!"Den mittleren Abstand von {v.postFrom} bis {v.postTo} berechnet.")
  return { value := r.meanPostGap, unit := unitText (← Calc.locale) " percentage points" }

def unemploymentGapMain : Calc Quantity := variantGap unemploymentId 0
def unemploymentGapNoProgramme : Calc Quantity := variantGap unemploymentId 3
def employmentGapNoProgramme : Calc Quantity := variantGap employmentId 3
def unemploymentGapAll : Calc Quantity := variantGap unemploymentId 4
def employmentGapAll : Calc Quantity := variantGap employmentId 4

/-- The range of the long-run mean gap of employment over the variants and the leave-one-out
fits. -/
def employmentGapRange : Calc Quantity := do
  let gs ← (variants.filter (·.postTo == longTo)).mapM fun v => do
    return (← synth employmentId v).meanPostGap
  let r ← synth employmentId main
  let units ← outcomes employmentId (#[focus] ++ main.pool)
  let loo := (leaveOneOut units r 0.01 maxIterations).map (·.2.meanPostGap)
  Calc.uses Models.syntheticControl (tr "Took the smallest and largest mean gap from 2003 to 2019 \
    over the choices of donors and years and the fits that leave out one donor of weight at a time."
    "Den kleinsten und den größten mittleren Abstand von 2003 bis 2019 über die Varianten von \
    Vergleichsländern und Jahren und die Anpassungen bestimmt, die jeweils ein Vergleichsland \
    mit Gewicht weglassen.")
  let all := gs ++ loo
  let lo := all.foldl min (all[0]?.getD 0)
  let hi := all.foldl max (all[0]?.getD 0)
  return textQuantity ((tr s!"{formatNumber lo 1} to {formatNumber hi 1} percentage points"
    s!"zwischen {fmtDe lo 1} und {fmtDe hi 1} Prozentpunkten").get (← Calc.locale))

/-- The difference-in-differences against the unweighted mean of the EU-15. -/
def differenceInDifferences (id : String) (postTo : Nat) : Calc Quantity := do
  let units ← outcomes id (#[focus] ++ eu15)
  let some r := equalWeights units { main with postTo }.spec | throw "no comparison"
  let l ← Calc.locale
  Calc.uses Models.syntheticControl (tr s!"Compared Germany with the unweighted mean of the EU-15 \
    countries with every year: the change of the mean gap from {preFrom}–{preTo} to \
    {postFrom}–{postTo}." s!"Deutschland mit dem ungewichteten Mittel der Länder der EU-15 \
    verglichen, die Werte für jedes Jahr haben: die Veränderung des mittleren Abstands von \
    {preFrom}–{preTo} zu {postFrom}–{postTo}.")
    (formulaIn l "mean gap after − mean gap before"
      "mittlerer Abstand nachher − mittlerer Abstand vorher")
  return { value := r.difference, unit := unitText l " percentage points" }

def employmentDid : Calc Quantity := differenceInDifferences employmentId longTo
def unemploymentDid : Calc Quantity := differenceInDifferences unemploymentId longTo

def donorCount : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step (tr "Counted the donors of the main synthetic control."
    "Die Vergleichsländer der synthetischen Kontrolle der Hauptvariante gezählt.")
  return { value := r.donors.size.toFloat, decimals := 0 }

def eu15Count : Calc Quantity := do
  Calc.step (tr "Counted the members of the EU before 2004 besides Germany."
    "Die Mitglieder der EU vor 2004 außer Deutschland gezählt.")
  return { value := eu15.size.toFloat, decimals := 0 }

def oecdCount : Calc Quantity := do
  Calc.step (tr "Counted the countries of polity's catalog besides Germany."
    "Die Länder des Katalogs von polity außer Deutschland gezählt.")
  return { value := oecd.size.toFloat, decimals := 0 }

def programmeNames : Calc Quantity := do
  citeIn euroAssistance
  Calc.step (tr "Named the countries of the catalog that received financial assistance from the EU in \
    the euro crisis." "Die Länder des Katalogs genannt, die in der Eurokrise Finanzhilfen der EU \
    erhielten.")
  let l ← Calc.locale
  return textQuantity (wordListIn l (programmeCountries.map (countryInSentenceIn l)))

def mainPeriod : Calc Quantity := do
  Calc.step (tr "The years the weights are fitted to: from the first with data for the whole of \
    Germany to the last before the reforms." "Die Jahre, an die die Gewichte angepasst sind: vom \
    ersten mit Daten für ganz Deutschland bis zum letzten vor den Reformen.")
  return textQuantity s!"{preFrom}–{preTo}"

/-! ## Other explanations -/

def exportsFigure : Calc Figure := do
  let de ← focusLine "exports-share" germany preFrom
  let m ← medianLine "exports-share" preFrom (← latestYearOf "exports-share")
  Calc.note (tr "Small economies trade more of what they make; the median is of countries much \
    smaller than Germany." "Kleine Volkswirtschaften handeln mehr von dem, was sie erzeugen; der \
    Median ist der von Ländern, die viel kleiner sind als Deutschland.")
  lineFigure (tr "Exports of goods and services" "Exporte von Waren und Dienstleistungen")
    (tr "% of GDP" "% des BIP") #[de, m]

def exportsBefore : Calc Quantity := valueAt "exports-share" preTo 0
def exportsPreCrisis : Calc Quantity := valueAt "exports-share" 2008 0
def exportsEarly : Calc Quantity := valueAt "exports-share" 1995 0
def exportsMedianChange : Calc Quantity := do
  let b ← medianAt "exports-share" preTo 0
  let a ← medianAt "exports-share" 2008 0
  let l ← Calc.locale
  Calc.step (tr "Subtracted the median of 2002 from that of 2008."
    "Den Median von 2002 von dem von 2008 abgezogen.")
    (formulaIn l "change = 2008 − 2002" "Veränderung = 2008 − 2002")
  return { value := a.value - b.value, decimals := 0, unit := unitText l " percentage points" }

def workingAgeBefore : Calc Quantity := valueAt "working-age-share" preTo
def workingAgeLong : Calc Quantity := valueAt "working-age-share" longTo
def workingAgeMedianChange : Calc Quantity := do
  let b ← medianAt "working-age-share" preTo
  let a ← medianAt "working-age-share" longTo
  Calc.step (tr s!"Subtracted the median of {preTo} from that of {longTo}."
    s!"Den Median von {preTo} von dem von {longTo} abgezogen.")
  return { value := a.value - b.value, unit := unitText (← Calc.locale) " percentage points" }

/-- The employment rate of people of 60 to 64 in 2005 and in 2019: it rose most as early
retirement was closed off, partly by the reforms' own measures. -/
def olderWorkersBefore : Calc Quantity := valueAt "employment-rate-60-64" 2005
def olderWorkersLong : Calc Quantity := valueAt "employment-rate-60-64" longTo

/-- The years after 2005 up to 2019 in which Eurostat flags a break in the employment rate of
people of 60 to 64, which the comparison of the two years spans. -/
def olderWorkersBreaks : Calc Quantity := do
  let ys ← flaggedBreaks "employment-rate-60-64" 2006 longTo
  Calc.note (tr s!"{indicatorName "employment-rate-60-64"}: Eurostat flags breaks in the series in \
    {wordList (ys.map toString)}, between the years compared."
    s!"{indicatorNameIn .de "employment-rate-60-64"}: Eurostat kennzeichnet \
    {inYearsDe (ys.map toString)} Brüche in der Reihe, zwischen den verglichenen Jahren.")
  return textQuantity (wordListIn (← Calc.locale) (ys.map toString))

/-- The pension reforms that raised the ages of early retirement before the Agenda. -/
def pensionReform1992 : Link := bgbl "Rentenreformgesetz 1992, BGBl. I 1989, p. 2261" "89" "2261"
def pensionReform1996 : Link :=
  bgbl "Wachstums- und Beschäftigungsförderungsgesetz, BGBl. I 1996, p. 1461" "96" "1461"

def earlierPensionReforms : Calc Quantity := do
  citeIn pensionReform1992
  citeIn pensionReform1996
  Calc.step (tr "Named the pension reforms that raised the ages at which early pensions are drawn \
    without a deduction, from 1997 on." "Die Rentenreformen genannt, die ab 1997 die Altersgrenzen \
    anhoben, ab denen vorgezogene Renten ohne Abschlag bezogen werden.")
  return textQuantity ((tr "1992 and 1996" "1992 und 1996").get (← Calc.locale))

/-! ## The literature -/

/-- One study of the effects of the reforms. -/
structure Study where
  cite : String
  /-- The citation in German, where it is more than the authors' "und" (`authorsDe`). -/
  citeDe : String := ""
  method : LText
  finding : LText
  link : Link

/-- The citation of a study in the language. -/
def Study.citeIn (s : Study) (l : Locale) : String :=
  if l == Locale.en then s.cite else if s.citeDe.isEmpty then authorsDe s.cite else s.citeDe

def doi (label d : String) : Link := { label, url := s!"https://doi.org/{d}" }

def dustmann : Study :=
  { cite := "Dustmann, Fitzenberger, Schönberg and Spitz-Oener (2014)",
    method := tr "Review of wage setting, unit labour costs and employment"
      "Überblick über Lohnfindung, Lohnstückkosten und Beschäftigung",
    finding := tr "The main reason for Germany's recovery was the flexibility of its labour market \
      institutions: the decentralisation of wage bargaining to firms, which began in the mid-1990s, \
      before the Hartz reforms."
      "Der Hauptgrund für die Erholung Deutschlands war die Flexibilität seiner \
      Arbeitsmarktinstitutionen: die Verlagerung der Lohnverhandlungen in die Betriebe, die Mitte \
      der 1990er Jahre begann, vor den Hartz-Reformen.",
    link := doi "Dustmann et al. (2014), From Sick Man of Europe to Economic Superstar, Journal \
      of Economic Perspectives 28(1)" "10.1257/jep.28.1.167" }

def krauseUhlig : Study :=
  { cite := "Krause and Uhlig (2012)",
    method := tr "Search-and-matching model with workers of different skills, calibrated to German \
      data" "Such- und Matching-Modell mit unterschiedlich qualifizierten Arbeitskräften, auf \
      deutsche Daten kalibriert",
    finding := tr "The cut in benefits for the long-term unemployed brings a large fall in \
      unemployment and its duration, completed after about three years; in the crisis of 2008–09 \
      short-time work likely prevented a strong rise in unemployment."
      "Die Kürzung der Leistungen für Langzeitarbeitslose senkt die Arbeitslosigkeit und ihre \
      Dauer stark, abgeschlossen nach etwa drei Jahren; in der Krise 2008/09 verhinderte die \
      Kurzarbeit wahrscheinlich einen starken Anstieg der Arbeitslosigkeit.",
    link := doi "Krause and Uhlig (2012), Transitions in the German labor market: Structure and \
      crisis, Journal of Monetary Economics 59(1)" "10.1016/j.jmoneco.2011.10.003" }

def krebsScheffel : Study :=
  { cite := "Krebs and Scheffel (2013)",
    method := tr "Incomplete-market model with search unemployment, calibrated to the years before \
      the reform" "Modell unvollständiger Märkte mit Sucharbeitslosigkeit, auf die Jahre vor der \
      Reform kalibriert",
    finding := tr "Hartz IV lowered the long-run unemployment rate by 1.4 percentage points; employed \
      households gained, unemployed households lost."
      "Hartz IV senkte die langfristige Arbeitslosenquote um 1,4 Prozentpunkte; Haushalte mit \
      Beschäftigten gewannen, Haushalte von Arbeitslosen verloren.",
    link := doi "Krebs and Scheffel (2013), Macroeconomic Evaluation of Labor Market Reform in \
      Germany, IMF Economic Review 61(4)" "10.1057/imfer.2013.19" }

def launovWalde2013 : Study :=
  { cite := "Launov and Wälde (2013)",
    method := tr "Matching model with benefits that fall with the length of unemployment, estimated \
      on German micro data" "Matching-Modell mit Leistungen, die mit der Dauer der \
      Arbeitslosigkeit sinken, auf deutschen Mikrodaten geschätzt",
    finding := tr "The benefit cut of Hartz IV lowered unemployment by less than 0.1 percentage \
      points, and made 76% of workers worse off once the insurance of benefits is counted."
      "Die Leistungskürzung von Hartz IV senkte die Arbeitslosigkeit um weniger als 0,1 \
      Prozentpunkte und stellte 76 % der Arbeitskräfte schlechter, wenn man die \
      Versicherung durch die Leistungen mitrechnet.",
    link := doi "Launov and Wälde (2013), Estimating incentive and welfare effects of \
      nonstationary unemployment benefits, International Economic Review 54(4)"
      "10.1111/iere.12032" }

def launovWalde2016 : Study :=
  { cite := "Launov and Wälde (2016)",
    method := tr "Matching model with the effectiveness of the employment agency, estimated"
      "Geschätztes Matching-Modell mit der Wirksamkeit der Arbeitsverwaltung",
    finding := tr "The more effective employment agency of Hartz III explains about 20% of the fall \
      in unemployment after the reforms, the benefit cut about 5%."
      "Die wirksamere Arbeitsverwaltung von Hartz III erklärt etwa 20 % des Rückgangs der \
      Arbeitslosigkeit nach den Reformen, die Leistungskürzung etwa 5 %.",
    link := doi "Launov and Wälde (2016), The employment effect of reforming a public employment \
      agency, European Economic Review 84" "10.1016/j.euroecorev.2015.08.008" }

def hertweckSigrist : Study :=
  { cite := "Hertweck and Sigrist (2013)",
    method := tr "Flows of workers in and out of unemployment, Socio-Economic Panel 1983–2009, and \
      an estimated matching function" "Ströme in die Arbeitslosigkeit und aus ihr heraus, \
      Sozio-oekonomisches Panel 1983–2009, und eine geschätzte Matching-Funktion",
    finding := tr "Until the early 2000s, changes in unemployment came mostly from people losing \
      jobs; since the reforms, more and more from the unemployed finding them. Matching became \
      more than 20% more efficient."
      "Bis Anfang der 2000er Jahre kamen Veränderungen der Arbeitslosigkeit vor allem daher, dass \
      Menschen ihre Stelle verloren; seit den Reformen immer mehr daher, dass Arbeitslose eine \
      fanden. Das Matching wurde um mehr als 20 % effizienter.",
    link := doi "Hertweck and Sigrist (2013), The Aggregate Effects of the Hartz Reforms in \
      Germany, SOEPpapers / SSRN" "10.2139/ssrn.2205031" }

def klingerRothe : Study :=
  { cite := "Klinger and Rothe (2012)",
    method := tr "Matching functions for the short-term and long-term unemployed, administrative data"
      "Matching-Funktionen für Kurz- und Langzeitarbeitslose, Verwaltungsdaten",
    finding := tr "The reforms made matching more efficient for both groups, more so for the \
      long-term unemployed; the coincidence with the upswing did not add to it."
      "Die Reformen machten das Matching für beide Gruppen effizienter, mehr noch für die \
      Langzeitarbeitslosen; das Zusammentreffen mit dem Aufschwung trug nichts dazu bei.",
    link := doi "Klinger and Rothe (2012), The Impact of Labour Market Reforms and Economic \
      Performance on the Matching of the Short-term and the Long-term Unemployed, Scottish \
      Journal of Political Economy 59(1)" "10.1111/j.1467-9485.2011.00570.x" }

def hochmuth : Study :=
  { cite := "Hochmuth, Kohlbrecher, Merkl and Gartner (2021)",
    method := tr "Model with partial and equilibrium effects, estimated on the IAB Job Vacancy Survey"
      "Modell mit Partial- und Gleichgewichtseffekten, geschätzt mit der IAB-Stellenerhebung",
    finding := tr "Hartz IV was a major driver of the fall in unemployment, partial and equilibrium \
      effects being of equal weight; the paper sets out to settle the disagreement of the earlier \
      models."
      "Hartz IV war eine wesentliche Ursache des Rückgangs der Arbeitslosigkeit, Partial- und \
      Gleichgewichtseffekte zu gleichen Teilen; die Arbeit will den Widerspruch zwischen den \
      früheren Modellen auflösen.",
    link := doi "Hochmuth et al. (2021), Hartz IV and the decline of German unemployment: A \
      macroeconomic evaluation, Journal of Economic Dynamics and Control 127"
      "10.1016/j.jedc.2021.104114" }

def carrilloTudela : Study :=
  { cite := "Carrillo-Tudela, Launov and Robin (2021)",
    method := tr "Flows between employment, unemployment and inactivity"
      "Ströme zwischen Beschäftigung, Arbeitslosigkeit und Nichterwerbstätigkeit",
    finding := tr "Unemployment fell in part because Hartz IV led many long-term unemployed to stop \
      registering; many took up low-paid part-time work, and mini-jobs as second jobs grew with \
      the tax advantages of Hartz II; inequality at the bottom rose, welfare overall rose."
      "Die Arbeitslosigkeit sank zum Teil, weil sich viele Langzeitarbeitslose wegen Hartz IV \
      nicht mehr arbeitslos meldeten; viele nahmen gering bezahlte Teilzeitarbeit auf, und \
      Minijobs als Nebenjobs nahmen mit den Steuervorteilen von Hartz II zu; die Ungleichheit am \
      unteren Ende stieg, die Wohlfahrt insgesamt auch.",
    link := doi "Carrillo-Tudela, Launov and Robin (2021), The fall in German unemployment: A flow \
      analysis, European Economic Review 132" "10.1016/j.euroecorev.2021.103658" }

def jacobiKluve : Study :=
  { cite := "Jacobi and Kluve (2007), on the evaluations commissioned by the government",
    citeDe := "Jacobi und Kluve (2007), zu den von der Bundesregierung beauftragten Evaluationen",
    method := tr "Review of the evaluations of active labour market policy after the reforms"
      "Überblick über die Evaluationen der aktiven Arbeitsmarktpolitik nach den Reformen",
    finding := tr "The reorganisation of the employment agency mainly worked, except the outsourcing \
      of placement; wage and start-up subsidies raised participants' employment; job creation \
      schemes harmed it."
      "Der Umbau der Arbeitsverwaltung wirkte überwiegend, außer der Auslagerung der \
      Vermittlung; Lohnkostenzuschüsse und Gründungsförderung erhöhten die Beschäftigung der \
      Teilnehmer; Arbeitsbeschaffungsmaßnahmen schadeten ihr.",
    link := doi "Jacobi and Kluve (2007), Before and after the Hartz reforms: The performance of \
      active labour market policy in Germany, IZA / SSRN" "10.2139/ssrn.900374" }

def burdaHunt : Study :=
  { cite := "Burda and Hunt (2011)",
    method := tr "Decomposition of employment in the recession of 2008–09"
      "Zerlegung der Beschäftigung in der Rezession 2008/09",
    finding := tr "Employers' restraint in hiring in the boom before explains about 40% of the \
      missing fall in employment, wage moderation about 20%; working-time accounts did much of \
      what short-time work is credited with."
      "Die Zurückhaltung der Arbeitgeber bei Einstellungen im Aufschwung davor erklärt etwa 40 % \
      des ausgebliebenen Beschäftigungsrückgangs, die Lohnzurückhaltung etwa 20 %; \
      Arbeitszeitkonten leisteten vieles von dem, was der Kurzarbeit zugeschrieben wird.",
    link := doi "Burda and Hunt (2011), What Explains the German Labor Market Miracle in the Great \
      Recession?, Brookings Papers on Economic Activity" "10.1353/eca.2011.0004" }

def rinneZimmermann : Study :=
  { cite := "Rinne and Zimmermann (2012)",
    method := tr "Review of the labour market in the recession of 2008–09"
      "Überblick über den Arbeitsmarkt in der Rezession 2008/09",
    finding := tr "The mild response came from the earlier reforms, a crisis concentrated in \
      exporters, short-time work, working-time accounts, the behaviour of unions and employers, \
      and automatic stabilisers."
      "Die milde Reaktion ging auf die früheren Reformen, eine Krise, die sich auf die Exporteure \
      konzentrierte, die Kurzarbeit, die Arbeitszeitkonten, das Verhalten von Gewerkschaften und \
      Arbeitgebern und die automatischen Stabilisatoren zurück.",
    link := doi "Rinne and Zimmermann (2012), Another economic miracle? The German labor market \
      and the Great Recession, IZA Journal of Labor Policy 1" "10.1186/2193-9004-1-3" }

def studies : Array Study := #[krauseUhlig, krebsScheffel, launovWalde2013, launovWalde2016,
  hochmuth, hertweckSigrist, klingerRothe, carrilloTudela, jacobiKluve, dustmann, burdaHunt,
  rinneZimmermann]

def governmentReport : Link :=
  { label := "Bundesregierung, Bericht 2006 zur Wirksamkeit moderner Dienstleistungen am \
      Arbeitsmarkt, Bundestag Drucksache 16/3982",
    url := "https://dserver.bundestag.de/btd/16/039/1603982.pdf" }

def literature : Calc Figure := do
  let l ← Calc.locale
  Calc.step (tr "Listed the studies of the effects of the reforms and of the years after, each with \
    its method and what it finds, in the words of its abstract." "Die Studien zu den Wirkungen der \
    Reformen und zu den Jahren danach aufgeführt, jede mit ihrer Methode und ihrem Ergebnis, nach \
    den Worten ihrer Zusammenfassung.")
  for s in studies do citeIn s.link
  citeIn governmentReport
  return { title := (tr "What the studies find" "Was die Studien finden").get l, kind := .table,
           columns := columnsIn l #[("Study", "Studie"), ("Method", "Methode"),
             ("What it finds", "Was sie findet")],
           cells := studies.map fun s =>
             #[{ text := s.citeIn l, href := s.link.url }, { text := s.method.get l },
               ({ text := s.finding.get l } : Cell)] }

/-- A study's finding quoted in the text, cited. -/
def quote (s : Study) (text : LText) : Calc Quantity := do
  let l ← Calc.locale
  citeIn s.link
  Calc.step (tr s!"Quoted {s.cite}." s!"{s.citeIn .de} zitiert.")
  return textQuantity (text.get l)

def krebsScheffelEffect : Calc Quantity :=
  quote krebsScheffel (tr "1.4 percentage points" "1,4 Prozentpunkte")
def launovWaldeEffect : Calc Quantity :=
  quote launovWalde2013 (tr "less than 0.1 percentage points" "weniger als 0,1 Prozentpunkte")
def launovWaldeWelfare : Calc Quantity := quote launovWalde2013 (tr "76%" "76 %")
def launovWaldeAgency : Calc Quantity := quote launovWalde2016 (tr "about 20%" "etwa 20 %")
def hertweckSigristGain : Calc Quantity := quote hertweckSigrist (tr "more than 20%" "mehr als 20 %")
def burdaHuntHiring : Calc Quantity := quote burdaHunt (tr "about 40%" "etwa 40 %")
def studyCount : Calc Quantity := do
  Calc.step (tr "Counted the studies of the table." "Die Studien der Tabelle gezählt.")
  return { value := studies.size.toFloat, decimals := 0 }

end Polity.Analyses.Agenda2010

open Polity Polity.Doc Polity.Analyses.Agenda2010

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.Agenda2010.docDe "Die Agenda 2010 und was folgte" :=
:::::::
%%%
slug := "agenda-2010"
date := "2026-12-26"
summary := "Was die Arbeitsmarkt- und Sozialreformen Deutschlands von 2003 bis 2006 änderten, was für Arbeit, Löhne und Armut folgte und wie viel davon ein Vergleich mit einem synthetischen Deutschland aus anderen Ländern ihnen zuschreiben kann."
tags := #["Reformen", "Arbeitsmarkt", "Ungleichheit", "Deutschland"]
buildsOn := #["reforms"]
%%%

Was änderte die Agenda 2010, die Reformen des Arbeitsmarkts und des Sozialstaats, die Bundeskanzler Schröder im März 2003 ankündigte und die von 2003 bis 2006 in Kraft traten? Was folgte für Beschäftigung, Arbeitslosigkeit, Löhne, Ungleichheit und Armut? Und wie viel von dem, was folgte, lässt sich den Reformen zuschreiben statt anderen Ursachen?

Die Analyse betrachtet Deutschland, von 1991, dem ersten Jahr mit Daten für das ganze Land, bis zum letzten Jahr mit Daten, {value latestLfsYear}[] für die Erwerbslosigkeit. Um die Reformen von dem zu trennen, was in diesen Jahren alle Länder bewegte, wird Deutschland mit den {value eu15Count}[] anderen Ländern verglichen, die vor der Erweiterung von 2004 Mitglied der EU waren (EU-15) und Deutschland bei Beginn der Reformen in Einkommen und Institutionen am nächsten waren, und zur Kontrolle mit allen {value oecdCount}[] anderen Ländern des Katalogs von polity. Der Vergleich ist eine {model "synthetic-control"}[synthetische Kontrolle]: ein gewichteter Durchschnitt dieser Länder, der der Erwerbstätigen- und der Erwerbslosenquote Deutschlands in den Jahren vor den Reformen, {value mainPeriod}[], so genau wie möglich folgt und zeigt, was diese Länder danach taten.

# Was die Reformen änderten
%%%
anchor := "what-the-reforms-changed"
%%%

Die Agenda 2010 war ein Programm aus {value measureCount}[] Gesetzen und Schritten, nicht ein einzelnes Gesetz. Die Hartz-Gesetze I bis IV, benannt nach dem Vorsitzenden der Kommission, die sie vorschlug, bauten die Arbeitsverwaltung um, deregulierten Leiharbeit und Minijobs und ersetzten die Arbeitslosenhilfe, die einen Teil des letzten Lohns zahlte, solange man arbeitslos war, durch eine nach dem Bedarf bemessene Leistung, das Arbeitslosengeld II. Andere Gesetze verkürzten die Bezugsdauer des Arbeitslosengelds, lockerten den Kündigungsschutz in Kleinbetrieben und die Regeln für die Gründung eines Handwerksbetriebs und senkten die Steuern. Die Gesundheits- und die Rentenreform derselben Jahre gehören zum Programm, wirken aber auf anderes als den Arbeitsmarkt; sie sind der Vollständigkeit halber aufgeführt und werden hier nicht weiter betrachtet.

:::figure timeline
Die Maßnahmen der Agenda 2010 nach dem Tag ihres Inkrafttretens, jede mit dem Gesetz, das sie einführte. Das Gesetz verweist auf seinen Text im Bundesgesetzblatt. Hartz IV hat außerdem eine eigene Seite unter den Reformen, auf der seine Reihen mit dem Trend davor verglichen werden.
:::

# Was geschah mit der Arbeitslosigkeit?
%%%
anchor := "what-happened-to-unemployment"
%%%

Die Erwerbslosenquote, wie die Arbeitskräfteerhebung sie nach der Definition der ILO misst, betrug 2002 {value unemploymentBefore}[] und erreichte {value unemploymentPeakYear}[], im Jahr, in dem Hartz IV in Kraft trat, mit {value unemploymentPeak}[] ihren Höchststand. 2008 betrug sie {value unemploymentPreCrisis}[], 2019 {value unemploymentLong}[] und {value unemploymentLatest}[] im Jahr {value latestLfsYear}[].

:::figure unemploymentFigure
Die Erwerbslosenquote in Deutschland nach der Arbeitskräfteerhebung und die registrierte Arbeitslosenquote der Bundesagentur für Arbeit. Beide Reihen haben 2005 einen Bruch (in der Abbildung markiert): Die Erhebung wurde auf das ganze Jahr verteilt, und in die registrierte Zahl gingen die erwerbsfähigen Bezieher von Arbeitslosengeld II ein.
:::

Ein Teil des Anstiegs von 2005 ist eine Änderung der Zählweise. Als das Arbeitslosengeld II für Erwerbsfähige die Sozialhilfe ablöste, mussten sich seine Bezieher arbeitslos melden, und die Zahl der registrierten Arbeitslosen stieg von 2004 auf 2005 um {value registeredJump}[]; ihren Höchststand erreichte sie {value registeredPeakYear}[] mit {value registeredPeak}[]. Die Arbeitskräfteerhebung, die Erwerbslose zählt, ob gemeldet oder nicht, hat im selben Jahr aus einem anderen Grund einen Bruch: Der Mikrozensus, zu dem sie gehört, wurde auf eine über das ganze Jahr verteilte Erhebung umgestellt. Keine der beiden Reihen lässt sich über 2005 hinweg lesen, ohne das zu bedenken.

Die Langzeitarbeitslosigkeit, ein Jahr oder länger, war ein Hauptziel der Reformen. Ihr Anteil an allen Arbeitslosen betrug 2002 {value longTermBefore}[], erreichte {value longTermPeakYear}[] mit {value longTermPeak}[] seinen Höchststand und betrug 2019 {value longTermLong}[], gegenüber einem Median von {value longTermMedianLong}[] in der EU-15.

:::figure longTermFigure
Die Arbeitslosen, die seit einem Jahr oder länger arbeitslos waren, als Anteil an allen Arbeitslosen, in Deutschland und im Median der EU-15 ohne Deutschland.
:::

# Was geschah mit der Beschäftigung?
%%%
anchor := "what-happened-to-employment"
%%%

Der Anteil der Menschen im erwerbsfähigen Alter, die erwerbstätig waren, betrug 2002 {value employmentBefore}[], 2008 {value employmentPreCrisis}[] und 2019 {value employmentLong}[]; der Median der EU-15 veränderte sich von {value employmentMedianBefore}[] auf {value employmentMedianLong}[]. Nicht alle neue Arbeit war Vollzeitarbeit: Die jährlichen Arbeitsstunden je Erwerbstätigen sanken von {value hoursBefore}[] 2002 auf {value hoursLong}[] 2019, wie es mehr Teilzeitarbeit bewirken würde, auch wenn die Stunden je Erwerbstätigen allein nicht zeigen, wie viel mehr davon es gab.

:::figure employmentFigure
Erwerbstätige im Alter von 15 bis 64 Jahren als Anteil an allen Menschen dieses Alters, in Deutschland und im Median der EU-15 ohne Deutschland. Als erwerbstätig zählt, wer in der Berichtswoche eine Stunde gearbeitet hat.
:::

Zwei Beschäftigungsformen, die die Reformen erleichterten, wuchsen, eine davon nur anfangs. Im Juni 2003, nachdem die Minijobs im April ausgeweitet worden waren, hatten {value minijobsFirst}[] Menschen einen Minijob als einzige Beschäftigung; ein Jahr später {value minijobsNext}[] und 2019 {value minijobsLong}[]: Minijobs als einzige Beschäftigung nahmen im ersten Jahr zu, und 2019 gab es weniger davon als ein Jahr nach der Reform. Die Leiharbeit wuchs von {value agencyBefore}[] Leiharbeitnehmern 2002 auf {value agencyPreCrisis}[] 2008, {value agencyShare2008}[] der sozialversicherungspflichtigen Beschäftigungsverhältnisse. Die Zahl der sozialversicherungspflichtig Beschäftigten, der regulären Stellen mit vollen Sozialbeiträgen, sank von {value socialJobsBefore}[] 2002 auf {value socialJobsLow}[] 2005 und stieg dann auf {value socialJobsLong}[] 2019.

:::figure jobsFigure
Menschen, deren einzige Beschäftigung ein Minijob ist, und Leiharbeitnehmer in Deutschland, Ende Juni. Die Tabelle der Minijobs beginnt 2003; die Zählung der Leiharbeitnehmer wechselt 2013 die Quelle (in der Abbildung markiert).
:::

Die Arbeitslosen und die offenen Stellen zeigen, wie gut beide zueinanderfinden. 2004 kamen auf hundert registrierte Arbeitslose {value vacanciesBefore}[] gemeldete Arbeitsstellen, 2008 {value vacanciesPreCrisis}[] und 2019 {value vacanciesLong}[]. Die Kurve selbst verschob sich: 2000 waren {value unemployedIn2000}[] Menschen arbeitslos gemeldet, bei {value vacanciesIn2000}[] offenen Stellen; 2012, bei etwa so vielen offenen Stellen, {value vacanciesIn2012}[], waren nur {value unemployedIn2012}[] arbeitslos. So sähe ein effizienteres Zusammenführen von Arbeitslosen und Stellen aus. So sähe es aber auch aus, wenn die Betriebe der Arbeitsagentur einen größeren Teil ihrer offenen Stellen meldeten, und die Zahl der registrierten Arbeitslosen hat 2005 einen Bruch; die Abbildung deutet also auf eine Veränderung hin, ohne sie zu messen.

:::figure beveridgeFigure
Registrierte Arbeitslose und gemeldete Arbeitsstellen in Deutschland, Jahresdurchschnitte, ein Punkt je Jahr; die Jahre ab 2005 hervorgehoben. Eine Verschiebung der Punkte zum Ursprung bedeutet weniger Arbeitslose bei gleich vielen offenen Stellen.
:::

# Was geschah mit den Löhnen und ihrer Spreizung?
%%%
anchor := "what-happened-to-wages-and-their-spread"
%%%

Unter den Vollzeitbeschäftigten verdienten die am 90. Perzentil 1995 {value p9010Before}[]-mal so viel wie die am 10., 2005 {value p9010Mid}[]-mal und 2019 {value p9010Long}[]-mal so viel. Der größte Teil der Zunahme kam vom unteren Rand: Das Verhältnis des Medians zum 10. Perzentil veränderte sich von {value p5010Before}[] auf {value p5010Mid}[] und {value p5010Long}[], das des 90. Perzentils zum Median von {value p9050Before}[] auf {value p9050Long}[]. Die Spreizung nahm schon vor Beginn der Reformen zu: Das Verhältnis des 90. zum 10. Perzentil betrug 2002 bereits {value p9010Pre}[].

:::figure wageDistributionFigure
Die Bruttoverdienste der Vollzeitbeschäftigten am 90. Perzentil im Verhältnis zu denen am 10. und die beiden Hälften dieses Verhältnisses. Die Verdienste von Teilzeitbeschäftigten und aus Minijobs gehen in diese Verhältnisse nicht ein.
:::

Der Anteil der Vollzeitbeschäftigten mit Niedriglohn, weniger als zwei Dritteln des Medians, betrug 1995 {value lowPayBefore}[], 2006 {value lowPayMid}[] und {value lowPayLongYear}[] {value lowPayLong}[], gegenüber einem Median von {value lowPayMedianLong}[] in der EU-15. Die Verdienststrukturerhebung, die auch Teilzeit- und Minijobbeschäftigte erfasst und Stundenverdienste misst, weist ab 2006 einen höheren Niedriglohnanteil aus; der Mindestlohn von 2015 gehört in ein anderes Kapitel.

:::figure lowPayFigure
Niedriglohn in Deutschland nach zwei Maßen und das Maß der OECD für den Median der EU-15 ohne Deutschland.
:::

Lohnzurückhaltung gab es schon vor den Reformen, nicht erst danach. Von 1995 bis 2005 wuchs der preisbereinigte Durchschnittslohn in Deutschland um {value realWageEarly}[], gegenüber einem Median von {value realWageEarlyMedian}[] in der EU-15; von 2005 bis 2019 um {value realWageLate}[] gegenüber {value realWageLateMedian}[]. Der Anteil der Beschäftigten mit Tarifbindung sank von {value coverageBefore}[] 1995 auf {value coverageMid}[] 2005 und {value coverageLong}[] 2019: Die Löhne wurden immer mehr in den Betrieben festgelegt, nicht durch Flächentarifverträge.

:::figure realWageFigure
Der preisbereinigte durchschnittliche Bruttolohn je Vollzeitäquivalent als Index (1995 = 100 für jedes Land), für Deutschland und den Median der EU-15 ohne Deutschland.
:::

# Was geschah mit der Armut?
%%%
anchor := "what-happened-to-poverty"
%%%

Der Anteil der armutsgefährdeten Menschen, mit weniger als 60 % des Medianeinkommens, lässt sich nicht über die Reformen hinweg verfolgen: Bis 2001 stammt er aus dem Europäischen Haushaltspanel, ab 2005 aus EU-SILC, und die beiden Erhebungen unterscheiden sich. Innerhalb jeder von ihnen sind Arbeitslose viel öfter arm. 2001 waren {value povertyUnemployedEchp}[] der Arbeitslosen armutsgefährdet, gegenüber {value povertyAllEchp}[] aller Menschen. 2009, nach der neuen Erhebung, {value povertyUnemployedSilc}[] gegenüber {value povertyAllSilc}[]; 2019 {value povertyUnemployedLong}[] gegenüber {value povertyAllLong}[]. Der Median der EU-15 für die Arbeitslosen betrug 2019 {value povertyUnemployedMedianLong}[]. {value povertyUnemployedHigher}[] war die Quote höher als in Deutschland.

:::figure povertyFigure
Die Armutsgefährdungsquote in Deutschland, aller Menschen und der Arbeitslosen. Die Erhebungen wechseln 2005 und 2020, als EU-SILC in Deutschland in den Mikrozensus integriert wurde (beides in der Abbildung markiert); für 2002–2008 und 2010–2014 veröffentlicht Eurostat keine Quote der Arbeitslosen in Deutschland.
:::

Teilzeit kann freiwillig sein oder mangels einer Vollzeitstelle hingenommen werden. Von den Teilzeitbeschäftigten in Deutschland wollten 2002 {value involuntaryBefore}[] eine Vollzeitstelle; der Anteil erreichte {value involuntaryPeakYear}[] mit {value involuntaryPeak}[] seinen Höchststand und betrug 2019 {value involuntaryLong}[].

:::figure involuntaryFigure
Teilzeitbeschäftigte, die in Teilzeit arbeiten, weil sie keine Vollzeitstelle finden konnten, als Anteil an allen Teilzeitbeschäftigten, in Deutschland und im Median der EU-15 ohne Deutschland.
:::

# Wie viel davon waren die Reformen?
%%%
anchor := "how-much-of-it-was-the-reforms"
%%%

Dass sich eine Reihe nach den Reformen bewegte, zeigt nicht, dass die Reformen sie bewegten: Die Konjunktur, der Euro, die Lohnzurückhaltung der Jahre davor, das Alter der Bevölkerung und die Finanzkrise bewegten dieselben Reihen. Ein synthetisches Deutschland ist ein Weg, herauszunehmen, was auch andere Länder bewegte. Seine Gewichte werden an Deutschlands eigene Erwerbstätigen- oder Erwerbslosenquote von 1991 bis 2002 angepasst, sodass der gewichtete Durchschnitt der Vergleichsländer ihr folgt; nach 2002 entwickelt sich der Zwilling weiter wie die Vergleichsländer. Der Abstand zwischen Deutschland und seinem Zwilling ist dann das, was Deutschland abhob: die Reformen und alles andere, was diese Jahre in Deutschland besonders machte.

Für die Erwerbstätigenquote wird der Zwilling aus {value employmentWeights}[] gebildet; die Wurzel der mittleren quadratischen Abweichung, mit der er Deutschland vor den Reformen folgt, beträgt {value employmentMisfit}[]. Von 2003 bis 2008 beträgt der mittlere Abstand, Deutschland abzüglich seines Zwillings, {value employmentGapEarly}[]: in den ersten Jahren unter dem Zwilling, 2008 darüber. Von 2009 bis 2019 beträgt er {value employmentGapLate}[].

:::figure synthEmployment
Die Erwerbstätigenquote Deutschlands und seines synthetischen Zwillings, eines gewichteten Durchschnitts von Ländern der EU-15, angepasst an 1991–2002. Die Arbeitskräfteerhebung Deutschlands hat 2005 einen Bruch (in der Abbildung markiert).
:::

Für die Erwerbslosenquote wird der Zwilling aus {value unemploymentWeights}[] gebildet; sein Anpassungsfehler vorher beträgt {value unemploymentMisfit}[]. Deutschlands Erwerbslosenquote lag nach den Reformen über der seines Zwillings: Der mittlere Abstand von 2003 bis 2008 beträgt {value unemploymentGapEarly}[], 2005 {value unemploymentGapPeak}[]. Von 2009 bis 2019 beträgt der mittlere Abstand {value unemploymentGapLate}[]. Doch {value unemploymentProgrammeWeight}[] des Gewichts des Zwillings liegen auf {value programmeNames}[], den Ländern, die in der Eurokrise Finanzhilfen brauchten: Ab 2009 steigt die Erwerbslosigkeit des Zwillings mit ihrer Krise, und der Abstand sagt mehr über sie als über Deutschland.

:::figure synthUnemployment
Die Erwerbslosenquote Deutschlands und seines synthetischen Zwillings, eines gewichteten Durchschnitts von Ländern der EU-15, angepasst an 1991–2002.
:::

Ist ein Abstand wie der Deutschlands ungewöhnlich? Jedes Vergleichsland erhält der Reihe nach einen eigenen Zwilling aus den anderen, als hätte es die Reformen gehabt. Gemessen am Abstand nach den Reformen im Verhältnis zum Anpassungsfehler davor, das größte Verhältnis zuerst, liegt Deutschlands Erwerbstätigenquote im Zeitraum 2003–2019 auf Platz {value employmentRank}[], was einem Permutations-p-Wert von {value employmentP}[] entspricht, mit {value employmentOwn}[]. Darüber {value employmentAbove}[]. Ein Verhältnis ist groß, wo der Abstand danach groß ist oder wo der Zwilling dem Land vorher genau folgte: Ein Land, dem sein Zwilling besser folgte als der Zwilling Deutschlands diesem, braucht für dasselbe Verhältnis einen kleineren Abstand. Das Verhältnis ist außerdem groß, gleich in welche Richtung der Abstand geht: Direkt unter Deutschland {value employmentBelow}[]. Nach dem mittleren Abstand selbst, mit Vorzeichen, liegt Deutschlands Erwerbstätigenquote auf Platz {value employmentGapRank}[]; doch dieses Maß übergeht, wie genau jeder Zwilling seinem Land vorher folgte, und ist kein stärkerer Beleg als das Verhältnis. In den Varianten der Tabelle, die die EU-15 oder deren Teil außerhalb der Programmländer bis 2019 auswerten, reicht der p-Wert von {value employmentPRangeEu15}[].

Unter allen Ländern des Katalogs liegt Deutschlands Erwerbstätigenquote auf Platz {value employmentRankAll}[], bei einem p-Wert von {value employmentPAll}[]. Doch dieser Zwilling besteht aus {value employmentWeightsAll}[], und er hat {value donorCountAll}[] Vergleichsländer für {value preYearCount}[] Jahre davor: So viele können fast jedem Land genau folgen. Sein Anpassungsfehler vorher beträgt {value employmentMisfitAll}[], in der EU-15 {value employmentMisfit}[], und ein kleiner Anpassungsfehler ergibt ein großes Verhältnis. Derselbe Kreis der Vergleichsländer gibt manchen Placebos Zwillinge, die ihnen schlecht folgen, was ihre Verhältnisse klein macht. Beschränkt auf die Placebos, deren Anpassungsfehler vorher höchstens fünfmal so groß ist wie der Deutschlands, wie bei Abadie, Diamond und Hainmueller, liegt Deutschland auf Platz {value employmentRankAll5}[] (p-Wert {value employmentPAll5}[]); bei höchstens dem Doppelten auf Platz {value employmentRankAll2}[] ({value employmentPAll2}[]). Der weitere und weniger ähnliche Kreis lässt den Abstand ungewöhnlich aussehen, aber nicht belastbar. In der EU-15 liegt die Erwerbslosenquote auf Platz {value unemploymentRank}[], bei einem p-Wert von {value unemploymentP}[], doch das ist die Eurokrise der Vergleichsländer, aus denen ihr Zwilling besteht, wie der nächste Absatz zeigt. Nur bis 2008, in der EU-15, liegt die Erwerbstätigenquote auf Platz {value employmentRankEarly}[] und die Erwerbslosenquote auf Platz {value unemploymentRankEarly}[]: In den ersten Jahren nach den Reformen sind Deutschlands Abstände von einer Größe, wie sie auch Länder ohne Reformen zeigen.

:::figure placeboEmployment
Für Deutschland und jedes Vergleichsland, behandelt, als hätte es die Reformen gehabt: die Wurzel der mittleren quadratischen Abweichung von seinem Zwilling im Zeitraum 2003–2019, geteilt durch die im Zeitraum 1991–2002. Deutschland hervorgehoben.
:::

:::figure placeboUnemployment
Dasselbe für die Erwerbslosenquote.
:::

Das Ergebnis hängt von Entscheidungen ab, deshalb zeigt die Tabelle es auch unter anderen Annahmen: nur die Jahre bis 2008, eine Anpassung an 1995–2002, ein Kreis der Vergleichsländer ohne die Programmländer der Eurokrise, alle Länder des Katalogs und alle ohne die Programmländer. Ohne die Programmländer beträgt der Abstand der Erwerbslosenquote von 2003 bis 2019 {value unemploymentGapNoProgramme}[] statt {value unemploymentGapMain}[] mit ihnen, für alle Länder {value unemploymentGapAll}[]. Der Abstand der Erwerbstätigenquote erweist sich als robuster: {value employmentGapNoProgramme}[] ohne die Programmländer, {value employmentGapAll}[] für alle Länder, und in allen Varianten und den Anpassungen, die jeweils ein Vergleichsland weglassen, liegt er {value employmentGapRange}[]. Die letzte Zeile unterstellt, die Reformen seien 1999 gekommen, und passt den Zwilling an 1991–1998 an: Von 1999 bis 2002, vor jeder Reform, wich die Erwerbstätigenquote bereits um {value employmentTimePlacebo}[] von ihrem Zwilling ab (unter den Placebos Platz {value employmentTimePlaceboRank}[]), die Erwerbslosenquote um {value unemploymentTimePlacebo}[]. Deutschlands Erwerbstätigenquote entfernte sich schon vor den Reformen von ihrem Zwilling, nach unten: Ein bis 2002 angepasster Zwilling beginnt bei einem Deutschland, das bereits in einer eigenen Flaute steckte.

:::figure robustness
Die synthetische Kontrolle beider Zielgrößen in jeder Variante von Vergleichsländern und Jahren: die Vergleichsländer mit einem Gewicht von mindestens 1 %, der Anpassungsfehler vorher, der mittlere Abstand nachher und Deutschlands Rang unter den Placebos mit seinem p-Wert. Die letzten Zeilen unterstellen, die Reformen seien 1999 gekommen.
:::

Der einfachste Vergleich, ein Differenz-von-Differenzen-Vergleich gegenüber dem ungewichteten Mittel der EU-15, ergibt eine Veränderung des Abstands von 1991–2002 zu 2003–2019 um {value employmentDid}[] für die Erwerbstätigenquote und um {value unemploymentDid}[] für die Erwerbslosenquote.

# Was könnte es sonst erklären?
%%%
anchor := "what-else-could-explain-it"
%%%

Das synthetische Deutschland nimmt heraus, was Deutschland mit seinen Vergleichsländern teilte, nicht das, was diese Jahre in Deutschland außer den Reformen besonders machte. Die Literatur nennt andere Ursachen; dies sind die wichtigsten.

Lohnzurückhaltung, die vor den Reformen begann. Die Löhne wurden immer mehr in den Betrieben festgelegt, die Tarifbindung sank, und die Reallöhne wuchsen ab 1995 langsamer als im Median der EU-15, wie der Abschnitt über die Löhne zeigt. Dustmann und Mitautoren argumentieren, dass diese Dezentralisierung, nicht die Hartz-Gesetze, der Hauptgrund für die Trendwende am deutschen Arbeitsmarkt war: Sie begann Mitte der 1990er Jahre, vor den Reformen, und machte deutsche Arbeit im Vergleich zu den Nachbarn billiger.

Der Euro und der Exportboom. Die Exporte betrugen 1995 {value exportsEarly}[] des BIP, 2002 {value exportsBefore}[] und 2008 {value exportsPreCrisis}[], während sich der Median der EU-15 von 2002 bis 2008 um {value exportsMedianChange}[] veränderte. Ein Exportboom erhöht die Beschäftigung, wie auch immer die Regeln des Arbeitsmarkts lauten, und ein Teil davon mag dieselbe Lohnzurückhaltung gewesen sein: Im Euro konnte sie nicht mehr durch eine steigende D-Mark ausgeglichen werden.

:::figure exportsFigure
Exporte von Waren und Dienstleistungen als Anteil am BIP, Deutschland und der Median der EU-15 ohne Deutschland.
:::

Das Alter der Bevölkerung. Menschen im erwerbsfähigen Alter machten 2002 {value workingAgeBefore}[] der Bevölkerung Deutschlands aus und 2019 {value workingAgeLong}[], während sich der Median der EU-15 um {value workingAgeMedianChange}[] veränderte: Der Anteil im erwerbsfähigen Alter hebt Deutschland nicht ab. Stärker veränderte sich in Deutschland die Arbeit im höheren Alter: Die Erwerbstätigenquote der 60- bis 64-Jährigen stieg von {value olderWorkersBefore}[] 2005 auf {value olderWorkersLong}[] 2019, doch Eurostat kennzeichnet für {value olderWorkersBreaks}[] Brüche in der Reihe, sodass der Anstieg nicht durchgehend gleich gemessen ist. Die Wege in die Frühverrentung wurden schrittweise geschlossen. Die Rentenreformen von {value earlierPensionReforms}[], außerhalb der Agenda, hoben ab 1997 die Altersgrenzen an, ab denen vorgezogene Renten ohne Abschlag bezogen werden konnten. Zwei der eigenen Maßnahmen der Agenda, in der Tabelle oben, versperrten den Weg über die Arbeitslosigkeit: Das Arbeitslosengeld für Ältere wurde von bis zu 32 auf 18 Monate gekürzt, und das RV-Nachhaltigkeitsgesetz hob ab 2006 das früheste Alter für die Altersrente wegen Arbeitslosigkeit oder nach Altersteilzeit von 60 auf 63 Jahre an. Beides erhöht die Erwerbstätigenquote, die die synthetische Kontrolle vergleicht. Diese Erklärung überschneidet sich also mit den Reformen: Ein Teil des Anstiegs im höheren Alter geht auf sie zurück, über Regeln für Leistungen und Renten statt über Vermittlung und Leiharbeit, und ein Teil auf die früheren Rentenreformen.

Kurzarbeit 2008/09. In der Rezession hielt Deutschland Menschen in Arbeit, indem es Stunden kürzte: mit Kurzarbeit, die die Arbeitsagentur bezahlte, und, wie Burda und Hunt finden, mehr noch mit Arbeitszeitkonten; die Zurückhaltung der Arbeitgeber bei Einstellungen im Aufschwung davor erklärt {value burdaHuntHiring}[] der Beschäftigung, die nicht verloren ging. Auch Rinne und Zimmermann zählen die früheren Reformen zu den Gründen für die milde Reaktion. Deshalb lassen sich die Jahre ab 2009 nicht allein als Folge der Reformen lesen, weder in Deutschland noch im Vergleich mit seinem Zwilling.

# Was die Studien finden
%%%
anchor := "what-the-studies-find"
%%%

:::figure literature
Studien zu den Wirkungen der Reformen und zu den Jahren danach, mit ihrer Methode und dem, was sie finden. Die eigene Evaluation der Bundesregierung von 2006 steht in den Quellen.
:::

Die {value studyCount}[] Studien sind sich über die Richtung einiger als über die Größe. Nach den Modellen, die die Wirkung von Hartz IV beziffern, senkte es die langfristige Arbeitslosigkeit um {value launovWaldeEffect}[] (Launov und Wälde) bis {value krebsScheffelEffect}[] (Krebs und Scheffel), und Krause und Uhlig finden einen großen Rückgang; Hochmuth und Mitautoren sehen in Hartz IV eine wesentliche Ursache, über Arbeitslose, die intensiver suchten, und in gleichem Maß über Betriebe, die daraufhin mehr Stellen schufen, und bieten dies als Weg an, den Widerspruch zwischen den früheren Modellen aufzulösen. Die Studien zu den Arbeitsmarktströmen stimmen darin überein, dass Arbeitslose nach den Reformen schneller Stellen fanden: Hertweck und Sigrist finden das Matching um {value hertweckSigristGain}[] effizienter, Klinger und Rothe finden den Gewinn für die Langzeitarbeitslosen am größten, und Launov und Wälde führen {value launovWaldeAgency}[] des Rückgangs der Arbeitslosigkeit auf die reformierte Arbeitsverwaltung zurück statt auf die Leistungskürzung. Die Evaluationen einzelner Programme finden, dass manche wirkten und manche nicht. Uneins sind die Studien darin, wie viel vom Rest auf die Reformen zurückging: Dustmann und Mitautoren stellen die Lohnfindung an die erste Stelle, und Carrillo-Tudela und Mitautoren finden, dass ein Teil des Rückgangs der Arbeitslosigkeit darauf beruhte, dass Menschen sich nicht mehr meldeten und gering bezahlte Teilzeitarbeit aufnahmen.

Die Studien der Tabelle, die die Wohlfahrt messen, finden Verlierer unter den Arbeitslosen: Krebs und Scheffel finden Haushalte von Arbeitslosen schlechter gestellt, während Haushalte mit Beschäftigten gewannen, und Launov und Wälde finden {value launovWaldeWelfare}[] der Arbeitskräfte schlechter gestellt, wenn man die Versicherung mitrechnet, die die Leistungen bieten.

# Wer gewann und wer verlor?
%%%
anchor := "who-gained-and-who-lost"
%%%

Was die Daten zeigen: mehr Menschen in Arbeit, viele davon in Minijobs, Leiharbeit und Teilzeit; eine größere Spreizung der Vollzeitverdienste, vor allem am unteren Ende, die vor den Reformen begonnen hatte; ein Anteil gering bezahlter Vollzeitbeschäftigter, der bis 2006 auf {value lowPayMid}[] stieg; und unter den Arbeitslosen eine Armutsgefährdung von {value povertyUnemployedLong}[] im Jahr 2019, weit über den {value povertyAllLong}[] aller Menschen, in einer Erhebung, die sich mit der vor den Reformen nicht vergleichen lässt. Weniger Arbeitslose, und weniger davon ein Jahr oder länger, bedeuten weniger Menschen, die diesem Risiko ausgesetzt sind; wer arbeitslos blieb, war ihm stärker ausgesetzt.

Eine normative Frage, kein Befund: Ob mehr Menschen in Arbeit, viele davon in gering bezahlten oder Teilzeitstellen, ein geringeres Einkommen für die wert sind, die arbeitslos bleiben, hängt davon ab, wie man Arbeit gegen Einkommenssicherheit abwägt und das untere Ende der Verteilung gegen die Mitte. Die Daten können das nicht entscheiden; sie zeigen, wer auf welcher Seite steht.

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Deutschlands Erwerbslosenquote stieg {value unemploymentPeakYear}[] auf {value unemploymentPeak}[] und sank bis 2019 auf {value unemploymentLong}[]; die Erwerbstätigenquote stieg von {value employmentBefore}[] 2002 auf {value employmentLong}[]. Gegenüber einem synthetischen Deutschland aus Ländern der EU-15 zeigen die Jahre bis 2008 keinen Abstand von ungewöhnlicher Größe: Die Erwerbstätigenquote wich im Mittel um {value employmentGapEarly}[] von ihrem Zwilling ab, die Erwerbslosenquote lag um {value unemploymentGapEarly}[] darüber. Von 2009 bis 2019 lag Deutschlands Erwerbstätigenquote im Mittel um {value employmentGapLate}[] über der ihres Zwillings. Der mittlere Abstand im Zeitraum 2003–2019 hält unter anderen Vergleichsländern und Jahren stand: Er liegt {value employmentGapRange}[]. Ob er ungewöhnlich ist, ist weniger klar. In der EU-15 liegt er unter den Placebos auf Platz {value employmentRank}[] (p-Wert {value employmentP}[], in den anderen Varianten {value employmentPRangeEu15}[]). Unter allen Ländern des Katalogs liegt er auf Platz {value employmentRankAll}[] (p-Wert {value employmentPAll}[]), aber gegenüber einem Zwilling aus vielen unähnlichen Vergleichsländern, und auf Platz {value employmentRankAll5}[] (p-Wert {value employmentPAll5}[]) unter den Placebos, die vorher etwa so gut angepasst sind. Ungewöhnlich ist er nur im weiteren und weniger ähnlichen Kreis, und auch dort nicht belastbar. Der Rückgang der Erwerbslosigkeit gegenüber ihrem Zwilling hängt von den Vergleichsländern ab: Viel davon ist die Eurokrise der Länder, aus denen der Zwilling gebildet ist.

Was der Vergleich nicht zeigen kann, ist ebenso wichtig:

1. Der Abstand ist das, was Deutschland von seinem Zwilling abhob, nicht das, was die Reformen bewirkten. Die Lohnzurückhaltung, die Mitte der 1990er Jahre begann, der Exportboom, die früheren Rentenreformen und die Alterung der Bevölkerung wirkten in denselben Jahren, und der Zwilling nimmt sie nicht heraus. Die Schließung der Frühverrentungswege ist zum Teil das Werk der Agenda selbst, über das kürzere Arbeitslosengeld für Ältere und die spätere Rente wegen Arbeitslosigkeit: Soweit sie die Beschäftigung erhöhte, gehört sie zu den Reformen, nicht zu den anderen Ursachen, wenn auch nicht zu ihren Arbeitsmarktgesetzen.
2. Der Abstand wächst ab 2009, Jahre nach den Reformen, in der Finanzkrise, der Deutschland mit Kurzarbeit und Arbeitszeitkonten begegnete und seine Vergleichsländer mit Entlassungen, und in der Eurokrise einiger Vergleichsländer. Eine späte Wirkung der Reformen und diese anderen Ursachen lassen sich in diesen Daten nicht unterscheiden.
3. In den ersten Jahren nach den Reformen sind die Abstände von einer Größe, wie sie die Placebos und das zeitliche Placebo ohne jede Reform zeigen: Eine synthetische Kontrolle eines einzelnen Landes mit einer Handvoll Vergleichsländern kann eine kleine oder langsame Wirkung nicht erkennen. Und mit {value placeboCountries}[] Ländern im Kreis der EU-15 kann ein p-Wert nicht kleiner sein als {value smallestP}[].
4. Die Arbeitskräfteerhebung Deutschlands hat 2005, im Jahr von Hartz IV, einen Bruch, und die Zahl der registrierten Arbeitslosen mit ihr. Ein Teil des Abstands von 2005 und danach kann an der Messung liegen.
5. Die Armutsdaten vor und nach den Reformen stammen aus zwei verschiedenen Erhebungen, und die Quote der Arbeitslosen fehlt für die meisten Jahre um die Reformen: Was die Daten über die Armut sagen, ist, wie hoch sie danach war, nicht, wie sie sich veränderte.
6. Die Verdienstrelationen erfassen nur Vollzeitbeschäftigte, und die Tabelle der Minijobs beginnt nach der Minijob-Reform: Das untere Ende der Verteilung, wo die Reformen am stärksten wirkten, ist der Teil, den diese Daten am wenigsten sehen.
7. Die Studien, die die Wirkung beziffern, verwenden Modelle mit unterschiedlichen Annahmen, und ihre Schätzungen unterscheiden sich um mehr als eine Größenordnung.

Die Antwort auf die Frage ist also begrenzt. Die Reformen änderten die Regeln für Leistungen, Vermittlung, Leiharbeit und Minijobs, und es folgte mehr Arbeit, mehr davon gering bezahlt oder in Teilzeit. Die Armutsgefährdung der Arbeitslosen lässt sich über die Reformen hinweg nicht vergleichen; in der Erhebung danach stieg sie, von {value povertyUnemployedSilc}[] 2009 auf {value povertyUnemployedLong}[] 2019, während die Erwerbslosenquote von {value unemploymentSilcYear}[] auf {value unemploymentLong}[] sank. Ein Vergleich mit anderen Ländern deutet auf einen Anstieg der Beschäftigung ab 2009 hin, über das hinaus, was die Vergleichsländer taten. Ungewöhnlich ist er nur gegenüber dem weiteren und weniger ähnlichen Kreis des Katalogs, und auch dort nicht belastbar; und der Vergleich kann die Reformen nicht von der Lohnzurückhaltung, dem Exportboom und der Krisenpolitik derselben Jahre trennen, und die Studien, die die Reformen modellieren, sind uneins, wie viel auf sie zurückging.
:::::::

def Polity.Analyses.Agenda2010.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Agenda 2010 and what followed" =>
%%%
slug := "agenda-2010"
date := "2026-12-26"
summary := "What Germany's labour-market and welfare reforms of 2003 to 2006 changed, what followed for work, wages and poverty, and how much of it a comparison with a synthetic Germany made of other countries can attribute to them."
tags := #["reforms", "labour market", "inequality", "Germany"]
buildsOn := #["reforms"]
%%%

What did the Agenda 2010, the reforms of the labour market and the welfare state that Chancellor Schröder announced in March 2003 and that took effect from 2003 to 2006, change? What followed for employment, unemployment, wages, inequality and poverty? And how much of what followed can be put down to the reforms rather than to other causes?

The analysis is about Germany, from 1991, the first year with data for the whole country, to the latest year with data, {value latestLfsYear}[] for unemployment. To separate the reforms from what moved every country in those years, Germany is compared with the {value eu15Count}[] other members of the EU before its enlargement of 2004, the EU-15, which were closest to Germany in income and institutions when the reforms began; and, as a check, with all {value oecdCount}[] other countries of polity's catalog. The comparison is a {model "synthetic-control"}[synthetic control]: a weighted average of those countries that follows Germany's employment and unemployment as closely as possible in the years before the reforms, {value mainPeriod}[], and shows what they did after.

# What the reforms changed

The Agenda 2010 was a programme of {value measureCount}[] laws and steps, not one law. The Hartz laws, I to IV, named after the chair of the commission that proposed them, changed the employment agency, deregulated agency work and mini-jobs, and replaced the unemployment assistance that had paid a share of the last wage for as long as one was unemployed with a benefit set by need, Arbeitslosengeld II. Other laws shortened unemployment benefit, loosened dismissal protection in small firms and the rules for opening a craft business, and cut taxes. The health and pension reforms of the same years belong to the programme but act on other things than the labour market; they are listed for completeness and not read further here.

:::figure timeline
The measures of the Agenda 2010 by the date they took effect, with the law that made each. The law links to its text in the Federal Law Gazette. Hartz IV also has a page of its own among the reforms, where its series are read against the trend before it.
:::

# What happened to unemployment?

Unemployment, as the labour force survey counts it by the ILO's rule, was {value unemploymentBefore}[] in 2002 and peaked at {value unemploymentPeak}[] in {value unemploymentPeakYear}[], the year Hartz IV took effect. It was {value unemploymentPreCrisis}[] in 2008, {value unemploymentLong}[] in 2019 and {value unemploymentLatest}[] in {value latestLfsYear}[].

:::figure unemploymentFigure
The unemployment rate in Germany, by the labour force survey and as registered with the employment agency. Both series break in 2005, marked: the survey became continuous, and the registered count took in the recipients of Arbeitslosengeld II able to work.
:::

Part of the rise of 2005 is a change in counting. When Arbeitslosengeld II replaced social assistance for those able to work, its recipients had to register, and the registered count rose by {value registeredJump}[] from 2004 to 2005; it peaked at {value registeredPeak}[] in {value registeredPeakYear}[]. The labour force survey, which counts the unemployed whether registered or not, breaks in the same year for another reason: the Mikrozensus, of which it is part, became a survey spread over the whole year. Neither series can be read across 2005 without that in mind.

Long-term unemployment, a year or more, was a main target of the reforms. Its share of all unemployed was {value longTermBefore}[] in 2002, peaked at {value longTermPeak}[] in {value longTermPeakYear}[] and was {value longTermLong}[] in 2019, against a median of {value longTermMedianLong}[] in the EU-15.

:::figure longTermFigure
The unemployed who had been unemployed for a year or more, as a share of all unemployed, in Germany and the median of the EU-15 without Germany.
:::

# What happened to employment?

The share of people of working age in work was {value employmentBefore}[] in 2002, {value employmentPreCrisis}[] in 2008 and {value employmentLong}[] in 2019; the EU-15 median went from {value employmentMedianBefore}[] to {value employmentMedianLong}[]. Not all of the new work was full-time: hours worked per worker fell from {value hoursBefore}[] a year in 2002 to {value hoursLong}[] in 2019, which more part-time work would bring about, though hours per worker alone do not show how much more of it there was.

:::figure employmentFigure
People of 15 to 64 in work as a share of all people that age, in Germany and the median of the EU-15 without Germany. Anyone who worked an hour in the reference week counts.
:::

Two kinds of work the reforms opened up grew, one of them only at first. In June 2003, after mini-jobs were widened in April, {value minijobsFirst}[] people had a mini-job as their only job; a year later {value minijobsNext}[], and {value minijobsLong}[] in 2019: mini-jobs as the only job grew in the first year, and were fewer in 2019 than a year after the reform. Agency work grew from {value agencyBefore}[] workers in 2002 to {value agencyPreCrisis}[] in 2008, {value agencyShare2008}[] of the jobs with social insurance. Those jobs, the regular ones with full social contributions, fell to {value socialJobsLow}[] in 2005 from {value socialJobsBefore}[] in 2002, and then rose to {value socialJobsLong}[] in 2019.

:::figure jobsFigure
People whose only job is a mini-job, and agency workers, in Germany, at the end of June. The table of mini-jobs begins in 2003; the count of agency workers changes source in 2013, marked.
:::

The unemployed and the vacancies tell how well the two find each other. In 2004 there were {value vacanciesBefore}[] registered vacancies for every hundred registered unemployed; in 2008 {value vacanciesPreCrisis}[], and in 2019 {value vacanciesLong}[]. The curve itself moved: in 2000, {value unemployedIn2000}[] were registered unemployed beside {value vacanciesIn2000}[] vacancies; in 2012, with about as many vacancies, {value vacanciesIn2012}[], only {value unemployedIn2012}[] were unemployed. That is what more efficient matching of the unemployed to jobs would look like. It is also what firms reporting a larger share of their vacancies to the agency would look like, and the count of the registered unemployed breaks in 2005, so the figure points to a change without measuring it.

:::figure beveridgeFigure
Registered unemployed and registered vacancies in Germany, yearly averages, one point a year; the years from 2005 highlighted. A shift of the points toward the origin means fewer unemployed for as many vacancies.
:::

# What happened to wages and their spread?

Among full-time employees, those at the 90th percentile earned {value p9010Before}[] times what those at the 10th earned in 1995, {value p9010Mid}[] times in 2005 and {value p9010Long}[] times in 2019. Most of the widening came from the bottom: the median over the 10th percentile went from {value p5010Before}[] to {value p5010Mid}[] and {value p5010Long}[], the top over the median from {value p9050Before}[] to {value p9050Long}[]. The spread was widening before the reforms began: the ratio of the 90th to the 10th percentile was already {value p9010Pre}[] in 2002.

:::figure wageDistributionFigure
The gross earnings of full-time employees at the 90th percentile over those at the 10th, and the two halves of that ratio. The earnings of part-time workers and of mini-jobs are not in these ratios.
:::

The share of full-time employees on low pay, less than two thirds of the median, was {value lowPayBefore}[] in 1995, {value lowPayMid}[] in 2006 and {value lowPayLong}[] in {value lowPayLongYear}[], against a median of {value lowPayMedianLong}[] in the EU-15. The Structure of Earnings Survey, which counts part-time and mini-job workers too, by the hour, finds more of them, from 2006 on; the minimum wage of 2015 belongs to another chapter.

:::figure lowPayFigure
Low pay in Germany by two measures, and the OECD's measure for the median of the EU-15 without Germany.
:::

Wages were held back before the reforms, not only after. From 1995 to 2005 the average wage after inflation grew by {value realWageEarly}[] in Germany, against a median of {value realWageEarlyMedian}[] in the EU-15; from 2005 to 2019 by {value realWageLate}[] against {value realWageLateMedian}[]. The share of employees covered by a collective agreement fell from {value coverageBefore}[] in 1995 to {value coverageMid}[] in 2005 and {value coverageLong}[] in 2019: wages were set more and more by firms, not by sector-wide agreements.

:::figure realWageFigure
The average gross wage per full-time equivalent employee after inflation, as an index of each country's own 1995, for Germany and the median of the EU-15 without Germany.
:::

# What happened to poverty?

The share of people at risk of poverty, with less than 60% of the median income, cannot be followed across the reforms: until 2001 it comes from the European Community Household Panel, from 2005 from EU-SILC, and the two surveys differ. Within each, the unemployed are much more often poor. In 2001, {value povertyUnemployedEchp}[] of the unemployed were at risk of poverty, against {value povertyAllEchp}[] of everyone. In 2009, by the new survey, {value povertyUnemployedSilc}[] against {value povertyAllSilc}[]; in 2019, {value povertyUnemployedLong}[] against {value povertyAllLong}[]. The median of the EU-15 for the unemployed in 2019 was {value povertyUnemployedMedianLong}[]; {value povertyUnemployedHigher}[] had a higher rate than Germany.

:::figure povertyFigure
The share at risk of poverty in Germany, of everyone and of the unemployed. The surveys change in 2005, and in 2020, when EU-SILC in Germany became part of the Mikrozensus, both marked; Eurostat publishes no rate of the unemployed for Germany for 2002–2008 and 2010–2014.
:::

Part-time work can be chosen or taken for want of a full-time job. Of the part-time workers in Germany, {value involuntaryBefore}[] wanted a full-time job in 2002; the share peaked at {value involuntaryPeak}[] in {value involuntaryPeakYear}[] and was {value involuntaryLong}[] in 2019.

:::figure involuntaryFigure
Part-time workers who work part time because they could not find a full-time job, as a share of all part-time workers, in Germany and the median of the EU-15 without Germany.
:::

# How much of it was the reforms?

A series that moved after the reforms does not show that the reforms moved it: the business cycle, the euro, the wage restraint of the years before, the age of the population, and the financial crisis moved the same series. A synthetic Germany is a way to take out what moved other countries too. Its weights are fitted to Germany's own employment or unemployment rate from 1991 to 2002, so that the weighted average of the donors follows it; after 2002 the twin goes on as the donors did. The gap between Germany and its twin is then what set Germany apart, the reforms and everything else that was German about those years.

For employment the twin is built from {value employmentWeights}[], and it follows Germany before the reforms with a root mean squared gap of {value employmentMisfit}[]. From 2003 to 2008 the mean gap, Germany less its twin, is {value employmentGapEarly}[]: below the twin in the first years, above it by 2008. From 2009 to 2019 it is {value employmentGapLate}[].

:::figure synthEmployment
The employment rate of Germany and of its synthetic twin, a weighted average of EU-15 countries fitted to 1991–2002. The labour force survey of Germany breaks in 2005, marked.
:::

For unemployment the twin is built from {value unemploymentWeights}[], with a misfit of {value unemploymentMisfit}[] before. Germany's unemployment was above its twin's after the reforms: the mean gap from 2003 to 2008 is {value unemploymentGapEarly}[], and {value unemploymentGapPeak}[] in 2005. From 2009 to 2019 the mean gap is {value unemploymentGapLate}[]. But {value unemploymentProgrammeWeight}[] of the twin's weight lies on {value programmeNames}[], the countries that needed financial assistance in the euro crisis: from 2009 the twin's unemployment rises with their crisis, and the gap says more about it than about Germany.

:::figure synthUnemployment
The unemployment rate of Germany and of its synthetic twin, a weighted average of EU-15 countries fitted to 1991–2002.
:::

Is a gap like Germany's unusual? Each donor in turn is given a twin of its own from the others, as if it had had the reforms. Measured by the gap after the reforms against the misfit before, largest first, Germany's employment ranks {value employmentRank}[] over 2003–2019, a permutation p-value of {value employmentP}[], with {value employmentOwn}[]. Above it are {value employmentAbove}[]. A ratio is large where the gap after is large, or where the twin followed the country closely before: a country whose twin fitted it better than Germany's needs a smaller gap for the same ratio. The ratio is also large for a gap in either direction: next below Germany come {value employmentBelow}[]. By the mean gap itself, signed, Germany's employment ranks {value employmentGapRank}[]; but that measure ignores how well each twin followed its country before, and is no stronger evidence than the ratio. Under the choices of the table that read the EU-15, or the part of it outside the programme countries, up to 2019, the p-value runs from {value employmentPRangeEu15}[].

Among all countries of the catalog Germany's employment ranks {value employmentRankAll}[], a p-value of {value employmentPAll}[]. But that twin is made of {value employmentWeightsAll}[], and it has {value donorCountAll}[] donors for {value preYearCount}[] years before: so many can follow almost any country closely. Its misfit before is {value employmentMisfitAll}[], against {value employmentMisfit}[] in the EU-15, and a small misfit makes a large ratio. The same pool gives some placebos twins that follow them badly, which makes their ratios small. Kept to the placebos whose misfit before is at most five times Germany's, as Abadie, Diamond and Hainmueller do, Germany ranks {value employmentRankAll5}[] (p-value {value employmentPAll5}[]); at most twice, {value employmentRankAll2}[] ({value employmentPAll2}[]). The wider and less similar pool makes the gap look unusual, but not robustly so. Among the EU-15, its unemployment ranks {value unemploymentRank}[], a p-value of {value unemploymentP}[], but that is the euro crisis of the donors its twin is made of, as the next paragraph shows. Up to 2008 alone, among the EU-15, employment ranks {value employmentRankEarly}[] and unemployment {value unemploymentRankEarly}[]: in the first years after the reforms, Germany's gaps are of a size seen in countries without them.

:::figure placeboEmployment
For Germany and every donor treated as if it had had the reforms: the root mean squared gap to its twin over 2003–2019 divided by that over 1991–2002. Germany highlighted.
:::

:::figure placeboUnemployment
The same for the unemployment rate.
:::

The result depends on choices, so the table shows it under others: only the years up to 2008, a fit to 1995–2002, a pool without the countries of the euro-crisis programmes, all countries of the catalog, and all of them without the programme countries. Without the programme countries, the gap of unemployment from 2003 to 2019 is {value unemploymentGapNoProgramme}[] instead of {value unemploymentGapMain}[] with them; over all countries {value unemploymentGapAll}[]. The gap of employment holds up better: {value employmentGapNoProgramme}[] without the programme countries, {value employmentGapAll}[] over all countries, and {value employmentGapRange}[] over all the choices and the fits that leave out one donor at a time. The last row pretends the reforms came in 1999 and fits the twin to 1991–1998: from 1999 to 2002, before any reform, employment was already {value employmentTimePlacebo}[] off its twin, a gap that ranks {value employmentTimePlaceboRank}[] among the placebos, and unemployment {value unemploymentTimePlacebo}[]. Germany's employment was leaving its twin before the reforms, downward: a twin fitted up to 2002 starts from a Germany already in a slump of its own.

:::figure robustness
The synthetic control of both outcomes under every choice of donors and years: the donors with a weight of at least 1%, the misfit before, the mean gap after, and Germany's rank among the placebos, with its p-value. The last rows pretend the reforms came in 1999.
:::

The simplest comparison, a difference-in-differences against the unweighted mean of the EU-15, gives a change of the gap from 1991–2002 to 2003–2019 of {value employmentDid}[] for employment and {value unemploymentDid}[] for unemployment.

# What else could explain it?

The synthetic Germany takes out what Germany shared with its donors, not what was German in those years besides the reforms. The literature names other causes, of which these are the main ones.

Wage restraint that began before the reforms. Wages were set more and more in firms, coverage by collective agreements fell, and real wages grew more slowly than in the median EU-15 country from 1995 on, as the section on wages shows. Dustmann and co-authors argue that this decentralisation, not the Hartz laws, was the main reason for Germany's turnaround: it began in the mid-1990s, before the reforms, and made German labour cheaper relative to its neighbours.

The euro and the export boom. Exports were {value exportsEarly}[] of GDP in 1995, {value exportsBefore}[] in 2002 and {value exportsPreCrisis}[] in 2008, while the EU-15 median changed by {value exportsMedianChange}[] from 2002 to 2008. An export boom raises employment whatever the labour market rules, and part of it may have been the same wage restraint: inside the euro, it could no longer be offset by a rising Deutsche Mark.

:::figure exportsFigure
Exports of goods and services as a share of GDP, Germany and the median of the EU-15 without Germany.
:::

The age of the population. People of working age were {value workingAgeBefore}[] of Germany's population in 2002 and {value workingAgeLong}[] in 2019, while the EU-15 median changed by {value workingAgeMedianChange}[]: the share of working age does not set Germany apart. What changed more in Germany was work at older ages: the employment rate of people of 60 to 64 rose from {value olderWorkersBefore}[] in 2005 to {value olderWorkersLong}[] in 2019, though Eurostat flags breaks in the series in {value olderWorkersBreaks}[], so the rise is not measured the same way throughout. Early retirement was closed off in steps. The pension reforms of {value earlierPensionReforms}[], outside the Agenda, raised from 1997 on the ages at which early pensions could be drawn without a deduction. Two of the Agenda's own measures, in the table above, closed the route through unemployment: unemployment benefit for older workers was cut from up to 32 months to 18, and the RV-Nachhaltigkeitsgesetz raised the earliest age for the pension after unemployment or partial retirement from 60 to 63, from 2006 on. Both raise the employment rate the synthetic control compares. So this explanation overlaps with the reforms: part of the rise at older ages is theirs, through benefit and pension rules rather than placement and agency work, and part is the earlier pension reforms.

Short-time work in 2008–09. In the recession Germany kept people in work by cutting hours: with short-time work paid by the employment agency and, as Burda and Hunt find, more with working-time accounts; employers' restraint in hiring during the boom before explains {value burdaHuntHiring}[] of the employment that was not lost. Rinne and Zimmermann count the earlier reforms among the reasons for the mild response too. This is why the years from 2009 cannot be read as the reforms alone, in Germany or against its twin.

# What the studies find

:::figure literature
Studies of the effects of the reforms and of the years after, with their method and what they find. The government's own evaluation of 2006 is in the sources.
:::

The {value studyCount}[] studies agree on direction more than on size. The models that put a number on Hartz IV range from {value launovWaldeEffect}[] (Launov and Wälde) to {value krebsScheffelEffect}[] (Krebs and Scheffel) of long-run unemployment, and Krause and Uhlig find a large fall; Hochmuth and co-authors find Hartz IV a major driver, through the unemployed searching harder and, in equal measure, through firms creating more jobs in response, and offer this as the way to settle the disagreement of the earlier models. The studies of flows agree that the unemployed found jobs faster after the reforms: Hertweck and Sigrist find matching {value hertweckSigristGain}[] more efficient, Klinger and Rothe find the gain largest for the long-term unemployed, and Launov and Wälde put {value launovWaldeAgency}[] of the fall in unemployment down to the reformed employment agency rather than the benefit cut. The evaluations of single programmes find some worked and some did not. Where they disagree is on how much of the rest was the reforms: Dustmann and co-authors put wage-setting first, and Carrillo-Tudela and co-authors find that part of the fall in unemployment was people ceasing to register and taking low-paid part-time work.

The studies in the table that measure welfare find losers among the unemployed: Krebs and Scheffel find unemployed households worse off, while employed households gained, and Launov and Wälde find {value launovWaldeWelfare}[] of workers worse off once the insurance that benefits give is counted.

# Who gained and who lost?

What the data show: more people in work, many of them in mini-jobs, agency work and part-time work; a wider spread of full-time earnings, mostly at the bottom, which had begun before the reforms; a share of low-paid full-time employees that rose to {value lowPayMid}[] by 2006; and among the unemployed, a risk of poverty of {value povertyUnemployedLong}[] in 2019, far above the {value povertyAllLong}[] of everyone, in a survey that cannot be compared with the one before the reforms. Fewer unemployed, and fewer of them for a year or more, means fewer people exposed to that risk; those who remained unemployed were more exposed.

A normative question, not a finding: whether more people in work, many of them in low-paid or part-time jobs, is worth a lower income for those who stay unemployed depends on how one weighs work against income security, and the bottom of the distribution against the middle. The data cannot settle that; they show who is on each side.

# What this shows, and what it does not

Germany's unemployment rose to {value unemploymentPeak}[] in {value unemploymentPeakYear}[] and fell to {value unemploymentLong}[] by 2019; the employment rate rose from {value employmentBefore}[] in 2002 to {value employmentLong}[]. Against a synthetic Germany made of EU-15 countries, the years up to 2008 show no gap of unusual size: employment was on average {value employmentGapEarly}[] off its twin, unemployment {value unemploymentGapEarly}[] above it. From 2009 to 2019 Germany's employment rate was on average {value employmentGapLate}[] above its twin. The mean gap over 2003–2019 holds up under other donors and years, {value employmentGapRange}[]. Whether it is unusual is less clear. Among the EU-15 it ranks {value employmentRank}[] among the placebos (p-value {value employmentP}[], and {value employmentPRangeEu15}[] under the other choices). Among all countries of the catalog it ranks {value employmentRankAll}[] (p-value {value employmentPAll}[]), but against a twin of many dissimilar donors, and {value employmentRankAll5}[] (p-value {value employmentPAll5}[]) among the placebos fitted about as well before. It is unusual only in the wider and less similar pool, and not robustly there. The fall of unemployment against its twin depends on the donors: much of it is the euro crisis of the countries it is built from.

What the comparison cannot show is as important:

1. The gap is what set Germany apart from its twin, not what the reforms did. The wage restraint that began in the mid-1990s, the export boom, the earlier pension reforms and the ageing of the population worked in the same years, and the twin does not take them out. The closing of early retirement is partly the Agenda's own, through the shorter benefit for older workers and the later pension after unemployment: in so far as it raised employment, it belongs to the reforms, not to the other causes, though not to their labour-market laws.
2. The gap grows from 2009, years after the reforms, in the financial crisis that Germany met with short-time work and working-time accounts and its donors with layoffs, and in the euro crisis of some donors. A late effect of the reforms and these other causes cannot be told apart in these data.
3. In the first years after the reforms the gaps are of a size the placebos and the placebo in time show without any reform: a synthetic control of one country with a handful of donors cannot detect a small or slow effect. And with {value placeboCountries}[] countries in the EU-15 pool, a p-value cannot be smaller than {value smallestP}[].
4. The labour force survey of Germany breaks in 2005, the year of Hartz IV, and the registered count of the unemployed breaks with it. A part of the gap of 2005 and after may be measurement.
5. Poverty before and after the reforms comes from two different surveys, and the rate of the unemployed is missing for most years around the reforms: what the data say about poverty is what it was after, not how it changed.
6. The earnings ratios count full-time employees only, and the mini-jobs table begins after the mini-job reform: the bottom of the distribution, where the reforms acted most, is the part these data see least.
7. The studies that put a number on the effect use models whose assumptions differ, and their estimates differ by more than an order of magnitude.

So the answer to the question is limited. The reforms changed the rules for benefits, placement, agency work and mini-jobs, and what followed was more work, more of it low-paid or part-time. The risk of poverty of the unemployed cannot be compared across the reforms; within the survey after them it rose, from {value povertyUnemployedSilc}[] in 2009 to {value povertyUnemployedLong}[] in 2019, while the unemployed became fewer, from {value unemploymentSilcYear}[] of the labour force to {value unemploymentLong}[]. A comparison with other countries points to a rise in employment, from 2009 on, beyond what the donors did. It is unusual only against the wider and less similar pool of the catalog, and not robustly there; and it cannot separate the reforms from the wage restraint, the export boom and the crisis policies of the same years, and the studies that model the reforms disagree on how much was theirs.
