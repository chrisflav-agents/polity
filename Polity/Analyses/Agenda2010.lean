import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Agenda 2010 and what followed

The labour-market and welfare reforms of 2003 to 2005, what followed for work, wages and poverty,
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
  Calc.step s!"Took {indicatorName id} in {countryName c} in {y}."
  return { value := v, decimals, unit }

/-- The latest year of a series of the focus country. -/
def latestYearOf (id : String) (c : String := focus) : Calc Nat := do
  let s ← Calc.series c id
  Calc.need s!"observations of {id}" (s.observations.back?.map (·.period.year))

def latestValue (id : String) (decimals : Nat := 1) (unit : String := "%") : Calc Quantity := do
  valueAt id (← latestYearOf id) decimals unit

def latestYear (id : String) : Calc Quantity := do
  let y ← latestYearOf id
  Calc.step s!"Took the latest year of {indicatorName id} in {countryName focus}."
  return textQuantity (toString y)

/-- The change of a series of the focus country from one year to another. -/
def changeBetween (id : String) (a b : Nat) (decimals : Nat := 1)
    (unit : String := " percentage points") : Calc Quantity := do
  let x ← yearValue focus id a
  let y ← yearValue focus id b
  Calc.step s!"Subtracted {indicatorName id} in {a} from that in {b}." (some "change = b − a")
  return { value := y - x, decimals, unit }

/-- The change in percent of a series of the focus country from one year to another. -/
def growthBetween (id : String) (a b : Nat) (c : String := focus) : Calc Quantity := do
  let x ← yearValue c id a
  let y ← yearValue c id b
  Calc.step s!"Divided {indicatorName id} of {countryName c} in {b} by that in {a}."
    (some "change = (b ÷ a − 1) × 100")
  return { value := (y / x - 1) * 100, decimals := 0, unit := "%" }

/-- The year in which a series of the focus country was highest between two years, and its
value. -/
def peak (id : String) (a b : Nat) : Calc (Nat × Float) := do
  let s ← Calc.series focus id
  let vs := (years a b).filterMap fun y => (s.annualValue? y).map (y, ·)
  Calc.step s!"Took the year in which {indicatorName id} was highest from {a} to {b}."
  Calc.need s!"values of {id}" (vs.foldl (init := none) fun acc p =>
    match acc with
    | some q => if p.2 > q.2 then some p else some q
    | none => some p)

def peakYear (id : String) (a b : Nat) : Calc Quantity := do
  return textQuantity (toString (← peak id a b).1)

def peakValue (id : String) (a b : Nat) (decimals : Nat := 1) (unit : String := "%") :
    Calc Quantity := do
  return { value := (← peak id a b).2, decimals, unit }

/-- The median over the countries with a value in a year, at least `least` of them. -/
def medianIn (id : String) (cs : Array String) (y : Nat) (least : Nat := 10) :
    Calc (Option Float) := do
  let vs ← cs.filterMapM fun c => do
    return (← Calc.series? c id).bind (·.annualValue? y)
  return if vs.size < least then none else Health.median? vs

def medianAt (id : String) (y : Nat) (decimals : Nat := 1) (unit : String := "%") :
    Calc Quantity := do
  let some m ← medianIn id eu15 y | throw s!"too few countries with {id} in {y}"
  Calc.uses Models.median s!"Took the median of {indicatorName id} in {y} over the countries of \
    the EU-15 besides Germany with a value, at least ten of the fourteen."
  return { value := m, decimals, unit }

/-- A line of the EU-15 median by year, for the years with at least ten countries. -/
def medianLine (id : String) (a b : Nat) : Calc Line := do
  let pts ← (years a b).filterMapM fun y => do
    return (← medianIn id eu15 y).map fun v =>
      ({ t := y.toFloat + 0.5, v, period := toString y } : LinePoint)
  Calc.uses Models.median s!"Drew the median of {indicatorName id} over the countries of the \
    EU-15 besides Germany, in the years in which at least ten of the fourteen have a value."
  let late ← eu15.filterMapM fun c => do
    let s? ← Calc.series? c id
    let first := s?.bind fun s => (s.observations.find? (·.period.year ≥ a)).map (·.period.year)
    return match first with
      | none => some s!"{countryName c} (none)"
      | some y => if y > a then some s!"{countryName c} (from {y})" else none
  unless late.isEmpty do
    Calc.note s!"{indicatorName id}: the median is of fewer countries where some have no value: \
      {wordList late}."
  return { id := "eu15", name := "EU-15 median, without Germany", color := some "--muted",
           points := pts, breaks := gapsOf pts }

/-- The line of a series of the focus country from a year on, broken where years are missing. -/
def focusLine (id name : String) (since : Nat) (color : Option String := none) : Calc Line := do
  let s ← Calc.series focus id
  return Line.ofSeries s name (since := since) (color := color) (gaps := true)

/-- The breaks the catalogue records for the focus country's series, cited and noted. -/
def breakNotes (ids : Array String) : Calc Unit := do
  for b in Catalog.seriesBreaks do
    if b.country == focus && ids.contains b.indicator then
      Calc.note s!"{indicatorName b.indicator}: a break in the series in {b.period}, when \
        {b.reason}; the years before and after are not comparable."
      Calc.cite b.source

/-- A marker of a date. -/
def marker (id date title : String) (emphasis := false) : Marker :=
  { id, t := (fractionalYearOfDate? date).getD 0, title, emphasis }

def reformMarkers : Array Marker := #[
  marker "hartz-i" "2003-01-01" "Hartz I and II, 2003" true,
  marker "hartz-iv" "2005-01-01" "Hartz IV, 2005" true,
  marker "crisis" "2008-09-15" "Financial crisis, 2008"]

/-- A line figure of the focus country with the reforms marked. -/
def lineFigure (title yUnit : String) (lines : Array Line) (decimals : Nat := 1)
    (since : Nat := preFrom) (extra : Array Marker := #[]) : Calc Figure := do
  Calc.step "Drew the series as published, broken where years are missing, with the reforms \
    marked."
  return { title, kind := .line, decimals, yUnit, lines := lines.zipIdx.map fun (l, i) =>
             if l.color.isSome then l else { l with color := some s!"--cat-{i + 1}" },
           markers := reformMarkers ++ extra,
           xDomain := some (since.toFloat, ((← latestYearOf employmentId) + 1).toFloat) }

/-- The years from `a` to `b` in which the provider flags a break in a series of the focus
country. -/
def flaggedBreaks (id : String) (a b : Nat) : Calc (Array Nat) := do
  let s ← Calc.series focus id
  Calc.step s!"Took the years from {a} to {b} in which the provider flags a break in \
    {indicatorName id}."
  return (s.observations.filter fun o =>
    o.period.year ≥ a && o.period.year ≤ b && o.flag.any (·.contains 'b')).map (·.period.year)

def breakMarker (id : String) (y : Nat) : Marker :=
  { id := s!"break-{id}", t := y.toFloat, title := s!"Break in {indicatorName id}, {y}" }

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
  title : String
  nativeTitle : String
  what : String
  source : Link

def measures : Array Measure := #[
  { date := "2003-01-01", title := "Hartz I", nativeTitle := "Erstes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := "Personnel service agencies at every job centre to place the unemployed as agency \
      workers; from 2004 the limits on temporary agency work (its longest duration, the bans on \
      re-hiring and on matching a contract to one assignment) were lifted, with equal pay unless \
      a collective agreement says otherwise.",
    source := bgbl "BGBl. I 2002, p. 4607" "02" "4607" },
  { date := "2003-04-01", title := "Hartz II", nativeTitle := "Zweites Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := "Mini-jobs: the earnings limit without the employee's social contributions rose from \
      €325 to €400 a month, and a mini-job beside a main job became free of them too; midi-jobs \
      from €400 to €800 with reduced contributions; the start-up subsidy for the unemployed \
      (Ich-AG) from January.",
    source := bgbl "BGBl. I 2002, p. 4621" "02" "4621" },
  { date := "2004-01-01", title := "Hartz III", nativeTitle := "Drittes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := "The Federal Employment Service became the Federal Employment Agency \
      (Bundesagentur für Arbeit), with job centres organised around placement.",
    source := bgbl "BGBl. I 2003, p. 2848" "03" "2848" },
  { date := "2004-01-01", title := "Dismissal protection and unemployment benefit",
    nativeTitle := "Gesetz zu Reformen am Arbeitsmarkt",
    what := "Dismissal protection no longer applies to firms of up to ten employees for those \
      hired from 2004 (five before); unemployment benefit (Arbeitslosengeld I) is paid for at \
      most twelve months, eighteen from 55, for claims from February 2006 (up to 32 months \
      before).",
    source := bgbl "BGBl. I 2003, p. 3002" "03" "3002" },
  { date := "2004-01-01", title := "Crafts code", nativeTitle := "Drittes Gesetz zur Änderung der \
      Handwerksordnung",
    what := "A master craftsman's diploma is no longer needed to open a business in 53 of the 94 \
      licensed crafts.",
    source := bgbl "BGBl. I 2003, p. 2934" "03" "2934" },
  { date := "2004-01-01", title := "Health reform", nativeTitle := "GKV-Modernisierungsgesetz \
      (GMG)",
    what := "A practice fee of €10 per quarter for visits to a doctor (Praxisgebühr, abolished \
      in 2013), higher co-payments, and some benefits no longer paid by statutory insurance.",
    source := bgbl "BGBl. I 2003, p. 2190" "03" "2190" },
  { date := "2004-01-01", title := "Income tax, second step",
    nativeTitle := "Steuersenkungsgesetz; Haushaltsbegleitgesetz 2004",
    what := "The step of the income tax reform of 2000 put off from 2003, with part of the step \
      of 2005 brought forward: the entry rate fell from 19.9% to 16% and the top rate from 48.5% \
      to 45%.",
    source := bgbl "BGBl. I 2003, p. 3076" "03" "3076" },
  { date := "2005-01-01", title := "Hartz IV", nativeTitle := "Viertes Gesetz für moderne \
      Dienstleistungen am Arbeitsmarkt",
    what := "Unemployment assistance, which had paid a share of the last wage without a time \
      limit, and social assistance for those able to work merged into one benefit for those in \
      need (Arbeitslosengeld II), set by need, not by the last wage, with stricter duties to \
      accept work.",
    source := bgbl "BGBl. I 2003, p. 2954" "03" "2954" },
  { date := "2005-01-01", title := "Income tax, last step", nativeTitle := "Steuersenkungsgesetz",
    what := "The entry rate fell to 15% and the top rate to 42%.",
    source := bgbl "BGBl. I 2000, p. 1433" "00" "1433" },
  { date := "2005-07-01", title := "Pension sustainability factor",
    nativeTitle := "RV-Nachhaltigkeitsgesetz",
    what := "Pensions rise more slowly when the number of pensioners grows faster than the number \
      of contributors; first applied to the adjustment of July 2005. From 2006 the earliest age \
      for the pension after unemployment or partial retirement rose step by step from 60 to 63 \
      (§ 237 SGB VI).",
    source := bgbl "BGBl. I 2004, p. 1791" "04" "1791" },
  { date := "2006-02-01", title := "Shorter unemployment benefit",
    nativeTitle := "Gesetz zu Reformen am Arbeitsmarkt",
    what := "The shorter duration of unemployment benefit took effect for new claims.",
    source := bgbl "BGBl. I 2003, p. 3002" "03" "3002" }]

def timeline : Calc Figure := do
  Calc.step "Listed the measures of the Agenda 2010 by the date they took effect, each with the \
    law that made it, as published in the Federal Law Gazette."
  Calc.cite agendaSpeech
  for m in measures do Calc.cite m.source
  return { title := "The measures of the Agenda 2010", kind := .table,
           columns := #["In force from", "Measure", "Law", "What it changed"],
           cells := measures.map fun m =>
             #[{ text := m.date }, { text := m.title },
               { text := m.nativeTitle, href := m.source.url }, ({ text := m.what } : Cell)] }

def measureCount : Calc Quantity := do
  Calc.step "Counted the measures of the table."
  return { value := measures.size.toFloat, decimals := 0 }

/-! ## Unemployment and employment -/

def unemploymentFigure : Calc Figure := do
  let lfs ← focusLine unemploymentId "By the labour force survey (ILO)" preFrom
  let reg ← focusLine "unemployment-rate-long" "Registered (Bundesagentur für Arbeit)" preFrom
  breakNotes #[unemploymentId, "unemployment-rate-long"]
  Calc.note "The registered rate counts those registered with the employment agency, from 2005 \
    with the recipients of Arbeitslosengeld II able to work; the survey counts those without \
    work who looked for it and could start, whether registered or not."
  lineFigure "Unemployment in Germany" "%" #[lfs, reg]
    (extra := #[breakMarker unemploymentId 2005])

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
  let de ← focusLine "long-term-unemployment-share" "Germany" preFrom
  let m ← medianLine "long-term-unemployment-share" preFrom (← latestYearOf
    "long-term-unemployment-share")
  breakNotes #["long-term-unemployment-share"]
  lineFigure "Unemployed for a year or more" "% of the unemployed" #[de, m]

def longTermBefore : Calc Quantity := valueAt "long-term-unemployment-share" preTo
def longTermPeakYear : Calc Quantity := peakYear "long-term-unemployment-share" postFrom longTo
def longTermPeak : Calc Quantity := peakValue "long-term-unemployment-share" postFrom longTo
def longTermLong : Calc Quantity := valueAt "long-term-unemployment-share" longTo
def longTermMedianLong : Calc Quantity := medianAt "long-term-unemployment-share" longTo

def employmentFigure : Calc Figure := do
  let de ← focusLine employmentId "Germany" preFrom
  let m ← medianLine employmentId preFrom (← latestYearOf employmentId)
  breakNotes #[employmentId]
  lineFigure "People of 15 to 64 in work" "% of people 15–64" #[de, m]
    (extra := #[breakMarker employmentId 2005])

def employmentBefore : Calc Quantity := valueAt employmentId preTo
def employmentPreCrisis : Calc Quantity := valueAt employmentId 2008
def employmentLong : Calc Quantity := valueAt employmentId longTo
def employmentMedianBefore : Calc Quantity := medianAt employmentId preTo
def employmentMedianLong : Calc Quantity := medianAt employmentId longTo
def hoursBefore : Calc Quantity := valueAt "hours-per-worker" preTo 0 " hours"
def hoursLong : Calc Quantity := valueAt "hours-per-worker" longTo 0 " hours"

def jobsFigure : Calc Figure := do
  let mini ← focusLine "minijobs" "Mini-jobs only" preFrom
  let agency ← focusLine "agency-workers" "Agency workers" preFrom
  breakNotes #["agency-workers"]
  Calc.note "The table of mini-jobs begins in June 2003, after the mini-job reform of April 2003."
  lineFigure "Mini-jobs and agency work in Germany" "thousands, end of June" #[mini, agency] 0
    (extra := #[breakMarker "agency-workers" 2013])

def minijobsFirst : Calc Quantity := valueAt "minijobs" 2003 0 " thousand"
def minijobsNext : Calc Quantity := valueAt "minijobs" 2004 0 " thousand"
def minijobsLong : Calc Quantity := valueAt "minijobs" longTo 0 " thousand"
def agencyBefore : Calc Quantity := valueAt "agency-workers" preTo 0 " thousand"
def agencyPreCrisis : Calc Quantity := valueAt "agency-workers" 2008 0 " thousand"
def agencyShare2008 : Calc Quantity := do
  let a ← yearValue focus "agency-workers" 2008
  let j ← yearValue focus "jobs-social-insurance" 2008
  Calc.step "Divided the agency workers of June 2008 by the jobs with social insurance of the \
    same date." (some "share = agency workers ÷ jobs with social insurance × 100")
  return { value := a / j * 100, unit := "%" }
def socialJobsLow : Calc Quantity := valueAt "jobs-social-insurance" 2005 0 " thousand"
def socialJobsBefore : Calc Quantity := valueAt "jobs-social-insurance" preTo 0 " thousand"
def socialJobsLong : Calc Quantity := valueAt "jobs-social-insurance" longTo 0 " thousand"

/-- Registered unemployment against registered vacancies, year by year. -/
def beveridgeFigure : Calc Figure := do
  let u ← Calc.series focus "registered-unemployed"
  let v ← Calc.series focus "registered-vacancies"
  breakNotes #["registered-unemployed"]
  Calc.note "Firms report only part of their vacancies to the employment agency, and the share \
    they report changes over time."
  Calc.step s!"Took registered unemployment and registered vacancies, the yearly averages, from \
    {preFrom} to {longTo}."
  let pts := (years preFrom longTo).filterMap fun y => do
    let x ← u.annualValue? y
    let w ← v.annualValue? y
    return ({ id := toString y, label := toString y, name := toString y, x, y := w,
              emphasis := y ≥ 2005,
              detail := #[s!"{formatNumber x 0} thousand unemployed, {formatNumber w 0} thousand \
                vacancies"] } : ScatterPoint)
  return { title := "Unemployment and vacancies in Germany (Beveridge curve)", kind := .scatter,
           decimals := 0, xUnit := "registered unemployed, thousands",
           yUnit := "registered vacancies, thousands", points := pts }

/-- Registered vacancies per hundred registered unemployed in a year. -/
def vacanciesPer100 (y : Nat) : Calc Quantity := do
  let u ← yearValue focus "registered-unemployed" y
  let v ← yearValue focus "registered-vacancies" y
  Calc.step s!"Divided registered vacancies by registered unemployment in {y}."
    (some "vacancies ÷ unemployed × 100")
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
  let a ← focusLine "earnings-p90-p10" "90th over 10th percentile" preFrom
  let b ← focusLine "earnings-p50-p10" "Median over 10th percentile" preFrom
  let c ← focusLine "earnings-p90-p50" "90th percentile over median" preFrom
  Calc.note "Full-time employees only: the earnings of part-time workers and of mini-jobs are not \
    in these ratios."
  lineFigure "How far apart the earnings of full-time employees in Germany are" "ratio"
    #[a, b, c] 2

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
  let de ← focusLine "low-pay-incidence" "Full-time employees (OECD)" preFrom
  let ses ← focusLine "low-wage-share" "All employees, hourly (Structure of Earnings Survey)"
    preFrom
  let m ← medianLine "low-pay-incidence" preFrom (← latestYearOf "low-pay-incidence")
  Calc.note "The two German series measure differently: the OECD's counts full-time employees \
    below two thirds of the median monthly earnings of full-time employees; the Structure of \
    Earnings Survey counts all employees below two thirds of the median hourly wage, every four \
    years from 2006."
  lineFigure "Low pay in Germany" "% of employees" #[de, ses, m]

def lowPayBefore : Calc Quantity := valueAt "low-pay-incidence" 1995
def lowPayMid : Calc Quantity := valueAt "low-pay-incidence" 2006
def lowPayLong : Calc Quantity := valueAt "low-pay-incidence" 2018
def lowPayMedianLong : Calc Quantity := medianAt "low-pay-incidence" 2018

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
  Calc.uses Models.indexNumbers "Divided each country's real average wage by its own of 1995."
    (some "index(t) = wage(t) ÷ wage(1995) × 100")
  Calc.uses Models.median "Took the median of the index over the countries of the EU-15 besides \
    Germany, in the years in which at least ten of the fourteen have a value."
  lineFigure "The real average wage since 1995" "index, 1995 = 100"
    #[{ id := "de", name := "Germany", points := de },
      { id := "eu15", name := "EU-15 median, without Germany", color := some "--muted",
        points := pts }] 0 (since := 1995)

/-- The growth of the real average wage from one year to another, for Germany or the EU-15
median. -/
def realWageGrowth (a b : Nat) (median := false) : Calc Quantity := do
  if !median then return ← growthBetween "real-average-wage" a b
  let gs ← eu15.filterMapM fun c => do
    let some t ← Calc.series? c "real-average-wage" | return none
    return do return ((← t.annualValue? b) / (← t.annualValue? a) - 1) * 100
  Calc.uses Models.median s!"Took the median, over the countries of the EU-15 besides Germany, of \
    the growth of the real average wage from {a} to {b}." (some "growth = (b ÷ a − 1) × 100")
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
  let all ← focusLine "poverty-risk-rate" "Everyone" 1995
  let une ← focusLine "poverty-rate-unemployed" "The unemployed (16 and over)" 1995
  breakNotes #["poverty-risk-rate", "poverty-rate-unemployed"]
  Calc.note "Eurostat publishes the poverty rate of the unemployed in Germany for 1995–2001, 2009 \
    and from 2015 only."
  let later ← flaggedBreaks "poverty-risk-rate" 2006 (← latestYearOf "poverty-risk-rate")
  let laterUne ← flaggedBreaks "poverty-rate-unemployed" 2010
    (← latestYearOf "poverty-rate-unemployed")
  let both := (later ++ laterUne).foldl (init := #[]) fun acc y =>
    if acc.contains y then acc else acc.push y
  unless both.isEmpty do
    Calc.note s!"Eurostat flags a later break in both series, in {wordList (both.map toString)}, \
      when EU-SILC in Germany became part of the Mikrozensus; the years before and after are not \
      comparable either."
  lineFigure "At risk of poverty in Germany" "%" #[all, une] (since := 1995)
    (extra := #[breakMarker "poverty-risk-rate" 2005] ++
      later.map fun y => { breakMarker "poverty-risk-rate" y with
        id := s!"break-poverty-{y}", title := s!"Break in both poverty rates, {y}" })

def povertyUnemployedEchp : Calc Quantity := valueAt "poverty-rate-unemployed" 2001
def povertyAllEchp : Calc Quantity := valueAt "poverty-risk-rate" 2001
def povertyUnemployedSilc : Calc Quantity := valueAt "poverty-rate-unemployed" 2009
def povertyAllSilc : Calc Quantity := valueAt "poverty-risk-rate" 2009
def povertyUnemployedLong : Calc Quantity := valueAt "poverty-rate-unemployed" longTo
def povertyAllLong : Calc Quantity := valueAt "poverty-risk-rate" longTo
def povertyUnemployedMedianLong : Calc Quantity := do
  let some m ← medianIn "poverty-rate-unemployed" eu15 longTo | throw "too few countries"
  Calc.uses Models.median s!"Took the median of the poverty rate of the unemployed in {longTo} \
    over the countries of the EU-15 besides Germany with a value, at least ten."
  return { value := m, unit := "%" }

/-- How many of the EU-15 countries with a value had a higher poverty rate of the unemployed than
Germany in a year. -/
def povertyUnemployedHigher : Calc Quantity := do
  let mine ← yearValue focus "poverty-rate-unemployed" longTo
  let vs ← eu15.filterMapM fun c => do
    return (← Calc.series? c "poverty-rate-unemployed").bind (·.annualValue? longTo)
  Calc.step s!"Counted the countries of the EU-15 besides Germany whose poverty rate of the \
    unemployed in {longTo} is higher than Germany's, of the {vs.size} with a value."
  let n := (vs.filter (· > mine)).size
  return { value := n.toFloat, decimals := 0,
           text := if n == 0 then s!"none of the {vs.size} others with a value"
             else s!"{n} of the {vs.size} others with a value" }

def involuntaryFigure : Calc Figure := do
  let de ← focusLine "involuntary-part-time" "Germany" preFrom
  let m ← medianLine "involuntary-part-time" preFrom (← latestYearOf "involuntary-part-time")
  lineFigure "Part-time workers who wanted a full-time job" "% of part-time workers" #[de, m]

def involuntaryBefore : Calc Quantity := valueAt "involuntary-part-time" preTo
def involuntaryPeakYear : Calc Quantity := peakYear "involuntary-part-time" postFrom longTo
def involuntaryPeak : Calc Quantity := peakValue "involuntary-part-time" postFrom longTo
def involuntaryLong : Calc Quantity := valueAt "involuntary-part-time" longTo

/-! ## Attribution: a synthetic Germany -/

/-- A choice of donors and years for the synthetic control. -/
structure Variant where
  label : String := ""
  pool : Array String
  preFrom : Nat := Agenda2010.preFrom
  preTo : Nat := Agenda2010.preTo
  postFrom : Nat := Agenda2010.postFrom
  postTo : Nat := Agenda2010.longTo
  deriving Inhabited

def Variant.spec (v : Variant) : Spec :=
  { treated := focus, pool := v.pool, preYears := years v.preFrom v.preTo,
    postYears := years v.postFrom v.postTo }

def main : Variant := { label := "EU-15, fitted 1991–2002", pool := eu15 }

def variants : Array Variant := #[
  main,
  { main with label := "EU-15, up to 2008 only", postTo := 2008 },
  { main with label := "EU-15, fitted 1995–2002", preFrom := 1995 },
  { main with
    label := "EU-15 without the euro-crisis programme countries", pool := withoutProgrammes eu15 },
  { main with label := "All countries of the catalog", pool := oecd },
  { main with
    label := "All countries without the programme countries", pool := withoutProgrammes oecd }]

/-- The placebo in time: a reform pretended for 1999, read up to 2002. -/
def inTime : Variant :=
  { label := "Placebo in time: reform pretended for 1999", pool := eu15, preTo := 1998,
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
  let some r := fit units v.spec maxIterations | throw s!"no synthetic control of {id} for {v.label}"
  Calc.uses Models.syntheticControl s!"Fitted weights on the donors ({v.label}) so that their \
    weighted average follows {indicatorName id} in Germany as closely as possible from \
    {v.preFrom} to {v.preTo}, and carried the weighted average on to {v.postTo}."
    (some "w = argmin Σₜ (yₜ − Σⱼ wⱼ xⱼₜ)², wⱼ ≥ 0, Σ wⱼ = 1")
  unless r.missing.isEmpty do
    Calc.note s!"Left out of the donors for want of data in some year from {v.preFrom} to \
      {v.postTo}: {wordList (r.missing.map countryName)}."
  breakNotes #[id]
  return r

def synthPlacebos (id : String) (v : Variant) : Calc (Result × Array Placebo) := do
  let r ← synth id v
  let units ← outcomes id (#[focus] ++ v.pool)
  Calc.uses Models.syntheticControl "Fitted a synthetic control for every donor in turn, as if it \
    had had the reform, from the other donors; and ranked Germany's ratio of the root mean \
    squared gap after the reform to that before among all of them."
    (some "p = rank ÷ number of countries")
  return (r, placebos units r maxIterations)

/-- The weights of the donors that carry weight, in words. -/
def weightsText (r : Result) : String :=
  wordList ((r.mainDonors 0.01).map fun (d, w) => s!"{countryName d} ({formatNumber (w * 100) 0}%)")

def synthFigure (id title yUnit : String) : Calc Figure := do
  let r ← synth id main
  let pt (p : Nat × Float) : LinePoint := { t := p.1.toFloat + 0.5, v := p.2, period := toString p.1 }
  Calc.step "Drew Germany and its synthetic twin."
  return { title, kind := .line, decimals := 1, yUnit,
           lines := #[{ id := "de", name := "Germany", points := r.actual.map pt },
             { id := "synthetic", name := "Synthetic Germany", kind := .trend,
               points := r.synthetic.map pt }],
           markers := reformMarkers ++ #[breakMarker id 2005],
           xDomain := some (preFrom.toFloat, (longTo + 1).toFloat),
           stats := #[{ label := s!"Misfit before, {preFrom}–{preTo}", value := r.preRmspe,
                        decimals := 2, unit := " points",
                        note := some "root mean squared gap" },
             { label := s!"Mean gap, {postFrom}–2008", value := (meanGap r postFrom 2008),
               decimals := 1, unit := " points" },
             { label := s!"Mean gap, {crisisYear}–{longTo}", value := (meanGap r crisisYear longTo),
               decimals := 1, unit := " points" }] }
where
  meanGap (r : Result) (a b : Nat) : Float :=
    let gs := (years a b).filterMap r.gap?
    if gs.isEmpty then 0 else gs.foldl (· + ·) 0 / gs.size.toFloat

def synthEmployment : Calc Figure :=
  synthFigure employmentId "Employment rate: Germany and its synthetic twin" "% of people 15–64"

def synthUnemployment : Calc Figure :=
  synthFigure unemploymentId "Unemployment rate: Germany and its synthetic twin" "% of the labour force"

/-- The mean gap of the main synthetic control between two years. -/
def meanGapOf (id : String) (a b : Nat) (v : Variant := main) : Calc Quantity := do
  let r ← synth id v
  let gs := (years a b).filterMap r.gap?
  Calc.step s!"Took the mean gap, Germany less its twin, from {a} to {b}."
    (some "mean of y(t) − synthetic(t)")
  return { value := gs.foldl (· + ·) 0 / gs.size.toFloat, unit := " percentage points" }

def employmentGapEarly : Calc Quantity := meanGapOf employmentId postFrom 2008
def employmentGapLate : Calc Quantity := meanGapOf employmentId crisisYear longTo
def unemploymentGapEarly : Calc Quantity := meanGapOf unemploymentId postFrom 2008
def unemploymentGapLate : Calc Quantity := meanGapOf unemploymentId crisisYear longTo
def unemploymentGapPeak : Calc Quantity := meanGapOf unemploymentId 2005 2005

def employmentWeights : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step "Listed the donors with a weight of at least 1%."
  return textQuantity (weightsText r)

def unemploymentWeights : Calc Quantity := do
  let r ← synth unemploymentId main
  Calc.step "Listed the donors with a weight of at least 1%."
  return textQuantity (weightsText r)

def misfit (id : String) : Calc Quantity := do
  let r ← synth id main
  Calc.step "Took the root mean squared gap of the years the weights are fitted to."
  return { value := r.preRmspe, decimals := 2, unit := " percentage points" }

def employmentMisfit : Calc Quantity := misfit employmentId
def unemploymentMisfit : Calc Quantity := misfit unemploymentId

/-- The weight the main synthetic control of unemployment puts on the programme countries. -/
def unemploymentProgrammeWeight : Calc Quantity := do
  let r ← synth unemploymentId main
  Calc.cite euroAssistance
  Calc.step "Added up the weights of the countries that received financial assistance in the \
    euro crisis."
  return { value := (programmeCountries.foldl (fun s c => s + r.weightOf c) 0) * 100,
           decimals := 0, unit := "%" }

def rankOf (id : String) (v : Variant := main) : Calc (Nat × Nat × Float) := do
  let (r, ps) ← synthPlacebos id v
  let (k, p) := rank r ps
  return (k, ps.size + 1, p)

def rankText (id : String) (v : Variant := main) : Calc Quantity := do
  let (k, n, _) ← rankOf id v
  return { value := k.toFloat, decimals := 0, text := s!"{k} of {n}" }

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
  Calc.step "Counted Germany and its donors."
  return { value := (r.donors.size + 1).toFloat, decimals := 0 }

def smallestP : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step "The smallest p-value the placebos can give: one over the number of countries."
    (some "1 ÷ (donors + 1)")
  return { value := 1 / (r.donors.size + 1).toFloat, decimals := 2 }

def employmentRankEarly : Calc Quantity := rankText employmentId variants[1]!

/-- The pool of all countries of the catalog. -/
def allPool : Variant := variants[4]!

def employmentWeightsAll : Calc Quantity := do
  let r ← synth employmentId allPool
  Calc.step "Listed the donors with a weight of at least 1%."
  return textQuantity (weightsText r)

def employmentMisfitAll : Calc Quantity := do
  let r ← synth employmentId allPool
  Calc.step "Took the root mean squared gap of the years the weights are fitted to."
  return { value := r.preRmspe, decimals := 2, unit := " percentage points" }

def donorCountAll : Calc Quantity := do
  let r ← synth employmentId allPool
  Calc.step "Counted the donors of the synthetic control over all countries of the catalog."
  return { value := r.donors.size.toFloat, decimals := 0 }

def preYearCount : Calc Quantity := do
  Calc.step "Counted the years the weights are fitted to."
  return { value := (years preFrom preTo).size.toFloat, decimals := 0 }

/-- Germany's rank among the placebos whose misfit before is at most `factor` times its own. -/
def screenedRank (id : String) (v : Variant) (factor : Float) : Calc (Nat × Nat × Float) := do
  let (r, ps) ← synthPlacebos id v
  Calc.uses Models.syntheticControl s!"Kept the placebos whose misfit before is at most \
    {formatNumber factor 0} times Germany's, and ranked Germany's ratio among them."
    (some "screened p = rank ÷ number of countries kept")
  return rankScreened r ps factor

def screenedRankText (factor : Float) : Calc Quantity := do
  let (k, n, _) ← screenedRank employmentId allPool factor
  return { value := k.toFloat, decimals := 0, text := s!"{k} of {n}" }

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

/-- The placebos of the main synthetic control of employment whose ratio is at least Germany's. -/
def employmentAbove : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step "Listed the placebos whose ratio is at least Germany's, largest first, with the \
    misfit before and the mean gap after that make it."
  let above := (ps.filter (·.ratio ≥ r.ratio)).qsort (·.ratio > ·.ratio)
  return { value := above.size.toFloat, decimals := 0,
           text := if above.isEmpty then "no placebo" else wordList (above.map placeboText) }

/-- The three placebos of the main synthetic control of employment ranked next below Germany, and
how many of them have a gap downward. -/
def employmentBelow : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step "Listed the three placebos whose ratio comes next below Germany's, and counted those \
    whose mean gap after is negative."
  let below := ((ps.filter (·.ratio < r.ratio)).qsort (·.ratio > ·.ratio)).extract 0 3
  let down := (below.filter (·.meanPostGap < 0)).size
  let tail := match down with
    | 0 => ""
    | 1 => ", one of them with employment below its twin"
    | 2 => ", two of them with employment below their twins"
    | _ => ", all of them with employment below their twins"
  return textQuantity (wordList (below.map placeboText) ++ tail)

/-- Germany's own ratio, misfit before and mean gap after in the main synthetic control of
employment, in the words of `placeboText`. -/
def employmentOwn : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step "Took Germany's ratio, its misfit before and its mean gap from 2003 to 2019."
  return { value := r.ratio, decimals := 1,
           text := s!"a ratio of {formatNumber r.ratio 1}, from a misfit before of \
             {formatNumber r.preRmspe 2} and a mean gap after of \
             {placeboText.signed r.meanPostGap} points" }

/-- Germany's rank by the mean gap after itself, signed, among the EU-15 placebos. -/
def employmentGapRank : Calc Quantity := do
  let (r, ps) ← synthPlacebos employmentId main
  Calc.step "Ranked Germany's mean gap from 2003 to 2019, largest first, among its own and the \
    placebos'."
  let k := rankByGap r ps
  return { value := k.toFloat, decimals := 0, text := s!"{k} of {ps.size + 1}" }

/-- The smallest and largest p-value of employment over the choices of the table that read the
EU-15, or part of it, up to 2019. -/
def employmentPRangeEu15 : Calc Quantity := do
  let vs := variants.filter fun v => v.postTo == longTo && v.pool.all eu15.contains
  let ps ← vs.mapM fun v => do return (← rankOf employmentId v).2.2
  Calc.step "Took the smallest and largest p-value of employment over the choices of donors and \
    years within the EU-15 read up to 2019."
  let lo := ps.foldl min (ps[0]?.getD 0)
  let hi := ps.foldl max (ps[0]?.getD 0)
  return textQuantity s!"{formatNumber lo 2} to {formatNumber hi 2}"

def unemploymentSilcYear : Calc Quantity := valueAt unemploymentId 2009
def unemploymentRankEarly : Calc Quantity := rankText unemploymentId variants[1]!

/-- The placebo ratios of the main synthetic control of employment, Germany highlighted. -/
def placeboFigure (id title : String) : Calc Figure := do
  let (r, ps) ← synthPlacebos id main
  let rows := (#[(focus, r.ratio)] ++ ps.map fun p => (p.unit, p.ratio)).qsort (·.2 > ·.2)
  return { title, kind := .bars, decimals := 1,
           xUnit := s!"root mean squared gap {postFrom}–{longTo} ÷ that of {preFrom}–{preTo}",
           rows := rows.map fun (c, x) =>
             { id := c, label := countryName c, values := #[x], emphasis := c == focus } }

def placeboEmployment : Calc Figure :=
  placeboFigure employmentId "Employment rate: Germany among the placebos"

def placeboUnemployment : Calc Figure :=
  placeboFigure unemploymentId "Unemployment rate: Germany among the placebos"

/-- Every variant, for both outcomes: the main weights, the misfit, the gaps and the rank. -/
def robustness : Calc Figure := do
  Calc.cite euroAssistance
  let rows ← (variants.push inTime).flatMapM fun v => #[employmentId, unemploymentId].mapM fun id => do
    let (r, ps) ← synthPlacebos id v
    let (k, p) := rank r ps
    let cell (x : Float) (d : Nat := 1) : Cell := { text := formatNumber x d, value := some x }
    return #[{ text := v.label }, { text := indicatorName id },
      { text := s!"{v.preFrom}–{v.preTo}" }, { text := s!"{v.postFrom}–{v.postTo}" },
      { text := weightsText r }, cell r.preRmspe 2, cell r.meanPostGap,
      { text := s!"{k} of {ps.size + 1}", value := some k.toFloat }, cell p 2]
  return { title := "The synthetic control under other choices", kind := .table,
           columns := #["Donors and years", "Outcome", "Fitted", "Read", "Weights",
             "Misfit before (points)", "Mean gap after (points)", "Rank among placebos",
             "p-value"],
           cells := rows }

/-- The time placebo: the mean gap of 1999–2002 for a reform pretended for 1999. -/
def timePlaceboGap (id : String) : Calc Quantity := do
  let r ← synth id inTime
  Calc.step "Took the mean gap from 1999 to 2002, before the reforms, of a twin fitted to \
    1991–1998."
  return { value := r.meanPostGap, unit := " percentage points" }

def employmentTimePlacebo : Calc Quantity := timePlaceboGap employmentId
def unemploymentTimePlacebo : Calc Quantity := timePlaceboGap unemploymentId

/-- The long-run mean gap under a variant. -/
def variantGap (id : String) (i : Nat) : Calc Quantity := do
  let v ← Calc.need "variant" variants[i]?
  let r ← synth id v
  Calc.step s!"Took the mean gap from {v.postFrom} to {v.postTo}."
  return { value := r.meanPostGap, unit := " percentage points" }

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
  Calc.uses Models.syntheticControl "Took the smallest and largest mean gap from 2003 to 2019 over \
    the choices of donors and years and the fits that leave out one donor of weight at a time."
  let all := gs ++ loo
  let lo := all.foldl min (all[0]?.getD 0)
  let hi := all.foldl max (all[0]?.getD 0)
  return textQuantity s!"{formatNumber lo 1} to {formatNumber hi 1} percentage points"

/-- The difference-in-differences against the unweighted mean of the EU-15. -/
def differenceInDifferences (id : String) (postTo : Nat) : Calc Quantity := do
  let units ← outcomes id (#[focus] ++ eu15)
  let some r := equalWeights units { main with postTo }.spec | throw "no comparison"
  Calc.uses Models.syntheticControl s!"Compared Germany with the unweighted mean of the EU-15 \
    countries with every year: the change of the mean gap from {preFrom}–{preTo} to \
    {postFrom}–{postTo}." (some "mean gap after − mean gap before")
  return { value := r.difference, unit := " percentage points" }

def employmentDid : Calc Quantity := differenceInDifferences employmentId longTo
def unemploymentDid : Calc Quantity := differenceInDifferences unemploymentId longTo

def donorCount : Calc Quantity := do
  let r ← synth employmentId main
  Calc.step "Counted the donors of the main synthetic control."
  return { value := r.donors.size.toFloat, decimals := 0 }

def eu15Count : Calc Quantity := do
  Calc.step "Counted the members of the EU before 2004 besides Germany."
  return { value := eu15.size.toFloat, decimals := 0 }

def oecdCount : Calc Quantity := do
  Calc.step "Counted the countries of polity's catalog besides Germany."
  return { value := oecd.size.toFloat, decimals := 0 }

def programmeNames : Calc Quantity := do
  Calc.cite euroAssistance
  Calc.step "Named the countries of the catalog that received financial assistance from the EU in \
    the euro crisis."
  return textQuantity (wordList (programmeCountries.map countryName))

def mainPeriod : Calc Quantity := do
  Calc.step "The years the weights are fitted to: from the first with data for the whole of \
    Germany to the last before the reforms."
  return textQuantity s!"{preFrom}–{preTo}"

/-! ## Other explanations -/

def exportsFigure : Calc Figure := do
  let de ← focusLine "exports-share" "Germany" preFrom
  let m ← medianLine "exports-share" preFrom (← latestYearOf "exports-share")
  Calc.note "Small economies trade more of what they make; the median is of countries much \
    smaller than Germany."
  lineFigure "Exports of goods and services" "% of GDP" #[de, m]

def exportsBefore : Calc Quantity := valueAt "exports-share" preTo 0
def exportsPreCrisis : Calc Quantity := valueAt "exports-share" 2008 0
def exportsEarly : Calc Quantity := valueAt "exports-share" 1995 0
def exportsMedianChange : Calc Quantity := do
  let b ← medianAt "exports-share" preTo 0
  let a ← medianAt "exports-share" 2008 0
  Calc.step "Subtracted the median of 2002 from that of 2008." (some "change = 2008 − 2002")
  return { value := a.value - b.value, decimals := 0, unit := " percentage points" }

def workingAgeBefore : Calc Quantity := valueAt "working-age-share" preTo
def workingAgeLong : Calc Quantity := valueAt "working-age-share" longTo
def workingAgeMedianChange : Calc Quantity := do
  let b ← medianAt "working-age-share" preTo
  let a ← medianAt "working-age-share" longTo
  Calc.step s!"Subtracted the median of {preTo} from that of {longTo}."
  return { value := a.value - b.value, unit := " percentage points" }

/-- The employment rate of people of 60 to 64 in 2005 and in 2019: it rose most as early
retirement was closed off, partly by the reforms' own measures. -/
def olderWorkersBefore : Calc Quantity := valueAt "employment-rate-60-64" 2005
def olderWorkersLong : Calc Quantity := valueAt "employment-rate-60-64" longTo

/-- The years after 2005 up to 2019 in which Eurostat flags a break in the employment rate of
people of 60 to 64, which the comparison of the two years spans. -/
def olderWorkersBreaks : Calc Quantity := do
  let ys ← flaggedBreaks "employment-rate-60-64" 2006 longTo
  Calc.note s!"{indicatorName "employment-rate-60-64"}: Eurostat flags breaks in the series in \
    {wordList (ys.map toString)}, between the years compared."
  return textQuantity (wordList (ys.map toString))

/-- The pension reforms that raised the ages of early retirement before the Agenda. -/
def pensionReform1992 : Link := bgbl "Rentenreformgesetz 1992, BGBl. I 1989, p. 2261" "89" "2261"
def pensionReform1996 : Link :=
  bgbl "Wachstums- und Beschäftigungsförderungsgesetz, BGBl. I 1996, p. 1461" "96" "1461"

def earlierPensionReforms : Calc Quantity := do
  Calc.cite pensionReform1992
  Calc.cite pensionReform1996
  Calc.step "Named the pension reforms that raised the ages at which early pensions are drawn \
    without a deduction, from 1997 on."
  return textQuantity "1992 and 1996"

/-! ## The literature -/

/-- One study of the effects of the reforms. -/
structure Study where
  cite : String
  method : String
  finding : String
  link : Link

def doi (label d : String) : Link := { label, url := s!"https://doi.org/{d}" }

def dustmann : Study :=
  { cite := "Dustmann, Fitzenberger, Schönberg and Spitz-Oener (2014)",
    method := "Review of wage setting, unit labour costs and employment",
    finding := "The main reason for Germany's recovery was the flexibility of its labour market \
      institutions: the decentralisation of wage bargaining to firms, which began in the mid-1990s, \
      before the Hartz reforms.",
    link := doi "Dustmann et al. (2014), From Sick Man of Europe to Economic Superstar, Journal \
      of Economic Perspectives 28(1)" "10.1257/jep.28.1.167" }

def krauseUhlig : Study :=
  { cite := "Krause and Uhlig (2012)",
    method := "Search-and-matching model with workers of different skills, calibrated to German \
      data",
    finding := "The cut in benefits for the long-term unemployed brings a large fall in \
      unemployment and its duration, completed after about three years; in the crisis of 2008–09 \
      short-time work likely prevented a strong rise in unemployment.",
    link := doi "Krause and Uhlig (2012), Transitions in the German labor market: Structure and \
      crisis, Journal of Monetary Economics 59(1)" "10.1016/j.jmoneco.2011.10.003" }

def krebsScheffel : Study :=
  { cite := "Krebs and Scheffel (2013)",
    method := "Incomplete-market model with search unemployment, calibrated to the years before \
      the reform",
    finding := "Hartz IV lowered the long-run unemployment rate by 1.4 percentage points; employed \
      households gained, unemployed households lost.",
    link := doi "Krebs and Scheffel (2013), Macroeconomic Evaluation of Labor Market Reform in \
      Germany, IMF Economic Review 61(4)" "10.1057/imfer.2013.19" }

def launovWalde2013 : Study :=
  { cite := "Launov and Wälde (2013)",
    method := "Matching model with benefits that fall with the length of unemployment, estimated \
      on German micro data",
    finding := "The benefit cut of Hartz IV lowered unemployment by less than 0.1 percentage \
      points, and made 76% of workers worse off once the insurance of benefits is counted.",
    link := doi "Launov and Wälde (2013), Estimating incentive and welfare effects of \
      nonstationary unemployment benefits, International Economic Review 54(4)"
      "10.1111/iere.12032" }

def launovWalde2016 : Study :=
  { cite := "Launov and Wälde (2016)",
    method := "Matching model with the effectiveness of the employment agency, estimated",
    finding := "The more effective employment agency of Hartz III explains about 20% of the fall \
      in unemployment after the reforms, the benefit cut about 5%.",
    link := doi "Launov and Wälde (2016), The employment effect of reforming a public employment \
      agency, European Economic Review 84" "10.1016/j.euroecorev.2015.08.008" }

def hertweckSigrist : Study :=
  { cite := "Hertweck and Sigrist (2013)",
    method := "Flows of workers in and out of unemployment, Socio-Economic Panel 1983–2009, and \
      an estimated matching function",
    finding := "Until the early 2000s, changes in unemployment came mostly from people losing \
      jobs; since the reforms, more and more from the unemployed finding them. Matching became \
      more than 20% more efficient.",
    link := doi "Hertweck and Sigrist (2013), The Aggregate Effects of the Hartz Reforms in \
      Germany, SOEPpapers / SSRN" "10.2139/ssrn.2205031" }

def klingerRothe : Study :=
  { cite := "Klinger and Rothe (2012)",
    method := "Matching functions for the short-term and long-term unemployed, administrative data",
    finding := "The reforms made matching more efficient for both groups, more so for the \
      long-term unemployed; the coincidence with the upswing did not add to it.",
    link := doi "Klinger and Rothe (2012), The Impact of Labour Market Reforms and Economic \
      Performance on the Matching of the Short-term and the Long-term Unemployed, Scottish \
      Journal of Political Economy 59(1)" "10.1111/j.1467-9485.2011.00570.x" }

def hochmuth : Study :=
  { cite := "Hochmuth, Kohlbrecher, Merkl and Gartner (2021)",
    method := "Model with partial and equilibrium effects, estimated on the IAB Job Vacancy Survey",
    finding := "Hartz IV was a major driver of the fall in unemployment, partial and equilibrium \
      effects being of equal weight; the paper sets out to settle the disagreement of the earlier \
      models.",
    link := doi "Hochmuth et al. (2021), Hartz IV and the decline of German unemployment: A \
      macroeconomic evaluation, Journal of Economic Dynamics and Control 127"
      "10.1016/j.jedc.2021.104114" }

def carrilloTudela : Study :=
  { cite := "Carrillo-Tudela, Launov and Robin (2021)",
    method := "Flows between employment, unemployment and inactivity",
    finding := "Unemployment fell in part because Hartz IV led many long-term unemployed to stop \
      registering; many took up low-paid part-time work, and mini-jobs as second jobs grew with \
      the tax advantages of Hartz II; inequality at the bottom rose, welfare overall rose.",
    link := doi "Carrillo-Tudela, Launov and Robin (2021), The fall in German unemployment: A flow \
      analysis, European Economic Review 132" "10.1016/j.euroecorev.2021.103658" }

def jacobiKluve : Study :=
  { cite := "Jacobi and Kluve (2007), on the evaluations commissioned by the government",
    method := "Review of the evaluations of active labour market policy after the reforms",
    finding := "The reorganisation of the employment agency mainly worked, except the outsourcing \
      of placement; wage and start-up subsidies raised participants' employment; job creation \
      schemes harmed it.",
    link := doi "Jacobi and Kluve (2007), Before and after the Hartz reforms: The performance of \
      active labour market policy in Germany, IZA / SSRN" "10.2139/ssrn.900374" }

def burdaHunt : Study :=
  { cite := "Burda and Hunt (2011)",
    method := "Decomposition of employment in the recession of 2008–09",
    finding := "Employers' restraint in hiring in the boom before explains about 40% of the \
      missing fall in employment, wage moderation about 20%; working-time accounts did much of \
      what short-time work is credited with.",
    link := doi "Burda and Hunt (2011), What Explains the German Labor Market Miracle in the Great \
      Recession?, Brookings Papers on Economic Activity" "10.1353/eca.2011.0004" }

def rinneZimmermann : Study :=
  { cite := "Rinne and Zimmermann (2012)",
    method := "Review of the labour market in the recession of 2008–09",
    finding := "The mild response came from the earlier reforms, a crisis concentrated in \
      exporters, short-time work, working-time accounts, the behaviour of unions and employers, \
      and automatic stabilisers.",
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
  Calc.step "Listed the studies of the effects of the reforms and of the years after, each with \
    its method and what it finds, in the words of its abstract."
  for s in studies do Calc.cite s.link
  Calc.cite governmentReport
  return { title := "What the studies find", kind := .table,
           columns := #["Study", "Method", "What it finds"],
           cells := studies.map fun s =>
             #[{ text := s.cite, href := s.link.url }, { text := s.method },
               ({ text := s.finding } : Cell)] }

/-- A study's finding quoted in the text, cited. -/
def quote (s : Study) (text : String) : Calc Quantity := do
  Calc.cite s.link
  Calc.step s!"Quoted {s.cite}."
  return textQuantity text

def krebsScheffelEffect : Calc Quantity := quote krebsScheffel "1.4 percentage points"
def launovWaldeEffect : Calc Quantity := quote launovWalde2013 "less than 0.1 percentage points"
def launovWaldeWelfare : Calc Quantity := quote launovWalde2013 "76%"
def launovWaldeAgency : Calc Quantity := quote launovWalde2016 "about 20%"
def hertweckSigristGain : Calc Quantity := quote hertweckSigrist "more than 20%"
def burdaHuntHiring : Calc Quantity := quote burdaHunt "about 40%"
def studyCount : Calc Quantity := do
  Calc.step "Counted the studies of the table."
  return { value := studies.size.toFloat, decimals := 0 }

end Polity.Analyses.Agenda2010

open Polity Polity.Doc Polity.Analyses.Agenda2010

def Polity.Analyses.Agenda2010.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Agenda 2010 and what followed" =>
%%%
slug := "agenda-2010"
date := "2026-12-26"
summary := "What Germany's labour-market and welfare reforms of 2003 to 2005 changed, what followed for work, wages and poverty, and how much of it a comparison with a synthetic Germany made of other countries can attribute to them."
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

The share of full-time employees on low pay, less than two thirds of the median, was {value lowPayBefore}[] in 1995, {value lowPayMid}[] in 2006 and {value lowPayLong}[] in 2019, against a median of {value lowPayMedianLong}[] in the EU-15. The Structure of Earnings Survey, which counts part-time and mini-job workers too, by the hour, finds more of them, from 2006 on; the minimum wage of 2015 belongs to another chapter.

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
