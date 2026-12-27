import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Pensions across countries

The figures of the analysis, then its text. Every figure reads the series it needs through
`Calc`, so that its trace lists exactly those. Each computation writes its words in English and
German (`Calc.locale`); the numbers are the same in both.
-/

namespace Polity.Analyses.Pensions

open Polity Pensions

/-- The country the analysis is written from. -/
def focus : String := "DE"

def countryName (code : String) : String := ((Catalog.country? code).map (·.name)).getD code

/-- The name of a country in German. -/
def countryNameDe (code : String) : String :=
  ((Catalog.country? code).map fun c => (Catalog.localizeCountry .de c).name).getD code

/-- The name of a country in the language. -/
def countryNameIn (l : Locale) (code : String) : String :=
  if l == Locale.de then countryNameDe code else countryName code

/-- The name of a country in a German sentence, with the article some names take. -/
def countryNameProse (code : String) : String :=
  match code with
  | "CH" => "die Schweiz"
  | "GB" => "das Vereinigte Königreich"
  | "NL" => "die Niederlande"
  | "SK" => "die Slowakei"
  | "US" => "die Vereinigten Staaten"
  | _ => countryNameDe code

/-- The name of a country in a German sentence after a preposition that takes the dative. -/
def countryNameDative (code : String) : String :=
  match code with
  | "CH" => "der Schweiz"
  | "GB" => "dem Vereinigten Königreich"
  | "NL" => "den Niederlanden"
  | "SK" => "der Slowakei"
  | "US" => "den Vereinigten Staaten"
  | _ => countryNameDe code

/-- The verb and the possessive that go with a single country as the subject of a German sentence:
`("weist", "sein")` for Luxemburg, `("weist", "ihr")` for die Schweiz, `("weisen", "ihr")` for die
Niederlande. -/
def countryAgreement (code : String) : String × String :=
  match code with
  | "NL" | "US" => ("weisen", "ihr")
  | "CH" | "SK" => ("weist", "ihr")
  | _ => ("weist", "sein")

def focusName : String := countryName focus

def focusNameDe : String := countryNameDe focus

/-- Names in a sentence: `A`, `A and B`, `A, B and C`; `none` for none. -/
def names (xs : Array String) : String :=
  match xs.size with
  | 0 => "none"
  | 1 => xs[0]!
  | n => ", ".intercalate (xs.extract 0 (n - 1)).toList ++ " and " ++ xs[n - 1]!

/-- Names in a German sentence: `A`, `A und B`, `A, B und C`; `keine` for none. -/
def namesDe (xs : Array String) : String :=
  if xs.isEmpty then "keine" else wordListIn .de xs

/-- A number as German writes it. -/
def fmtDe (v : Float) (decimals : Nat := 1) : String := formatNumberIn .de v decimals

/-- An optional number as German writes it: `–` if there is none. -/
def optDe (v : Option Float) (decimals : Nat := 1) : String :=
  (v.map (fmtDe · decimals)).getD "–"

/-- A number in the language, or `–` if there is none. -/
def optIn (l : Locale) (v : Option Float) (decimals : Nat := 1) : String :=
  if l == Locale.de then optDe v decimals else formatOpt v decimals

/-- A span of years: `2021`, or `2019–2024` when they differ. -/
def yearRange (ys : Array Nat) : String :=
  match ys.toList.min?, ys.toList.max? with
  | some a, some b => if a == b then toString a else s!"{a}–{b}"
  | _, _ => "–"

/-- A result that is a text, not a number. -/
def textQuantity (text : String) : Quantity := { value := 0, text }

/-- A text in the computation's language, as a result. -/
def wordsQ (t : LText) : Calc Quantity := return textQuantity (t.get (← Calc.locale))

/-- A unit of a number in the text, in the language. -/
def unitText (l : Locale) (unit : String) : String :=
  match l with
  | .en => unit
  | .de => match unit with
    | " points" => " Prozentpunkte"
    | " years" => " Jahre"
    | u => u

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : Option String :=
  some (if l == Locale.de then de else en)

/-- The German name of a scheme of the catalog, by its English name; the English where it is a
name of its own. -/
def schemesDe : Array (String × String) := #[
  ("Pension funds and insurers", "Pensionsfonds und Versicherer"),
  ("Growth of total wages", "Wachstum der Lohnsumme"),
  ("Quebec Pension Plan reserve", "Reserve des Quebec Pension Plan"),
  ("State Pension Fund (VER)", "Staatlicher Pensionsfonds (VER)"),
  ("Social Security trust fund", "Treuhandfonds der Social Security"),
  ("Demographic Reserve Fund", "Demografischer Reservefonds"),
  ("Social Security Reserve Fund", "Reservefonds der Sozialversicherung"),
  ("Income pension (personal accounts, paid from current wages)",
    "Einkommensrente (individuelle Konten, umlagefinanziert)"),
  ("Statutory pension, men born 1945", "Gesetzliche Rente, Männer des Jahrgangs 1945"),
  ("Statutory pension insurance", "Gesetzliche Rentenversicherung"),
  ("Public pensions", "Öffentliche Renten"),
  ("All pension schemes", "Alle Rentensysteme"),
  ("AOW (flat-rate state pension)", "AOW (staatliche Volksrente)")]

/-- The name of a scheme in the language. -/
def schemeIn (l : Locale) (scheme : String) : String :=
  if l == Locale.de then ((schemesDe.find? (·.1 == scheme)).map (·.2)).getD scheme else scheme

/-- The period of a return in the language. -/
def periodIn (l : Locale) (period : String) : String :=
  if l == Locale.de && period == "lifetime" then "über das ganze Leben" else period

/-- The German labels of the publications the analysis cites, by address. -/
def sourcesDe : Array (String × String) := #[
  ("https://www.oecd.org/content/dam/oecd/en/publications/reports/2025/11/\
      pensions-at-a-glance-2025_76510fe4/e40274c1-en.pdf",
    "OECD, Pensions at a Glance 2025, Tabelle 8.1"),
  ("https://stat.link/4ers8n",
    "OECD, Pension Markets in Focus 2025, Abbildung 2.2, Teile A und C (Durchschnitte über \
      20 Jahre)"),
  ("https://dserver.bundestag.de/btd/21/093/2109300.pdf", "Rentenversicherungsbericht 2026, \
      BT-Drs. 21/9300"),
  ("https://www.diw.de/documents/publikationen/73/diw_01.c.513464.de/15-37-3.pdf",
    "Lüthen, H., Die „Verzinsung“ von Rentenbeiträgen, DIW Wochenbericht 37/2015, S. 816"),
  ("https://www.pensionsmyndigheten.se/content/dam/pensionsmyndigheten/pressmeddelanden/\
      Bilaga%20till%20pressmeddelande%20inkomstpensionens%20utveckling%202023.pdf",
    "Pensionsmyndigheten, Bilaga till pressmeddelande: inkomst- och tilläggspensionens \
      utveckling 2023, Tabelle Basbelopp och index"),
  ("https://www.parlament.gv.at/dokument/budgetdienst/untergliederungsanalysen/\
      BD-UG-22-Pensionsversicherung-Budgets-2025-und-2026.pdf",
    "Parlament, Budgetdienst, Analyse der UG 22 2025/26"),
  ("https://dserver.bundestag.de/btd/20/140/2014085.pdf", "Rentenversicherungsbericht 2024, \
      BT-Drs. 20/14085"),
  ("https://dserver.bundestag.de/btd/21/030/2103080.pdf", "Rentenversicherungsbericht 2025, \
      BT-Drs. 21/3080")]

/-- Record a publication, with its German label where its label has English words. -/
def citeIn (link : Link) : Calc Unit := do
  match (← Calc.locale), sourcesDe.find? (·.1 == link.url) with
  | .de, some (_, label) => Calc.cite { link with label }
  | _, _ => Calc.cite link

/-- The series of the cost of pensions per old person. -/
def costIds : Array String := #[publicSpendingId, privateSpendingId, dependencyId, gdpId, gniId]

/-- The pension comparison, reading only the indicators given. The growth of total wages is taken
over the same twenty years as the OECD's fund returns. -/
def comparison (ids : Array String) : Calc PensionComparison := do
  let find ← Calc.finder (Catalog.countries.map (·.code)) ids
  return Pensions.compare focus Catalog.countries find Catalog.contributionRates
    Catalog.realReturns Catalog.taxFinancing Catalog.pensionAccounts
    (wageBillEnd := some Catalog.pmfLastYear)

def focusRow (p : PensionComparison) : Calc CountryPensions :=
  Calc.need s!"pensions of {focus}" (p.countries.find? (·.country == focus))

/-- Record how the cost per old person is made. -/
def costSteps (withPrivate : Bool) : Calc Unit := do
  let what := if withPrivate then "State and private pension spending" else "State pension spending"
  let whatDe := if withPrivate then "Staatliche und private Rentenausgaben"
    else "Staatliche Rentenausgaben"
  Calc.uses Models.costPerOldPerson
    (tr s!"{what}, in % of GDP, divided by the old-age dependency ratio of the same year (or up to \
      two years away) and multiplied by GDP over national income of that year."
      s!"{whatDe} in % des BIP, geteilt durch den Altenquotienten desselben Jahres (oder eines bis \
      zu zwei Jahre entfernten) und multipliziert mit dem Verhältnis von BIP zu \
      Nationaleinkommen dieses Jahres.")
    (formulaIn (← Calc.locale) "cost = spending × GDP ÷ GNI ÷ (people 65+ ÷ people 15–64) × 100"
      "Kosten = Ausgaben × BIP ÷ BNE ÷ (Menschen ab 65 ÷ Menschen von 15 bis 64) × 100")

/-- The period of the growth of total wages, in words. -/
def wageBillPeriodText : String := s!"{Catalog.pmfFirstYear}–{Catalog.pmfLastYear}"

/-- Record how the growth of total wages is computed. -/
def wageBillStep (what : LText) : Calc Unit :=
  Calc.uses Models.wageBillReturn
    (tr s!"{what.en}: the growth of total wages above inflation over the twenty years \
      {wageBillPeriodText}, the years the OECD averages the returns of funds over."
      s!"{what.de}: das Wachstum der Lohnsumme über der Inflation in den zwanzig Jahren \
      {wageBillPeriodText}, den Jahren, über die die OECD die Renditen der Fonds mittelt.")
    (some s!"((W_{Catalog.pmfLastYear} ÷ P_{Catalog.pmfLastYear}) ÷ \
      (W_{Catalog.pmfLastYear - 20} ÷ P_{Catalog.pmfLastYear - 20}))^(1 ÷ 20) − 1")

/-- The step of the growth of total wages country by country. -/
def byCountry : LText := tr "Computed, country by country" "Für jedes Land berechnet"

/-- The step of the growth of total wages of the focus country. -/
def inFocus : LText :=
  tr s!"Computed the growth of total wages in {focusName}"
    s!"Das Wachstum der Lohnsumme in {focusNameDe} berechnet"

/-- The parameters of the working life, in words. -/
def lifeCycleText (l : LifeCycle) : String :=
  s!"a pension of {formatNumber l.replacement 0}% of the last wage, {l.workingYears} years of \
    work, {l.retiredYears} years of retirement and wages rising {formatNumber l.wageGrowth}% a \
    year above inflation, all assumed"

/-- The parameters of the working life, in German words. -/
def lifeCycleTextDe (l : LifeCycle) : String :=
  s!"eine Rente von {fmtDe l.replacement 0} % des letzten Lohns, {l.workingYears} Arbeitsjahre, \
    {l.retiredYears} Jahre Ruhestand und ein Lohnwachstum von {fmtDe l.wageGrowth} % im Jahr über \
    der Inflation"

/-- Record the use of the model of a working life, with its parameters and formula. -/
def lifeCycleStep (l : LifeCycle) (what : LText) : Calc Unit := do
  Calc.uses Models.lifeCycle
    (tr s!"Computed the contribution rate that {lifeCycleText l} needs {what.en}."
      s!"Den Beitragssatz berechnet, den das Modell {what.de} erfordert; angenommen sind \
        {lifeCycleTextDe l}.")
    (formulaIn (← Calc.locale)
      "contribution rate = replacement × P(r) ÷ C(r), with C and P as on the model's page"
      "Beitragssatz = Ersatzquote × P(r) ÷ C(r), mit C und P wie auf der Seite des Modells")

/-- Name the countries a figure leaves out. -/
def missingNote (p : PensionComparison) (has : CountryPensions → Bool) : Calc Unit := do
  let missing := p.countries.filter (!has ·)
  unless missing.isEmpty do
    Calc.note (tr s!"Left out for want of data: {names (missing.map (·.name))}."
      s!"Mangels Daten nicht enthalten: {namesDe (missing.map (countryNameDe ·.country))}.")

/-- What a reader should know about Luxembourg's cost, with the cost as shown. -/
def luxembourgNote (p : PensionComparison) (cost : CountryPensions → Option Float) :
    Calc Unit := do
  if let some c := (p.countries.find? (·.country == "LU")).bind cost then
    Calc.note (tr s!"Luxembourg's cost per old person, {formatNumber c 0}%, overstates what it spends \
      on each old person living there: part of its pensions go to former cross-border workers \
      who live abroad and are not counted among its people 65 and over."
      s!"Die Kosten Luxemburgs je älteren Menschen, {fmtDe c 0} %, überzeichnen, was es für jeden \
      dort lebenden älteren Menschen ausgibt: Ein Teil seiner Renten geht an frühere \
      Grenzgänger, die im Ausland leben und nicht zu seiner Bevölkerung ab 65 zählen.")

def grossNote : LText :=
  tr "Spending is gross, before the taxes pensioners pay; incomes are after tax. Where pensions are \
  taxed heavily, part of the spending flows back to the state, so the cost looks higher than in \
  countries that tax pensions lightly."
  "Die Ausgaben sind brutto, vor den Steuern, die Rentner zahlen; die Einkommen sind nach Steuern. \
  Wo Renten hoch besteuert werden, fließt ein Teil der Ausgaben an den Staat zurück, sodass die \
  Kosten höher aussehen als in Ländern, die Renten niedrig besteuern."

def confoundersNote : LText :=
  tr "The cost and the income of the old also depend on things the figure does not show: when \
  people retire, how much the old still work, the homes they own, and how pensions are taxed. \
  The figure shows how the two go together, not what a policy would change."
  "Die Kosten und das Einkommen der Älteren hängen auch von Dingen ab, die die Abbildung nicht \
  zeigt: wann die Menschen in Rente gehen, wie viel die Älteren noch arbeiten, ob sie Wohneigentum \
  haben und wie Renten besteuert werden. Die Abbildung zeigt, wie beides zusammenhängt, nicht, was \
  eine politische Maßnahme ändern würde."

/-- The countries whose total wages of the last year of the window are provisional. -/
def provisional (countries : Array String) : Calc (Array String) := do
  let mut out := #[]
  for c in countries do
    if let some s ← Calc.series? c wageBillId then
      if s.observations.any fun o =>
          o.period.year == Catalog.pmfLastYear && o.flag == some "p" then
        out := out.push c
  return out

def provisionalNote (countries : Array String) : Calc Unit := do
  let ps ← provisional countries
  unless ps.isEmpty do
    Calc.note (tr s!"The national accounts of {Catalog.pmfLastYear} are provisional for \
      {names (ps.map countryName)}, and may be revised."
      s!"Die Volkswirtschaftlichen Gesamtrechnungen {Catalog.pmfLastYear} sind für \
      {namesDe (ps.map countryNameProse)} vorläufig und können revidiert werden.")

/-- How an outcome of the scatters is named: in English (`average`), and in German as a noun in
the genitive (`Durchschnitts`) and as the income it is (`Durchschnittseinkommen`). -/
structure Outcome where
  en : String
  deOf : String
  deIncome : String

def averageOutcome : Outcome := { en := "average", deOf := "Durchschnitts",
                                  deIncome := "Durchschnittseinkommen" }
def medianOutcome : Outcome := { en := "median", deOf := "Medians", deIncome := "Medianeinkommen" }

/-- The cost of pensions per old person against an outcome, by country, with the frontier. -/
def costOutcome (title : LText) (withPrivate : Bool) (outcomeId : Array String)
    (outcome : CountryPensions → Option Dated) (what : Outcome) (yUnit : LText) :
    Calc Figure := do
  let l ← Calc.locale
  let p ← comparison (costIds ++ outcomeId)
  costSteps withPrivate
  let cost (r : CountryPensions) := if withPrivate then r.totalCost else r.publicCost
  let rows := p.countries.filter fun r => (cost r).isSome && (outcome r).isSome
  Calc.step (tr s!"Took the latest {what.en} income of the old relative to everyone's."
    s!"Das jüngste {what.deIncome} der Älteren im Verhältnis zu dem der Gesamtbevölkerung herangezogen.")
  Calc.uses Models.costFrontier
    (tr "Marked the countries no other country beats on both a lower cost and a higher income."
      "Die Länder markiert, die kein anderes Land zugleich mit niedrigeren Kosten und höherem \
      Einkommen übertrifft.")
  let frontier := costFrontier rows cost (fun r => (outcome r).map (·.value))
  Calc.uses Models.median (tr "Drew the medians of both measures as dashed lines."
    "Die Mediane beider Größen als gestrichelte Linien gezeichnet.")
  let median' (f : CountryPensions → Option Float) := median (rows.filterMap f)
  missingNote p fun r => (cost r).isSome && (outcome r).isSome
  Calc.note grossNote
  luxembourgNote p cost
  Calc.note confoundersNote
  return {
    title := title.get l, kind := .scatter, decimals := 1,
    xUnit := (tr "spending per person 65+, % of national income per person 15–64"
      "Ausgaben je Person ab 65, % des Nationaleinkommens je Person von 15 bis 64").get l,
    yUnit := yUnit.get l,
    points := rows.map fun r =>
      let o := (outcome r).get!
      let year := (r.publicSpending.map (toString ·.year)).getD "–"
      let spending := r.publicSpending.map (·.value)
      { id := r.country, label := r.country, name := countryNameIn l r.country,
        x := (cost r).get!, y := o.value,
        emphasis := r.country == focus,
        detail := if l == Locale.de then #[
          s!"Einkommen der Älteren: {fmtDe o.value} % des {what.deOf} aller Altersgruppen \
            ({o.year})",
          s!"Staatliche Ausgaben {optDe spending} % des BIP ({year}); BIP {optDe r.gdpToGni 2} × \
            Nationaleinkommen; {optDe r.dependency 0} Menschen ab 65 je 100 von 15 bis 64"]
        else #[
          s!"Income of the old: {formatNumber o.value}% of the {what.en} for all ages ({o.year})",
          s!"State spending {formatOpt spending}% of GDP \
            ({year}); GDP {formatOpt r.gdpToGni 2} × \
            national income; {formatOpt r.dependency 0} people 65+ per 100 aged 15–64"] },
    frontier, xReference := median' cost, yReference := median' fun r => (outcome r).map (·.value) }

def costAverage : Calc Figure :=
  costOutcome (tr "State pensions and the average income of the old"
      "Staatliche Renten und das Durchschnittseinkommen der Älteren") false #[relativeIncomeId]
    (·.relativeIncome) averageOutcome
    (tr "average income of people 66+, % of the average for all ages"
      "Durchschnittseinkommen der Menschen ab 66, % des Durchschnitts aller Altersgruppen")

def costMedian : Calc Figure :=
  costOutcome (tr "State pensions and the median income of the old"
      "Staatliche Renten und das Medianeinkommen der Älteren") false
    #[medianIncomeId, medianIncomeOldId] (·.medianIncome) medianOutcome
    (tr "median income of people over 65, % of the median for all ages"
      "Medianeinkommen der Menschen über 65, % des Medians aller Altersgruppen")

def costTotalAverage : Calc Figure :=
  costOutcome (tr "State and private pensions and the average income of the old"
      "Staatliche und private Renten und das Durchschnittseinkommen der Älteren") true
    #[relativeIncomeId] (·.relativeIncome) averageOutcome
    (tr "average income of people 66+, % of the average for all ages"
      "Durchschnittseinkommen der Menschen ab 66, % des Durchschnitts aller Altersgruppen")

/-- The cost per old person in the focus country. -/
def focusCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps false
  let r ← focusRow p
  return { value := ← Calc.need "pension cost" r.publicCost, decimals := 0, unit := "%" }

def medianCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps false
  Calc.uses Models.median (tr "Took the median over the countries."
    "Den Median über die Länder ermittelt.")
  return { value := ← Calc.need "median cost" p.medians.publicCost, decimals := 0, unit := "%" }

def countryCount : Calc Quantity := do
  let p ← comparison costIds
  Calc.step (tr "Counted the countries with a cost per old person."
    "Die Länder mit Kosten je älteren Menschen gezählt.")
  return { value := (p.countries.filter (·.publicCost.isSome)).size.toFloat, decimals := 0 }

def catalogCount : Calc Quantity := do
  Calc.step (tr "Counted the countries of polity's catalog." "Die Länder des Katalogs von polity gezählt.")
  return { value := Catalog.countries.size.toFloat, decimals := 0 }

def totalCostCount : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step (tr "Counted the countries with a cost per old person that counts private spending."
    "Die Länder gezählt, deren Kosten je älteren Menschen die privaten Ausgaben einschließen.")
  return { value := (p.countries.filter (·.totalCost.isSome)).size.toFloat, decimals := 0 }

/-- The years of the latest public spending, over the countries with a cost. -/
def spendingYears : Calc Quantity := do
  let p ← comparison costIds
  Calc.step (tr "Took the year of the latest public pension spending of each country with a cost."
    "Für jedes Land mit Kosten das Jahr der jüngsten öffentlichen Rentenausgaben herangezogen.")
  return textQuantity <| yearRange <| p.countries.filterMap fun r =>
    r.publicCost.bind fun _ => r.publicSpending.map (·.year)

/-- The years of the latest income of the old, over the countries with a cost. -/
def incomeYears : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  Calc.step (tr "Took the year of the latest average income of the old of each country with a cost."
    "Für jedes Land mit Kosten das Jahr des jüngsten Durchschnittseinkommens der Älteren herangezogen.")
  return textQuantity <| yearRange <| p.countries.filterMap fun r =>
    r.publicCost.bind fun _ => r.relativeIncome.map (·.year)

def wageBillPeriod : Calc Quantity := do
  Calc.step (tr "The twenty years the OECD averages the returns of pension funds over."
    "Die zwanzig Jahre, über die die OECD die Renditen der Pensionsfonds mittelt.")
  citeIn (Catalog.realReturns.find? (·.id == "ca-cpp")).get!.source
  return textQuantity wageBillPeriodText

def focusTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  let r ← focusRow p
  return { value := ← Calc.need "total pension cost" r.totalCost, decimals := 0, unit := "%" }

def medianTotalCost : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.uses Models.median (tr "Took the median over the countries with private spending."
    "Den Median über die Länder mit privaten Ausgaben ermittelt.")
  return { value := ← Calc.need "median cost" p.medians.totalCost, decimals := 0, unit := "%" }

/-- The formula of the rise of the cost when private spending is counted. -/
def riseFormula : Calc (Option String) := do
  return formulaIn (← Calc.locale) "rise = cost with private spending − cost to the state"
    "Anstieg = Kosten mit privaten Ausgaben − Kosten für den Staat"

/-- The countries whose cost rises most when private spending is counted, with the rise. -/
def privateMovers : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step (tr "Took the three countries whose cost per old person rises most when private pension \
    spending is counted." "Die drei Länder ausgewählt, deren Kosten je älteren Menschen am stärksten \
    steigen, wenn die privaten Rentenausgaben mitgezählt werden.") (← riseFormula)
  let rows := p.countries.filterMap fun r => do return (r, (← r.totalCost) - (← r.publicCost))
  let top := (rows.qsort (·.2 > ·.2)).extract 0 3
  wordsQ (tr (names <| top.map fun (r, d) => s!"{r.name} ({formatNumber d 0} points)")
    (namesDe <| top.map fun (r, d) => s!"{countryNameProse r.country} ({fmtDe d 0} Prozentpunkte)"))

/-- How much the cost of the focus country rises when private spending is counted. -/
def focusPrivateRise : Calc Quantity := do
  let p ← comparison costIds
  costSteps true
  Calc.step (tr s!"Subtracted the cost to the state in {focusName} from the cost with private \
    spending." s!"Die Kosten für den Staat in {focusNameDe} von den Kosten mit privaten Ausgaben \
    abgezogen.") (← riseFormula)
  let r ← focusRow p
  let t ← Calc.need "total cost" r.totalCost
  let c ← Calc.need "public cost" r.publicCost
  return { value := t - c, decimals := 0, unit := unitText (← Calc.locale) " points" }

def relativeIncomeStep : LText :=
  tr "Took the latest average income of people 66+ relative to everyone's."
    "Das jüngste Durchschnittseinkommen der Menschen ab 66 im Verhältnis zu dem der Gesamtbevölkerung herangezogen."

def focusIncome : Calc Quantity := do
  let p ← comparison #[relativeIncomeId]
  Calc.step relativeIncomeStep
  let r ← focusRow p
  return { value := (← Calc.need "income of the old" r.relativeIncome).value, unit := "%" }

def medianIncome : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  Calc.step relativeIncomeStep
  Calc.uses Models.median (tr "Took the median over the countries."
    "Den Median über die Länder ermittelt.")
  return { value := ← Calc.need "median income" p.medians.relativeIncome, unit := "%" }

def focusMedianIncome : Calc Quantity := do
  let p ← comparison #[medianIncomeId, medianIncomeOldId]
  Calc.step (tr "Divided the median income of people over 65 by the median of all ages, in the \
    latest year with both." "Das Medianeinkommen der Menschen über 65 durch den Median aller \
    Altersgruppen geteilt, im jüngsten Jahr, für das beide vorliegen.")
    (formulaIn (← Calc.locale) "median income 65+ ÷ median income of all ages × 100"
      "Medianeinkommen über 65 ÷ Medianeinkommen aller Altersgruppen × 100")
  let r ← focusRow p
  return { value := (← Calc.need "median income of the old" r.medianIncome).value, unit := "%" }

/-- On how many of the three frontiers of the scatters the focus country lies. -/
def focusFrontiers : Calc Quantity := do
  let p ← comparison (costIds ++ #[relativeIncomeId, medianIncomeId, medianIncomeOldId])
  costSteps false
  costSteps true
  Calc.uses Models.costFrontier (tr s!"Counted the frontiers of the three figures above that \
    {focusName} lies on." s!"Die Grenzen der drei Abbildungen oben gezählt, auf denen \
    {focusNameDe} liegt.")
  let fs := #[p.publicFrontier, p.publicMedianFrontier, p.totalFrontier]
  let n := (fs.filter (·.contains focus)).size
  let l ← Calc.locale
  return { value := n.toFloat, decimals := 0,
           text := if n == 0 then (tr "none" "keiner").get l else toString n }

/-- The country of the frontier of state cost and average income with the highest income at no
more than the focus country's cost, with the focus country's row. -/
def frontierPeer : Calc (CountryPensions × CountryPensions) := do
  let p ← comparison (costIds ++ #[relativeIncomeId])
  costSteps false
  Calc.uses Models.costFrontier (tr s!"Of the countries on the frontier of state cost and the \
    average income of the old, took the one with the highest income among those whose state \
    spends no more per old person than {focusName}'s." s!"Von den Ländern auf der Grenze von \
    staatlichen Kosten und Durchschnittseinkommen der Älteren dasjenige mit dem höchsten \
    Einkommen unter denen ausgewählt, deren Staat je älteren Menschen nicht mehr ausgibt als der \
    Staat in {focusNameDe}.")
  let me ← focusRow p
  let c ← Calc.need "cost" me.publicCost
  let income (r : CountryPensions) := (r.relativeIncome.map (·.value)).getD 0
  let peers := p.countries.filter fun r =>
    p.publicFrontier.contains r.country && r.publicCost.any (· ≤ c)
  let best ← Calc.need "a frontier country"
    (peers.foldl (init := none) fun acc r =>
      match acc with
      | some a => if income r > income a then some r else some a
      | none => some r)
  return (me, best)

def frontierPeerName : Calc Quantity := do
  let (_, b) ← frontierPeer
  let l ← Calc.locale
  return textQuantity (if l == Locale.de then countryNameProse b.country else countryName b.country)

def frontierPeerCost : Calc Quantity := do
  let (_, b) ← frontierPeer
  return { value := ← Calc.need "cost" b.publicCost, decimals := 0, unit := "%" }

def frontierPeerIncome : Calc Quantity := do
  let (_, b) ← frontierPeer
  return { value := (← Calc.need "income" b.relativeIncome).value, unit := "%" }

/-- The share of state pensions and benefits in the income of the old, scaled as in the figure. -/
def publicShare (i : IncomeShares) : Float :=
  let sum := i.shares.foldl (· + ·) 0
  if sum > 0 then i.shares[0]! / sum * 100 else 0

/-- The countries where the state provides less of the income of the old than in the median
country, with the focus country's row. -/
def lowState : Calc (Array CountryPensions × CountryPensions) := do
  let p ← comparison (costIds ++ incomeSourceIds ++ #[relativeIncomeId])
  Calc.step (tr "Took the share of state pensions and benefits in the income of people 66+, as in \
    the figure of the sources of income." "Den Anteil staatlicher Renten und Sozialleistungen am \
    Einkommen der Menschen ab 66 herangezogen, wie in der Abbildung der Einkommensquellen.")
  Calc.uses Models.median (tr "Took the countries where the share is below the median."
    "Die Länder ausgewählt, in denen der Anteil unter dem Median liegt.")
  let m ← Calc.need "median share" (median (p.countries.filterMap (·.incomeSources.map publicShare)))
  let low := p.countries.filter fun r =>
    r.incomeSources.any (publicShare · < m) && r.relativeIncome.isSome
  return (low, ← focusRow p)

def lowStateCount : Calc Quantity := do
  let (low, _) ← lowState
  return { value := low.size.toFloat, decimals := 0 }

def lowStateBelow : Calc Quantity := do
  let (low, me) ← lowState
  Calc.step (tr s!"Counted those where the average income of the old, relative to everyone's, is \
    below {focusName}'s." s!"Die Länder gezählt, in denen das Durchschnittseinkommen der Älteren \
    im Verhältnis zu dem der Gesamtbevölkerung niedriger ist als in {focusNameDe}.")
  let mine := (me.relativeIncome.map (·.value)).getD 0
  let n := (low.filter fun r => r.relativeIncome.any (·.value < mine)).size
  return { value := n.toFloat, decimals := 0 }

def lowStateWithTotal : Calc Quantity := do
  let (low, _) ← lowState
  costSteps true
  Calc.step (tr "Counted those with a cost that counts private spending."
    "Die Länder gezählt, deren Kosten die privaten Ausgaben einschließen.")
  return { value := (low.filter (·.totalCost.isSome)).size.toFloat, decimals := 0 }

def lowStateCostlier : Calc Quantity := do
  let (low, me) ← lowState
  costSteps true
  Calc.step (tr s!"Counted those that spend more per old person than {focusName}, private spending \
    counted." s!"Die Länder gezählt, die je älteren Menschen mehr ausgeben als {focusNameDe}, \
    private Ausgaben eingeschlossen.")
  let mine ← Calc.need "total cost" me.totalCost
  return { value := (low.filter (·.totalCost.any (· > mine))).size.toFloat, decimals := 0 }

/-- Where the income of people 66+ comes from, by country. -/
def incomeSources : Calc Figure := do
  let l ← Calc.locale
  let p ← comparison (incomeSourceIds ++ #[assetsId])
  Calc.step (tr "Took each source's share of the income before tax of people 66+, all four of the \
    latest year that has all of them, scaled so that the four add up to 100."
    "Den Anteil jeder Quelle am Einkommen vor Steuern der Menschen ab 66 herangezogen, alle vier aus \
    dem jüngsten Jahr, für das alle vorliegen, so skaliert, dass die vier zusammen 100 ergeben.")
    (formulaIn l "share shown = share ÷ sum of the four shares × 100"
      "gezeigter Anteil = Anteil ÷ Summe der vier Anteile × 100")
  let names' := if l == Locale.de then #["Staatliche Renten und Sozialleistungen", "Betriebsrenten",
      "Ersparnisse und Vermögen", "Arbeit"]
    else #["State pensions and benefits", "Workplace pensions", "Savings and \
    property", "Work"]
  let rows := p.countries.filterMap fun r => r.incomeSources.map (r, ·)
  let rows := rows.qsort fun a b => publicShare a.2 > publicShare b.2
  let assets := p.medians.assets.getD 0
  let noWorkplace := rows.filter fun (r, i) =>
    i.shares[1]! == 0 && r.assets.any (·.value > assets)
  Calc.step (tr "Took the countries that show no income from workplace pensions but whose pension \
    savings are above the median." "Die Länder ausgewählt, die kein Einkommen aus Betriebsrenten \
    ausweisen, deren Vorsorgevermögen aber über dem Median liegt.")
  unless noWorkplace.isEmpty do
    let (verb, their) := if noWorkplace.size == 1 then countryAgreement noWorkplace[0]!.1.country
      else ("weisen", "ihr")
    Calc.note (tr s!"The OECD's sources sort workplace pensions differently by country: mandatory \
      occupational pensions may be counted as public transfers, and occupational pensions as \
      income from capital. {names (noWorkplace.map (·.1.name))} show no income from workplace \
      pensions, though their pension savings are above the median: a share of 0 does not mean \
      there are none."
      s!"Die Quellen der OECD ordnen Betriebsrenten je nach Land unterschiedlich zu: \
      Verpflichtende Betriebsrenten können als öffentliche Transfers zählen, betriebliche Renten \
      als Kapitaleinkommen. {namesDe (noWorkplace.map (countryNameProse ·.1.country))} {verb} kein \
      Einkommen aus Betriebsrenten aus, obwohl {their} Vorsorgevermögen über dem Median liegt: \
      Ein Anteil von 0 heißt nicht, dass es keine gibt.")
  missingNote p (·.incomeSources.isSome)
  return {
    title := (tr "Where the income of the old comes from" "Woher das Einkommen der Älteren stammt").get l,
    kind := .bars, decimals := 0,
    xUnit := (tr "% of income before tax of people 66+"
      "% des Einkommens vor Steuern der Menschen ab 66").get l, max := some 100,
    segments := names'.zipIdx.map fun (name, i) => { name, color := s!"--cat-{i + 1}" },
    rows := rows.map fun (r, i) =>
      let sum := i.shares.foldl (· + ·) 0
      let sum := if sum > 0 then sum else 100
      { id := r.country, label := countryNameIn l r.country, values := i.shares.map (· / sum * 100),
        note := some (if l == Locale.de then s!"{fmtDe (publicShare i) 0} % staatlich ({i.year})"
          else s!"{formatNumber (publicShare i) 0}% public ({i.year})"),
        emphasis := r.country == focus } }

/-- The OECD's assets of Germany by vehicle: autonomous pension funds alone. -/
def germanAssetsByVehicle : Link :=
  { label := "OECD, Assets earmarked for retirement, Germany, by vehicle type",
    url := "https://sdmx.oecd.org/public/rest/data/OECD.DAF.CM,DSD_FP@DF_PA/\
      DEU.A..PT_B1GQ...?format=csvfilewithlabels" }

/-- Pension savings by country. -/
def savings : Calc Figure := do
  let l ← Calc.locale
  let p ← comparison #[assetsId]
  Calc.step (tr "Took the latest pension savings in % of GDP."
    "Das jüngste Vorsorgevermögen in % des BIP herangezogen.")
  Calc.uses Models.median (tr "Drew the median as a dashed line."
    "Den Median als gestrichelte Linie gezeichnet.")
  Calc.note (tr "What the OECD counts differs by country. For Germany it counts autonomous pension \
    funds alone (Pensionskassen and Pensionsfonds): firms' book reserves for the pensions they \
    owe (Direktzusagen) and pension insurance contracts are not in the figure, so Germany's \
    savings are larger than shown."
    "Was die OECD zählt, unterscheidet sich von Land zu Land. Für Deutschland zählt sie nur \
    rechtlich selbständige Einrichtungen (Pensionskassen und Pensionsfonds): Die \
    Pensionsrückstellungen der Unternehmen für die Renten, die sie schulden (Direktzusagen), und \
    Versicherungsverträge der Altersvorsorge sind in der Abbildung nicht enthalten; das Vorsorgevermögen \
    Deutschlands ist also größer als gezeigt.")
  Calc.citeText (tr germanAssetsByVehicle.label
    "OECD, Assets earmarked for retirement, Deutschland, nach Art der Anlage")
    germanAssetsByVehicle.url
  missingNote p (·.assets.isSome)
  let rows := p.countries.filter (·.assets.isSome)
  let rows := rows.qsort fun a b => a.assets.get!.value > b.assets.get!.value
  return {
    title := (tr "Pension savings" "Vorsorgevermögen").get l, kind := .bars, decimals := 0,
    xUnit := (tr "% of GDP" "% des BIP").get l,
    xReference := p.medians.assets,
    rows := rows.map fun r =>
      let a := r.assets.get!
      { id := r.country, label := countryNameIn l r.country, values := #[a.value],
        note := some (if l == Locale.de then s!"{fmtDe a.value 0} % ({a.year})"
          else s!"{formatNumber a.value 0}% ({a.year})"), emphasis := r.country == focus } }

/-- The contribution the model pension needs, by real return, with the alternative. -/
def contributionCurve : Calc Figure := do
  let lo ← Calc.locale
  let l : LifeCycle := {}
  let alt := LifeCycle.longerRetirement
  lifeCycleStep l (tr "at returns from 0% to 6% above inflation"
    "bei Renditen von 0 % bis 6 % über der Inflation")
  lifeCycleStep alt (tr "at the same returns, as an alternative"
    "bei denselben Renditen als Alternative")
  let line (id : String) (name : LText) (l : LifeCycle) : Line :=
    { id, name := name.get lo, points := (curve l).map fun c =>
        { t := c.realReturn, v := c.contributionRate,
          period := if lo == Locale.de then s!"{fmtDe c.realReturn} %"
            else s!"{formatNumber c.realReturn}%" } }
  return {
    title := (tr "The contribution a pension needs, by the return it earns"
      "Der Beitrag, den eine Rente erfordert, nach der Rendite, die sie erzielt").get lo,
    kind := .line,
    decimals := 1, xUnit := (tr "return above inflation, % a year"
      "Rendite über der Inflation, % im Jahr").get lo,
    yUnit := (tr "contribution, % of wage" "Beitrag, % des Lohns").get lo,
    lines := #[line "curve" (tr s!"{l.retiredYears} years of retirement"
        s!"{l.retiredYears} Jahre Ruhestand") l,
      { line "longer" (tr s!"{alt.retiredYears} years of retirement"
          s!"{alt.retiredYears} Jahre Ruhestand") alt with
        color := some "--cat-2" }] }

def financingColor : Financing → String
  | .payAsYouGo => "--cat-2"
  | .funded => "--cat-3"
  | .reserveFund => "--cat-4"

def financingName : Financing → LText
  | .payAsYouGo => tr "Paid from current wages" "Umlagefinanziert"
  | .funded => tr "Saved and invested" "Kapitalgedeckt"
  | .reserveFund => tr "State reserve fund" "Staatlicher Reservefonds"

def focusWageBillId : String := s!"{focus.toLower}-wage-bill"

/-- Past real returns of pension schemes, with the wage-bill return of the focus country. -/
def pastReturns : Calc Figure := do
  let l ← Calc.locale
  let p ← comparison #[wageBillId, cpiId]
  Calc.step (tr "Took the average yearly returns above inflation of every private pension provider \
    and public reserve fund of the catalog's countries that the OECD reports over twenty years, \
    and of two pay-as-you-go schemes as their returns are measured."
    "Die durchschnittlichen jährlichen Renditen über der Inflation aller privaten Vorsorgeträger \
    und öffentlichen Reservefonds der Länder des Katalogs herangezogen, für die die OECD zwanzig \
    Jahre ausweist, und die zweier umlagefinanzierter Systeme, so wie ihre Renditen gemessen \
    werden.")
  for r in Catalog.realReturns do citeIn r.source
  wageBillStep (tr s!"For {focusName}, computed the growth of total wages"
    s!"Für {focusNameDe} das Wachstum der Lohnsumme berechnet")
  Calc.note (tr "The returns of funds are market returns: they carry the risk of losses, and past \
    returns promise nothing. The growth of total wages is not a market return."
    "Die Renditen der Fonds sind Marktrenditen: Sie bergen Verlustrisiken, und \
    vergangene Renditen versprechen nichts. Das Wachstum der Lohnsumme ist keine Marktrendite.")
  let pmfPeriod := wageBillPeriodText
  let others := Catalog.realReturns.filter (·.period != pmfPeriod)
  Calc.note (tr s!"Periods differ. The OECD's averages and the growth of total wages are of \
    {pmfPeriod}; {"; ".intercalate (others.map fun r =>
      s!"{countryName r.country}, {r.scheme}: {r.period}").toList}."
    s!"Die Zeiträume unterscheiden sich. Die Durchschnitte der OECD und das Wachstum der \
    Lohnsumme beziehen sich auf {pmfPeriod}; {"; ".intercalate (others.map fun r =>
      s!"{countryNameDe r.country}, {schemeIn .de r.scheme}: {periodIn .de r.period}").toList}.")
  provisionalNote #[focus]
  let own := p.returns.filter (·.entry.id == focusWageBillId)
  let curated := p.returns.filter (!·.entry.id.endsWith "-wage-bill")
  let rows := (curated ++ own).qsort (·.entry.value < ·.entry.value)
  return {
    title := (tr "Past returns above inflation" "Vergangene Renditen über der Inflation").get l,
    kind := .bars, decimals := 1,
    xUnit := (tr "% a year above inflation" "% im Jahr über der Inflation").get l,
    segments := #[.payAsYouGo, .funded, .reserveFund].map fun f =>
      { name := (financingName f).get l, color := financingColor f },
    rows := rows.map fun r =>
      let scheme := schemeIn l r.entry.scheme
      { id := r.entry.id, label := s!"{countryNameIn l r.entry.country}: \
        {scheme}", values := #[r.entry.value],
        note := some (if l == Locale.de then s!"{fmtDe r.entry.value} % ({periodIn l r.entry.period})"
          else s!"{formatNumber r.entry.value}% ({r.entry.period})"),
        color := some (if r.entry.id == focusWageBillId then "--series"
          else financingColor r.entry.financing),
        emphasis := r.entry.id == focusWageBillId } }

/-- The growth of total wages of a country, split into the growth of the average wage per
full-time job and the rest: `(first, last, total, average wage, jobs)`. -/
def wageSplit (c : String) : Calc (Option (Nat × Nat × Float × Float × Float)) := do
  let some comp ← Calc.series? c wageBillId | return none
  let some cpi ← Calc.series? c cpiId | return none
  let some (first, last, total) := realGrowth comp cpi 20 (some Catalog.pmfLastYear)
    | return none
  let some w ← Calc.series? c averageWageId | return none
  let some wage := realGrowthBetween w cpi first last | return none
  return some (first, last, total, wage, ((1 + total / 100) / (1 + wage / 100) - 1) * 100)

def wageSplitStep : Calc Unit := do
  Calc.step (tr "Split the growth of total wages into the growth of the average wage per full-time \
    job, over the same years and after the same inflation, and the rest: the growth of \
    full-time-equivalent employment. The average wage leaves out employers' contributions, so the rest \
    also holds changes in them."
    "Das Wachstum der Lohnsumme aufgeteilt in das Wachstum des Durchschnittslohns je \
    Vollzeitstelle, über dieselben Jahre und nach derselben Inflation, und den Rest: das Wachstum \
    der Beschäftigung in Vollzeitäquivalenten. Der Durchschnittslohn enthält die \
    Arbeitgeberbeiträge nicht, der Rest enthält also auch deren Veränderungen.")
    (formulaIn (← Calc.locale)
      "jobs = (1 + growth of total wages) ÷ (1 + growth of the average wage) − 1"
      "Beschäftigung = (1 + Wachstum der Lohnsumme) ÷ (1 + Wachstum des Durchschnittslohns) − 1")

/-- The growth of total wages above inflation, by country. -/
def wageBillReturns : Calc Figure := do
  let l ← Calc.locale
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep byCountry
  wageSplitStep
  Calc.uses Models.median (tr "Drew the median as a dashed line."
    "Den Median als gestrichelte Linie gezeichnet.")
  missingNote p (·.wageBillReturn.isSome)
  let rows := p.countries.filterMap fun r => r.wageBillReturn.map (r, ·)
  let rows := rows.qsort (·.2.value > ·.2.value)
  provisionalNote (rows.map (·.1.country))
  let mut out := #[]
  for (c, r) in rows do
    let split ← wageSplit c.country
    let tail := match split with
      | some (_, _, _, wage, jobs) =>
        if l == Locale.de then s!"; Durchschnittslohn {fmtDe wage} %, Vollzeitstellen {fmtDe jobs} %"
        else s!"; average wage {formatNumber wage}%, full-time jobs {formatNumber jobs}%"
      | none => ""
    out := out.push
      { id := c.country, label := countryNameIn l c.country, values := #[r.value],
        note := some (if l == Locale.de then s!"{fmtDe r.value} % ({r.period}){tail}"
          else s!"{formatNumber r.value}% ({r.period}){tail}"),
        emphasis := c.country == focus : BarRow }
  return {
    title := (tr "What paying from current wages earns" "Was das Umlageverfahren erzielt").get l,
    kind := .bars, decimals := 1,
    xUnit := (tr "growth of total wages above inflation, % a \
      year" "Wachstum der Lohnsumme über der Inflation, % im Jahr").get l,
    xReference := p.medians.wageBillReturn, rows := out }

/-- The countries with the fastest growth of total wages, with how their wages and jobs grew. -/
def fastestWageBills : Calc (Array (String × Float × Float × Float)) := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep byCountry
  wageSplitStep
  Calc.step (tr "Took the three countries where total wages grew fastest."
    "Die drei Länder ausgewählt, in denen die Lohnsumme am schnellsten wuchs.")
  let rows := (p.countries.filterMap fun r => r.wageBillReturn.map (r, ·)).qsort
    (·.2.value > ·.2.value)
  let mut out := #[]
  for (c, _) in rows.extract 0 3 do
    if let some (_, _, total, wage, jobs) ← wageSplit c.country then
      out := out.push (c.country, total, wage, jobs)
  return out

def fastestNames : Calc Quantity := do
  let rs ← fastestWageBills
  wordsQ (tr (names <| rs.map (countryName ·.1)) (namesDe <| rs.map (countryNameDative ·.1)))

/-- Percentages of the fastest growths of total wages in words. -/
def fastestPercents (f : String × Float × Float × Float → Float) : Calc Quantity := do
  let rs ← fastestWageBills
  wordsQ (tr (names <| rs.map fun r => s!"{formatNumber (f r)}%")
    (namesDe <| rs.map fun r => s!"{fmtDe (f r)} %"))

def fastestTotals : Calc Quantity := fastestPercents (·.2.1)

def fastestWages : Calc Quantity := fastestPercents (·.2.2.1)

def fastestJobs : Calc Quantity := fastestPercents (·.2.2.2)

/-- The split of the focus country's growth of total wages. -/
def focusSplit : Calc (Float × Float) := do
  wageBillStep inFocus
  wageSplitStep
  let some (_, _, _, wage, jobs) ← wageSplit focus | throw s!"no split of total wages for {focus}"
  return (wage, jobs)

def focusAverageWageGrowth : Calc Quantity := do
  return { value := (← focusSplit).1, unit := "%" }

def focusJobsGrowth : Calc Quantity := do
  return { value := (← focusSplit).2, unit := "%" }

def wageBillCount : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep byCountry
  Calc.step (tr "Counted the countries with a growth of total wages."
    "Die Länder mit einem Wachstum der Lohnsumme gezählt.")
  return { value := (p.countries.filter (·.wageBillReturn.isSome)).size.toFloat, decimals := 0 }

/-- A return of the comparison by id. -/
def returnOf (p : PensionComparison) (id : String) : Calc RealReturn := do
  let r ← Calc.need s!"the return {id}" (p.returns.find? (·.entry.id == id))
  return r.entry

def focusWageGrowth : Calc Quantity := do
  let p ← comparison #[wageBillId, cpiId]
  wageBillStep inFocus
  return { value := (← returnOf p focusWageBillId).value, unit := "%" }

/-- The contribution rate the model pension needs at a return of the comparison. -/
def contributionAt (id : String) (l : LifeCycle := {}) : Calc Quantity := do
  let wageBill := id.endsWith "-wage-bill"
  let p ← comparison (if wageBill then #[wageBillId, cpiId] else #[])
  let r ← returnOf p id
  if wageBill then wageBillStep inFocus
  else citeIn r.source
  lifeCycleStep l (tr s!"at the return of {countryName r.country}: {r.scheme}, \
    {formatNumber r.value 2}% a year above inflation"
    s!"bei der Rendite „{countryNameDe r.country}: {schemeIn .de r.scheme}“ ({fmtDe r.value 2} % im \
    Jahr über der Inflation)")
  return { value := l.contributionRate r.value, decimals := 0, unit := "%" }

def contributionAtWages : Calc Quantity := contributionAt focusWageBillId
def contributionAtCpp : Calc Quantity := contributionAt "ca-cpp"
def contributionAtFocusFunded : Calc Quantity := contributionAt s!"{focus.toLower}-providers"
def contributionAtWagesLonger : Calc Quantity :=
  contributionAt focusWageBillId LifeCycle.longerRetirement
def contributionAtCppLonger : Calc Quantity := contributionAt "ca-cpp" LifeCycle.longerRetirement

def cppReturn : Calc Quantity := do
  let p ← comparison #[]
  let r ← returnOf p "ca-cpp"
  citeIn r.source
  Calc.step (tr "Took the 20-year average return above inflation of CPP Investments."
    "Die durchschnittliche reale Rendite von CPP Investments über 20 Jahre herangezogen.")
  return { value := r.value, unit := "%" }

def focusFundedReturn : Calc Quantity := do
  let p ← comparison #[]
  let r ← returnOf p s!"{focus.toLower}-providers"
  citeIn r.source
  Calc.step (tr s!"Took the 20-year average return above inflation of {focusName}'s pension funds \
    and insurers." s!"Die durchschnittliche reale Rendite der Pensionsfonds und Versicherer in \
    {focusNameDe} über 20 Jahre herangezogen.")
  return { value := r.value, unit := "%" }

/-- The returns of the private pension providers, chosen by the rule of the catalog. -/
def fundedReturns : Calc (Array RealReturn) := do
  let p ← comparison #[]
  let rs := (p.returns.filter (·.entry.financing == .funded)).map (·.entry)
  for r in rs do citeIn r.source
  Calc.step (tr "Took the 20-year average returns above inflation of the private pension providers \
    of every country of the catalog that the OECD reports." "Die durchschnittlichen Renditen der \
    privaten Vorsorgeträger über der Inflation in 20 Jahren herangezogen, für jedes Land des \
    Katalogs, für das die OECD sie ausweist.")
  return rs

def fundedCount : Calc Quantity := do
  return { value := (← fundedReturns).size.toFloat, decimals := 0 }

def medianFundedValue : Calc Float := do
  let rs ← fundedReturns
  Calc.uses Models.median (tr "Took the median of these returns." "Den Median dieser Renditen ermittelt.")
  Calc.need "median return" (median (rs.map (·.value)))

def medianFunded : Calc Quantity := do
  return { value := ← medianFundedValue, unit := "%" }

def contributionAtMedianFunded : Calc Quantity := do
  let r ← medianFundedValue
  let l : LifeCycle := {}
  lifeCycleStep l (tr s!"at the median return, {formatNumber r 2}% a year above inflation"
    s!"beim Median der Renditen ({fmtDe r 2} % im Jahr über der Inflation)")
  return { value := l.contributionRate r, decimals := 0, unit := "%" }

def modelReplacement : Calc Quantity := do
  Calc.step (tr "The pension of the model of a working life, in % of the last wage, assumed."
    "Die Rente des Modells eines Erwerbslebens, in % des letzten Lohns, angenommen.")
  return { value := ({} : LifeCycle).replacement, decimals := 0, unit := "%" }

def longerRetiredYears : Calc Quantity := do
  Calc.step (tr "The alternative working life of the model: five more years of retirement, assumed."
    "Das alternative Erwerbsleben des Modells: fünf Jahre mehr Ruhestand, angenommen.")
  return { value := LifeCycle.longerRetirement.retiredYears.toFloat, decimals := 0,
           unit := unitText (← Calc.locale) " years" }

/-- How much of state pension schemes general taxes pay. -/
def taxShares : Calc Figure := do
  let l ← Calc.locale
  Calc.step (tr "Took the share of each scheme's spending paid from general taxes, from the schemes' \
    accounts." "Den Anteil der Ausgaben jedes Systems, den allgemeine Steuern zahlen, aus den \
    Rechnungen der Systeme herangezogen.")
  for t in Catalog.taxFinancing do citeIn t.source
  Calc.note (tr "The schemes cover different things: the notes say what."
    "Die Systeme umfassen Unterschiedliches; was jeweils, steht in den Anmerkungen.")
  let rows := Catalog.taxFinancing.qsort (·.share > ·.share)
  return {
    title := (tr "Paid from taxes" "Aus Steuern gezahlt").get l, kind := .bars, decimals := 1,
    xUnit := (tr "% paid from general taxes" "% aus allgemeinen Steuern gezahlt").get l,
    rows := rows.map fun t =>
      { id := s!"{t.country}-{t.scheme}",
        label := s!"{countryNameIn l t.country}: {schemeIn l t.scheme}",
        values := #[t.share],
        note := some (if l == Locale.de then s!"{fmtDe t.share} % ({t.year})"
          else s!"{formatNumber t.share}% ({t.year})"),
        emphasis := t.country == focus } }

/-- The German short names of the schemes general taxes pay nothing of, with their articles. -/
def untaxedDe : Array (String × String) := #[
  ("Income pension", "die Einkommensrente"), ("Canada Pension Plan", "der Canada Pension Plan")]

/-- The schemes of the figure that general taxes pay nothing of. -/
def untaxedSchemes : Calc Quantity := do
  Calc.step (tr "Took the schemes general taxes pay nothing of."
    "Die Systeme ausgewählt, zu denen allgemeine Steuern nichts beitragen.")
  for t in Catalog.taxFinancing do citeIn t.source
  let rows := Catalog.taxFinancing.filter (·.share == 0)
  let short (scheme : String) := ((scheme.splitOn " (")[0]!)
  let shortDe (scheme : String) :=
    ((untaxedDe.find? (·.1 == short scheme)).map (·.2)).getD (short (schemeIn .de scheme))
  wordsQ (tr (names <| rows.map fun t => s!"the {short t.scheme} in {countryName t.country}")
    (namesDe <| rows.map fun t => s!"{shortDe t.scheme} in {countryNameDative t.country}"))

/-- The accounts of the statutory scheme of the focus country. -/
def accounts : Calc Figure := do
  let l ← Calc.locale
  let rows := Catalog.pensionAccounts.filter (·.country == focus)
  Calc.step (tr "Took contributions, state funds and spending from the scheme's accounts, and divided \
    state funds by spending." "Beiträge, Bundesmittel und Ausgaben aus den Rechnungen der \
    Rentenversicherung herangezogen und die Bundesmittel durch die Ausgaben geteilt.")
    (formulaIn l "state share = state funds ÷ spending × 100"
      "Bundesanteil = Bundesmittel ÷ Ausgaben × 100")
  for a in rows do citeIn a.source
  let cell (v : Float) (d : Nat := 1) : Cell := { text := formatNumberIn l v d, value := some v }
  return {
    title := (tr s!"The statutory pension scheme of {focusName}, billions"
      s!"Die gesetzliche Rentenversicherung in {focusNameDe}, in Mrd. Euro").get l, kind := .table,
    columns := if l == Locale.de then #["Jahr", "Beiträge", "Bundesmittel", "Ausgaben", "Bundesanteil, %"]
      else #["Year", "Contributions", "State funds", "Spending", "State share, %"],
    cells := rows.map fun a =>
      #[{ text := toString a.year }, cell a.contributions, cell a.stateFunds, cell a.expenditure,
        cell (if a.expenditure > 0 then a.stateFunds / a.expenditure * 100 else 0)] }

def stateShare : Calc Quantity := do
  let a ← Calc.need "pension accounts" (Catalog.pensionAccounts.filter (·.country == focus)).back?
  citeIn a.source
  Calc.step (tr s!"Divided the state funds of {a.year} by the spending of that year."
    s!"Die Bundesmittel {a.year} durch die Ausgaben desselben Jahres geteilt.")
    (formulaIn (← Calc.locale) "state funds ÷ spending × 100" "Bundesmittel ÷ Ausgaben × 100")
  return { value := a.stateFunds / a.expenditure * 100, unit := "%" }

/-- Every figure of every country, in one table. -/
def allCountries : Calc Figure := do
  let l ← Calc.locale
  let p ← comparison (costIds ++ #[relativeIncomeId, povertyId, replacementId,
    replacementVoluntaryId, assetsId, wageBillId, cpiId])
  costSteps false
  wageBillStep byCountry
  Calc.step (tr "Took the mandatory contribution rates of 2024 from the OECD's table: the OECD's \
    effective rate, the public and private rates together at the average wage, after ceilings \
    on the wages contributions are paid on."
    "Die Pflichtbeitragssätze 2024 aus der Tabelle der OECD herangezogen: den effektiven Satz der \
    OECD, die öffentlichen und privaten Sätze zusammen beim Durchschnittslohn, nach den \
    Beitragsbemessungsgrenzen.")
  for r in Catalog.contributionRates.toList.take 1 do citeIn r.source
  Calc.step (tr "Divided the cost per old person by the income of the old: the cost per point of \
    income." "Die Kosten je älteren Menschen durch das Einkommen der Älteren geteilt: die Kosten \
    je Punkt Einkommen.")
    (formulaIn l "cost per point = cost ÷ income of people 66+ × 100"
      "Kosten je Punkt = Kosten ÷ Einkommen der Menschen ab 66 × 100")
  Calc.note grossNote
  luxembourgNote p (·.publicCost)
  let rows := p.countries.qsort fun a b => a.publicCost.getD 1e9 < b.publicCost.getD 1e9
  let cell (v : Option Float) (d : Nat := 1) : Cell := { text := optIn l v d, value := v }
  let m := p.medians
  return {
    title := (tr "All countries" "Alle Länder").get l, kind := .table,
    columns := if l == Locale.de then #["Land", "Kosten für den Staat je Person ab 65", "Mit privaten",
        "Einkommen ab 66", "Armut ab 66", "Rente, % des letzten Lohns", "Mit freiwilligen",
        "Pflichtbeitrag, % des Durchschnittslohns (effektiver Satz der OECD)",
        "Vorsorgevermögen, % des BIP", "Wachstum der Lohnsumme", "Kosten je Punkt Einkommen"]
      else #["Country", "Cost to the state per person 65+", "With private", "Income 66+",
      "Poverty 66+", "Pension, % of last wage", "With voluntary",
      "Mandatory contribution, % of average wage (OECD effective rate)",
      "Savings, % GDP", "Growth of total wages", "Cost per point of income"],
    cells := rows.map (fun r =>
      #[{ text := countryNameIn l r.country }, cell r.publicCost, cell r.totalCost,
        cell (r.relativeIncome.map (·.value)), cell (r.poverty.map (·.value)), cell r.replacement,
        cell r.replacementVoluntary, cell (r.contribution.map (·.effective)),
        cell (r.assets.map (·.value)) 0, cell (r.wageBillReturn.map (·.value)),
        cell r.costPerIncomePoint]) ++
      #[#[{ text := (tr "Median" "Median").get l }, cell m.publicCost, cell m.totalCost,
        cell m.relativeIncome, cell m.poverty, cell m.replacement, { text := "–" },
        cell m.contribution, cell m.assets 0, cell m.wageBillReturn, cell m.costPerIncomePoint]] }

end Polity.Analyses.Pensions

open Polity Polity.Doc Polity.Analyses.Pensions

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.Pensions.docDe "Renten im Ländervergleich" :=
:::::::
%%%
slug := "pensions"
date := "2026-12-26"
summary := "Was die Länder für jeden älteren Menschen für Renten ausgeben, was die Älteren dafür erhalten und was ein Beitrag erbringt, wenn er aus den laufenden Löhnen gezahlt oder angespart und angelegt wird."
tags := #["Rente", "Staatsfinanzen", "Deutschland"]
%%%

Diese Analyse fragt aus deutscher Sicht, was der Staat für jeden älteren Menschen für Renten ausgibt, was die Älteren dafür erhalten und was ein Beitrag erbringt, wenn er aus den laufenden Löhnen gezahlt oder angespart und angelegt wird. Sie umfasst die {value countryCount}[] Länder mit Daten unter den {value catalogCount}[] im Katalog von polity. Die Ausgaben sind die des Jahres {value spendingYears}[], des letzten, das die OECD veröffentlicht; die Einkommen der Älteren die des Jahres {value incomeYears}[]; die Renditen sind Durchschnitte über {value wageBillPeriod}[].

Die öffentlichen Rentenausgaben in Deutschland, geteilt durch die Zahl der Menschen ab 65, betragen {value focusCost}[] des Nationaleinkommens je Person im erwerbsfähigen Alter (15 bis 64 Jahre). Der Median der Länder liegt bei {value medianCost}[]. Mit den privaten Renten beträgt der Wert für Deutschland {value focusTotalCost}[]; der Median der {value totalCostCount}[] Länder, für die die OECD private Ausgaben veröffentlicht, liegt bei {value medianTotalCost}[].

Die Rechnung je älteren Menschen bereinigt um die Altersstruktur der Bevölkerung: Der Altenquotient, die Zahl der Menschen ab 65 je 100 Menschen von 15 bis 64 Jahren, ist von Land zu Land sehr verschieden. Das Nationaleinkommen, das Bruttonationaleinkommen, ist das BIP ohne die Einkommen, die ins Ausland gehen, etwa die Gewinne von Unternehmen in ausländischem Besitz; der Bezug darauf bereinigt um Unterschiede in Wohlstand und Preisniveau. Wie das geschieht, erklärt das Modell der {model "cost-per-old-person"}[Rentenausgaben je älteren Menschen]. Die Kosten sind ein Verhältnis, kein Geldbetrag, den jeder ältere Mensch erhält: Die Ausgaben umfassen Hinterbliebenenrenten und Renten, die vor 65 gezahlt werden.

# Kaufen höhere Ausgaben den Älteren mehr Einkommen?
%%%
anchor := "does-spending-more-buy-the-old-more-income"
%%%

Weiter links kosten die Renten den Staat je älteren Menschen weniger. Weiter oben haben die Älteren mehr Einkommen im Vergleich zu allen Altersgruppen: Einkommen nach Steuern und Sozialleistungen, nach der Haushaltsgröße gewichtet. Die OECD misst den Durchschnitt für Menschen ab 66 und den Median für Menschen über 65. Gestrichelte Linien markieren die Mediane. Die durchgezogene Linie ist die {model "cost-frontier"}[Grenze]: Sie verbindet die Länder, die kein anderes Land bei Kosten und Einkommen zugleich übertrifft; entlang dieser Grenze kostet mehr Einkommen für die Älteren also mehr.

In Deutschland beträgt das Durchschnittseinkommen der Älteren {value focusIncome}[] des Durchschnitts aller Altersgruppen; der Median der Länder liegt bei {value medianIncome}[]. Deutschland liegt auf {value focusFrontiers}[] der Grenzen der Abbildungen unten. Von den Ländern auf der Grenze der ersten hat unter denen, deren Staat je älteren Menschen nicht mehr ausgibt als der deutsche, {value frontierPeerName}[] das höchste Einkommen der Älteren, bei Kosten von {value frontierPeerCost}[] und einem Einkommen der Älteren von {value frontierPeerIncome}[].

:::figure costAverage
Staatliche Rentenausgaben je Person ab 65 und das Durchschnittseinkommen der Menschen ab 66, nach Ländern. Die Ausgaben sind brutto, vor den Steuern, die Rentner zahlen; die Einkommen sind nach Steuern.
:::

Die Reichsten unter den Älteren ziehen deren Durchschnittseinkommen nach oben; der Median zeigt, wo die Mitte steht. In Deutschland beträgt das Medianeinkommen der Älteren {value focusMedianIncome}[] des Medians aller Altersgruppen.

:::figure costMedian
Staatliche Rentenausgaben je Person ab 65 und das Medianeinkommen der Menschen über 65, nach Ländern.
:::

Wo Betriebsrenten und private Ersparnisse groß sind, bilden die Ausgaben des Staates nur einen Teil des Bildes ab. Zählt man die privaten Rentenausgaben mit, rücken diese Länder am weitesten nach rechts: {value privateMovers}[]. Deutschland rückt um {value focusPrivateRise}[] nach rechts.

:::figure costTotalAverage
Staatliche und private Rentenausgaben je Person ab 65 und das Durchschnittseinkommen der Menschen ab 66, nach Ländern, für die Länder mit Daten zu den privaten Ausgaben.
:::

Keine dieser Abbildungen zeigt, was eine politische Maßnahme ändern würde. Die Kosten und das Einkommen der Älteren hängen auch davon ab, wann die Menschen in Rente gehen, wie viel die Älteren noch arbeiten, ob sie Wohneigentum haben und wie Renten besteuert werden: Die Ausgaben werden vor Steuern gezählt, die Einkommen nach Steuern.

# Woher stammt das Einkommen der Älteren?
%%%
anchor := "where-does-the-income-of-the-old-come-from"
%%%

Von den {value lowStateCount}[] Ländern, in denen staatliche Renten und Sozialleistungen einen kleineren Teil des Einkommens der Älteren ausmachen als im Median der Länder, haben die Älteren in {value lowStateBelow}[] ein im Verhältnis zu allen niedrigeres Durchschnittseinkommen als in Deutschland. Mit den privaten Renten geben {value lowStateCostlier}[] der {value lowStateWithTotal}[] unter ihnen, für die Daten vorliegen, je älteren Menschen mehr aus als Deutschland. Wo Betriebsrenten und Ersparnisse einen großen Teil des Einkommens der Älteren tragen, gibt der Staat weniger aus, aber die Älteren haben am Ende nicht immer mehr: Man vergleiche die Abbildungen oben.

:::figure incomeSources
Quellen des Einkommens vor Steuern der Menschen ab 66 Jahren, nach Ländern, jeweils alle aus einem Jahr (in der Anmerkung).
:::

Geld, das für das Alter zurückgelegt ist, in Pensionsfonds, Versicherungsverträgen und in manchen Ländern in Pensionsrückstellungen der Unternehmen. Was die OECD zählt, unterscheidet sich: Für Deutschland zählt sie nur Pensionskassen und Pensionsfonds.

:::figure savings
Vorsorgevermögen als Anteil am BIP, nach Ländern.
:::

# Was erbringt ein Beitrag?
%%%
anchor := "what-does-a-contribution-earn"
%%%

Eine Rente aus den laufenden Löhnen, bei der die Erwerbstätigen von heute die Rentner von heute bezahlen, erbringt so viel, wie die Lohnsumme wächst. Eine angesparte und angelegte Rente erbringt, was die Märkte zahlen. Das {model "life-cycle"}[Modell eines Erwerbslebens] rechnet jede der beiden Renditen in den Anteil jedes Lohns um, den eine gegebene Rente erfordert. Erwerbsleben, Ruhestand, Lohnwachstum und Rente des Modells sind angenommen, nicht gemessen; die Abbildung zeigt die Sätze auch für {value longerRetiredYears}[] Ruhestand. Angenommen ist eine Rente von {value modelReplacement}[] des letzten Lohns. Die gesetzliche Haltelinie in Deutschland, das Sicherungsniveau vor Steuern, ist ein anderes Maß: Sie vergleicht eine Standardrente mit dem Durchschnittslohn aller Beschäftigten, nicht mit dem eigenen letzten Lohn.

:::figure contributionCurve
Der Beitrag, den die Rente des Modells erfordert, nach der jährlichen Rendite über der Inflation, für zwei Längen des Ruhestands.
:::

Beim Wachstum der Lohnsumme in Deutschland, {value focusWageGrowth}[] im Jahr über der Inflation in den Jahren {value wageBillPeriod}[], erfordert die Rente des Modells {value contributionAtWages}[] jedes Lohns. Der Median der Renditen der Pensionsfonds und Versicherer der {value fundedCount}[] Länder in der Abbildung unten, {value medianFunded}[], erfordert {value contributionAtMedianFunded}[]. Die deutschen Pensionsfonds und Versicherer erzielten {value focusFundedReturn}[] und würden {value contributionAtFocusFunded}[] erfordern. Bei der Rendite des kanadischen öffentlichen Pensionsfonds CPP Investments, {value cppReturn}[], erfordert sie {value contributionAtCpp}[]. Dauert der Ruhestand {value longerRetiredYears}[], betragen die Sätze beim Wachstum der deutschen Lohnsumme und bei der Rendite von CPP Investments {value contributionAtWagesLonger}[] und {value contributionAtCppLonger}[].

Diese Sätze geben an, was jede Rendite kaufen würde, wenn sie sicher erzielt würde, nicht, was ein Wechsel von einem System zum anderen kosten würde. Der Vergleich lässt weg, was die Kapitaldeckung teurer macht, als sie aussieht. Marktrenditen bergen Risiken: Ein Durchschnitt über zwanzig Jahre verbirgt Verlustjahre, und ein Jahrgang, der nach einem Kurssturz in Rente geht, erhält weniger. Der Übergang von der Umlage zum Ansparen lässt eine Generation doppelt zahlen, für die Renten ihrer Eltern und für die eigenen. Und Fonds verlangen Gebühren, und die Umwandlung der Ersparnisse in eine lebenslange Rente kostet noch einmal. Die Umlage trägt eigene Risiken: Weniger Erwerbstätige oder ein langsameres Lohnwachstum senken ihre Rendite.

:::figure pastReturns
Kapitalgedeckte Systeme und staatliche Reservefonds so, wie die Fonds sie ausweisen; zwei umlagefinanzierte Systeme so, wie ihre Renditen gemessen werden; für Deutschland außerdem das Wachstum der Lohnsumme, hervorgehoben. Die Zeiträume unterscheiden sich: siehe die Anmerkungen.
:::

Die Rendite der Umlage hängt davon ab, wie viele arbeiten und was sie verdienen: Eine schrumpfende Erwerbsbevölkerung senkt sie, wenn die Löhne nicht schneller wachsen. In Deutschland wuchs die Lohnsumme um {value focusWageGrowth}[] im Jahr: der Durchschnittslohn je Vollzeitäquivalent um {value focusAverageWageGrowth}[] und die Beschäftigung in Vollzeitäquivalenten, der Rest, der auch Veränderungen der Arbeitgeberbeiträge enthält, um {value focusJobsGrowth}[]. Wo die Lohnsumme am schnellsten wuchs, in {value fastestNames}[] ({value fastestTotals}[] im Jahr), stiegen die Durchschnittslöhne um {value fastestWages}[] im Jahr über der Inflation, und die Beschäftigung in Vollzeitäquivalenten veränderte sich um {value fastestJobs}[]. Die Abbildung zeigt die {value wageBillCount}[] Länder mit Volkswirtschaftlichen Gesamtrechnungen von Eurostat.

:::figure wageBillReturns
Das Wachstum der Lohnsumme über der Inflation in zwanzig Jahren, nach Ländern, mit dem Wachstum des Durchschnittslohns und der Beschäftigung in Vollzeitäquivalenten in den Anmerkungen.
:::

# Wie viel zahlen die Steuern?
%%%
anchor := "how-much-do-taxes-pay"
%%%

Die meisten staatlichen Systeme werden zum Teil aus allgemeinen Steuern bezahlt; wo ein System nichts aus Steuern erhält ({value untaxedSchemes}[]), steht eine eigene steuerfinanzierte Rente daneben. Wie viel die allgemeinen Steuern zahlen, ist sehr verschieden, und die Systeme umfassen Unterschiedliches. Steuern ändern die Kosten je älteren Menschen oben nicht; sie ändern, wer sie trägt.

:::figure taxShares
Der Anteil der Ausgaben staatlicher Rentensysteme, den allgemeine Steuern zahlen.
:::

In Deutschland zahlte der Bundeshaushalt im jüngsten Berichtsjahr {value stateShare}[] der Ausgaben der gesetzlichen Rentenversicherung.

:::figure accounts
Beiträge, Bundesmittel und Ausgaben der gesetzlichen Rentenversicherung in Deutschland.
:::

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Der deutsche Staat gibt für jeden Menschen ab 65 {value focusCost}[] des Nationaleinkommens je Person im erwerbsfähigen Alter aus; im Median der Länder sind es {value medianCost}[]. Dafür haben die Älteren in Deutschland ein Durchschnittseinkommen von {value focusIncome}[] des Einkommens aller, gegenüber einem Median von {value medianIncome}[]. Deutschland liegt auf {value focusFrontiers}[] der Grenzen. Auf der Grenze von staatlichen Kosten und Durchschnittseinkommen gibt {value frontierPeerName}[] je älteren Menschen {value frontierPeerCost}[] aus, nicht mehr als Deutschland, und seine Älteren haben {value frontierPeerIncome}[] des Einkommens aller. Wo private Renten mehr leisten, gibt der Staat weniger aus, aber die Älteren sind in der Regel nicht besser gestellt: In {value lowStateBelow}[] der {value lowStateCount}[] Länder, in denen der Staat einen kleineren Teil ihres Einkommens stellt als im Median der Länder, haben die Älteren im Verhältnis zu allen ein niedrigeres Einkommen als in Deutschland, und mit den privaten Ausgaben geben {value lowStateCostlier}[] von {value lowStateWithTotal}[] je älteren Menschen mehr aus als Deutschland. Ein aus den laufenden Löhnen gezahlter Beitrag erbrachte in Deutschland {value focusWageGrowth}[] im Jahr, und zwar in den Jahren {value wageBillPeriod}[]; die deutschen Pensionsfonds und Versicherer erzielten {value focusFundedReturn}[] und der Median der privaten Pensionsfonds und Versicherer der {value fundedCount}[] Länder in der Abbildung {value medianFunded}[]. Im Modell eines Erwerbslebens erfordern diese Renditen {value contributionAtWages}[], {value contributionAtFocusFunded}[] und {value contributionAtMedianFunded}[] jedes Lohns, wenn sie sicher erzielt würden.

Was der Vergleich nicht zeigen kann, ist ebenso wichtig:

1. Die Ausgaben sind brutto, die Einkommen netto. Länder, die Renten hoch besteuern, sehen teurer aus als Länder, die sie niedrig besteuern.
2. Die Kosten je älteren Menschen berücksichtigen nicht, wann die Menschen in Rente gehen und wie viel die Älteren noch arbeiten, und das Einkommen der Älteren hängt von beidem ab.
3. Luxemburg zahlt Renten an frühere Grenzgänger, die im Ausland leben; das überzeichnet seine Kosten je dort lebenden älteren Menschen.
4. Die OECD ordnet die Einkommensquellen der Älteren je nach Land unterschiedlich zu; ein Anteil von 0 für Betriebsrenten heißt nicht, dass es keine gibt.
5. Die Renditen der Fonds sind vergangene Durchschnitte mit Marktrisiko, vor den Kosten der Umwandlung der Ersparnisse in eine lebenslange Rente; und ein Wechsel zum Ansparen lässt eine Generation doppelt zahlen.
6. Die Parameter des Erwerbslebens sind angenommen; mit einem längeren Ruhestand ist jeder Satz höher.
7. Das Wachstum der Lohnsumme ist das der vergangenen zwanzig Jahre, in denen sich die Beschäftigung in Vollzeitäquivalenten in Deutschland um {value focusJobsGrowth}[] im Jahr veränderte. Es muss sich nicht fortsetzen, wenn die Erwerbsbevölkerung schrumpft.
8. Ein Streudiagramm und seine Grenze zeigen, wie Kosten und Einkommen zusammenhängen, nicht, was eine politische Maßnahme ändern würde. Steuern, die einen Teil der staatlichen Renten bezahlen, und die Garantien, die sie finanzieren, ändern, wer zahlt, nicht die Kosten.

# Alle Länder
%%%
anchor := "all-countries"
%%%

Alle Zahlen der Analyse, Land für Land, damit man jedes Land nachschlagen kann.

:::figure allCountries
Die Zahlen jedes Landes, mit den niedrigsten Kosten je älteren Menschen zuerst. Die Kosten je Punkt Einkommen teilen die Kosten je älteren Menschen durch das Einkommen der Menschen ab 66 als Anteil an dem aller. Der Beitrag ist der effektive Satz der OECD: die öffentlichen und privaten Pflichtbeitragssätze zusammen beim Durchschnittslohn, nach den Beitragsbemessungsgrenzen.
:::
:::::::

def Polity.Analyses.Pensions.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Pensions across countries" =>
%%%
slug := "pensions"
date := "2026-12-20"
summary := "What countries spend on pensions for each old person, what the old get for it, and what a contribution earns when it is paid from current wages or saved and invested."
tags := #["pensions", "public finances", "Germany"]
%%%

This analysis asks, from Germany's point of view, what the state spends on pensions for each old person, what the old get for it, and what a contribution earns when it is paid from current wages or saved and invested. It covers the {value countryCount}[] countries with figures, of the {value catalogCount}[] in polity's catalog. Spending is of {value spendingYears}[], the latest year the OECD publishes; the incomes of the old are of {value incomeYears}[]; returns are averages over {value wageBillPeriod}[].

Public pension spending in Germany, divided by the number of people 65 and over, comes to {value focusCost}[] of the national income per person of working age (15 to 64). The median of the countries is {value medianCost}[]. Counting private pensions too, Germany's figure is {value focusTotalCost}[]; the median of the {value totalCostCount}[] countries for which the OECD publishes private spending is {value medianTotalCost}[].

Counting per old person takes out the age of the population: the old-age dependency ratio, the number of people 65 and over per 100 aged 15 to 64, differs widely between countries. National income, the gross national income, is GDP without the income that leaves the country, such as the profits of foreign-owned firms; measuring against it takes out differences in wealth and prices. How this is done is set out under {model "cost-per-old-person"}[the cost per old person]. The cost is a ratio, not money paid to each old person: spending includes survivors' pensions and pensions paid before 65.

# Does spending more buy the old more income?

Further left, pensions cost the state less for each old person. Higher up, the old have more income compared with all ages: income after tax and benefits, adjusted for household size. The OECD measures it for people 66 and over, and the median for people over 65. Dashed lines mark the medians. The solid line is the {model "cost-frontier"}[frontier]: it joins the countries that no other country beats on both cost and income, so along it more income for the old costs more.

In Germany the average income of the old is {value focusIncome}[] of the average for all ages; the median of the countries is {value medianIncome}[]. Germany lies on {value focusFrontiers}[] of the frontiers of the figures below. Of the countries on the frontier of the first, the one with the highest income among those whose state spends no more per old person than Germany's is {value frontierPeerName}[], at a cost of {value frontierPeerCost}[] and an income of the old of {value frontierPeerIncome}[].

:::figure costAverage
State pension spending per person 65+ and the average income of people 66+, by country. Spending is gross, before the taxes pensioners pay; incomes are after tax.
:::

The richest of the old pull up their average income; the median shows where the middle stands. In Germany the median income of the old is {value focusMedianIncome}[] of the median for all ages.

:::figure costMedian
State pension spending per person 65+ and the median income of people over 65, by country.
:::

Where workplace pensions and private savings are large, the state's spending tells only part of the story. Counting private pension spending too moves these countries furthest to the right: {value privateMovers}[]. Germany moves {value focusPrivateRise}[].

:::figure costTotalAverage
State and private pension spending per person 65+ and the average income of people 66+, by country, for the countries with figures of private spending.
:::

None of these figures shows what a policy would change. The cost and the income of the old also depend on when people retire, on how much the old still work, on the homes they own, and on how pensions are taxed: spending is counted before tax, incomes after.

# Where does the income of the old come from?

Of the {value lowStateCount}[] countries where state pensions and benefits are a smaller share of the income of the old than in the median country, {value lowStateBelow}[] give the old a lower average income, relative to everyone's, than Germany does. Counting private pensions, {value lowStateCostlier}[] of the {value lowStateWithTotal}[] of them with figures spend more per old person than Germany. Where workplace pensions and savings provide much of the income of the old, the state spends less, but the old do not always end up with more: compare the figures above.

:::figure incomeSources
Sources of the income before tax of people aged 66 and over, by country, all of one year (in the note).
:::

Money set aside for old age, in pension funds, insurance contracts and, in some countries, firms' book reserves. What the OECD counts differs: for Germany it counts pension funds alone.

:::figure savings
Pension savings as a share of GDP, by country.
:::

# What does a contribution earn?

A pension paid from current wages, where today's workers pay today's pensioners, earns as much as total wages grow. A pension saved and invested earns what markets pay. The {model "life-cycle"}[model of a working life] turns either return into the share of every wage that a given pension needs. Its working life, retirement, wage growth and pension are assumed, not measured; the figure shows the rates also for {value longerRetiredYears}[] of retirement. The pension of {value modelReplacement}[] of the last wage is assumed. Germany's legal floor for pensions, the Sicherungsniveau vor Steuern, is a different measure: it compares a standard pension with the average wage of all workers, not with one's own last wage.

:::figure contributionCurve
The contribution needed for the model pension, by yearly return above inflation, for two lengths of retirement.
:::

At the growth of total wages in Germany, {value focusWageGrowth}[] a year above inflation over {value wageBillPeriod}[], the model pension needs {value contributionAtWages}[] of every wage. The median return of the {value fundedCount}[] countries' pension funds and insurers in the figure below, {value medianFunded}[], needs {value contributionAtMedianFunded}[]. Germany's own pension funds and insurers earned {value focusFundedReturn}[] and would need {value contributionAtFocusFunded}[]. At the return of Canada's public pension fund, CPP Investments, {value cppReturn}[], it needs {value contributionAtCpp}[]. With {value longerRetiredYears}[] of retirement, the rates at Germany's growth of total wages and at CPP Investments' return are {value contributionAtWagesLonger}[] and {value contributionAtCppLonger}[].

These rates are what each return would buy if it were earned for certain, not what a switch from one system to the other would cost. The comparison leaves out what makes funding dearer than it looks. Market returns carry risk: a twenty-year average hides years of losses, and a cohort that retires after a crash gets less. Moving from paying from current wages to saving makes one generation pay twice, for its parents' pensions and for its own. And funds charge fees, and turning savings into a pension for life costs more again. Paying from current wages carries risks of its own: fewer workers, or slower wage growth, lower its return.

:::figure pastReturns
Saved and invested schemes and state reserve funds as the funds report them; two pay-as-you-go schemes as their returns are measured; for Germany also the growth of total wages, highlighted. Periods differ: see the notes.
:::

The return of paying from current wages depends on how many work and on what they earn: a shrinking workforce lowers it unless wages grow faster. In Germany total wages grew {value focusWageGrowth}[] a year: the average wage per full-time-equivalent employee by {value focusAverageWageGrowth}[] and full-time-equivalent employment, the rest, which also takes in changes in employers' contributions, by {value focusJobsGrowth}[]. Where total wages grew fastest, in {value fastestNames}[] ({value fastestTotals}[] a year), average wages rose {value fastestWages}[] a year above inflation and full-time-equivalent employment changed by {value fastestJobs}[]. The figure shows the {value wageBillCount}[] countries with national accounts from Eurostat.

:::figure wageBillReturns
The growth of total wages above inflation over twenty years, by country, with the growth of the average wage and of full-time-equivalent employment in the notes.
:::

# How much do taxes pay?

Most state schemes are paid partly from general taxes; where a scheme is not ({value untaxedSchemes}[]), a separate tax-financed pension sits beside it. How much general taxes pay differs widely, and the schemes cover different things. Taxes do not change the cost per old person above; they change who pays it.

:::figure taxShares
The share of state pension schemes' spending paid from general taxes.
:::

In Germany the federal budget paid {value stateShare}[] of the statutory scheme's spending in the latest year.

:::figure accounts
Contributions, state funds and spending of the German statutory pension scheme.
:::

# What this shows, and what it does not

The German state spends {value focusCost}[] of the national income per person of working age for each person 65 and over; the median country spends {value medianCost}[]. For it, the old in Germany have an average income of {value focusIncome}[] of everyone's, against a median of {value medianIncome}[]. Germany lies on {value focusFrontiers}[] of the frontiers. On the frontier of state cost and average income, {value frontierPeerName}[] spends {value frontierPeerCost}[] per old person, no more than Germany, and its old have {value frontierPeerIncome}[] of everyone's income. Where private pensions do more of the work the state spends less, but the old are not as a rule better off: in {value lowStateBelow}[] of the {value lowStateCount}[] countries where the state provides less of their income than in the median country, the old have a lower income relative to everyone's than in Germany, and counting private spending {value lowStateCostlier}[] of {value lowStateWithTotal}[] spend more per old person than Germany. A contribution paid from current wages earned {value focusWageGrowth}[] a year in Germany over {value wageBillPeriod}[]; Germany's own pension funds and insurers earned {value focusFundedReturn}[], and the median of the {value fundedCount}[] countries' private pension funds and insurers in the figure {value medianFunded}[]. In the model of a working life these returns need {value contributionAtWages}[], {value contributionAtFocusFunded}[] and {value contributionAtMedianFunded}[] of every wage, if they were earned for certain.

What the comparison cannot show is as important:

1. Spending is gross and income net. Countries that tax pensions heavily look costlier than countries that tax them lightly.
2. The cost per old person takes no account of when people retire or of how much the old still work, and the income of the old depends on both.
3. Luxembourg pays pensions to former cross-border workers living abroad, which overstates its cost per old person living there.
4. The OECD sorts the sources of income of the old differently by country; a share of 0 for workplace pensions does not mean there are none.
5. The returns of funds are past averages that carry market risk, before the cost of turning savings into a pension for life; and a switch to saving makes one generation pay twice.
6. The parameters of the working life are assumed; with a longer retirement every rate is higher.
7. The growth of total wages is of the past twenty years, in which full-time-equivalent employment in Germany changed by {value focusJobsGrowth}[] a year. It need not continue as the workforce shrinks.
8. A scatter and its frontier show how cost and income go together, not what a policy would change. Taxes that pay part of the state's pensions, and the guarantees they fund, change who pays, not the cost.

# All countries

Every figure of the analysis, country by country, so that a reader can look up any country.

:::figure allCountries
The figures of every country, lowest cost per old person first. Cost per point of income divides the cost per old person by the income of people 66+ as a share of everyone's. The contribution is the OECD's effective rate: the public and private mandatory rates together at the average wage, after ceilings.
:::
