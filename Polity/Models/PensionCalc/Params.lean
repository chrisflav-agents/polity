import Polity.Models.Lang.Calc

/-!
# The rules and numbers of the pension calculator

Every rule, rate and table the calculator uses, each with the law or publication it comes from and
the date it applies from. The law is taken as it stands on 26 December 2026: the values of 2026,
and the changes from 2027 that are already in the Federal Law Gazette (the full credit for
children born before 1992, "Mütterrente III"). Changes not yet in the Gazette are left out and
named in the analysis: the income tax tariff of 2027, still in parliament, and the higher
surcharge for the childless in the care insurance (0.9 points from 2027, Pflegeneuordnungsgesetz),
passed by the Bundestag on 11 December 2026 and let through by the Bundesrat on 18 December 2026,
but not promulgated by the Gazette of 23 December 2026.

The future contribution rate and pension level are not the law of 2026 held fixed but the
government's projection to 2040 (Rentenversicherungsbericht 2026), which applies the rules of
the law in force: the rate set by § 158 SGB VI, the hold line of 48 % to 2031 and then the
adjustment formula of § 68 with the sustainability factor. Beyond 2040 the values of 2040 are held.
-/

namespace Polity.PensionCalc

open Polity Polity.Lang

/-- A link to a section of a German law on gesetze-im-internet.de. -/
def law (label path : String) : Link :=
  { label, url := s!"https://www.gesetze-im-internet.de/{path}" }

/-- The year the rules are those of: amounts in euros are euros of this year. -/
def baseYear : Param :=
  { name := "baseYear", value := 2026, description := "Year of the rules and prices",
    source := law "Rules in force on 26 December 2026" "sgb_6/" }

/-! ## Contributions and earnings points -/

def contributionRate : Param :=
  { name := "contributionRate", value := 18.6, unit := "%",
    description := "Contribution rate of the statutory pension insurance, 2026 and 2027",
    source := law "Beitragssatzbekanntmachung 2026 und 2027 (§ 158 SGB VI)"
      "rvbeitrsbek_2027/BJNR1770A0026.html" }

def unemploymentRate : Param :=
  { name := "unemploymentRate", value := 2.6, unit := "%",
    description := "Contribution rate of the unemployment insurance, half paid by the employee",
    source := law "§ 341 Abs. 2 SGB III" "sgb_3/__341.html" }

def ceiling : Param :=
  { name := "ceiling", value := 101400, unit := " €",
    description := "Contribution ceiling (Beitragsbemessungsgrenze) a year, 2026",
    source := law "Sozialversicherungs-Rechengrößenverordnung 2026, § 4" "svbezgrv_2026/BJNR1160A0025.html" }

def averageEarnings : Param :=
  { name := "averageEarnings", value := 51944, unit := " €",
    description := "Provisional average earnings (Durchschnittsentgelt) of 2026: one earnings point a year",
    source := law "Sozialversicherungs-Rechengrößenverordnung 2026, § 3" "svbezgrv_2026/BJNR1160A0025.html" }

def pensionValue : Param :=
  { name := "pensionValue", value := 42.52, unit := " €",
    description := "Aktueller Rentenwert from 1 July 2026: the monthly pension of one earnings point",
    source := law "Rentenwertbestimmungsverordnung 2026, § 1" "rwbestv_2026/BJNR0B20A0026.html" }

/-! ## The Rentenwert's own record, for a reading of the statutory pension like that of a
professional scheme's Punktwert -/

def pensionValue2000 : Param :=
  { name := "pensionValue2000", value := 48.58 / 1.95583, unit := " €",
    description := "Aktueller Rentenwert from 1 July 2000, 48.58 DM, in euros",
    source := law "Rentenanpassungsverordnung 2000, § 1" "rav_2000/BJNR078800000.html" }

def pensionValue2025 : Param :=
  { name := "pensionValue2025", value := 40.79, unit := " €",
    description := "Aktueller Rentenwert from 1 July 2025",
    source := law "Rentenwertbestimmungsverordnung 2025, § 1" "rwbestv_2025/BJNR0940A0025.html" }

def priceGrowthHistory : Param :=
  { name := "priceGrowthHistory", value := 1.918, unit := "%",
    description := "Growth of consumer prices a year, 2000 to 2025 (the analysis checks it against \
      the stored index)",
    source := ⟨"World Bank, World Development Indicators, FP.CPI.TOTL, Germany (data/series/DE/cpi.json)",
      "https://data.worldbank.org/indicator/FP.CPI.TOTL?locations=DE"⟩ }

def childPointsBefore1992 : Param :=
  { name := "childPointsBefore1992", value := 3, unit := " EP",
    description := "Earnings points for raising a child born before 1992: 30 months (§ 249) plus the \
      supplement of 0.5 points from 2027, 36 months for pensions from 2028",
    source := ⟨"Gesetz zur Stabilisierung des Rentenniveaus und zur vollständigen \
      Gleichstellung der Kindererziehungszeiten, BGBl. 2025 I Nr. 362 (§ 249, § 307d SGB VI)",
      "https://www.recht.bund.de/bgbl/1/2025/362/VO.html"⟩ }

def childPointsSince1992 : Param :=
  { name := "childPointsSince1992", value := 3, unit := " EP",
    description := "Earnings points for raising a child born in 1992 or later: 36 months",
    source := law "§ 56 Abs. 5 SGB VI" "sgb_6/__56.html" }

/-- The contribution rates and ceilings by year, as committed. -/
def ratesCsv : String := include_str "../../../data/sources/DE/pension-contribution-rates.csv"

def ratesSource : Link :=
  ⟨"Bundesamt für Soziale Sicherung, Beitragssätze ab 1957; Anlagen 1 und 2 SGB VI \
    (data/sources/DE/pension-contribution-rates.csv)",
    "https://www.bundesamtsozialesicherung.de/fileadmin/redaktion/Rentenversicherung/Beitraege/Beitragssaetze_ab_1957.pdf"⟩

/-- The rows of the committed rates: year, rate, ceiling and average earnings. -/
def rateRows : Array (Nat × Float × Float × Float) :=
  ((ratesCsv.splitOn "\n").drop 1).toArray.filterMap fun l =>
    match l.splitOn "," with
    | [y, r, b, a] => do return (← y.trimAscii.toString.toNat?, ← parseDecimal r, ← parseDecimal b,
        ← parseDecimal a)
    | _ => none

/-- The contribution rate by year, 1957–2026, in %: the average of the year where it changed
within it. Years after 2026 take the rate of 2026, also set for 2027. -/
def rateByYear : Table :=
  { name := "rateByYear", description := "Contribution rate of the pension insurance by year, in %",
    source := ratesSource, start := 1957, rows := rateRows.size, keys := #["year"],
    values := rateRows.map (·.2.1) }

/-- The government's projection of the contribution rate and the pension level, 2026–2040, middle
variant of wages and employment. -/
def projectionSource : Link :=
  ⟨"Rentenversicherungsbericht 2026, BT-Drs. 21/9300, Übersichten B 2.1 und B 2.3 \
    (mittlere Lohn- und Beschäftigungsvariante)", "https://dserver.bundestag.de/btd/21/093/2109300.pdf"⟩

/-- The contribution rate the government projects by year, 2026–2040, in %; later years take the
rate of 2040. -/
def projectedRate : Table :=
  { name := "projectedRate",
    description := "Contribution rate of the pension insurance projected by the government, in % \
      (held at the value of 2040 after it)",
    source := projectionSource, start := 2026, rows := 15, keys := #["year"],
    values := #[18.6, 18.6, 19.8, 19.8, 19.9, 20.1, 20.4, 20.5, 20.7, 20.8, 20.9, 20.9, 20.9, 21.0,
      21.0] }

/-- The pension level before tax (Sicherungsniveau vor Steuern, § 154 Abs. 3a SGB VI) the
government projects by year, 2026–2040, in %: 48 % to 2031 under the hold line, then falling with
the sustainability factor; later years take the level of 2040. -/
def pensionLevel : Table :=
  { name := "pensionLevel",
    description := "Pension level before tax (Sicherungsniveau vor Steuern) projected by the \
      government, in % (held at the value of 2040 after it)",
    source := projectionSource, start := 2026, rows := 15, keys := #["year"],
    values := #[48.0, 48.0, 48.0, 48.0, 48.0, 48.0, 47.8, 47.5, 47.2, 46.9, 46.8, 46.6, 46.5, 46.5,
      46.4] }

def holdLineEnd : Param :=
  { name := "holdLineEnd", value := 2031,
    description := "Last year of the hold line, under which the pension level does not fall below 48 %",
    source := ⟨"Gesetz zur Stabilisierung des Rentenniveaus und zur vollständigen \
      Gleichstellung der Kindererziehungszeiten, BGBl. 2025 I Nr. 362 (§ 255e SGB VI)",
      "https://www.recht.bund.de/bgbl/1/2025/362/VO.html"⟩ }

/-- The contribution ceiling over average earnings by year, 1957–2026: the most earnings points a
year of contributions can give. Years after 2026 take the ratio of 2026. -/
def ceilingRatio : Table :=
  { name := "ceilingRatio",
    description := "Contribution ceiling (West) over average earnings by year: the most earnings points a year",
    source := ratesSource, start := 1957, rows := rateRows.size, keys := #["year"],
    values := rateRows.map fun (_, _, b, a) => b / a }

/-! ## When a pension can start, and the access factor -/

def earlyDeduction : Param :=
  { name := "earlyDeduction", value := 0.003,
    description := "Reduction of the access factor per month drawn before the normal age",
    source := law "§ 77 Abs. 2 Nr. 2 a SGB VI" "sgb_6/__77.html" }

def lateIncrease : Param :=
  { name := "lateIncrease", value := 0.005,
    description := "Increase of the access factor per month drawn after the normal age",
    source := law "§ 77 Abs. 2 Nr. 2 b SGB VI" "sgb_6/__77.html" }

def longWaiting : Param :=
  { name := "longWaiting", value := 35, unit := " years",
    description := "Waiting period (Wartezeit) for the pension for long service (langjährig \
      Versicherte), which can start before the Regelaltersgrenze",
    source := law "§ 36 Satz 1 Nr. 2, § 51 Abs. 3 SGB VI" "sgb_6/__36.html" }

def veryLongWaiting : Param :=
  { name := "veryLongWaiting", value := 45, unit := " years",
    description := "Waiting period for the pension for very long service (besonders langjährig \
      Versicherte), without deductions from an earlier age",
    source := law "§ 38 Nr. 2, § 51 Abs. 3a SGB VI" "sgb_6/__38.html" }

def earliestAge : Param :=
  { name := "earliestAge", value := 756, unit := " months",
    description := "Earliest start, with deductions, after 35 years (Altersrente für langjährig \
      Versicherte): age 63, for every cohort born from 1949",
    source := law "§ 36, § 236 Abs. 1 SGB VI" "sgb_6/__236.html" }

/-- The ages in months of a table by birth year, from the age at `first` and the months added. -/
private def agesFrom (base : Nat) (added : List Nat) : Array Float :=
  (added.map fun m => (base + m).toFloat).toArray

/-- The Regelaltersgrenze in months by birth year, 1946 to 1964: 65 years before 1947, rising to
67 years for those born from 1964. -/
def normalAge : Table :=
  { name := "normalAge", description := "Regelaltersgrenze by birth year, in months of age",
    source := law "§ 35, § 235 Abs. 2 SGB VI" "sgb_6/__235.html", start := 1946, rows := 19,
    keys := #["birth year"],
    values := agesFrom 780 [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 14, 16, 18, 20, 22, 24] }

/-- The age in months from which those with 45 years draw a pension without deductions, by birth
year, 1952 to 1964: 63 years before 1953, rising to 65 years from 1964. -/
def longServiceAge : Table :=
  { name := "longServiceAge",
    description := "Age without deductions after 45 years (besonders langjährig Versicherte) \
      by birth year, in months of age",
    source := law "§ 38, § 236b Abs. 2 SGB VI" "sgb_6/__236b.html", start := 1952, rows := 13,
    keys := #["birth year"],
    values := agesFrom 756 [0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24] }

/-! ## Survivors -/

def widowShare : Param :=
  { name := "widowShare", value := 0.55,
    description := "Große Witwen- or Witwerrente: share of the deceased's pension",
    source := law "§ 67 Nr. 6 SGB VI" "sgb_6/__67.html" }

def smallWidowShare : Param :=
  { name := "smallWidowShare", value := 0.25,
    description := "Kleine Witwen- or Witwerrente: share of the deceased's pension",
    source := law "§ 67 Nr. 5 SGB VI" "sgb_6/__67.html" }

def smallWidowMonths : Param :=
  { name := "smallWidowMonths", value := 24, unit := " months",
    description := "Months after the death for which the kleine Witwen- or Witwerrente is paid \
      (without limit under the old law)",
    source := law "§ 46 Abs. 1 Satz 2, § 242a Abs. 1 SGB VI" "sgb_6/__46.html" }

def oldWidowShare : Param :=
  { name := "oldWidowShare", value := 0.6,
    description := "Große Witwen- or Witwerrente under the old law: share of the deceased's pension",
    source := law "§ 255 Abs. 1 SGB VI" "sgb_6/__255.html" }

def oldLawMarriage : Param :=
  { name := "oldLawMarriage", value := 2002,
    description := "The old law of survivors' pensions applies to marriages before this year, \
      if one spouse was born before the year below",
    source := law "§ 255 Abs. 1, § 242a Abs. 1 SGB VI" "sgb_6/__242a.html" }

def oldLawBirth : Param :=
  { name := "oldLawBirth", value := 1962,
    description := "Birth year before which one spouse must be born for the old law (born before \
      2 January 1962; those born on 1 January 1962 are counted with 1962)",
    source := law "§ 255 Abs. 1, § 242a Abs. 1 SGB VI" "sgb_6/__242a.html" }

def widowAge : Param :=
  { name := "widowAge", value := 47, unit := " years",
    description := "Age from which a survivor without a child under 18 gets the große Witwenrente \
      (46 and a half for deaths in 2026, rising to 47 for deaths from 2029; 47 is used for all years)",
    source := law "§ 46 Abs. 2, § 242a Abs. 5 SGB VI" "sgb_6/__242a.html" }

def deathQuarter : Param :=
  { name := "deathQuarter", value := 3, unit := " months",
    description := "Months after the death in which the survivor gets the full pension (Sterbevierteljahr)",
    source := law "§ 67 Nr. 5 und 6 SGB VI" "sgb_6/__67.html" }

def survivorAllowance : Param :=
  { name := "survivorAllowance", value := 26.4,
    description := "Income of a survivor that is not offset, in multiples of the Rentenwert a month",
    source := law "§ 97 Abs. 2 SGB VI" "sgb_6/__97.html" }

def survivorOffset : Param :=
  { name := "survivorOffset", value := 0.4,
    description := "Share of a survivor's income above the allowance that reduces the survivor's pension",
    source := law "§ 97 Abs. 2 SGB VI" "sgb_6/__97.html" }

def pensionNetShare : Param :=
  { name := "pensionNetShare", value := 0.86,
    description := "A pension from the statutory insurance counted as income of a survivor: \
      the gross pension less 14 % (pensions from 2011)",
    source := law "§ 18b Abs. 5 Nr. 8 SGB IV" "sgb_4/__18b.html" }

/-! ## Income tax -/

/-- The share of a pension that is taxable, in percent, by the year it starts: 50 % up to 2005,
then 2 points a year to 80 % in 2020, 1 point to 82 % in 2022, then half a point a year to 100 %
in 2058. -/
def taxableShare : Table :=
  { name := "taxableShare", description := "Besteuerungsanteil by the year the pension starts, in %",
    source := law "§ 22 Nr. 1 Satz 3 Buchst. a Doppelbuchst. aa EStG" "estg/__22.html",
    start := 2005, rows := 54, keys := #["year the pension starts"],
    values := ((List.range 54).map fun k =>
      let y := 2005 + k
      if y ≤ 2020 then 50 + 2 * (y - 2005).toFloat
      else if y ≤ 2022 then 80 + (y - 2020).toFloat
      else 82.5 + 0.5 * (y - 2023).toFloat).toArray }

/-- The share of the employee's contribution that was deductible, in percent, by year. From 2005
the deductible amount is p % of both halves less the tax-free employer's half (§ 10 Abs. 3 Satz 4–6
EStG), with p = 60 in 2005 rising by 2 points a year to 94 in 2022 and 100 from 2023; with equal
halves this is (2 p − 100) % of the employee's half: 20 % in 2005, 88 % in 2022. Before 2005 the
contributions fell under the Vorsorgehöchstbeträge of the old law, which an employee's health, care
and unemployment contributions mostly used up: the model counts no relief then, an approximation.
The more favourable comparison with the old law (§ 10 Abs. 4a EStG) is not applied. -/
def deductibleShare : Table :=
  { name := "deductibleShare",
    description := "Share of the employee's pension contribution deductible from taxable income, \
      in %: none before 2005 (an approximation), (2 p − 100) % from 2005, all from 2023",
    source := law "§ 10 Abs. 3 Satz 4 bis 6 EStG" "estg/__10.html",
    start := 2004, rows := 20, keys := #["year"],
    values := ((List.range 20).map fun k =>
      let y := 2004 + k
      if y < 2005 then 0
      else if y ≥ 2023 then 100
      else 2 * (60 + 2 * (y - 2005).toFloat) - 100).toArray }

def taxFree : Param :=
  { name := "taxFree", value := 12348, unit := " €",
    description := "Basic allowance (Grundfreibetrag), 2026",
    source := law "§ 32a Abs. 1 EStG" "estg/__32a.html" }

def zone2End : Param :=
  { name := "zone2End", value := 17799, unit := " €", description := "End of the first progressive zone, 2026",
    source := law "§ 32a Abs. 1 EStG" "estg/__32a.html" }

def zone3End : Param :=
  { name := "zone3End", value := 69878, unit := " €", description := "End of the second progressive zone, 2026",
    source := law "§ 32a Abs. 1 EStG" "estg/__32a.html" }

def zone4End : Param :=
  { name := "zone4End", value := 277825, unit := " €", description := "End of the 42 % zone, 2026",
    source := law "§ 32a Abs. 1 EStG" "estg/__32a.html" }

/-- The coefficients of the tariff of 2026, as § 32a writes them. -/
def tariffParam (name : String) (value : Float) : Param :=
  { name, value, description := s!"Coefficient of the income tax tariff 2026",
    source := law "§ 32a Abs. 1 EStG" "estg/__32a.html" }

def a2 : Param := tariffParam "a2" 914.51
def b2 : Param := tariffParam "b2" 1400
def a3 : Param := tariffParam "a3" 173.10
def b3 : Param := tariffParam "b3" 2397
def c3 : Param := tariffParam "c3" 1034.87
def c4 : Param := tariffParam "c4" 11135.63
def c5 : Param := tariffParam "c5" 19470.38

def pensionAllowance : Param :=
  { name := "pensionAllowance", value := 102, unit := " €",
    description := "Lump sum for expenses on pension income (Werbungskosten-Pauschbetrag)",
    source := law "§ 9a Satz 1 Nr. 3 EStG" "estg/__9a.html" }

def workAllowance : Param :=
  { name := "workAllowance", value := 1230, unit := " €",
    description := "Lump sum for expenses on wages (Arbeitnehmer-Pauschbetrag), 2026",
    source := law "§ 9a Satz 1 Nr. 1 a EStG" "estg/__9a.html" }

def specialAllowance : Param :=
  { name := "specialAllowance", value := 36, unit := " €",
    description := "Lump sum for special expenses (Sonderausgaben-Pauschbetrag) per person",
    source := law "§ 10c EStG" "estg/__10c.html" }

def soliRate : Param :=
  { name := "soliRate", value := 5.5, unit := "%", description := "Solidarity surcharge on the income tax",
    source := law "§ 4 SolZG 1995" "solzg_1995/__4.html" }

def soliFree : Param :=
  { name := "soliFree", value := 20350, unit := " €",
    description := "Income tax below which no solidarity surcharge is due (single; doubled when assessed jointly), 2026",
    source := law "§ 3 Abs. 3 SolZG 1995" "solzg_1995/__3.html" }

def soliPhaseIn : Param :=
  { name := "soliPhaseIn", value := 11.9, unit := "%",
    description := "Solidarity surcharge at most this share of the tax above the exemption",
    source := law "§ 4 Satz 2 SolZG 1995" "solzg_1995/__4.html" }

/-! ## Health and long-term care -/

def healthRate : Param :=
  { name := "healthRate", value := 14.6, unit := "%",
    description := "General contribution rate of the statutory health insurance; a pensioner pays half",
    source := law "§ 241, § 249a SGB V" "sgb_5/__249a.html" }

def careRate : Param :=
  { name := "careRate", value := 3.6, unit := "%",
    description := "Contribution rate of the long-term care insurance from 2025, paid by pensioners in full",
    source := law "Pflegeversicherungsbeitragssatzanpassungsverordnung 2025; § 59 Abs. 1 SGB XI"
      "pbav_2025/BJNR1BE0A0024.html" }

def childlessSurcharge : Param :=
  { name := "childlessSurcharge", value := 0.6, unit := "%",
    description := "Surcharge on the care contribution for the childless (2026; 0.9 from 2027 under \
      the Pflegeneuordnungsgesetz, not yet promulgated)",
    source := law "§ 55 Abs. 3 SGB XI" "sgb_11/__55.html" }

def healthCeiling : Param :=
  { name := "healthCeiling", value := 69750, unit := " €",
    description := "Contribution ceiling of health and care insurance a year, 2026",
    source := law "Sozialversicherungs-Rechengrößenverordnung 2026, § 2" "svbezgrv_2026/BJNR1160A0025.html" }

/-- The surcharge the Pflegeneuordnungsgesetz sets from 2027, not yet promulgated: named in the
analysis, not used by the model. -/
def childlessSurchargeNew : Param :=
  { name := "childlessSurchargeNew", value := 0.9, unit := "%",
    description := "Surcharge on the care contribution for the childless from 2027 under the \
      Pflegeneuordnungsgesetz, passed by the Bundestag and the Bundesrat, not yet promulgated",
    source := ⟨"Gesetz zur Neuordnung der Pflegeversicherung, Art. 1 Nr. 47 Buchst. c (§ 55 Abs. 3 \
      SGB XI), Gesetzesbeschluss des Bundestages of 11 December 2026, BR-Drs. 727/26, p. 37",
      "https://dserver.bundestag.de/brd/2026/0727-26.pdf"⟩ }

def averageTopUp : Param :=
  { name := "averageTopUp", value := 2.9, unit := "%",
    description := "Average additional contribution rate (durchschnittlicher Zusatzbeitragssatz) 2026, \
      used for the subsidy to a private insurance",
    source := ⟨"Bekanntmachung des BMG, BAnz AT 10.11.2025 B7 (§ 242a SGB V)",
      "https://www.bundesanzeiger.de/pub/publication/oUJYVk8GYRXybnb9Y4h/content/oUJYVk8GYRXybnb9Y4h/BAnz%20AT%2010.11.2025%20B7.pdf"⟩ }

/-! ## Life tables -/

/-- The cohort life tables as committed. -/
def lifeTableCsv : String := include_str "../../../data/sources/DE/cohort-life-tables-destatis.csv"

def lifeTableSource : Link :=
  { label := "Destatis, Kohortensterbetafeln für Deutschland 1926–2026, Variante 2 (mittel), \
      16 September 2026 (data/sources/DE/cohort-life-tables-destatis.csv)",
    url := "https://www.destatis.de/DE/Themen/Gesellschaft-Umwelt/Bevoelkerung/Sterbefaelle-Lebenserwartung/Publikationen/Downloads-Sterbefaelle/statistischer-bericht-kohortensterbetafeln-5126101269005.html" }

/-- The first and last cohort and the ages of the committed tables. -/
def firstCohort : Nat := 1940
def lastCohort : Nat := 2005
def lastAge : Nat := 100

/-- The death probabilities of one sex, by cohort (rows) and age (columns). -/
def lifeTableValues (sex : String) : Array Float := Id.run do
  let cohorts := lastCohort - firstCohort + 1
  let ages := lastAge + 1
  let mut out : Array Float := Array.replicate (cohorts * ages) (0 / 0)
  for l in (lifeTableCsv.splitOn "\n").drop 1 do
    match l.splitOn "," with
    | [s, c, a, q] =>
      if s == sex then
        if let (some c, some a, some q) := (c.toNat?, a.toNat?, parseDecimal q) then
          if firstCohort ≤ c && c ≤ lastCohort && a ≤ lastAge then
            out := out.set! ((c - firstCohort) * ages + a) q
    | _ => pure ()
  return out

def lifeTable (name sex what : String) : Table :=
  { name, description := s!"Probability of dying within a year, {what}, by birth cohort and age \
      (cohorts {firstCohort}–{lastCohort}, ages 0–{lastAge}; 100 is the open age group)",
    source := lifeTableSource, start := firstCohort, rows := lastCohort - firstCohort + 1,
    colStart := 0, cols := lastAge + 1, values := lifeTableValues sex,
    keys := #["birth cohort", "age"] }

def deathMale : Table := lifeTable "deathMale" "m" "men"
def deathFemale : Table := lifeTable "deathFemale" "f" "women"

end Polity.PensionCalc
