import Polity.Models.PensionCalc.Params

/-!
# The rules and numbers of the Baden-Württembergische Versorgungsanstalt

The professional pension scheme of physicians, dentists and veterinarians in Baden-Württemberg
(Baden-Württembergische Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte, Tübingen), as its
Satzung stands in the version in force from 1 January 2021, the latest: the Punktwert reports of
2023, 2024 and 2025 were computed under it, and the Satzung committee did not meet from 2021 to
2025. Whether it was amended during 2026 could not be checked in the Staatsanzeiger; the scheme's
website names no change. The Satzung does not date its paragraphs; every citation below is to
that version. The figures are the scheme's own (Punktwert from 1 July 2026, Versorgungsbrief of
June 2026) and the federal ones it refers to (the contribution ceiling of the statutory pension).
-/

namespace Polity.PensionCalc

open Polity Polity.Lang

/-- The Satzung of the Versorgungsanstalt, in the version in force from 1 January 2021, at a
paragraph. -/
def satzung (paragraph : String) : Link :=
  ⟨s!"Satzung der Baden-Württembergischen Versorgungsanstalt für Ärzte, Zahnärzte und \
    Tierärzte, {paragraph} (Fassung vom 1. Januar 2021)",
    "https://www.bwva.de/fileadmin/user_upload/download_files/BWVA-Satzung-Gesetz2023.pdf"⟩

/-! ## Contributions (Versorgungsabgabe) -/

def levyRate : Param :=
  { name := "levyRate", value := 12, unit := "%",
    description := "Versorgungsabgabe: share of the income from professional work",
    source := satzung "§ 23 Abs. 1" }

def averageLevyFactor : Param :=
  { name := "averageLevyFactor", value := 0.172,
    description := "Durchschnittsabgabe a year, as a multiple of the contribution ceiling of the \
      statutory pension (rounded up to euros divisible by twelve)",
    source := satzung "§ 23 Abs. 5" }

def minLevy : Param :=
  { name := "minLevy", value := 0.2,
    description := "Mindestabgabe, as a multiple of the Durchschnittsabgabe; for employees exempt \
      from the statutory pension (§ 6 Abs. 1 Nr. 1 SGB VI) at least the contribution the \
      statutory pension would charge",
    source := satzung "§ 23 Abs. 2 a" }

def reducedLevy : Param :=
  { name := "reducedLevy", value := 0.1,
    description := "Reduced levy of a member who does not practise, on application, as a multiple \
      of the Durchschnittsabgabe (without the application the Mindestabgabe)",
    source := satzung "§ 23 Abs. 3, § 22 Abs. 1, 3" }

def maxLevy : Param :=
  { name := "maxLevy", value := 1.7,
    description := "Höchstabgabe, as a multiple of the Durchschnittsabgabe",
    source := satzung "§ 23 Abs. 2 b" }

/-- The nominal contribution ceiling and average earnings by year, from the committed table of the
statutory pension: the Durchschnittsabgabe of a year is 0.172 times its ceiling. -/
def bbgByYear : Table :=
  { name := "bbgByYear",
    description := "Contribution ceiling (Beitragsbemessungsgrenze, West) of the statutory pension \
      by year, in euros of the year",
    source := ratesSource, start := 1957, rows := rateRows.size, keys := #["year"],
    values := rateRows.map (·.2.2.1) }

def averageByYear : Table :=
  { name := "averageByYear",
    description := "Average earnings (Durchschnittsentgelt) of the statutory pension by year, in \
      euros of the year",
    source := ratesSource, start := 1957, rows := rateRows.size, keys := #["year"],
    values := rateRows.map (·.2.2.2) }

/-- The share of the contributions to a basic pension (both halves) deductible from taxable
income, in %, by year: 60 % in 2005 rising by 2 points a year, 100 % from 2023 (§ 10 Abs. 3
Satz 4 to 6 EStG); the tax-free employer's part is then subtracted. None before 2005, the model's
approximation of the old caps. -/
def provisionShare : Table :=
  { name := "provisionShare",
    description := "Share of the contributions to a basic pension, both halves, deductible as \
      special expenses, in %, before the tax-free employer's part is subtracted (none before 2005, \
      an approximation)",
    source := law "§ 10 Abs. 1 Nr. 2 Buchst. a, Abs. 3 Satz 4 bis 6 EStG" "estg/__10.html",
    start := 2004, rows := 20, keys := #["year"],
    values := ((List.range 20).map fun k =>
      let y := 2004 + k
      if y < 2005 then 0 else if y ≥ 2023 then 100 else 60 + 2 * (y - 2005).toFloat).toArray }

/-! ## From contributions to the pension -/

def pointValue : Param :=
  { name := "pointValue", value := 96.69, unit := " €",
    description := "Punktwert from 1 July 2026: the monthly pension of one Jahresleistungszahl of \
      100 %, the Durchschnittsabgabe paid for a year, for pensions in payment and entitlements alike",
    source := ⟨"Versorgungsanstalt, Punktwertsteigerung zum 01.07.2026 (§ 28 Abs. 1, 4 der Satzung)",
      "https://www.bwva.de/ueber-uns/aktuelles/news/punktwertsteigerung-zum-01072026"⟩ }

/-- The Punktwert by year, from 1 July, 2000–2026, in euros (2000 and 2001 converted from DM at
1.95583). The changes of 2003 and 2007 are not published as such; the values before and after
are. -/
def pointHistory : Table :=
  { name := "pointHistory",
    description := "Punktwert of the Versorgungsanstalt from 1 July of each year, in euros",
    source := ⟨"Versorgungsanstalt, VA-Aktuell 2/2000 to 2/2008, Versorgungsbriefe 2010 to June 2026 \
      and the news of each 1 July (§ 28 Abs. 4 der Satzung)",
      "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/11_VB-75_Juni2026.pdf"⟩,
    start := 2000, rows := 27, keys := #["year"],
    values := #[142.88 / 1.95583, 145.94 / 1.95583, 75.20, 75.86, 77.07, 77.27, 78.24, 79.25,
      80.08, 80.36, 81.30, 82.21, 82.21, 82.81, 83.25, 83.60, 83.96, 84.49, 85.05, 85.58, 86.63,
      87.16, 88.25, 88.25, 91.12, 92.75, 96.69] }

def technicalRate : Param :=
  { name := "technicalRate", value := 3.63, unit := "%",
    description := "Rechnungszins with which the Punktwert of 2022 to 2026 was computed",
    source := ⟨"Versorgungsanstalt, Versorgungsbrief Juni 2026, pp. 24 and 29",
      "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/11_VB-75_Juni2026.pdf"⟩ }

/-! ## When the pension can start -/

/-- The Altersgrenze in months by birth year, 1949 to 1961: 65 years up to 1949, two months more
for each later year, 67 years from 1961. -/
def baevNormalAge : Table :=
  { name := "baevNormalAge", description := "Altersgrenze of the Versorgungsanstalt by birth year, in months of age",
    source := satzung "§ 25 Abs. 4", start := 1949, rows := 13, keys := #["birth year"],
    values := (List.range 13).toArray.map fun k => 780 + 2 * k.toFloat }

/-- The vorgezogene Altersgrenze, five years before the Altersgrenze: 62 from 1961. -/
def baevEarlyAge : Table :=
  { name := "baevEarlyAge",
    description := "Vorgezogene Altersgrenze of the Versorgungsanstalt by birth year, in months of age",
    source := satzung "§ 25 Abs. 5, § 40 Abs. 1", start := 1949, rows := 13, keys := #["birth year"],
    values := (List.range 13).toArray.map fun k => 720 + 2 * k.toFloat }

/-- The cut of the sum of the Jahresleistungszahlen per month before the Altersgrenze, in %, for
those who give up practising for good, by birth year: 0.3 % up to 1949, 0.34 % from 1961. -/
def quitDeduction : Table :=
  { name := "quitDeduction",
    description := "Cut per month drawn before the Altersgrenze after giving up practising for \
      good, by birth year, in %",
    source := satzung "§ 29 Abs. 5", start := 1949, rows := 13, keys := #["birth year"],
    values := #[0.3, 0.3033, 0.3066, 0.31, 0.3133, 0.3166, 0.32, 0.3233, 0.3266, 0.33, 0.3333,
      0.3366, 0.34] }

def practiceDeduction : Param :=
  { name := "practiceDeduction", value := 0.45, unit := "%",
    description := "Cut per month drawn before the Altersgrenze while still practising",
    source := satzung "§ 29 Abs. 5" }

def baevLateIncrease : Param :=
  { name := "baevLateIncrease", value := 0.45, unit := "%",
    description := "Increase per full month drawn after the Altersgrenze, without an upper age",
    source := satzung "§ 29 Abs. 7, § 25 Abs. 6" }

/-! ## Survivors -/

def baevWidowShare : Param :=
  { name := "baevWidowShare", value := 0.6,
    description := "Witwen- or Witwerrente: share of the deceased's pension, without an income test",
    source := satzung "§ 28 Abs. 2, § 27 Abs. 1 a" }

def deathGrant : Param :=
  { name := "deathGrant", value := 2, unit := " months",
    description := "Sterbegeld to the surviving spouse, in monthly pensions",
    source := satzung "§ 26 Abs. 1, § 28 Abs. 2" }

end Polity.PensionCalc
