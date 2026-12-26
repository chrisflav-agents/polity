import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# The statutory pension by the age it starts

The analysis of the pension calculator: the calculator itself, as a figure the website runs with
the TypeScript generated from the model, and a worked example computed in Lean from the same
model. Every number is the model evaluated on stated inputs (`Polity.Lang.Fn.calc`), so that its
trace lists the steps, rules and tables it used.

Each computation writes its words in English and German (`Calc.locale`); the numbers are the same
in both. The German text values are written for the German sentences they stand in: the ages of
`ageText` in the dative (`mit 66 Jahren und 4 Monaten`), as the German text uses them after
`mit`, `ab`, `bei` and `von`.
-/

namespace Polity.Analyses.PensionCalculator

open Polity Polity.Lang Polity.PensionCalc

/-- The ages the worked example starts the pension at, in months: 63, 65, 67 and 70. -/
def exampleStarts : Array Float := #[756, 780, 804, 840]

/-- The ages of the figures: every quarter from 63 to 70, in months. -/
def curveStarts : Array Float := (List.range 29).toArray.map fun k => 756 + 3 * k.toFloat

/-- The example with the start and some inputs changed. -/
def exampleInputs (start : Float) (changes : List (String × Float) := []) : Inputs :=
  inputsWith grv (("startAge", start) :: changes)

/-- A woman of the example. -/
def woman : List (String × Float) := [("female", 1)]

/-- The example, married to a woman three years younger with a pension of her own. -/
def couple : List (String × Float) :=
  [("married", 1), ("spouseBirthYear", 1967), ("spouseFemale", 1), ("spousePension", 900)]

/-- An age in months as words: `63`, `63 and 3 months`. In German in the dative, as the text uses
it after a preposition (`mit 63 Jahren und 3 Monaten`), or in the nominative for a table's cell or
a figure's axis (`63 Jahre und 3 Monate`). -/
def ageText (l : Locale) (months : Float) (dative : Bool := true) : String :=
  let y := (months / 12).floor
  let m := months - 12 * y
  match l with
  | .en => if m == 0 then formatNumber y 0 else s!"{formatNumber y 0} and {formatNumber m 0} months"
  | .de =>
    let ys := formatNumberIn .de y 0
    let ms := formatNumberIn .de m 0
    if m == 0 then ys
    else if dative then s!"{ys} Jahren und {ms} {if m == 1 then "Monat" else "Monaten"}"
    else s!"{ys} Jahre und {ms} {if m == 1 then "Monat" else "Monate"}"

/-- A unit of a quantity in the language. `%` and `€` are the same: the website sets them apart
as each language does. -/
def unitText (l : Locale) (unit : String) : String :=
  match l with
  | .en => unit
  | .de => match unit with
    | " years" => " Jahre"
    | " points" => " Prozentpunkte"
    | " billion €" => " Mrd. €"
    | u => u

def modelStep (what : LText) : Calc Unit :=
  Calc.uses Models.pensionCalculator
    (tr s!"Evaluated the pension calculator's model: {what.en}."
      s!"Modell des Rentenrechners ausgewertet: {what.de}.")

/-- The value of a function of the model on the example with a start and changes. -/
def evalAt (f : Fn) (start : Float) (changes : List (String × Float) := []) : Calc Float := do
  modelStep (tr s!"{f.name}, starting at {ageText .en start}"
    s!"{f.name}, Rentenbeginn mit {ageText .de start}")
  f.calcNum (exampleInputs start changes) (tr := grv.translations)

/-- A quantity of the model on the example. -/
def quantity (f : Fn) (start : Float) (changes : List (String × Float) := [])
    (decimals : Nat := 0) (unit : String := " €") : Calc Quantity := do
  return { value := ← evalAt f start changes, decimals, unit := unitText (← Calc.locale) unit }

/-- A quantity in euros, rounded to hundreds. -/
def hundreds (f : Fn) (start : Float) (changes : List (String × Float) := []) : Calc Quantity := do
  let v ← evalAt f start changes
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

/-- Cite a parameter of the model, with its German description where it has one. -/
def citeParam (p : Param) : Calc Unit :=
  Calc.citeText { en := s!"{p.description}: {p.source.label}",
                  de := ((PensionCalc.german.param? p.name <|> PensionCalc.germanBaev.param? p.name <|>
                    PensionCalc.germanCited.param? p.name).map fun d =>
                    s!"{d}: {PensionCalc.germanCited.term p.source.label}").getD "" } p.source.url

/-- Cite a table of the model, with its German description where it has one. -/
def citeTable (t : Table) : Calc Unit :=
  Calc.citeText { en := s!"{t.description}: {t.source.label}",
                  de := ((PensionCalc.german.table? t.name <|> PensionCalc.germanBaev.table? t.name <|>
                    PensionCalc.germanCited.table? t.name).map fun d =>
                    s!"{d}: {PensionCalc.germanCited.term t.source.label}").getD "" } t.source.url

/-- A parameter of the model, cited. -/
def param (p : Param) (decimals : Nat) (unit : String) (scale : Float := 1) : Calc Quantity := do
  citeParam p
  return { value := p.value * scale, decimals, unit := unitText (← Calc.locale) unit }

/-- A year as written: `1964`. -/
def yearText (y : Float) : String := toString y.toUInt64

/-- A result that is a text. -/
def textQ (text : String) : Quantity := { value := 0, text }

/-! ## The example -/

/-- The example in words, from its inputs. -/
def exampleText : Calc Quantity := do
  let l ← Calc.locale
  let d (i : Input) := formatNumberIn l i.default 0
  Calc.step (tr "Described the example from the defaults of the calculator's inputs."
    "Das Beispiel aus den Voreinstellungen der Eingaben des Rechners beschrieben.")
  return textQ <| match l with
    | .en => s!"born in {yearText birthYear.default}, single, who paid contributions from {d careerStart} for \
      {d contributionYears} years on the average earnings of all insured, and so has \
      {d contributionYears} earnings points"
    | .de => s!"geboren {yearText birthYear.default}, ledig, der ab einem Alter von {d careerStart} \
      Jahren {d contributionYears} Jahre lang Beiträge aus dem Durchschnittsentgelt aller \
      Versicherten gezahlt und damit {d contributionYears} Entgeltpunkte erworben hat"

def regularAge : Calc Quantity := do
  citeTable normalAge
  Calc.step (tr s!"Looked up the Regelaltersgrenze of the birth year {formatNumber birthYear.default 0}."
    s!"Die Regelaltersgrenze des Geburtsjahrgangs {yearText birthYear.default} nachgeschlagen.")
  return textQ (ageText (← Calc.locale) (normalAge.at #[birthYear.default]))

def longServiceAgeQ : Calc Quantity := do
  citeTable longServiceAge
  Calc.step (tr s!"Looked up the age without deductions after 45 years for the birth year \
    {formatNumber birthYear.default 0}."
    s!"Das Alter, ab dem die Rente nach 45 Jahren ohne Abschläge beginnt, für den \
    Geburtsjahrgang {yearText birthYear.default} nachgeschlagen.")
  return textQ (ageText (← Calc.locale) (longServiceAge.at #[birthYear.default]))

def earliestAgeQ : Calc Quantity := do
  citeParam earliestAge
  return textQ (ageText (← Calc.locale) earliestAge.value)

def latestAgeQ : Calc Quantity := do
  Calc.step (tr "The calculator lets the pension start up to this age."
    "Der Rechner lässt die Rente bis zu diesem Alter beginnen.")
  return textQ (ageText (← Calc.locale) startAge.max)

def pensionValueQ : Calc Quantity := param pensionValue 2 " €"
def earlyDeductionQ : Calc Quantity := param earlyDeduction 1 "%" 100
def lateIncreaseQ : Calc Quantity := param lateIncrease 1 "%" 100
def contributionRateQ : Calc Quantity := param contributionRate 1 "%"
def employeeRateQ : Calc Quantity := param contributionRate 1 "%" 0.5
def widowShareQ : Calc Quantity := param widowShare 0 "%" 100
def offsetQ : Calc Quantity := param survivorOffset 0 "%" 100
def childPointsQ : Calc Quantity := param childPointsSince1992 0 ""
def careRateQ : Calc Quantity := param careRate 1 "%"
def childlessQ : Calc Quantity := param childlessSurcharge 1 "%"

/-- A formula in the language: German writes the decimal comma. -/
def formulaIn (l : Locale) (en de : String) : Option String :=
  some (match l with | .en => en | .de => de)

/-- The pensioner's share of the health contribution at the average additional contribution. -/
def healthShareQ : Calc Quantity := do
  citeParam healthRate
  citeParam averageTopUp
  Calc.step (tr "Half the general rate plus half the average additional contribution."
    "Die Hälfte des allgemeinen Beitragssatzes und die Hälfte des durchschnittlichen Zusatzbeitrags.")
    (formulaIn (← Calc.locale) "(14.6 % + 2.9 %) ÷ 2" "(14,6 % + 2,9 %) ÷ 2")
  return { value := (healthRate.value + averageTopUp.value) / 2, decimals := 2, unit := "%" }

/-- The taxable share for a pension starting in the year the example reaches the
Regelaltersgrenze. -/
def taxableShareQ : Calc Quantity := do
  let year := birthYear.default + normalAge.at #[birthYear.default] / 12
  citeTable taxableShare
  Calc.step (tr s!"Looked up the taxable share of a pension starting in {formatNumber year 0}."
    s!"Den Besteuerungsanteil einer Rente mit Rentenbeginn im Jahr {yearText year} nachgeschlagen.")
  return { value := taxableShare.at #[year], decimals := 1, unit := "%" }

def startYearQ : Calc Quantity := do
  Calc.step (tr "The birth year plus the Regelaltersgrenze."
    "Das Geburtsjahr zuzüglich der Regelaltersgrenze.")
  return textQ (yearText (birthYear.default + normalAge.at #[birthYear.default] / 12))

/-! ## Numbers of the example -/

def gross63 : Calc Quantity := quantity Grv.grossMonthly 756
def gross65 : Calc Quantity := quantity Grv.grossMonthly 780
def gross67 : Calc Quantity := quantity Grv.grossMonthly 804
def gross70 : Calc Quantity := quantity Grv.grossMonthly 840
def net63 : Calc Quantity := quantity Grv.netMonthly 756
def net67 : Calc Quantity := quantity Grv.netMonthly 804
def factor63 : Calc Quantity := quantity Grv.accessFactor 756 [] 3 ""
def factor70 : Calc Quantity := quantity Grv.accessFactor 840 [] 2 ""
def years67 : Calc Quantity := quantity Grv.expectedYears 804 [] 1 " years"
def years70 : Calc Quantity := quantity Grv.expectedYears 840 [] 1 " years"
def lifetime65 : Calc Quantity := hundreds Grv.expectedLifetime 780
def lifetime67 : Calc Quantity := hundreds Grv.expectedLifetime 804
def lifetime70 : Calc Quantity := hundreds Grv.expectedLifetime 840
def lifetimeNet67 : Calc Quantity := hundreds Grv.expectedLifetimeNet 804
def wealth67 : Calc Quantity := hundreds Grv.pensionWealth 804
def returnEmployee67 : Calc Quantity := quantity Grv.returnEmployee 804 [] 1 "%"
def returnEmployeeNet67 : Calc Quantity := quantity Grv.returnEmployeeNet 804 [] 1 "%"
def returnFull67 : Calc Quantity := quantity Grv.returnFull 804 [] 1 "%"
def returnFullNet67 : Calc Quantity := quantity Grv.returnFullNet 804 [] 1 "%"
def breakEven67 : Calc Quantity := quantity Grv.breakEvenEmployee 804 [] 0 ""
def breakEvenFull67 : Calc Quantity := quantity Grv.breakEvenFull 804 [] 0 ""
def returnWoman67 : Calc Quantity := quantity Grv.returnEmployee 804 woman 1 "%"
def returnFullWoman67 : Calc Quantity := quantity Grv.returnFull 804 woman 1 "%"
def years67Woman : Calc Quantity := quantity Grv.expectedYears 804 woman 1 " years"
def lifetimeCouple67 : Calc Quantity := hundreds Grv.expectedLifetime 804 couple
def returnCouple67 : Calc Quantity := quantity Grv.returnEmployee 804 couple 1 "%"
def returnFullSlow : Calc Quantity := quantity Grv.returnFull 804 [("indexation", 0)] 1 "%"
def returnFullFast : Calc Quantity := quantity Grv.returnFull 804 [("indexation", 1.5)] 1 "%"
def indexationQ : Calc Quantity := do
  Calc.step (tr "The calculator's default assumption." "Die Voreinstellung des Rechners.")
  return { value := indexation.default, decimals := 1, unit := "%" }
def discountQ : Calc Quantity := do
  Calc.step (tr "The calculator's default assumption." "Die Voreinstellung des Rechners.")
  return { value := discount.default, decimals := 0, unit := "%" }

/-- The start, among every quarter from 63 to 70, at which a function of the example is highest. -/
def bestStart (f : Fn) (changes : List (String × Float) := []) : Calc Float := do
  modelStep (tr s!"{f.name} for every quarter of a year from 63 to 70, and took the highest"
    s!"{f.name} für jedes Quartal von 63 bis 70, davon den höchsten Wert genommen")
  let vals := curveStarts.map fun m => (m, (f.eval (exampleInputs m changes)).1.toFloat)
  let best := vals.foldl (init := (0, -1e300)) fun acc (m, v) => if v > acc.2 then (m, v) else acc
  return best.1

def bestLifetimeStart : Calc Quantity := do
  return textQ (ageText (← Calc.locale) (← bestStart Grv.expectedLifetime))

def bestReturnStartWoman : Calc Quantity := do
  return textQ (ageText (← Calc.locale) (← bestStart Grv.returnEmployee woman))

/-! ## Figures -/

/-- The cells of a row of the example's table. -/
def exampleRow (l : Locale) (start : Float) : Array Cell :=
  let i := exampleInputs start
  let v (f : Fn) := (f.eval i).1.toFloat
  let cell (x : Float) (d : Nat) : Cell := { text := formatNumberIn l x d, value := some x }
  #[{ text := ageText l start false }, cell (v Grv.grossMonthly) 0, cell (v Grv.netMonthly) 0,
    cell (v Grv.expectedYears) 1, cell (v Grv.expectedLifetime) 0, cell (v Grv.pensionWealth) 0,
    cell (v Grv.returnEmployee) 2, cell (v Grv.returnEmployeeNet) 2, cell (v Grv.returnFull) 2,
    cell (v Grv.returnFullNet) 2]

def exampleColumns : Locale → Array String
  | .en => #["Start", "Gross a month, €", "Net a month, €", "Expected years", "Expected pensions, €",
    "Value today, €", "Return, employee's half, %", "after tax, %", "Return, whole contribution, %",
    "after tax, %"]
  | .de => #["Rentenbeginn", "Brutto im Monat, €", "Netto im Monat, €", "Erwartete Jahre",
    "Erwartete Renten, €", "Barwert, €", "Rendite, Arbeitnehmeranteil, %", "nach Steuern, %",
    "Rendite, Gesamtbeitrag, %", "nach Steuern, %"]

/-- The calculator, run by the website; its table is the worked example, computed in Lean. -/
def calculator : Calc Figure := do
  let l ← Calc.locale
  modelStep (tr "every number of the example at the starts of the table"
    "jede Zahl des Beispiels für die Rentenbeginne der Tabelle")
  let _ ← Grv.grossMonthly.calc (exampleInputs 804) (tr := grv.translations)
  let rows := exampleStarts.map (exampleRow l)
  return { title := (tr "The pension calculator" "Der Rentenrechner").get l, kind := .custom,
           component := "pensionCalculator",
           payload := Lean.Json.mkObj [("scheme", Lean.Json.str grv.id),
             ("schemes", Lean.Json.arr (schemes.map (Lean.Json.str ·.id)))],
           columns := exampleColumns l, cells := rows }

/-- The example's numbers at four starts, as a table. -/
def exampleTable : Calc Figure := do
  let l ← Calc.locale
  modelStep (tr "every number of the example at 63, 65, 67 and 70"
    "jede Zahl des Beispiels bei Rentenbeginn mit 63, 65, 67 und 70")
  let _ ← Grv.returnFullNet.calc (exampleInputs 804) (tr := grv.translations)
  return { title := (tr "The example at four starts" "Das Beispiel bei vier Rentenbeginnen").get l,
           kind := .table, columns := exampleColumns l, cells := exampleStarts.map (exampleRow l) }

/-- A line of a function of the example by start age. -/
def curve (l : Locale) (f : Fn) (id : String) (name : LText) (color : String)
    (changes : List (String × Float) := []) (scale : Float := 1) : Line :=
  { id, name := name.get l, color := some color,
    points := curveStarts.filterMap fun m =>
      let v := (f.eval (exampleInputs m changes)).1.toFloat
      if v.isNaN then none else some { t := m / 12, v := v * scale, period := ageText l m false } }

/-- The axis of the start age. -/
def startAxis : LText := tr "age the pension starts" "Alter bei Rentenbeginn"

def returnsByStart : Calc Figure := do
  let l ← Calc.locale
  modelStep (tr "the internal rates of return of the example for every quarter from 63 to 70"
    "die internen Zinsfüße des Beispiels für jedes Quartal von 63 bis 70")
  let _ ← Grv.returnFullNet.calc (exampleInputs 804) (tr := grv.translations)
  return { title := (tr "The return by the age the pension starts"
             "Die Rendite nach dem Alter bei Rentenbeginn").get l, kind := .line, decimals := 2,
           xUnit := startAxis.get l, yUnit := (tr "% a year, real" "% im Jahr, real").get l,
           lines := #[curve l Grv.returnEmployee "e" (tr "Employee's half, gross" "Arbeitnehmeranteil, brutto") "--cat-1",
             curve l Grv.returnEmployeeNet "en" (tr "Employee's half, after tax" "Arbeitnehmeranteil, nach Steuern") "--cat-2",
             curve l Grv.returnFull "f" (tr "Whole contribution, gross" "Gesamtbeitrag, brutto") "--cat-3",
             curve l Grv.returnFullNet "fn" (tr "Whole contribution, after tax" "Gesamtbeitrag, nach Steuern") "--cat-4",
             curve l Grv.returnEmployee "w" (tr "Employee's half, gross, a woman" "Arbeitnehmeranteil, brutto, eine Frau")
               "--cat-5" woman] }

/-- The axis of sums in thousands of euros. -/
def thousandsAxis : LText := tr "thousand € of 2026" "Tausend €, in Preisen von 2026"

def sumsByStart : Calc Figure := do
  let l ← Calc.locale
  modelStep (tr "the expected pensions of the example for every quarter from 63 to 70"
    "die erwarteten Renten des Beispiels für jedes Quartal von 63 bis 70")
  let _ ← Grv.expectedLifetime.calc (exampleInputs 804) (tr := grv.translations)
  Calc.note (tr "Expected pensions are summed in euros of 2026 without discounting; the value today \
    discounts them at the real rate of the calculator's default."
    "Die erwarteten Renten sind in Euro von 2026 ohne Abzinsung summiert; der Barwert zinst sie mit \
    dem voreingestellten realen Zins des Rechners ab.")
  return { title := (tr "Expected pensions by the age the pension starts"
             "Erwartete Renten nach dem Alter bei Rentenbeginn").get l, kind := .line, decimals := 0,
           xUnit := startAxis.get l, yUnit := thousandsAxis.get l,
           lines := #[curve l Grv.expectedLifetime "g" (tr "Expected pensions, gross" "Erwartete Renten, brutto") "--cat-1" [] 0.001,
             curve l Grv.expectedLifetimeNet "n" (tr "Expected pensions, net" "Erwartete Renten, netto") "--cat-2" [] 0.001,
             curve l Grv.pensionWealth "w" (tr "Value today, gross" "Barwert, brutto") "--cat-3" [] 0.001] }

/-- Fail the build if a claim of the text no longer holds on the model. -/
def holds (claim : LText) (ok : Bool) : Calc Unit := do
  unless ok do throw s!"the text claims that {claim.en}, which no longer holds"
  Calc.step (tr s!"Checked that {claim.en}." s!"Geprüft, dass {claim.de}.")

def bestReturnStart : Calc Quantity := do
  let best ← bestStart Grv.returnEmployee
  holds (tr "the return on the employee's half is highest at the earliest age without deductions"
      "die Rendite auf den Arbeitnehmeranteil beim frühesten Alter ohne Abschläge am höchsten ist")
    (best == longServiceAge.at #[birthYear.default])
  holds (tr "the expected pensions are highest at the same start"
      "die erwarteten Renten beim selben Rentenbeginn am höchsten sind")
    (best == (← bestStart Grv.expectedLifetime))
  return textQ (ageText (← Calc.locale) best)

/-- Whether the return after tax is above or below the return before, and why: the text follows
the model. -/
def afterTaxComparison : Calc Quantity := do
  let l ← Calc.locale
  let gross ← evalAt Grv.returnEmployee 804
  let net ← evalAt Grv.returnEmployeeNet 804
  citeTable deductibleShare
  if net < gross then
    Calc.step (tr "Checked that the return on the employee's half is lower after tax than before."
      "Geprüft, dass die Rendite auf den Arbeitnehmeranteil nach Steuern niedriger ist als vor Steuern.")
    return textQ <| (tr "lower than before: the example's contributions saved little tax, none in the \
      model before 2005 and only part of it up to 2022, while the pension is taxed on most of \
      its amount; the taxable share below 100 % is the transition's compensation for the \
      contributions that were not deductible"
      "niedriger als vor Steuern: Die Beiträge des Beispiels haben wenig Steuern erspart, im Modell \
      vor 2005 keine und bis 2022 nur einen Teil, während die Rente zum größten Teil besteuert \
      wird; dass der Besteuerungsanteil unter 100 % liegt, ist der Ausgleich der Übergangsregelung \
      für die Beiträge, die nicht abziehbar waren").get l
  else
    Calc.step (tr "Checked that the return on the employee's half is not lower after tax than before."
      "Geprüft, dass die Rendite auf den Arbeitnehmeranteil nach Steuern nicht niedriger ist als vor Steuern.")
    return textQ <| (tr "higher than before: the contributions saved tax at the rate of a working life, \
      and the pension is taxed at the lower rate of a smaller income"
      "höher als vor Steuern: Die Beiträge haben Steuern zum Steuersatz des Erwerbslebens erspart, \
      und die Rente wird zum niedrigeren Steuersatz eines kleineren Einkommens besteuert").get l


def coupleText : Calc Quantity := do
  let l ← Calc.locale
  let v (n : String) := ((couple.lookup n).getD 0)
  Calc.step (tr "Described the couple of the example from its inputs."
    "Das Ehepaar des Beispiels aus seinen Eingaben beschrieben.")
  return textQ <| match l with
    | .en => s!"a woman born in {yearText (v "spouseBirthYear")} with her own pension of \
      {formatNumber (v "spousePension") 0} € a month"
    | .de => s!"einer {yearText (v "spouseBirthYear")} geborenen Frau mit einer eigenen Rente von \
      {formatNumberIn .de (v "spousePension") 0} € im Monat"

def fastGrowthQ : Calc Quantity := do
  Calc.step (tr "The growth of the alternative assumption." "Das Wachstum der alternativen Annahme.")
  return { value := 1.5, decimals := 1, unit := "%" }

def widowAgeQ : Calc Quantity := param widowAge 0 ""

def oldWidowShareQ : Calc Quantity := param oldWidowShare 0 "%" 100

/-- A year that a parameter gives, cited. -/
def yearParam (p : Param) : Calc Quantity := do
  citeParam p
  return textQ (yearText p.value)

def oldLawMarriageQ : Calc Quantity := yearParam oldLawMarriage
def oldLawBirthQ : Calc Quantity := yearParam oldLawBirth
def holdLineEndQ : Calc Quantity := yearParam holdLineEnd

def firstBirthYearQ : Calc Quantity := do
  Calc.step (tr "The earliest birth year the calculator takes: a start at 63 is then in 2026 or later."
    "Der früheste Geburtsjahrgang, den der Rechner zulässt: Ein Rentenbeginn mit 63 liegt dann im \
    Jahr 2026 oder später.")
  return textQ (yearText birthYear.min)

/-! ## The projection of the rate and the pension level -/

/-- A value of a table of the projection in a year, cited. -/
def tableAt (t : Table) (year : Float) (decimals : Nat) (unit : String) : Calc Quantity := do
  citeTable t
  Calc.step (tr s!"Looked up {t.name} in {yearText year}." s!"{t.name} im Jahr {yearText year} nachgeschlagen.")
  return { value := t.at #[year], decimals, unit }

def rate2026Q : Calc Quantity := tableAt projectedRate 2026 1 "%"
def rate2028Q : Calc Quantity := tableAt projectedRate 2028 1 "%"
def rate2040Q : Calc Quantity := tableAt projectedRate 2040 1 "%"
def level2040Q : Calc Quantity := tableAt pensionLevel 2040 1 "%"
def holdLevelQ : Calc Quantity := tableAt pensionLevel holdLineEnd.value 0 "%"
def deductible2005Q : Calc Quantity := tableAt deductibleShare 2005 0 "%"
def deductible2022Q : Calc Quantity := tableAt deductibleShare 2022 0 "%"

/-- How much the model's Rentenwert, wages × level ÷ 48, overstates the pension of 2040. The
Sicherungsniveau vor Steuern (§ 154 Abs. 3a SGB VI) is the standard pension net of the
pensioner's social contributions over average wages net of the employee's: as the employee's half
of the pension contribution rises to 2040, net wages fall behind gross wages, and a level held on
net wages gives a pension that falls behind gross wages by as much. The other contribution rates
are those of 2026, held. -/
def netLevelOverstatement : Calc Quantity := do
  for p in [healthRate, averageTopUp, careRate, unemploymentRate] do
    citeParam p
  citeTable projectedRate
  let others := (healthRate.value + averageTopUp.value + careRate.value + unemploymentRate.value) / 2
  let share (year : Float) := (others + projectedRate.at #[year] / 2) / 100
  Calc.step (tr "The employee's social contributions as a share of the wage, 2026 and 2040: half the \
    health contribution at the average additional contribution, half the care contribution, half \
    the unemployment contribution, and half the projected pension contribution; the ratio of net \
    wages of 2026 to those of 2040, less one."
    "Die Sozialversicherungsbeiträge der Beschäftigten als Anteil am Lohn, 2026 und 2040: die \
    Hälfte des Krankenversicherungsbeitrags beim durchschnittlichen Zusatzbeitrag, die Hälfte des \
    Pflegeversicherungsbeitrags, die Hälfte des Beitrags zur Arbeitslosenversicherung und die \
    Hälfte des projizierten Rentenversicherungsbeitrags; das Verhältnis der Nettolöhne von 2026 zu \
    denen von 2040, abzüglich eins.")
    (some "(1 − s₂₀₂₆) ÷ (1 − s₂₀₄₀) − 1")
  return { value := 100 * ((1 - share 2026) / (1 - share 2040) - 1), decimals := 1, unit := "%" }

/-- The law of 2026 held fixed: the rate of 2026 and a Rentenwert that follows wages. -/
def frozen : List (String × Float) := [("projection", 0)]

/-- A person born in 1990 who works from 22 for 45 years. -/
def young : List (String × Float) := [("birthYear", 1990), ("careerStart", 22), ("contributionYears", 45)]

def returnEmployee67Fine : Calc Quantity := quantity Grv.returnEmployee 804 [] 2 "%"
def returnEmployeeFrozen67 : Calc Quantity := quantity Grv.returnEmployee 804 frozen 2 "%"
def returnFull67Fine : Calc Quantity := quantity Grv.returnFull 804 [] 2 "%"
def returnFullFrozen67 : Calc Quantity := quantity Grv.returnFull 804 frozen 2 "%"
def returnYoung : Calc Quantity := quantity Grv.returnEmployee 804 young 2 "%"
def returnYoungFrozen : Calc Quantity := quantity Grv.returnEmployee 804 (young ++ frozen) 2 "%"
def returnFullYoung : Calc Quantity := quantity Grv.returnFull 804 young 2 "%"
def returnFullYoungFrozen : Calc Quantity := quantity Grv.returnFull 804 (young ++ frozen) 2 "%"

/-- How the return of the person born in 1990 compares with the example's, under the projection. -/
def youngComparison : Calc Quantity := do
  let old ← evalAt Grv.returnEmployee 804
  let new ← evalAt Grv.returnEmployee 804 young
  Calc.step (tr "Compared the two returns." "Die beiden Renditen verglichen.")
  let l ← Calc.locale
  return textQ (if new < old then (tr "lower than" "niedriger als").get l
    else (tr "higher than" "höher als").get l)

/-- The year the example's pension starts, checked to be the last year of the hold line. -/
def startYearHoldLineQ : Calc Quantity := do
  let year := birthYear.default + normalAge.at #[birthYear.default] / 12
  holds (tr "the example's pension starts in the last year of the hold line"
      "die Rente des Beispiels im letzten Jahr der Haltelinie beginnt")
    (year == holdLineEnd.value)
  return textQ (yearText year)

/-! ## Later starts, and a law not yet promulgated -/

def aktivrenteQ : Calc Quantity := do
  Calc.citeText (tr "Wages earned after the Regelaltersgrenze, tax-free up to 24 000 € a year (Aktivrente): \
    § 3 Nr. 21 EStG"
    "Arbeitslohn nach Erreichen der Regelaltersgrenze, steuerfrei bis 24.000 € im Jahr \
    (Aktivrente): § 3 Nr. 21 EStG") "https://www.gesetze-im-internet.de/estg/__3.html"
  return { value := 24000, decimals := 0, unit := " €" }

def childlessNewQ : Calc Quantity := param childlessSurchargeNew 1 "%"

/-- What the higher surcharge of the Pflegeneuordnungsgesetz would take from the example's
pension a month from 67: 0.3 points of the gross. -/
def childlessNewEffect : Calc Quantity := do
  let g ← evalAt Grv.grossMonthly 804
  citeParam childlessSurchargeNew
  Calc.step (tr "The gross pension from 67 times the rise of the surcharge."
      "Die Bruttorente ab 67 mal die Erhöhung des Zuschlags.")
    (formulaIn (← Calc.locale) "gross × (0.9 % − 0.6 %)" "Brutto × (0,9 % − 0,6 %)")
  return { value := (childlessSurchargeNew.value - childlessSurcharge.value) / 100 * g, decimals := 0,
           unit := " €" }


/-! ## A physician in the Versorgungsanstalt -/

/-- The physician of the second example: born 1975, employed from 30 for 35 years at twice the
average earnings, about the contribution ceiling, privately insured. -/
def doctor : List (String × Float) :=
  [("birthYear", 1975), ("earnings", 2), ("careerStart", 30), ("contributionYears", 35),
    ("insurance", 2)]

/-- The ages the physician's pension starts at, in months: 62, 65, 67 and 70. -/
def doctorStarts : Array Float := #[744, 780, 804, 840]

/-- The ages of the comparison's figures: every quarter from 62 to 70, in months. -/
def doctorCurveStarts : Array Float := (List.range 33).toArray.map fun k => 744 + 3 * k.toFloat

def baevStep (what : LText) : Calc Unit :=
  Calc.uses Models.versorgungsanstalt
    (tr s!"Evaluated the model of the Versorgungsanstalt: {what.en}."
      s!"Modell der Versorgungsanstalt ausgewertet: {what.de}.")

/-- The physician's inputs in a scheme, with the start and some inputs changed. -/
def doctorInputs (sc : Scheme) (start : Float) (changes : List (String × Float) := []) : Inputs :=
  inputsWith sc (doctor ++ [("startAge", start)] ++ changes)

/-- A function of a scheme on the physician, recorded with the scheme's model. -/
def evalDoctor (sc : Scheme) (f : Fn) (start : Float) (changes : List (String × Float) := []) :
    Calc Float := do
  if sc.id == baev.id then
    baevStep (tr s!"{f.name}, starting at {ageText .en start}"
      s!"{f.name}, Rentenbeginn mit {ageText .de start}")
  else
    modelStep (tr s!"{f.name} for the physician, starting at {ageText .en start}"
      s!"{f.name} für den Arzt, Rentenbeginn mit {ageText .de start}")
  f.calcNum (doctorInputs sc start changes) (tr := sc.translations)

def doctorQ (sc : Scheme) (f : Fn) (start : Float) (changes : List (String × Float) := [])
    (decimals : Nat := 0) (unit : String := " €") : Calc Quantity := do
  return { value := ← evalDoctor sc f start changes, decimals, unit := unitText (← Calc.locale) unit }

def doctorHundreds (sc : Scheme) (f : Fn) (start : Float) : Calc Quantity := do
  let v ← evalDoctor sc f start
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

def doctorText : Calc Quantity := do
  let l ← Calc.locale
  let v (n : String) := (doctor.lookup n).getD 0
  let first := v "birthYear" + v "careerStart"
  let years := (List.range (v "contributionYears").toUInt64.toNat).map fun k => first + k.toFloat
  let below := years.filter fun y => ceilingRatio.at #[y] > v "earnings"
  let above := years.filter fun y => ceilingRatio.at #[y] <= v "earnings"
  let some firstAbove := above.head? | throw "the physician's earnings are never above the ceiling"
  holds (tr "the physician's earnings are below the ceiling up to a year and above it after"
      "das Entgelt des Arztes bis zu einem Jahr unter der Beitragsbemessungsgrenze liegt und danach darüber")
    (below.all (· < firstAbove) && above.all (· >= firstAbove))
  citeTable ceilingRatio
  Calc.step (tr "Described the physician from the inputs of the example, and counted the years in \
    which twice the average earnings were below the contribution ceiling."
    "Den Arzt aus den Eingaben des Beispiels beschrieben und die Jahre gezählt, in denen das \
    doppelte Durchschnittsentgelt unter der Beitragsbemessungsgrenze lag.")
  return textQ <| match l with
    | .en => s!"born in {yearText (v "birthYear")}, employed from {formatNumber (v "careerStart") 0} \
      for {formatNumber (v "contributionYears") 0} years on twice the average earnings, about the \
      contribution ceiling (below it in {below.length} of the {years.length} years, and just above \
      it from {yearText firstAbove}), and privately insured"
    | .de => s!"geboren {yearText (v "birthYear")}, ab einem Alter von \
      {formatNumberIn .de (v "careerStart") 0} Jahren {formatNumberIn .de (v "contributionYears") 0} \
      Jahre lang angestellt mit dem doppelten Durchschnittsentgelt, etwa an der \
      Beitragsbemessungsgrenze (in {below.length} der {years.length} Jahre darunter und ab \
      {yearText firstAbove} knapp darüber), und privat krankenversichert"

def levyRateQ : Calc Quantity := param levyRate 0 "%"
def maxLevyQ : Calc Quantity := param maxLevy 0 "%" 100
def minLevyQ : Calc Quantity := param minLevy 0 "%" 100
def pointValueQ : Calc Quantity := param pointValue 2 " €"
def quitDeductionQ : Calc Quantity := do
  citeTable quitDeduction
  return { value := quitDeduction.at #[1961], decimals := 2, unit := "%" }
def practiceDeductionQ : Calc Quantity := param practiceDeduction 2 "%"
def baevLateQ : Calc Quantity := param baevLateIncrease 2 "%"
def baevWidowQ : Calc Quantity := param baevWidowShare 0 "%" 100
def deathGrantQ : Calc Quantity := param deathGrant 0 ""
def technicalRateQ : Calc Quantity := param technicalRate 2 "%"
def ceilingQ : Calc Quantity := param ceiling 0 " €"
def averageLevyFactorQ : Calc Quantity := param averageLevyFactor 3 ""

def baevAgeQ (t : Table) : Calc Quantity := do
  citeTable t
  Calc.step (tr "Looked up the birth year 1961 and later."
    "Den Wert für die Geburtsjahrgänge ab 1961 nachgeschlagen.")
  return textQ (ageText (← Calc.locale) (t.at #[1961]))

def baevNormalQ : Calc Quantity := baevAgeQ baevNormalAge
def baevEarlyQ : Calc Quantity := baevAgeQ baevEarlyAge

/-- The Durchschnittsabgabe of 2026, from the Satzung's formula. -/
def averageLevy2026 : Calc Quantity := do
  baevStep (tr "the Durchschnittsabgabe of 2026" "die Durchschnittsabgabe 2026")
  return { value := ← Baev.averageLevy.calcNum [] #[.num 2026] (tr := baev.translations),
           decimals := 0, unit := " €" }

/-- The Jahresleistungszahl of a year's statutory maximum contribution. -/
def jlzAtCeiling (year : Float) : Calc Quantity := do
  baevStep (tr s!"the Jahresleistungszahl of the statutory maximum contribution in {yearText year}"
    s!"die Jahresleistungszahl des gesetzlichen Höchstbeitrags im Jahr {yearText year}")
  -- Earnings of 2.5 times the average are above the ceiling in every year.
  let v ← Baev.yearPoints.calcNum (inputsWith baev [("earnings", earnings.max)]) #[.num year]
    (tr := baev.translations)
  return { value := 100 * v, decimals := 2, unit := "%" }

def jlz2026Q : Calc Quantity := jlzAtCeiling 2026
def jlz2019Q : Calc Quantity := jlzAtCeiling 2019
def jlz2040Q : Calc Quantity := jlzAtCeiling 2040

/-- The earnings, as a multiple of the ceiling, above which an employee's levy is 12 % of the
whole income: the statutory rate over 12 %. -/
def levyKinkQ : Calc Quantity := do
  citeParam contributionRate
  citeParam levyRate
  Calc.step (tr "The statutory rate of 2026 over the levy rate."
      "Der gesetzliche Beitragssatz 2026 geteilt durch den Abgabesatz.")
    (formulaIn (← Calc.locale) "18.6 % ÷ 12 %" "18,6 % ÷ 12 %")
  return { value := rateByYear.at #[2026] / levyRate.value, decimals := 2, unit := "" }

def pointAt (year : Float) : Calc Quantity := do
  citeTable pointHistory
  Calc.step (tr s!"Looked up the Punktwert of {yearText year}."
    s!"Den Punktwert {yearText year} nachgeschlagen.")
  return { value := pointHistory.at #[year], decimals := 2, unit := " €" }

def point2000Q : Calc Quantity := pointAt 2000
def point2025Q : Calc Quantity := pointAt 2025

def historyFrom : Float := 2000
def historyTo : Float := 2025

/-- Growth a year between two values over the years between, in %. -/
def annualGrowth (a b years : Float) : Float := 100 * ((b / a) ^ (1 / years) - 1)

def pointNominalQ : Calc Quantity := do
  let _ ← pointAt historyFrom
  let _ ← pointAt historyTo
  Calc.step (tr "The Punktwert's growth a year, 2000 to 2025."
      "Das jährliche Wachstum des Punktwerts, 2000 bis 2025.")
    (some "(P₂₀₂₅ ÷ P₂₀₀₀)^(1/25) − 1")
  let g := annualGrowth (pointHistory.at #[historyFrom]) (pointHistory.at #[historyTo]) (historyTo - historyFrom)
  return { value := g, decimals := 1, unit := "%" }

/-- The growth of consumer prices a year, 2000 to 2025, from the stored index. -/
def priceGrowth : Calc Float := do
  let s ← Calc.series "DE" "cpi"
  let some a := s.annualValue? historyFrom.toUInt64.toNat | throw "no CPI for 2000"
  let some b := s.annualValue? historyTo.toUInt64.toNat | throw "no CPI for 2025"
  Calc.step (tr "Consumer prices' growth a year, 2000 to 2025."
      "Der jährliche Anstieg der Verbraucherpreise, 2000 bis 2025.")
    (formulaIn (← Calc.locale) "(CPI₂₀₂₅ ÷ CPI₂₀₀₀)^(1/25) − 1" "(VPI₂₀₂₅ ÷ VPI₂₀₀₀)^(1/25) − 1")
  return annualGrowth a b (historyTo - historyFrom)

def priceGrowthQ : Calc Quantity := do
  return { value := ← priceGrowth, decimals := 1, unit := "%" }

/-- The Punktwert's real growth a year, 2000 to 2025; the calculator's default is this, rounded. -/
def pointRealQ : Calc Quantity := do
  let p ← priceGrowth
  let nominal := annualGrowth (pointHistory.at #[historyFrom]) (pointHistory.at #[historyTo])
    (historyTo - historyFrom)
  let real := 100 * ((1 + nominal / 100) / (1 + p / 100) - 1)
  holds (tr "the default growth of the Punktwert is its real growth from 2000 to 2025, rounded"
      "das voreingestellte Wachstum des Punktwerts sein reales Wachstum von 2000 bis 2025 ist, gerundet")
    ((real * 10).round / 10 == Baev.pointGrowth.default)
  Calc.step (tr "The nominal growth over the growth of prices."
      "Das nominale Wachstum bereinigt um den Anstieg der Preise.")
    (some "(1 + g) ÷ (1 + π) − 1")
  return { value := real, decimals := 1, unit := "%" }

/-- The physician's contributions are the same in both schemes: the employee's levy is the
statutory contribution, below 1.55 times the ceiling. -/
def sameContributions : Calc Quantity := do
  let a := (Baev.contributionFlows.eval (doctorInputs baev 804) #[.bool true, .bool false]).1.toVec
  let b := (Grv.contributionFlows.eval (doctorInputs grv 804) #[.bool true, .bool false]).1.toVec
  let total (v : Array Float) := v.foldl (· + ·) 0
  holds (tr "the physician's levy is the contribution the statutory pension would charge"
      "die Abgabe des Arztes der Beitrag ist, den die gesetzliche Rentenversicherung erheben würde")
    (Float.abs (total a - total b) < 1e-6 * total b)
  baevStep (tr "the physician's expected contributions to both schemes"
    "die erwarteten Beiträge des Arztes an beide Systeme")
  return { value := (total a / 100).round * 100, decimals := 0, unit := " €" }

def doctorPointsQ : Calc Quantity := do
  return { value := ← evalDoctor baev Baev.points 804, decimals := 1, unit := "" }

/-- Which of the schemes gives more on a measure, for the text. -/
def moreIn (f g : Fn) (start : Float) (more less : LText) : Calc Quantity := do
  let a ← evalDoctor baev f start
  let b ← evalDoctor grv g start
  Calc.step (tr "Compared the two schemes." "Die beiden Systeme verglichen.")
  let l ← Calc.locale
  return textQ (if a > b then more.get l else less.get l)

def grossCompare67 : Calc Quantity :=
  moreIn Baev.grossMonthly Grv.grossMonthly 804 (tr "more" "mehr") (tr "less" "weniger")
def lifetimeCompare67 : Calc Quantity :=
  moreIn Baev.expectedLifetime Grv.expectedLifetime 804 (tr "more" "mehr") (tr "less" "weniger")
def returnCompare67 : Calc Quantity :=
  moreIn Baev.returnEmployee Grv.returnEmployee 804 (tr "higher" "höher") (tr "lower" "niedriger")

def baevGross62 : Calc Quantity := doctorQ baev Baev.grossMonthly 744
def baevGross67 : Calc Quantity := doctorQ baev Baev.grossMonthly 804
def baevGross70 : Calc Quantity := doctorQ baev Baev.grossMonthly 840
def grvGross67 : Calc Quantity := doctorQ grv Grv.grossMonthly 804
def baevNet67 : Calc Quantity := doctorQ baev Baev.netMonthly 804
def grvNet67 : Calc Quantity := doctorQ grv Grv.netMonthly 804
def baevLifetime67 : Calc Quantity := doctorHundreds baev Baev.expectedLifetime 804
def grvLifetime67 : Calc Quantity := doctorHundreds grv Grv.expectedLifetime 804
def baevWealth67 : Calc Quantity := doctorHundreds baev Baev.pensionWealth 804
def grvWealth67 : Calc Quantity := doctorHundreds grv Grv.pensionWealth 804
def baevReturn67 : Calc Quantity := doctorQ baev Baev.returnEmployee 804 [] 2 "%"
def grvReturn67 : Calc Quantity := doctorQ grv Grv.returnEmployee 804 [] 2 "%"
def baevReturnNet67 : Calc Quantity := doctorQ baev Baev.returnEmployeeNet 804 [] 2 "%"
def grvReturnNet67 : Calc Quantity := doctorQ grv Grv.returnEmployeeNet 804 [] 2 "%"
def baevReturnFull67 : Calc Quantity := doctorQ baev Baev.returnFull 804 [] 2 "%"
def grvReturnFull67 : Calc Quantity := doctorQ grv Grv.returnFull 804 [] 2 "%"
def baevBreakEven67 : Calc Quantity := doctorQ baev Baev.breakEvenEmployee 804 [] 0 ""
def grvBreakEven67 : Calc Quantity := doctorQ grv Grv.breakEvenEmployee 804 [] 0 ""
def baevReturnFlat67 : Calc Quantity := doctorQ baev Baev.returnEmployee 804 [("pointGrowth", 0)] 2 "%"
def baevReturnWages67 : Calc Quantity :=
  doctorQ baev Baev.returnEmployee 804 [("pointGrowth", indexation.default)] 2 "%"
def baevLifetimeFlat67 : Calc Quantity := do
  let v ← evalDoctor baev Baev.expectedLifetime 804 [("pointGrowth", 0)]
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

/-! ### Each scheme by its own record, or both with prices -/

/-- The statutory pension with the Rentenwert at its own real growth of 2000 to 2025. -/
def ownRecord : List (String × Float) := [("rentenwertPath", 1)]

/-- The statutory pension with the Rentenwert keeping up with prices. -/
def rentenwertPrices : List (String × Float) := [("rentenwertPath", 2)]

def rentenwert2000Q : Calc Quantity := param pensionValue2000 2 " €"
def rentenwert2025Q : Calc Quantity := param pensionValue2025 2 " €"

def rentenwertNominalQ : Calc Quantity := do
  let _ ← rentenwert2000Q
  let _ ← rentenwert2025Q
  Calc.step (tr "The Rentenwert's growth a year, 2000 to 2025."
      "Das jährliche Wachstum des Rentenwerts, 2000 bis 2025.")
    (some "(R₂₀₂₅ ÷ R₂₀₀₀)^(1/25) − 1")
  return { value := annualGrowth pensionValue2000.value pensionValue2025.value (historyTo - historyFrom),
           decimals := 1, unit := "%" }

/-- The Rentenwert's real growth a year, 2000 to 2025, against the stored price index; the model's
choice "at its real growth of 2000 to 2025" uses the same, with the price growth as a parameter
checked here against the index. -/
def rentenwertRealQ : Calc Quantity := do
  let p ← priceGrowth
  holds (tr "the model's price growth of 2000 to 2025 is that of the stored index"
      "der Preisanstieg des Modells von 2000 bis 2025 der des gespeicherten Index ist")
    (Float.abs (p - priceGrowthHistory.value) < 0.0005)
  let nominal := annualGrowth pensionValue2000.value pensionValue2025.value (historyTo - historyFrom)
  let real := 100 * ((1 + nominal / 100) / (1 + p / 100) - 1)
  let model := (Grv.historyGrowth.eval (inputsWith grv [])).1.toFloat
  holds (tr "the model's real growth of the Rentenwert is the one computed here"
      "das reale Wachstum des Rentenwerts im Modell das hier berechnete ist")
    (Float.abs (real - model) < 0.001)
  Calc.step (tr "The nominal growth over the growth of prices."
      "Das nominale Wachstum bereinigt um den Anstieg der Preise.")
    (some "(1 + g) ÷ (1 + π) − 1")
  return { value := real, decimals := 2, unit := "%" }

def pointRealFineQ : Calc Quantity := do
  let q ← pointRealQ
  return { q with decimals := 2 }

/-- The Punktwert's growth a year from 2000 to 2026, to show how much the window matters. -/
def pointNominal2026Q : Calc Quantity := do
  let _ ← pointAt historyFrom
  let _ ← pointAt 2026
  Calc.step (tr "The Punktwert's growth a year, 2000 to 2026."
      "Das jährliche Wachstum des Punktwerts, 2000 bis 2026.")
    (some "(P₂₀₂₆ ÷ P₂₀₀₀)^(1/26) − 1")
  return { value := annualGrowth (pointHistory.at #[historyFrom]) (pointHistory.at #[2026]) 26,
           decimals := 2, unit := "%" }

def pointNominalFineQ : Calc Quantity := do
  let q ← pointNominalQ
  return { q with decimals := 2 }

def grvReturnOwn67 : Calc Quantity := doctorQ grv Grv.returnEmployee 804 ownRecord 2 "%"
def grvReturnPrices67 : Calc Quantity := doctorQ grv Grv.returnEmployee 804 rentenwertPrices 2 "%"
def grvLifetimeOwn67 : Calc Quantity := do
  let v ← evalDoctor grv Grv.expectedLifetime 804 ownRecord
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

/-- How the two returns compare on a pairing of assumptions, in words: level within a twentieth
of a point. In German as the text uses it, after "liegen": `gleichauf`, `in der
Versorgungsanstalt vorn`. -/
def pairWords (baevChanges grvChanges : List (String × Float)) : Calc Quantity := do
  let a ← evalDoctor baev Baev.returnEmployee 804 baevChanges
  let b ← evalDoctor grv Grv.returnEmployee 804 grvChanges
  Calc.step (tr "Compared the two returns: level if within 0.05 points."
    "Die beiden Renditen verglichen: gleichauf bei weniger als 0,05 Prozentpunkten Abstand.")
  let l ← Calc.locale
  return textQ (if Float.abs (a - b) < 0.05 then (tr "level" "gleichauf").get l
    else if a > b then (tr "ahead in the Versorgungsanstalt" "in der Versorgungsanstalt vorn").get l
    else (tr "ahead in the statutory pension" "in der gesetzlichen Rente vorn").get l)

def ownRecordWords : Calc Quantity := pairWords [] ownRecord
def pricesWords : Calc Quantity := pairWords [("pointGrowth", 0)] rentenwertPrices
def wagesWords : Calc Quantity := pairWords [("pointGrowth", indexation.default)] []
def defaultWords : Calc Quantity := pairWords [] []

/-- Longer lives: the physician as a woman, whose cohort table stands in for a longer-lived group. -/
def baevReturnWoman67 : Calc Quantity := doctorQ baev Baev.returnEmployee 804 woman 2 "%"
def grvReturnWoman67 : Calc Quantity := doctorQ grv Grv.returnEmployee 804 woman 2 "%"

/-- How much the gap between the returns moves with the longer lives of the female table, in
points; the text says it barely moves. -/
def longerLivesGap : Calc Quantity := do
  let b ← evalDoctor baev Baev.returnEmployee 804
  let g ← evalDoctor grv Grv.returnEmployee 804
  let bw ← evalDoctor baev Baev.returnEmployee 804 woman
  let gw ← evalDoctor grv Grv.returnEmployee 804 woman
  let change := (gw - bw) - (g - b)
  holds (tr "longer lives raise both returns about equally"
      "ein längeres Leben beide Renditen etwa gleich stark erhöht")
    (Float.abs change < 0.1)
  holds (tr "longer lives raise both returns" "ein längeres Leben beide Renditen erhöht")
    (bw > b && gw > g)
  Calc.step (tr "The change of the gap between the returns."
      "Die Veränderung des Abstands zwischen den Renditen.")
    (formulaIn (← Calc.locale) "(GRV − BWVA) as a woman − (GRV − BWVA)"
      "(GRV − BWVA) als Frau − (GRV − BWVA)")
  return { value := Float.abs change, decimals := 2, unit := unitText (← Calc.locale) " points" }

/-- The effect of the year-before-last rule on a self-employed member's pension: two years of
nominal wage growth, at the calculator's default real growth and inflation. -/
def yearBeforeLastQ : Calc Quantity := do
  citeParam levyRate
  Calc.step (tr "Two years of nominal wage growth, at the default real growth and inflation."
      "Zwei Jahre nominales Lohnwachstum, beim voreingestellten realen Wachstum und der \
      voreingestellten Inflation.")
    (some "1 − ((1 + g)(1 + π))^−2")
  let g := (1 + indexation.default / 100) * (1 + inflation.default / 100)
  return { value := 100 * (1 - g ^ (-2 : Float)), decimals := 0, unit := "%" }

/-- The Höchstabgabe, as a multiple of the average earnings a self-employed member reaches it at
in 2026. -/
def hoechstEarningsQ : Calc Quantity := do
  citeParam maxLevy
  baevStep (tr "the earnings at which 12 % of them reach the Höchstabgabe in 2026"
    "das Einkommen, bei dem 12 % davon 2026 die Höchstabgabe erreichen")
  let avg ← Baev.averageLevy.calcNum [] #[.num 2026] (tr := baev.translations)
  return { value := maxLevy.value * avg / (levyRate.value / 100) / averageEarnings.value,
           decimals := 1, unit := "" }

/-- The Versorgungsbrief of June 2026, with the Geschäftsbericht 2025. -/
def versorgungsbrief2026 : String :=
  "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/11_VB-75_Juni2026.pdf"

def mortalityTable : Calc Quantity := do
  Calc.citeText (tr "Versorgungsanstalt, Versorgungsbrief Juni 2026, p. 29: the Punktwert of 2026 computed \
    with the Berufsständische Richttafeln nach Klaus Heubeck / ABV (bRT 2006 P)"
    "Versorgungsanstalt, Versorgungsbrief Juni 2026, S. 29: der Punktwert 2026, berechnet mit den \
    Berufsständischen Richttafeln nach Klaus Heubeck / ABV (bRT 2006 P)") versorgungsbrief2026
  return textQ "bRT 2006 P"

def kinderzuschlagQ : Calc Quantity := do
  Calc.citeText (tr "Satzung der Versorgungsanstalt, § 28 Abs. 2, § 25a (Fassung vom 1. Januar 2021): the \
    Kinderzuschlag to the Ruhegeld, 10 % of the sum of the Jahresleistungszahlen per child up to \
    18, or 25 in training"
    "Satzung der Versorgungsanstalt, § 28 Abs. 2, § 25a (Fassung vom 1. Januar 2021): der \
    Kinderzuschlag zum Ruhegeld, 10 % der Summe der Jahresleistungszahlen je Kind bis 18 Jahre, \
    in Ausbildung bis 25 Jahre")
    "https://www.bwva.de/fileadmin/user_upload/download_files/BWVA-Satzung-Gesetz2023.pdf"
  return { value := 10, decimals := 0, unit := "%" }

def reducedLevyQ : Calc Quantity := param reducedLevy 0 "%" 100

/-- The claim of the closing section: a higher pension a month at the start, from a Punktwert
assumed to fall behind prices. In German inflected for "eine … Monatsrente". -/
def higherAtStart : Calc Quantity := do
  let a ← evalDoctor baev Baev.grossMonthly 804
  let b ← evalDoctor grv Grv.grossMonthly 804
  holds (tr "the Versorgungsanstalt pays the doctor more a month at the start"
      "die Versorgungsanstalt dem Arzt zu Beginn mehr im Monat zahlt")
    (a > b)
  holds (tr "the default Punktwert falls behind prices"
      "der voreingestellte Punktwert hinter den Preisen zurückbleibt")
    (Baev.pointGrowth.default < 0)
  return textQ ((tr "higher" "höhere").get (← Calc.locale))

def grvEarliestDoctor : Calc Quantity := do
  return textQ (ageText (← Calc.locale) (← evalDoctor grv Grv.earliestStart 804))

/-- The start among every quarter from 62 to 70 at which the physician's return on the own part
is highest in the Versorgungsanstalt. -/
def baevBestStart : Calc Quantity := do
  baevStep (tr "the physician's return for every quarter from 62 to 70, and took the highest"
    "die Rendite des Arztes für jedes Quartal von 62 bis 70, davon die höchste genommen")
  let vals := doctorCurveStarts.map fun m => (m, (Baev.returnEmployee.eval (doctorInputs baev m)).1.toFloat)
  let best := vals.foldl (init := (0, -1e300)) fun acc (m, v) => if v > acc.2 then (m, v) else acc
  return textQ (ageText (← Calc.locale) best.1)

def longWaitingQ : Calc Quantity := param longWaiting 0 ""
def historyFromQ : Calc Quantity := do
  Calc.step (tr "The first year of the Punktwert's history used."
    "Das erste verwendete Jahr der Entwicklung des Punktwerts.")
  return textQ (yearText historyFrom)
def historyToQ : Calc Quantity := do
  Calc.step (tr "The last full year of the Punktwert's history used."
    "Das letzte verwendete volle Jahr der Entwicklung des Punktwerts.")
  return textQ (yearText historyTo)

def indexationText : Calc Quantity := do
  Calc.step (tr "The calculator's default real growth of wages."
    "Das voreingestellte reale Lohnwachstum des Rechners.")
  return { value := indexation.default, decimals := 1, unit := "%" }

/-- The scheme's accounts of 2025, from a page of the Versorgungsbrief. -/
def accounts (what : LText) (value : Float) (decimals : Nat) (unit : String) (page : Nat) :
    Calc Quantity := do
  Calc.citeText (tr s!"Versorgungsanstalt, Versorgungsbrief Juni 2026 (Geschäftsbericht 2025), p. {page}: {what.en}"
    s!"Versorgungsanstalt, Versorgungsbrief Juni 2026 (Geschäftsbericht 2025), S. {page}: {what.de}")
    versorgungsbrief2026
  return { value, decimals, unit := unitText (← Calc.locale) unit }

def membersQ : Calc Quantity :=
  accounts (tr "active members at the end of 2025" "aktive Mitglieder Ende 2025") 68806 0 "" 39
def recipientsQ : Calc Quantity :=
  accounts (tr "recipients of benefits at the end of 2025" "Leistungsempfänger Ende 2025") 28786 0 "" 45
def reserveQ : Calc Quantity :=
  accounts (tr "Deckungsstock at the end of 2025, in billion euros" "Deckungsstock Ende 2025, in Milliarden Euro")
    17.547 1 " billion €" 61
def leviesQ : Calc Quantity :=
  accounts (tr "levies of 2025, in billion euros" "Abgaben 2025, in Milliarden Euro") 1.131 2 " billion €" 42
def benefitsQ : Calc Quantity :=
  accounts (tr "benefits paid in 2025, in billion euros" "gezahlte Leistungen 2025, in Milliarden Euro")
    0.921 2 " billion €" 48
def payAsYouGoQ : Calc Quantity := do
  Calc.citeText (tr "Versorgungsanstalt, Versorgungsbrief 2024, p. 7: \"Der Punktwert speist sich dabei \
    aktuell zu über 60 % aus der Umlage und nur zu knapp 40 % aus der Kapitalanlage.\""
    "Versorgungsanstalt, Versorgungsbrief 2024, S. 7: „Der Punktwert speist sich dabei aktuell zu \
    über 60 % aus der Umlage und nur zu knapp 40 % aus der Kapitalanlage.“")
    "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/versorgungsbrief_internet_01_2024.pdf"
  return { value := 60, decimals := 0, unit := "%" }

/-! ### Figures of the comparison -/

def comparisonColumns : Locale → Array String
  | .en => #["Start", "Scheme", "Gross a month, €", "Net a month, €", "Expected pensions, €",
    "Value today, €", "Own part back by age", "Return, own part, %", "after tax, %",
    "Return, whole contribution, %", "after tax, %"]
  | .de => #["Rentenbeginn", "System", "Brutto im Monat, €", "Netto im Monat, €",
    "Erwartete Renten, €", "Barwert, €", "Eigener Anteil zurück mit", "Rendite, eigener Anteil, %",
    "nach Steuern, %", "Rendite, Gesamtbeitrag, %", "nach Steuern, %"]

def comparisonRow (l : Locale) (sc : Scheme) (start : Float) (changes : List (String × Float) := [])
    (variant : LText := "") : Array Cell :=
  let i := doctorInputs sc start changes
  let v (f : Fn) := (f.eval i).1.toFloat
  let cell (x : Float) (d : Nat) : Cell :=
    if x.isNaN then { text := (tr "none" "keine").get l } else { text := formatNumberIn l x d, value := some x }
  let short := sc.shortName.get l
  let name := if variant.en.isEmpty then short else s!"{short}, {variant.get l}"
  let head : Array Cell := #[{ text := ageText l start false }, { text := name }]
  if !(sc.startAllowed.eval i).1.toBool then
    head ++ #[{ text := (tr s!"cannot start before {ageText .en (v sc.earliestStart)}"
        s!"Beginn erst ab {ageText .de (v sc.earliestStart)}").get l }] ++
      (List.replicate 8 ({ text := "–" } : Cell)).toArray
  else head ++ #[cell (v sc.grossMonthly) 0, cell (v sc.netMonthly) 0, cell (v sc.expectedLifetime) 0,
    cell (v sc.pensionWealth) 0, cell (v sc.breakEvenEmployee) 0, cell (v sc.returnEmployee) 2,
    cell (v sc.returnEmployeeNet) 2, cell (v sc.returnFull) 2, cell (v sc.returnFullNet) 2]

def comparisonTable : Calc Figure := do
  let l ← Calc.locale
  baevStep (tr "every number of the physician at 62, 65, 67 and 70"
    "jede Zahl des Arztes bei Rentenbeginn mit 62, 65, 67 und 70")
  modelStep (tr "every number of the physician at 62, 65, 67 and 70, in the statutory pension"
    "jede Zahl des Arztes bei Rentenbeginn mit 62, 65, 67 und 70, in der gesetzlichen Rente")
  let _ ← Baev.returnFullNet.calc (doctorInputs baev 804) (tr := baev.translations)
  let _ ← Grv.returnFullNet.calc (doctorInputs grv 804) (tr := grv.translations)
  let _ ← Grv.returnEmployee.calc (doctorInputs grv 804 ownRecord) (tr := grv.translations)
  let _ ← Baev.returnEmployee.calc (doctorInputs baev 804 [("pointGrowth", 0)]) (tr := baev.translations)
  let normal := baevNormalAge.at #[1961]
  let variants : Array (Array Cell) :=
    #[comparisonRow l baev normal [] (tr "Punktwert as from 2000 to 2025 (the default)"
        "Punktwert wie 2000 bis 2025 (Voreinstellung)"),
      comparisonRow l grv normal ownRecord (tr "Rentenwert as from 2000 to 2025"
        "Rentenwert wie 2000 bis 2025"),
      comparisonRow l baev normal [("pointGrowth", 0)] (tr "Punktwert with prices"
        "Punktwert mit den Preisen"),
      comparisonRow l grv normal rentenwertPrices (tr "Rentenwert with prices"
        "Rentenwert mit den Preisen"),
      comparisonRow l baev normal [("pointGrowth", indexation.default)] (tr "Punktwert with wages"
        "Punktwert mit den Löhnen"),
      comparisonRow l grv normal [] (tr "Rentenwert with wages and the projected level (the default)"
        "Rentenwert mit den Löhnen und dem projizierten Rentenniveau (Voreinstellung)")]
  return { title := (tr "The physician in both schemes, at four starts, and at 67 on three pairings of assumptions"
             "Der Arzt in beiden Systemen bei vier Rentenbeginnen und mit 67 unter drei Kombinationen \
             von Annahmen").get l,
           kind := .table, columns := comparisonColumns l,
           cells := doctorStarts.flatMap (fun m => #[comparisonRow l baev m, comparisonRow l grv m]) ++ variants }

/-- A line of a scheme's function for the physician by start age, where the start is allowed. -/
def doctorCurve (l : Locale) (sc : Scheme) (f : Fn) (id : String) (name : LText) (color : String)
    (changes : List (String × Float) := []) (scale : Float := 1) : Line :=
  { id, name := name.get l, color := some color,
    points := doctorCurveStarts.filterMap fun m =>
      let i := doctorInputs sc m changes
      let v := (f.eval i).1.toFloat
      if v.isNaN || !(sc.startAllowed.eval i).1.toBool then none
      else some { t := m / 12, v := v * scale, period := ageText l m false } }

def comparisonReturns : Calc Figure := do
  let l ← Calc.locale
  baevStep (tr "the physician's returns for every quarter from 62 to 70"
    "die Renditen des Arztes für jedes Quartal von 62 bis 70")
  modelStep (tr "the physician's returns for every quarter from 63 to 70, in the statutory pension"
    "die Renditen des Arztes für jedes Quartal von 63 bis 70, in der gesetzlichen Rente")
  let _ ← Baev.returnEmployee.calc (doctorInputs baev 804) (tr := baev.translations)
  let _ ← Grv.returnEmployee.calc (doctorInputs grv 804 ownRecord) (tr := grv.translations)
  return { title := (tr "The physician's return on the own part in both schemes by the age the pension starts, on three pairings of assumptions"
             "Die Rendite des Arztes auf den eigenen Anteil in beiden Systemen nach dem Alter bei \
             Rentenbeginn, unter drei Kombinationen von Annahmen").get l,
           kind := .line, decimals := 2, xUnit := startAxis.get l,
           yUnit := (tr "% a year, real" "% im Jahr, real").get l,
           lines := #[
             doctorCurve l baev Baev.returnEmployee "be"
               (tr "Versorgungsanstalt, Punktwert as from 2000 to 2025 (default)"
                 "Versorgungsanstalt, Punktwert wie 2000 bis 2025 (Voreinstellung)") "--cat-1",
             doctorCurve l grv Grv.returnEmployee "go"
               (tr "Statutory pension, Rentenwert as from 2000 to 2025"
                 "Gesetzliche Rente, Rentenwert wie 2000 bis 2025") "--cat-2" ownRecord,
             doctorCurve l baev Baev.returnEmployee "bf"
               (tr "Versorgungsanstalt, Punktwert with prices"
                 "Versorgungsanstalt, Punktwert mit den Preisen") "--cat-3" [("pointGrowth", 0)],
             doctorCurve l grv Grv.returnEmployee "gp"
               (tr "Statutory pension, Rentenwert with prices"
                 "Gesetzliche Rente, Rentenwert mit den Preisen") "--cat-4" rentenwertPrices,
             doctorCurve l baev Baev.returnEmployee "bw"
               (tr "Versorgungsanstalt, Punktwert with wages"
                 "Versorgungsanstalt, Punktwert mit den Löhnen") "--cat-5"
               [("pointGrowth", indexation.default)],
             doctorCurve l grv Grv.returnEmployee "ge"
               (tr "Statutory pension, Rentenwert with wages and the projected level (default)"
                 "Gesetzliche Rente, Rentenwert mit den Löhnen und dem projizierten Rentenniveau \
                 (Voreinstellung)") "--cat-6"] }

def comparisonSums : Calc Figure := do
  let l ← Calc.locale
  baevStep (tr "the physician's expected pensions for every quarter from 62 to 70"
    "die erwarteten Renten des Arztes für jedes Quartal von 62 bis 70")
  modelStep (tr "the physician's expected pensions for every quarter from 63 to 70, in the statutory pension"
    "die erwarteten Renten des Arztes für jedes Quartal von 63 bis 70, in der gesetzlichen Rente")
  let _ ← Baev.expectedLifetime.calc (doctorInputs baev 804) (tr := baev.translations)
  return { title := (tr "The physician's expected pensions in both schemes by the age the pension starts"
             "Die erwarteten Renten des Arztes in beiden Systemen nach dem Alter bei Rentenbeginn").get l,
           kind := .line, decimals := 0, xUnit := startAxis.get l, yUnit := thousandsAxis.get l,
           lines := #[doctorCurve l baev Baev.expectedLifetime "bg" (tr "Versorgungsanstalt, gross" "Versorgungsanstalt, brutto") "--cat-1" [] 0.001,
             doctorCurve l baev Baev.pensionWealth "bw" (tr "Versorgungsanstalt, value today" "Versorgungsanstalt, Barwert") "--cat-2" [] 0.001,
             doctorCurve l grv Grv.expectedLifetime "gg" (tr "Statutory pension, gross" "Gesetzliche Rente, brutto") "--cat-3" [] 0.001,
             doctorCurve l grv Grv.pensionWealth "gw" (tr "Statutory pension, value today" "Gesetzliche Rente, Barwert") "--cat-4" [] 0.001] }

end Polity.Analyses.PensionCalculator

open Polity Polity.Doc Polity.Analyses.PensionCalculator

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.PensionCalculator.docDe "Die gesetzliche Rente nach dem Alter bei Rentenbeginn" :=
:::::::
%%%
slug := "pension-calculator"
date := "2026-12-26"
summary := "Was die gesetzliche Rente brutto und netto zahlt und was sie im Erwartungswert wert ist, je nachdem, wann sie beginnt: ein Rechner für eine Person, mit einem durchgerechneten Beispiel, und dasselbe für einen Arzt in der Versorgungsanstalt in Baden-Württemberg, beide nebeneinander."
tags := #["Rente", "Deutschland", "Rechner"]
buildsOn := #["pensions"]
%%%

Diese Analyse fragt für eine einzelne Person in Deutschland, wie die gesetzliche Rente und ihr Wert vom Alter bei Rentenbeginn abhängen: was sie im Monat zahlt, brutto und nach Krankenversicherung und Steuern, wie viel sie im Erwartungswert über den Rest des Lebens auszahlt und welche Rendite sie auf die Beiträge erbringt. Der Rechner unten beantwortet das für eine Person, die der Leser beschreibt; der Text rechnet ein Beispiel durch, einen Mann, {value exampleText}[]. Alles wird mit dem {model "pension-calculator"}[Modell der gesetzlichen Rente einer Person] berechnet, nach dem Recht, wie es Ende 2026 gilt, in Euro von 2026. Weil er dieses Recht anwendet, erfasst der Rechner Personen, die {value firstBirthYearQ}[] oder später geboren sind und deren Rente 2026 oder später beginnt; früher begonnene Renten wurden nach früherem Recht festgesetzt. Die Analyse {analysis "pensions"}[Renten im Ländervergleich] fragt, was ein Beitrag für ein ganzes Land erbringt; diese fragt es für eine Person. Ein letzter Abschnitt fragt dasselbe für einen Arzt im berufsständischen Versorgungswerk Baden-Württembergs, das für Ärzte an die Stelle der gesetzlichen Rente tritt, und vergleicht beide.

:::figure calculator
Der Rechner: links die Eingaben, rechts die Ergebnisse für den gewählten Rentenbeginn und darunter die Rendite und die erwarteten Renten für jeden Rentenbeginn vom frühesten zulässigen bis zum spätesten. Die Tabelle unter der Abbildung enthält das durchgerechnete Beispiel des Textes.
:::

# Wie die Rente berechnet wird
%%%
anchor := "how-the-pension-is-computed"
%%%

Die Monatsrente ist das Produkt aus der Zahl der Entgeltpunkte, dem Zugangsfaktor und dem aktuellen Rentenwert, der ab Juli 2026 {value pensionValueQ}[] im Monat beträgt. Ein Jahr mit Beiträgen aus dem Durchschnittsentgelt aller Versicherten ergibt einen Entgeltpunkt, ein höheres Entgelt bis zur Beitragsbemessungsgrenze entsprechend mehr. Für die Erziehung eines Kindes erhält ein Elternteil {value childPointsQ}[] Entgeltpunkte, ab 2027 auch für vor 1992 geborene Kinder, aber nur soweit diese Punkte zusammen mit dem Entgelt derselben Jahre unter der Beitragsbemessungsgrenze bleiben: Wer während der Kindererziehung nahe der Beitragsbemessungsgrenze verdient, erhält weniger.

Die Rente kann mit Erreichen der Regelaltersgrenze beginnen, die für das Beispiel bei {value regularAge}[] liegt, oder nach 35 Beitragsjahren ab {value earliestAgeQ}[]. Jeder Monat vor der Regelaltersgrenze senkt den Zugangsfaktor dauerhaft um {value earlyDeductionQ}[], jeder Monat danach erhöht ihn um {value lateIncreaseQ}[]. Nach 45 Jahren entfallen die Abschläge schon ab einem früheren Alter, für das Beispiel ab {value longServiceAgeQ}[]. Im Beispiel sind die 45 Jahre mit {value earliestAgeQ}[] erreicht; der Zugangsfaktor beträgt daher {value factor63}[], wenn die Rente dann beginnt, ab {value longServiceAgeQ}[] liegt er nicht mehr unter eins, und mit {value latestAgeQ}[] beträgt er {value factor70}[]. Beginnt die Rente mit {value earliestAgeQ}[], beträgt sie {value gross63}[] im Monat, mit {value longServiceAgeQ}[] {value gross65}[], mit {value regularAge}[] {value gross67}[] und mit {value latestAgeQ}[] {value gross70}[]. Diese Beträge sind in Euro von 2026 angegeben und wachsen bis zum Rentenbeginn mit dem aktuellen Rentenwert.

Der künftige aktuelle Rentenwert und der künftige Beitragssatz stehen noch nicht fest. Das Gesetz setzt den Beitragssatz jedes Jahr so fest, dass die Nachhaltigkeitsrücklage innerhalb ihrer Grenzen bleibt (§ 158 SGB VI), und passt den Rentenwert an die Löhne an, sichert dabei aber bis {value holdLineEndQ}[] ein Rentenniveau von mindestens {value holdLevelQ}[] (Haltelinie) und dämpft ihn danach über den Nachhaltigkeitsfaktor, wenn auf einen Beitragszahler mehr Rentner kommen (§§ 68, 255e SGB VI). Was diese Regeln ergeben, übernimmt das Modell aus der Vorausberechnung der Bundesregierung in der mittleren Variante des Rentenversicherungsberichts 2026: Der Beitragssatz steigt von {value rate2026Q}[] auf {value rate2028Q}[] im Jahr 2028 und {value rate2040Q}[] im Jahr 2040, und das Rentenniveau sinkt nach {value holdLineEndQ}[] auf {value level2040Q}[] im Jahr 2040. Die Vorausberechnung endet 2040; danach hält das Modell beide auf ihren Werten von 2040. Für die Löhne wird angenommen, dass sie jährlich um {value indexationQ}[] schneller steigen als die Preise, und der Rentenwert mit ihnen, multipliziert mit der Veränderung des Rentenniveaus.

Stirbt die Person, erhält der Ehegatte {value widowShareQ}[] der Rente (weniger und nur für zwei Jahre, wenn er jünger als {value widowAgeQ}[] ist), abzüglich {value offsetQ}[] seines eigenen Einkommens oberhalb eines Freibetrags. Für eine vor {value oldLawMarriageQ}[] geschlossene Ehe, in der ein Ehegatte vor {value oldLawBirthQ}[] geboren ist, gilt das alte Recht: {value oldWidowShareQ}[] und die kleine Witwenrente eines jüngeren Ehegatten ohne zeitliche Begrenzung; der Rechner fragt das ab.

# Vom Brutto zum Netto
%%%
anchor := "from-gross-to-net"
%%%

Ein Rentner in der gesetzlichen Krankenversicherung trägt die Hälfte des Beitrags, beim durchschnittlichen Zusatzbeitrag {value healthShareQ}[] der Rente, und den vollen Beitrag zur Pflegeversicherung, {value careRateQ}[] zuzüglich {value childlessQ}[] für Kinderlose. Die Rentenversicherung trägt die andere Hälfte des Krankenversicherungsbeitrags; bei einer privaten Krankenversicherung zahlt sie stattdessen einen Beitragszuschuss.

Von einer Rente mit Beginn im Jahr {value startYearQ}[], dem Jahr, in dem das Beispiel die Regelaltersgrenze erreicht, beträgt der Besteuerungsanteil {value taxableShareQ}[]; der steuerfreie Teil wird als fester Eurobetrag festgeschrieben, sodass sein Anteil sinkt, wenn die Rente steigt und wenn die Preise steigen. Die Steuer ist die von 2026: Das Modell nimmt an, dass der Tarif mit den Preisen steigt. Der Arbeitgeberanteil der Beiträge wird nicht als Arbeitslohn besteuert, und der Arbeitnehmeranteil ist vom zu versteuernden Einkommen abziehbar, vollständig aber erst seit 2023: von 2005 bis 2022 zu einem Anteil, der von {value deductible2005Q}[] auf {value deductible2022Q}[] stieg (§ 10 Abs. 3 EStG), und vor 2005 kaum, weil die alten Höchstbeträge für abziehbare Vorsorgeaufwendungen meist schon durch die Kranken-, Pflege- und Arbeitslosenversicherung ausgeschöpft waren. Für die Rendite nach Steuern rechnet das Modell vor 2005 näherungsweise ohne Entlastung und danach mit dem Anteil des jeweiligen Jahres. Für das Beispiel beträgt die Nettorente {value net63}[] im Monat, wenn sie mit {value earliestAgeQ}[] beginnt, und {value net67}[] bei Beginn mit {value regularAge}[].

# Was eine Rente wert ist
%%%
anchor := "what-a-pension-is-worth"
%%%

Eine Rente wird gezahlt, solange man lebt; was sie wert ist, hängt also davon ab, wie lange das ist. Das Modell gewichtet die Rente jedes Jahres mit der Wahrscheinlichkeit, in diesem Jahr noch zu leben, nach den Kohortensterbetafeln des Statistischen Bundesamtes für Geburtsjahrgang und Geschlecht der Person, unter der Bedingung, dass sie heute lebt. Für das Beispiel wird eine Rente, die mit {value regularAge}[] beginnt, voraussichtlich {value years67}[] lang gezahlt (erwartete Bezugsdauer), eine mit {value latestAgeQ}[] beginnende {value years70}[] lang.

Über diese Jahre summiert, betragen die erwarteten Renten des Beispiels {value lifetime67}[] brutto und {value lifetimeNet67}[] netto, wenn die Rente mit {value regularAge}[] beginnt, in Euro von 2026 und ohne Abzinsung. Beginnt sie mit {value longServiceAgeQ}[], sind es {value lifetime65}[]; beginnt sie mit {value latestAgeQ}[], {value lifetime70}[]. Von allen Rentenbeginnen zwischen {value earliestAgeQ}[] und {value latestAgeQ}[] ist die erwartete Summe bei {value bestLifetimeStart}[] am höchsten. Mit {value discountQ}[] im Jahr über der Preisentwicklung abgezinst, sind die Renten ab {value regularAge}[] heute {value wealth67}[] wert.

Die Rendite ist der Zinssatz, bei dem die erwarteten Renten so viel wert sind wie die erwarteten Beiträge: der interne Zinsfuß, real, also über der Preisentwicklung. Sie hängt davon ab, was als Beitrag zählt. Der Arbeitnehmer zahlt {value employeeRateQ}[] des Lohns, der Arbeitgeber noch einmal so viel; zusammen sind es {value contributionRateQ}[]. Aus Sicht der Gehaltsabrechnung des Arbeitnehmers wird nur der Arbeitnehmeranteil gezahlt. Als Teil dessen gesehen, was die Stelle den Arbeitgeber kostet, ist es der ganze Beitrag. Der Rechner zeigt beides. Beginnt die Rente des Beispiels mit {value regularAge}[], beträgt die Rendite auf den Arbeitnehmeranteil {value returnEmployee67}[] im Jahr vor Steuern und {value returnEmployeeNet67}[] nach Steuern; auf den Gesamtbeitrag {value returnFull67}[] und {value returnFullNet67}[]. Nach Steuern ist die Rendite {value afterTaxComparison}[]. Es ist die Rendite eines Mannes, der heute lebt: Die bereits gezahlten Beiträge zählen als gezahlt, und die Renten werden mit seiner Überlebenswahrscheinlichkeit ab heute gewichtet, nicht ab dem Beginn seines Erwerbslebens; es ist nicht die Rendite, die sein Jahrgang mit 18 erwarten konnte. Ein Mann, der lange genug lebt, hat seinen eigenen Anteil bis zum Alter von {value breakEven67}[] zurückerhalten und den Gesamtbeitrag bis zum Alter von {value breakEvenFull67}[], in Euro von 2026 und ohne Abzinsung.

:::figure returnsByStart
Der interne Zinsfuß des Beispiels nach dem Alter bei Rentenbeginn, real, für den Arbeitnehmeranteil und für den Gesamtbeitrag, vor und nach Steuern und Krankenversicherung; dazu die Rendite auf den Arbeitnehmeranteil für eine Frau mit demselben Erwerbsleben.
:::

Die Rendite des Beispiels auf seinen Anteil ist am höchsten, wenn die Rente mit {value bestReturnStart}[] beginnt, dem frühesten Alter ohne Abschläge. Ein früherer Beginn kostet lebenslang {value earlyDeductionQ}[] je Monat; ein späterer bringt {value lateIncreaseQ}[] je Monat, doch für einen Mann dieses Jahrgangs gleicht das Mehr die entgangenen Jahre nicht aus. Weiterzuarbeiten über die Regelaltersgrenze hinaus ist auf andere Weise attraktiver geworden: Seit 2026 ist Arbeitslohn, der nach Erreichen der Regelaltersgrenze verdient wird, bis zu {value aktivrenteQ}[] im Jahr einkommensteuerfrei (die Aktivrente), unabhängig davon, ob die Rente schon begonnen hat. Das ändert, was längeres Arbeiten einbringt, nicht die Rente, und der Rechner, der nur die Rente abbildet, lässt es außer Acht.

:::figure sumsByStart
Die erwarteten Renten des Beispiels, eigene und Hinterbliebenenrente, nach dem Alter bei Rentenbeginn: summiert, brutto und netto, und ihr Barwert, brutto.
:::

# Frauen, Ehegatten und die Annahmen
%%%
anchor := "women-spouses-and-the-assumptions"
%%%

Frauen leben länger: Eine Frau mit dem Erwerbsleben des Beispiels bezieht eine Rente ab {value regularAge}[] voraussichtlich {value years67Woman}[] lang, und ihre Rendite auf den Arbeitnehmeranteil beträgt {value returnWoman67}[] ({value returnFullWoman67}[] auf den Gesamtbeitrag). Ihre Rendite ist bei einem Rentenbeginn mit {value bestReturnStartWoman}[] am höchsten. Die Sterbetafeln sind Durchschnitte eines ganzen Jahrgangs: Menschen mit mehr Bildung und höherem Einkommen leben länger als der Durchschnitt, andere kürzer, und die Rendite unterscheidet sich entsprechend.

Mit einem Ehegatten kommt die Hinterbliebenenrente hinzu. Ist der Mann des Beispiels mit {value coupleText}[] verheiratet, betragen die erwarteten Renten, seine eigene und ihre nach seinem Tod, {value lifetimeCouple67}[], wenn seine Rente mit {value regularAge}[] beginnt, und die Rendite auf seinen Anteil {value returnCouple67}[].

Die Rendite auf den Gesamtbeitrag hängt davon ab, wie schnell Löhne und Renten wachsen, was das Modell annimmt. Ohne reales Wachstum beträgt sie {value returnFullSlow}[], bei einem Wachstum von {value fastGrowthQ}[] im Jahr {value returnFullFast}[].

Sie hängt auch von der Vorausberechnung des Beitragssatzes und des Rentenniveaus ab. Für das Beispiel, dessen Rente im Jahr {value startYearHoldLineQ}[] beginnt, dem letzten Jahr der Haltelinie, beträgt die Rendite auf seinen Anteil nach der Vorausberechnung {value returnEmployee67Fine}[] und {value returnEmployeeFrozen67}[], wenn das Recht von 2026 festgeschrieben bliebe, mit dem Beitragssatz von 2026 und einem Rentenwert, der für immer den Löhnen folgt, was kein Gesetz vorsieht; auf den Gesamtbeitrag {value returnFull67Fine}[] gegenüber {value returnFullFrozen67}[]. Für einen 1990 geborenen Mann, der ab einem Alter von 22 Jahren 45 Jahre lang arbeitet, beträgt die Rendite auf seinen Anteil nach der Vorausberechnung {value returnYoung}[] ({value returnYoungFrozen}[] bei festgeschriebenem Recht von 2026) und ist damit {value youngComparison}[] die des Beispiels; auf den Gesamtbeitrag {value returnFullYoung}[] ({value returnFullYoungFrozen}[]). Seine Rente wird fast vollständig nach 2040 gezahlt, also nach dem Ende der Vorausberechnung, und das Modell hält Beitragssatz und Rentenniveau von 2040 fest, während die Bevölkerung weiter altert. Für Renten, die nach {value holdLineEndQ}[] beginnen, sind die gezeigten Renditen daher eine Obergrenze, und der Rechner weist darauf hin.

:::figure exampleTable
Das durchgerechnete Beispiel bei vier Rentenbeginnen: die Monatsrente bei Rentenbeginn, brutto und netto, in Euro von 2026; die erwartete Zahl der Bezugsjahre; die erwartete Summe der Renten, eigene und Hinterbliebenenrente, ohne Abzinsung; ihr Barwert; und die internen Zinsfüße.
:::

# Ein Arzt in der Versorgungsanstalt
%%%
anchor := "a-physician-in-the-versorgungsanstalt"
%%%

Ärzte, Zahnärzte und Tierärzte, die in Baden-Württemberg ihren Beruf ausüben, sind als Mitglieder ihrer Kammer kraft Gesetzes Mitglieder der {model "pension-calculator-baev"}[Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte] in Tübingen (§ 7 Abs. 1 des Gesetzes über die Versorgungsanstalt). Angestellte Mitglieder werden für diese Beschäftigung auf Antrag von der Versicherungspflicht in der gesetzlichen Rentenversicherung befreit (§ 6 Abs. 1 Nr. 1 SGB VI); ohne die Befreiung würden sie in beide Systeme einzahlen. Selbständige sind in der gesetzlichen Rentenversicherung gar nicht versichert. Ein Arzt wählt also in der Regel nicht zwischen den beiden Systemen; der Vergleich unten fragt, was dasselbe Geld in jedem von ihnen bringt, nicht, welchem man beitreten sollte. Der Rechner oben berechnet beide: Oben in seinen Eingaben lässt sich das System wählen, oder beide nebeneinander.

Die Versorgungsanstalt hatte Ende 2025 {value membersQ}[] aktive Mitglieder und {value recipientsQ}[] Leistungsempfänger. Sie erhebt eine Abgabe von {value levyRateQ}[] der Einkünfte aus der Berufstätigkeit; ein angestelltes Mitglied zahlt mindestens, was die gesetzliche Rentenversicherung erheben würde, wovon der Arbeitgeber die Hälfte trägt (§ 172a SGB VI). Die Abgabe jedes Jahres wird ins Verhältnis zur Durchschnittsabgabe gesetzt, dem {value averageLevyFactorQ}[]-Fachen der Beitragsbemessungsgrenze der gesetzlichen Rentenversicherung: {value averageLevy2026}[] im Jahr 2026, bei einer Beitragsbemessungsgrenze von {value ceilingQ}[]. Dieses Verhältnis ist die Jahresleistungszahl des Jahres, zwischen {value minLevyQ}[] und {value maxLevyQ}[]; der gesetzliche Höchstbeitrag ergibt 2026 {value jlz2026Q}[] (die Versorgungsanstalt veröffentlichte für 2019 {value jlz2019Q}[], was das Modell reproduziert) und 2040 {value jlz2040Q}[], wenn der gesetzliche Beitragssatz wie vorausberechnet steigt. Die Abgabe eines Angestellten beträgt erst oberhalb des {value levyKinkQ}[]-Fachen der Beitragsbemessungsgrenze {value levyRateQ}[] des gesamten Einkommens, und die Abgabe eines Selbständigen erreicht 2026 beim {value hoechstEarningsQ}[]-Fachen des Durchschnittsentgelts die Höchstabgabe; für die Versorgungsanstalt lassen sich im Rechner so hohe Einkommen eingeben. Ein mit 30 erworbener Punkt zählt so viel wie ein mit 60 erworbener: Eine Umrechnung nach dem Alter gibt es nicht.

Die Monatsrente ist das Produkt aus der Summe der Jahresleistungszahlen und dem Punktwert, der ab Juli 2026 {value pointValueQ}[] beträgt. Sie beginnt mit Erreichen der Altersgrenze, für die Geburtsjahrgänge ab 1961 mit {value baevNormalQ}[], ohne Wartezeit, oder ab {value baevEarlyQ}[]: Jeder Monat vor der Altersgrenze mindert sie um {value quitDeductionQ}[] für ein Mitglied, das seine Berufstätigkeit endgültig aufgibt, was eine volle Rente vor der Altersgrenze voraussetzt; ein Mitglied, das weiter praktiziert, kann vorher nur eine Teilrente von 30, 50 oder 70 % beziehen (§ 25 Abs. 7), gemindert um {value practiceDeductionQ}[] je Monat, die der Rechner nicht berechnet. Jeder Monat nach der Altersgrenze erhöht die Rente um {value baevLateQ}[], ohne Höchstalter. Abgaben sind geschuldet, solange keine volle Rente beansprucht werden kann (§ 22 Abs. 1, 3): Ein Mitglied, das seine Tätigkeit vor dem Rentenbeginn beendet hat, zahlt auf Antrag {value reducedLevyQ}[] der Durchschnittsabgabe (§ 23 Abs. 3) und erwirbt deren Jahresleistungszahl. Das Modell erhebt diese Abgabe für ein Mitglied, das seine Berufstätigkeit endgültig aufgibt, bis zur vorgezogenen Altersgrenze und liest die Satzung so, dass ein Mitglied jenseits davon Anspruch auf eine volle Rente hat, gemindert für die Monate vor der Altersgrenze; diese Lesart wurde nicht mit der Versorgungsanstalt geklärt. Für ein Mitglied, das weiter praktiziert und vor der Altersgrenze keinen Anspruch auf eine volle Rente hat, erhebt es die Abgabe bis zur Altersgrenze. Ein hinterbliebener Ehegatte erhält {value baevWidowQ}[] der Rente, in jedem Alter und ohne Einkommensanrechnung (das Modell legt dabei die für ihren Beginn geminderte oder erhöhte Rente zugrunde, eine Annahme: Die Satzung spricht von der Summe der Jahresleistungszahlen), sowie ein Sterbegeld von {value deathGrantQ}[] Monatsrenten. Die Rente wird wie eine gesetzliche besteuert, mit dem Besteuerungsanteil des Jahres ihres Beginns, und die Abgabe ist wie ein gesetzlicher Beitrag abziehbar. Ein privat krankenversichertes Mitglied, wie es viele Ärzte sind, zahlt eine Prämie, die nicht von der Rente abhängt, und erhält keinen Zuschuss dazu; in beiden Systemen ist die Prämie für die Basisabsicherung vom zu versteuernden Einkommen abziehbar, bei der gesetzlichen Rente abzüglich des steuerfreien Beitragszuschusses (§ 10 Abs. 1 Nr. 3 EStG); in der gesetzlichen Krankenversicherung zahlt ein Mitglied auf die Rente allein den vollen Beitrag, und die Krankenversicherung der Rentner (KVdR) steht nur denen offen, die eine gesetzliche Rente beziehen und in der zweiten Hälfte ihres Erwerbslebens zu neun Zehnteln versichert waren (§ 5 Abs. 1 Nr. 11 SGB V).

Die Versorgungsanstalt setzt den Punktwert jedes Jahr nach ihrem Jahresabschluss fest, für laufende Renten und Anwartschaften gleichermaßen, und sagt keine Dynamisierung zu. Er stieg von {value point2000Q}[] im Jahr 2000 auf {value point2025Q}[] im Jahr 2025, um {value pointNominalQ}[] im Jahr, während die Verbraucherpreise um {value priceGrowthQ}[] im Jahr stiegen: Real veränderte er sich um {value pointRealQ}[] im Jahr. Der Rechner übernimmt das als Voreinstellung für die Zukunft, eine Annahme, die der Leser ändern kann; für den gesetzlichen Rentenwert ist voreingestellt, dass er den Löhnen folgt, {value indexationText}[] im Jahr über den Preisen, und dem projizierten Rentenniveau. Die beiden Voreinstellungen sind nicht gleichartig, die eine eine Rückschau, die andere eine Vorausberechnung; der Vergleich unten rechnet beide Systeme auch unter gleichen Annahmen.

Das zweite Beispiel ist ein Arzt, {value doctorText}[]. Unterhalb des {value levyKinkQ}[]-Fachen der Beitragsbemessungsgrenze ist die Abgabe eines Angestellten der gesetzliche Beitrag; der Arzt zahlt also in beide Systeme dasselbe: im Erwartungswert {value sameContributions}[], in Euro von 2026, einschließlich des Arbeitgeberanteils. In der Versorgungsanstalt erwirbt er damit {value doctorPointsQ}[] Jahresleistungszahlen. Die gesetzliche Rente könnte frühestens mit {value grvEarliestDoctor}[] beginnen, wenn die {value longWaitingQ}[] Jahre erreicht sind; die der Versorgungsanstalt ab {value baevEarlyQ}[], mit {value baevGross62}[] im Monat. Ab {value baevNormalQ}[] zahlt die Versorgungsanstalt {value baevGross67}[] brutto im Monat, {value grossCompare67}[] als die {value grvGross67}[] der gesetzlichen Rente, und netto {value baevNet67}[] gegenüber {value grvNet67}[]; ab {value latestAgeQ}[] sind es {value baevGross70}[]. Was die Renten wert sind, hängt davon ab, wie jede nach dem Beginn wächst, und die Voreinstellungen des Rechners schreiben die beiden Systeme verschieden fort: den Punktwert nach seiner Vergangenheit, mit einer Veränderung von {value pointRealQ}[] im Jahr gegenüber den Preisen wie von {value historyFromQ}[] bis {value historyToQ}[], und den Rentenwert nach seiner Vorausberechnung, den Löhnen folgend, {value indexationText}[] im Jahr über den Preisen, multipliziert mit dem projizierten Rentenniveau. Bei dieser voreingestellten Kombination betragen die erwarteten Renten, eigene und Hinterbliebenenrente, {value baevLifetime67}[] gegenüber {value grvLifetime67}[] (in der Versorgungsanstalt {value lifetimeCompare67}[]), mit einem heutigen Wert von {value baevWealth67}[] und {value grvWealth67}[]. Die Rendite auf den eigenen Anteil des Arztes beträgt {value baevReturn67}[] im Jahr gegenüber {value grvReturn67}[], in der Versorgungsanstalt {value returnCompare67}[]; nach Steuern {value baevReturnNet67}[] und {value grvReturnNet67}[]; auf den Gesamtbeitrag {value baevReturnFull67}[] und {value grvReturnFull67}[]. Seinen eigenen Anteil an den Beiträgen erhält der Arzt in der Versorgungsanstalt bis zum Alter von {value baevBreakEven67}[] zurück, in der gesetzlichen Rente bis zum Alter von {value grvBreakEven67}[]. In der Versorgungsanstalt ist die Rendite auf den eigenen Anteil bei einem Beginn mit {value baevBestStart}[] am höchsten.

:::figure comparisonTable
Der Arzt des Beispiels in beiden Systemen bei vier Rentenbeginnen: die Monatsrente bei Rentenbeginn, brutto und netto, in Euro von 2026; die erwarteten Renten, eigene und Hinterbliebenenrente, ohne Abzinsung, und ihr Barwert; das Alter, bis zu dem die bezogenen Renten den eigenen Anteil des Arztes an den Beiträgen erreichen; und die internen Zinsfüße. Die gesetzliche Rente kann nicht mit 62 beginnen. Die letzten sechs Zeilen zeigen den Arzt mit 67 unter drei Kombinationen von Annahmen: jedes System nach seiner eigenen Entwicklung von 2000 bis 2025, beide mit den Preisen und beide mit den Löhnen. Diese letzte Kombination ist nicht ganz symmetrisch: Der Punktwert folgt allein den Löhnen, der Rentenwert den Löhnen, multipliziert mit dem projizierten Rentenniveau, das sinkt; sie wirkt also zulasten der gesetzlichen Rente.
:::

:::figure comparisonReturns
Die Rendite des Arztes auf den eigenen Anteil an den Beiträgen, brutto, nach dem Alter bei Rentenbeginn, in beiden Systemen unter drei Kombinationen von Annahmen: jedes nach seiner eigenen Entwicklung von 2000 bis 2025, beide mit den Preisen und beide mit den Löhnen. Diese letzte Kombination ist nicht ganz symmetrisch: Der Punktwert folgt allein den Löhnen, der Rentenwert den Löhnen, multipliziert mit dem projizierten Rentenniveau, das sinkt; sie wirkt also zulasten der gesetzlichen Rente. Die Renditen nach Steuern stehen in der Tabelle.
:::

:::figure comparisonSums
Die erwarteten Renten des Arztes, eigene und Hinterbliebenenrente, nach dem Alter bei Rentenbeginn, ohne Abzinsung summiert und als Barwert, in beiden Systemen.
:::

Die voreingestellte Kombination vergleicht nicht Gleiches mit Gleichem. In denselben Jahren folgte auch der Rentenwert nicht den Löhnen: Er stieg von {value rentenwert2000Q}[] (48,58 DM) im Juli 2000 auf {value rentenwert2025Q}[] im Juli 2025, um {value rentenwertNominalQ}[] im Jahr oder {value rentenwertRealQ}[] im Jahr über den Preisen, gegenüber {value pointRealFineQ}[] beim Punktwert. Schreibt man jedes System nach seiner eigenen Entwicklung von {value historyFromQ}[] bis {value historyToQ}[] fort, beträgt die Rendite des Arztes auf den eigenen Anteil {value baevReturn67}[] in der Versorgungsanstalt und {value grvReturnOwn67}[] in der gesetzlichen Rente: Die Renditen liegen {value ownRecordWords}[], und die erwarteten Renten betragen {value baevLifetime67}[] gegenüber {value grvLifetimeOwn67}[]. Halten beide mit den Preisen Schritt, sind es {value baevReturnFlat67}[] gegenüber {value grvReturnPrices67}[], die Renditen liegen {value pricesWords}[], und die erwarteten Renten der Versorgungsanstalt betragen {value baevLifetimeFlat67}[]; folgen beide den Löhnen, {value baevReturnWages67}[] gegenüber {value grvReturn67}[], die Renditen liegen {value wagesWords}[]. Diese letzte Kombination ist nicht ganz symmetrisch: Der Punktwert folgt allein den Löhnen, der Rentenwert dagegen, wie voreingestellt, den Löhnen, multipliziert mit dem projizierten Rentenniveau, das sinkt. Die Asymmetrie wirkt zulasten der gesetzlichen Rente. Die letzten Zeilen der Tabelle geben die drei Kombinationen bei einem Rentenbeginn mit {value baevNormalQ}[] wieder, die Abbildung nach dem Rentenbeginn; die Wahl für die gesetzliche Rente findet sich im Rechner unter den Annahmen. Das Vorzeichen des Vergleichs hängt also davon ab, wie die Annahmen der beiden Systeme kombiniert werden, nicht vom Punktwert allein. Die Entwicklung hängt auch vom Zeitfenster ab: Mit der Erhöhung im Juli 2026 wuchs der Punktwert von {value historyFromQ}[] bis 2026 um {value pointNominal2026Q}[] im Jahr, gegenüber {value pointNominalFineQ}[] bis {value historyToQ}[], und die Berichte der Versorgungsanstalt nennen keine jährlichen Veränderungen vor 2000. Keiner dieser Verläufe ist eine Prognose. Vier Unterschiede zwischen den Systemen stecken nicht in diesen Zahlen und wirken in verschiedene Richtungen:

1. *Das Sterblichkeitskollektiv.* Beide werden mit den Sterbetafeln der Gesamtbevölkerung berechnet. Ärzte leben, wie andere mit langer Ausbildung und hohem Einkommen, wahrscheinlich länger als der Durchschnitt, doch das Modell hat keine eigene Tafel für sie. Die Versorgungsanstalt kalkuliert ihre Renten mit Tafeln für die Mitglieder berufsständischer Versorgungswerke, den berufsständischen Richttafeln von Heubeck ({value mortalityTable}[]), sodass ihr Punktwert bereits auf langlebige Mitglieder ausgelegt ist; zum Kollektiv der gesetzlichen Rente gehören auch diejenigen, die früh sterben und deren Beiträge die Renten der Langlebigen bezahlen, sodass eine langlebige Gruppe darin gewinnt. Ein längeres Leben erhöht beide Renditen etwa gleich stark und lässt den Abstand nahezu unverändert: Mit der Sterbetafel der Frauen als Ersatz für eine langlebigere Gruppe, wie sie der Schalter „Frau“ des Rechners zeigt, beträgt die Rendite des Arztes {value baevReturnWoman67}[] in der Versorgungsanstalt und {value grvReturnWoman67}[] in der gesetzlichen Rente, und der Abstand verschiebt sich um {value longerLivesGap}[].
2. *Die Finanzierung.* Die gesetzliche Rente wird im Umlageverfahren aus den Beiträgen des jeweiligen Jahres gezahlt. Die Versorgungsanstalt finanziert sich im offenen Deckungsplanverfahren: Sie hält einen Deckungsstock, Ende 2025 {value reserveQ}[], bei Abgaben von {value leviesQ}[] und Leistungen von {value benefitsQ}[] in diesem Jahr, und berechnet den Punktwert so, dass Abgaben und Deckungsstock mit einem Rechnungszins von {value technicalRateQ}[] die Leistungen decken; dennoch speist sich der Punktwert zu mehr als {value payAsYouGoQ}[] aus den Abgaben späterer Mitglieder. Ihre Renten hängen von der Rendite des Deckungsstocks und von neuen Mitgliedern ab, die der gesetzlichen Rente von den Löhnen und der Zahl der Beitragszahler.
3. *Die Anpassung.* Der gesetzliche Rentenwert folgt kraft Gesetzes den Löhnen, gedämpft durch den Nachhaltigkeitsfaktor; der Punktwert folgt dem Jahresabschluss der Versorgungsanstalt. Von {value historyFromQ}[] bis {value historyToQ}[] blieb der Punktwert hinter den Preisen zurück, während der Rentenwert mit ihnen ungefähr Schritt hielt. Eine Änderung der Satzung kann auch laufende Renten erhöhen oder senken.
4. *Die Leistungen.* Die Versorgungsanstalt zahlt Hinterbliebenen {value baevWidowQ}[] ohne Einkommensanrechnung, die gesetzliche Rente {value widowShareQ}[] abzüglich {value offsetQ}[] des Einkommens des Hinterbliebenen oberhalb eines Freibetrags; für einen Arzt, dessen Ehegatte eine eigene Rente hat, spricht das für die Versorgungsanstalt, ebenso ihr Kinderzuschlag von {value kinderzuschlagQ}[] der Rente für jedes Kind unter 18 oder, in Ausbildung, unter 25 Jahren (§ 25a, § 28 Abs. 2 der Satzung), den die gesetzliche Rente nicht zahlt und das Modell außer Acht lässt. Ihre Berufsunfähigkeitsrente fragt, ob man als Arzt arbeiten kann, die gesetzliche Rente, ob man überhaupt arbeiten kann; das Modell lässt beide außer Acht. Die gesetzliche Rentenversicherung trägt die Hälfte des Krankenversicherungsbeitrags eines Rentners oder zahlt einen Zuschuss zu einer privaten Krankenversicherung; die Versorgungsanstalt zahlt keines von beiden.

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Für das Beispiel, einen Mann, {value exampleText}[], beträgt die Monatsrente brutto {value gross63}[], wenn sie mit {value earliestAgeQ}[] beginnt, und {value gross70}[] bei Beginn mit {value latestAgeQ}[]; nach Krankenversicherung und Steuern {value net63}[] und {value net67}[] bei Beginn mit {value earliestAgeQ}[] und mit {value regularAge}[]. Seine erwarteten Renten sind am höchsten, wenn er mit {value bestLifetimeStart}[] in Rente geht, und ebenso seine Rendite (bei {value bestReturnStart}[]); ein späterer Beginn erhöht die Monatsrente, für einen Mann mit der durchschnittlichen Lebenserwartung seines Jahrgangs aber nicht das, was er insgesamt erhält. Seine Rendite auf den eigenen Anteil an den Beiträgen beträgt etwa {value returnEmployee67}[] im Jahr über der Preisentwicklung, auf den Gesamtbeitrag {value returnFull67}[], bei dem vom Modell angenommenen Lohnwachstum von {value indexationQ}[] im Jahr und der Vorausberechnung der Bundesregierung für Beitragssatz und Rentenniveau. Das sind die Zahlen seines Jahrgangs; für jüngere Jahrgänge, deren Renten über den Zeitraum der Vorausberechnung hinaus gezahlt werden, sind die Renditen des Modells Obergrenzen.

Für den Arzt des zweiten Beispiels ergeben dieselben Beiträge in der Versorgungsanstalt zu Beginn eine {value higherAtStart}[] Monatsrente ({value baevGross67}[] gegenüber {value grvGross67}[] ab {value baevNormalQ}[]). Welches System über das ganze Leben mehr zahlt, hängt davon ab, welches Wachstum man für jedes nach 2026 annimmt und wie die Annahmen der beiden kombiniert werden. Schreibt man jedes System nach seiner eigenen Entwicklung von {value historyFromQ}[] bis {value historyToQ}[] fort, liegen die Renditen auf den eigenen Anteil {value ownRecordWords}[] ({value baevReturn67}[] und {value grvReturnOwn67}[]); halten beide mit den Preisen Schritt, betragen sie {value baevReturnFlat67}[] und {value grvReturnPrices67}[], und folgen beide den Löhnen, {value baevReturnWages67}[] und {value grvReturn67}[], wobei der Rentenwert zusätzlich den projizierten Rückgang des Rentenniveaus trägt, der zulasten der gesetzlichen Rente wirkt. Die Voreinstellung des Rechners schreibt den Punktwert nach seiner Vergangenheit fort, den Rentenwert nach der Vorausberechnung; bei dieser Kombination, die nicht Gleiches mit Gleichem vergleicht, betragen die Renditen {value baevReturn67}[] und {value grvReturn67}[] und liegen damit {value defaultWords}[], und die Versorgungsanstalt zahlt im Erwartungswert insgesamt {value lifetimeCompare67}[]. Über diese Verläufe hinaus hängt der Vergleich davon ab, was das Modell außer Acht lässt: ein längeres Leben, das beide Renditen etwa gleich stark erhöht; die Hinterbliebenenrente ohne Einkommensanrechnung und den Kinderzuschlag, die für die Versorgungsanstalt sprechen; und die unterschiedliche Finanzierung. Ein Arzt kann in der Regel nicht zwischen ihnen wählen.

Ebenso wichtig ist, was der Rechner nicht leistet:

1. Er ist keine Beratung im Einzelfall. Die Rente einer Person setzt die Deutsche Rentenversicherung anhand des Versicherungskontos fest; maßgeblich sind die Renteninformation und die Rentenauskunft, und ihre Beratungsstellen beantworten Fragen zum eigenen Fall. Die Entgeltpunkte des Modells beruhen auf einem stilisierten Erwerbsleben mit jedes Jahr demselben Vielfachen des Durchschnitts. Es rechnet ohne die gesetzlichen Rundungsschritte (Entgeltpunkte und Faktoren auf vier Dezimalstellen, § 121 SGB VI, Beträge auf Cent, § 123 SGB VI), sodass seine „Bruttorente im Monat“ dem Betrag, den die Deutsche Rentenversicherung zahlt, nahekommt, ihm aber nicht gleicht. Für die Versorgungsanstalt ist deren jährliche Mitteilung über die Anwartschaften maßgeblich.
2. Die Lebenserwartung ist der Durchschnitt eines Jahrgangs und Geschlechts. Gesundheit, Bildung, Einkommen und Beruf lassen sie von Person zu Person verschieden ausfallen, und mit ihr die Rendite. Für die Hinterbliebenenrenten wird angenommen, dass die Ehegatten unabhängig voneinander sterben. Die Mitglieder der Versorgungsanstalt werden mit denselben Sterbetafeln der Gesamtbevölkerung beschrieben, obwohl Ärzte wahrscheinlich länger leben und die Versorgungsanstalt ihre Renten mit Tafeln für die Mitglieder berufsständischer Versorgungswerke kalkuliert; ein längeres Leben erhöht beide Renditen etwa gleich stark.
3. Das Modell nimmt die Regeln von 2026 als dauerhaft an: den Steuertarif (von dem angenommen wird, dass er mit den Preisen steigt) und die Regeln für den Rentenbeginn und für Hinterbliebene. Beitragssatz und Rentenniveau folgen der Vorausberechnung der Bundesregierung bis 2040 und behalten danach ihre Werte von 2040, was die Rendite für Renten, die lange nach 2040 gezahlt werden, überzeichnet. Der Rentenwert des Modells ist der Lohn, multipliziert mit dem Verhältnis des projizierten Rentenniveaus zu seinem Wert von 2026; das Rentenniveau wird aber an Löhnen und Renten nach Abzug der Sozialversicherungsbeiträge gemessen, und wenn der Arbeitnehmeranteil am Rentenversicherungsbeitrag steigt, bleiben die Nettolöhne hinter den Bruttolöhnen zurück, sodass dies die Renten von 2040 um etwa {value netLevelOverstatement}[] überzeichnet, in dieselbe Richtung. Gesetze, die noch nicht im Bundesgesetzblatt verkündet sind, bleiben außer Acht: die für 2027 vorgeschlagene Einkommensteuerreform und das Pflegeneuordnungsgesetz, das der Bundestag beschlossen und der Bundesrat im Dezember 2026 hat passieren lassen, das aber noch nicht verkündet ist. Es erhöht den Zuschlag für Kinderlose ab 2027 auf {value childlessNewQ}[], was der Rente des Beispiels weitere {value childlessNewEffect}[] im Monat nehmen würde. Die Vergangenheit wird mit dem Tarif von 2026 in Euro von 2026 besteuert, und Beiträge vor 2005 werden ohne Steuerentlastung gerechnet, eine Näherung an die alten Höchstbeträge.
4. Der Punktwert der Versorgungsanstalt nach 2026 ist eine Annahme, voreingestellt sein reales Wachstum von {value historyFromQ}[] bis {value historyToQ}[]; die Versorgungsanstalt sagt keines zu, und die Satzung in der Fassung vom 1. Januar 2021 wird als geltend angenommen, was die Berichte der Versorgungsanstalt bis 2025 bestätigen und was sich im Staatsanzeiger für 2026 nicht prüfen ließ. Die Abgabe wird aus dem Einkommen desselben Jahres berechnet, nicht aus dem des vorletzten Jahres (§ 23 Abs. 1), was für den angestellten Arzt des Beispiels nichts ändert, dessen Abgabe der gesetzliche Beitrag des Jahres ist. Für ein Mitglied, dessen Abgabe {value levyRateQ}[] des Einkommens beträgt, insbesondere ein selbständiges, setzt die Satzung die Abgabe auf das Einkommen von zwei Jahren zuvor ins Verhältnis zur Durchschnittsabgabe des laufenden Jahres, sodass die Jahresleistungszahlen und die Monatsrente bei gleichem Einkommen um etwa {value yearBeforeLastQ}[] niedriger sind als im Modell, beim voreingestellten Wachstum von Löhnen und Preisen; die Abgabe ist um ebenso viel niedriger und die Rendite etwa gleich. Der Faktor der Durchschnittsabgabe aus der Satzung von 2021 wird auf jedes vergangene Jahr angewandt; er stimmt mit den Beträgen überein, die die Versorgungsanstalt für 2014, 2017 und 2019 veröffentlicht hat, doch nicht jedes frühere Jahr ließ sich prüfen.
5. Außer Acht bleiben Renten wegen verminderter Erwerbsfähigkeit, Waisenrenten, Hinterbliebenenrenten nach einem Tod vor Rentenbeginn, die Grundrente, eine Wiederheirat sowie andere Einkünfte als Renten bei den Steuern und in einer freiwilligen Krankenversicherung. Die Entgeltpunkte für Kindererziehung werden an der Beitragsbemessungsgrenze gekappt, unter der Annahme, dass der Elternteil während der Erziehung das angegebene Vielfache verdient hat. Das Alter, ab dem ein Hinterbliebener ohne Kind unter 18 die große Witwenrente erhält, wird für alle Jahre mit 47 angesetzt, seinem Wert für Todesfälle ab 2029. Steuer und Krankenversicherung eines Ehegatten werden wie die der Person angesetzt. Bei der Versorgungsanstalt lässt das Modell außer Acht: die Berufsunfähigkeitsrente, Waisenrenten und den Kinderzuschlag, freiwillige Mehrzahlungen, Teilrenten (einen Beginn vor der Altersgrenze ohne Aufgabe der Berufstätigkeit lehnt es ab), die Öffnungsklausel der Einkommensteuer (§ 22 Nr. 1 Satz 3 Buchstabe a Doppelbuchstabe bb Satz 2 EStG), die den Teil einer Rente, der auf mindestens zehn Jahre vor 2005 über dem gesetzlichen Höchstbeitrag gezahlten Abgaben beruht, mit dem niedrigeren Ertragsanteil besteuert und daher selbständige Ärzte mit hohem Einkommen betrifft, sowie die Kürzung der Hinterbliebenenrente für einen mehr als 15 Jahre jüngeren Ehegatten ohne gemeinsames Kind. Es erhebt die ermäßigte Abgabe zwischen dem Ende der Tätigkeit und der vorgezogenen Altersgrenze und danach keine, nach seiner Lesart von § 22 (ohne den Antrag wäre die Mindestabgabe geschuldet); es setzt die Hinterbliebenenrente mit {value baevWidowQ}[] der für ihren Beginn geminderten oder erhöhten Rente an; und es nimmt an, dass die Ehe vor Rentenbeginn geschlossen wurde, da eine später geschlossene keine Hinterbliebenenrente begründet. Eine private Prämie gilt als reine Basisabsicherung und als voll abziehbar; die Prämie des Ehegatten bleibt außer Acht.
6. Die Rendite vergleicht erwartete Ein- und Auszahlungen für jemanden, der heute lebt, wobei die bereits gezahlten Beiträge als gezahlt zählen. Sie bewertet weder den Versicherungsschutz, den das System gegen ein langes Leben, Invalidität und den Tod eines Ehegatten bietet, noch das Risiko, dass sich das Recht ändert.
7. Die Modelle sind einmal geschrieben und werden zweimal ausgewertet: in Lean für diesen Text und im Browser für den Rechner, mit daraus erzeugtem TypeScript. Tests prüfen, dass beide dieselben Zahlen ergeben.
:::::::

def Polity.Analyses.PensionCalculator.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "The statutory pension by the age it starts" =>
%%%
slug := "pension-calculator"
date := "2026-12-26"
summary := "What the statutory pension pays, gross and net, and what it is worth in expectation, depending on when it starts: a calculator for one person, with a worked example, and the same for a doctor in the Versorgungsanstalt of Baden-Württemberg, side by side."
tags := #["pensions", "Germany", "calculator"]
buildsOn := #["pensions"]
%%%

This analysis asks, for one person in Germany, how the statutory pension and what it is worth depend on the age at which it starts: what it pays a month, gross and net of health insurance and tax, how much it pays in expectation over the rest of a life, and the return it earns on the contributions. The calculator below answers this for a person the reader describes; the text works through one example, a man {value exampleText}[]. Everything is computed by the {model "pension-calculator"}[model of the statutory pension of one person], under the law as it stands at the end of 2026, in euros of 2026. Because it applies that law, the calculator covers people born in {value firstBirthYearQ}[] or later, whose pension starts in 2026 or later; pensions that started earlier were set under earlier law. The analysis {analysis "pensions"}[Pensions across countries] asks what a contribution earns for a whole country; this one asks it for a person. A last section asks the same for a doctor in the professional pension scheme of Baden-Württemberg, which takes the place of the statutory pension for doctors, and compares the two.

:::figure calculator
The calculator: the inputs on the left, the results for the chosen start on the right, and below them the return and the expected pensions for every start from the earliest allowed to the latest. The table under the figure gives the worked example of the text.
:::

# How the pension is computed

A pension a month is the number of earnings points times the access factor times the Rentenwert, which is {value pensionValueQ}[] a month from July 2026. A year's contributions on the average earnings of all insured give one earnings point; on more, up to the contribution ceiling, more. Raising a child gives {value childPointsQ}[] points to one parent, for children born before 1992 too from 2027, but only as far as they and the earnings of the same years stay below the contribution ceiling: a parent who earns near the ceiling while raising a child gets fewer.

The pension can start at the Regelaltersgrenze, which for the example is {value regularAge}[], or from {value earliestAgeQ}[] after 35 years of contributions. Each month before the Regelaltersgrenze lowers the access factor by {value earlyDeductionQ}[], for good; each month after it raises it by {value lateIncreaseQ}[]. After 45 years the deductions fall away from an earlier age, {value longServiceAgeQ}[] for the example. So the example, with 45 years by {value earliestAgeQ}[], has an access factor of {value factor63}[] if the pension starts then, none below one from {value longServiceAgeQ}[], and {value factor70}[] at {value latestAgeQ}[]. Starting at {value earliestAgeQ}[], the pension is {value gross63}[] a month, at {value longServiceAgeQ}[] {value gross65}[], at {value regularAge}[] {value gross67}[] and at {value latestAgeQ}[] {value gross70}[]. These amounts are in euros of 2026, and grow with the Rentenwert until the start.

The Rentenwert and the contribution rate of the future are not set yet. The law sets the rate each year so that the reserve stays within its bounds (§ 158 SGB VI), and the Rentenwert with wages, but held to a pension level of at least {value holdLevelQ}[] until {value holdLineEndQ}[] and after that slowed by the sustainability factor when there are more pensioners per contributor (§§ 68, 255e SGB VI). The model follows the government's projection of what these rules give, in the middle variant of the Rentenversicherungsbericht 2026: the rate rises from {value rate2026Q}[] to {value rate2028Q}[] in 2028 and {value rate2040Q}[] in 2040, and the pension level falls after {value holdLineEndQ}[] to {value level2040Q}[] in 2040. The projection ends in 2040, and the model holds both at their values of 2040 after it. Wages are assumed to rise {value indexationQ}[] a year faster than prices, and the Rentenwert with them, times the change of the pension level.

If the person dies, a spouse gets {value widowShareQ}[] of the pension (less, and for two years only, if younger than {value widowAgeQ}[]), less {value offsetQ}[] of the spouse's own income above an allowance. For a marriage before {value oldLawMarriageQ}[] in which one spouse was born before {value oldLawBirthQ}[], the old law applies: {value oldWidowShareQ}[], and the smaller pension of a younger spouse without a time limit; the calculator asks for it.

# From gross to net

A pensioner in the statutory health insurance pays half its contribution, {value healthShareQ}[] of the pension at the average additional contribution, and the whole care contribution, {value careRateQ}[] plus {value childlessQ}[] for the childless. The pension insurance pays the other half of the health contribution; for a private insurance it pays a subsidy instead.

Of a pension starting in {value startYearQ}[], the year the example reaches the Regelaltersgrenze, {value taxableShareQ}[] is taxable; the rest is fixed in euros, so that its share falls as the pension rises and as prices rise. The tax is that of 2026: the model assumes the tariff rises with prices. The employer's half of the contributions is not taxed as wages, and the employee's half is deductible from taxable income, in full only since 2023: from 2005 to 2022 a share rising from {value deductible2005Q}[] to {value deductible2022Q}[] of it (§ 10 Abs. 3 EStG), and before 2005 little, since the old caps on deductible insurance contributions were mostly taken up by health, care and unemployment insurance. The model counts no relief before 2005, an approximation, and the share of each year after it, when it computes the return after tax. For the example, the net pension is {value net63}[] a month if it starts at {value earliestAgeQ}[] and {value net67}[] at {value regularAge}[].

# What a pension is worth

A pension is paid for as long as one lives, so what it is worth depends on how long that is. The model weights each year's pension by the probability of being alive in it, from the cohort life tables of the Federal Statistical Office for the person's birth year and sex, given that the person is alive today. For the example, a pension from {value regularAge}[] is paid for {value years67}[] in expectation, and from {value latestAgeQ}[] for {value years70}[].

Summed over these years, the example's expected pensions are {value lifetime67}[] gross and {value lifetimeNet67}[] net if the pension starts at {value regularAge}[], in euros of 2026, without discounting. Starting at {value longServiceAgeQ}[], they are {value lifetime65}[]; at {value latestAgeQ}[], {value lifetime70}[]. Of all starts from {value earliestAgeQ}[] to {value latestAgeQ}[], the expected sum is highest at {value bestLifetimeStart}[]. Discounted at {value discountQ}[] a year above prices, the pensions from {value regularAge}[] are worth {value wealth67}[] today.

The return is the rate at which the expected pensions are worth as much as the expected contributions: the internal rate of return, above prices. It depends on what counts as the contribution. The employee pays {value employeeRateQ}[] of the wage; the employer pays as much again, and the total is {value contributionRateQ}[]. Seen from the employee's payslip, only the employee's half is paid. Seen as part of what the job costs the employer, the whole contribution is. The calculator shows both. For the example starting at {value regularAge}[], the return on the employee's half is {value returnEmployee67}[] a year before tax and {value returnEmployeeNet67}[] after; on the whole contribution, {value returnFull67}[] and {value returnFullNet67}[]. After tax the return is {value afterTaxComparison}[]. The return is that of a man alive today: the contributions he has paid count as paid, and the pensions are weighted by his chance of living from today, not from the start of his working life; it is not the return his cohort could expect at 18. A man who lives long enough gets his own half back by {value breakEven67}[] and the whole contribution by {value breakEvenFull67}[], in euros of 2026 and without discounting.

:::figure returnsByStart
The internal rate of return of the example by the age the pension starts, above prices, for the employee's half and for the whole contribution, before and after tax and health insurance; and the return on the employee's half for a woman with the same working life.
:::

The example's return on his half is highest if the pension starts at {value bestReturnStart}[], the earliest age without deductions. Starting earlier costs {value earlyDeductionQ}[] a month for life; starting later gains {value lateIncreaseQ}[] a month, but for a man of this cohort the extra does not make up for the years forgone. Working on past the Regelaltersgrenze has become more attractive in another way: since 2026, wages of up to {value aktivrenteQ}[] a year earned after it are free of income tax (the Aktivrente), whether or not the pension has started. That changes what working longer pays, not the pension, and the calculator, which models the pension only, leaves it out.

:::figure sumsByStart
The expected pensions of the example, own and a survivor's, by the age the pension starts: summed, gross and net, and their value today, gross.
:::

# Women, spouses and the assumptions

Women live longer: a woman with the example's working life draws a pension from {value regularAge}[] for {value years67Woman}[] in expectation, and her return on the employee's half is {value returnWoman67}[] ({value returnFullWoman67}[] on the whole contribution). Her return is highest at {value bestReturnStartWoman}[]. The life tables are averages of a whole cohort: people with more education and income live longer than the average, others shorter, and the return differs accordingly.

A spouse adds the survivor's pension. Married to {value coupleText}[], the example's expected pensions, his own and hers after his death, are {value lifetimeCouple67}[] from {value regularAge}[], and the return on his half {value returnCouple67}[].

The return on the whole contribution depends on how fast wages and pensions grow, which the model assumes. With no real growth it is {value returnFullSlow}[]; with growth of {value fastGrowthQ}[] a year, {value returnFullFast}[].

It also depends on the projection of the rate and the pension level. For the example, whose pension starts in {value startYearHoldLineQ}[], the last year of the hold line, the return on his half is {value returnEmployee67Fine}[] under the projection, and {value returnEmployeeFrozen67}[] if the law of 2026 were held fixed, with the rate of 2026 and a Rentenwert that follows wages for ever, which no law provides; on the whole contribution {value returnFull67Fine}[] against {value returnFullFrozen67}[]. For a man born in 1990 who works from 22 for 45 years, the return on his half is {value returnYoung}[] under the projection ({value returnYoungFrozen}[] with the law of 2026 held fixed), {value youngComparison}[] the example's; on the whole contribution {value returnFullYoung}[] ({value returnFullYoungFrozen}[]). His pension is paid almost entirely after 2040, where the projection ends and the model holds the rate and level of 2040, while the population keeps ageing. For pensions that start after {value holdLineEndQ}[] the returns shown are therefore an upper bound, and the calculator says so.

:::figure exampleTable
The worked example at four starts: the pension a month at the start, gross and net, in euros of 2026; the expected years of drawing it; the expected sum of pensions, own and a survivor's, undiscounted; its value today; and the internal rates of return.
:::

# A physician in the Versorgungsanstalt

Physicians, dentists and veterinarians who practise in Baden-Württemberg are members of the {model "pension-calculator-baev"}[Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte] in Tübingen by law, as members of their chamber (§ 7 Abs. 1 of the Gesetz über die Versorgungsanstalt). Employed members are exempted, on application, from the statutory pension for that work (§ 6 Abs. 1 Nr. 1 SGB VI); without the exemption they would pay into both. The self-employed are not in the statutory pension at all. So a doctor usually does not choose between the two schemes; the comparison below asks what the same money buys in each, not which to join. The calculator above computes both: choose the scheme, or both side by side, at the top of its inputs.

The scheme had {value membersQ}[] active members and {value recipientsQ}[] recipients of benefits at the end of 2025. It takes a levy of {value levyRateQ}[] of the income from the profession; an employed member pays at least what the statutory pension would charge, of which the employer pays half (§ 172a SGB VI). Each year's levy is set against the Durchschnittsabgabe, {value averageLevyFactorQ}[] times the statutory contribution ceiling: {value averageLevy2026}[] in 2026, with the ceiling of {value ceilingQ}[]. The levy over it is the year's Jahresleistungszahl, between {value minLevyQ}[] and {value maxLevyQ}[]; the statutory maximum contribution gives {value jlz2026Q}[] in 2026 (the scheme published {value jlz2019Q}[] for 2019, which the model reproduces), and {value jlz2040Q}[] in 2040 if the statutory rate rises as projected. An employee's levy is {value levyRateQ}[] of the whole income only above {value levyKinkQ}[] times the ceiling, and a self-employed member's levy reaches the Höchstabgabe at {value hoechstEarningsQ}[] times the average earnings in 2026; in the Versorgungsanstalt the calculator's earnings reach that far. A point earned at 30 counts as much as one earned at 60: there is no conversion by age.

The pension a month is the sum of the Jahresleistungszahlen times the Punktwert, {value pointValueQ}[] from July 2026. It starts at the Altersgrenze, {value baevNormalQ}[] for those born from 1961, without a waiting period, or from {value baevEarlyQ}[]: each month before the Altersgrenze cuts it by {value quitDeductionQ}[] for a member who gives up practising for good, which a full pension before it requires; a member who goes on practising can draw before it only a partial pension of 30, 50 or 70 % (§ 25 Abs. 7), cut by {value practiceDeductionQ}[] a month, which the calculator does not compute. Each month after the Altersgrenze raises the pension by {value baevLateQ}[], with no upper age. Levies are owed as long as no full pension can be claimed (§ 22 Abs. 1, 3): a member who has stopped work before the start pays, on application, {value reducedLevyQ}[] of the Durchschnittsabgabe (§ 23 Abs. 3), and earns its Jahresleistungszahl. The model charges it up to the vorgezogene Altersgrenze for a member who gives up practising for good, reading the Satzung as giving a member past it a claim to a full pension, cut for the months before the Altersgrenze; this reading was not checked with the scheme. For a member who goes on practising, who has no claim to a full pension before the Altersgrenze, it charges the levy up to the Altersgrenze. A surviving spouse gets {value baevWidowQ}[] of the pension, at any age and without an income test (the model takes the pension as cut or raised for its start, an assumption: the Satzung speaks of the sum of the Jahresleistungszahlen), and a death grant of {value deathGrantQ}[] monthly pensions. The pension is taxed like a statutory one, at the taxable share of the year it starts, and the levy is deductible like a statutory contribution. A privately insured member, as many doctors are, pays a premium that does not depend on the pension and gets no subsidy towards it; in both schemes the premium for basic cover is deductible from the taxable income, in the statutory pension less its tax-free subsidy (§ 10 Abs. 1 Nr. 3 EStG); in the statutory health insurance a member pays the whole contribution on the pension alone, and the compulsory insurance of pensioners (KVdR) is open only to those with a statutory pension and nine tenths of the second half of their working life insured (§ 5 Abs. 1 Nr. 11 SGB V).

The scheme sets the Punktwert each year from its accounts, for pensions in payment and entitlements alike, and promises no indexation. It rose from {value point2000Q}[] in 2000 to {value point2025Q}[] in 2025, {value pointNominalQ}[] a year, while consumer prices rose {value priceGrowthQ}[] a year: in real terms it changed by {value pointRealQ}[] a year. The calculator takes that as the default for the future, an assumption the reader can change; the statutory Rentenwert is assumed by default to follow wages, {value indexationText}[] a year above prices, and the projected pension level. The two defaults are not alike, one a record and the other a projection; the comparison below also reads both schemes alike.

The second example is a doctor {value doctorText}[]. Below {value levyKinkQ}[] times the ceiling the employee's levy is the statutory contribution, so the doctor pays the same into either scheme: {value sameContributions}[] in expectation, in euros of 2026, employer's half included. In the Versorgungsanstalt this buys {value doctorPointsQ}[] Jahresleistungszahlen. The statutory pension could start at {value grvEarliestDoctor}[] at the earliest, when the {value longWaitingQ}[] years are reached; the Versorgungsanstalt from {value baevEarlyQ}[], with {value baevGross62}[] a month. From {value baevNormalQ}[] the Versorgungsanstalt pays {value baevGross67}[] gross a month, {value grossCompare67}[] than the statutory pension's {value grvGross67}[], and {value baevNet67}[] net against {value grvNet67}[]; from {value latestAgeQ}[], {value baevGross70}[]. What the pensions are worth depends on how each grows after the start, and the calculator's defaults read the two schemes differently: the Punktwert by its past, changing by {value pointRealQ}[] a year against prices as it did from {value historyFromQ}[] to {value historyToQ}[], and the Rentenwert by its projection, following wages, {value indexationText}[] a year above prices, times the projected pension level. On this default pairing the expected pensions, own and survivor's, are {value baevLifetime67}[] against {value grvLifetime67}[] ({value lifetimeCompare67}[] in the Versorgungsanstalt), worth {value baevWealth67}[] and {value grvWealth67}[] today. The return on the doctor's own part is {value baevReturn67}[] a year against {value grvReturn67}[], {value returnCompare67}[] in the Versorgungsanstalt; after tax {value baevReturnNet67}[] and {value grvReturnNet67}[]; on the whole contribution {value baevReturnFull67}[] and {value grvReturnFull67}[]. The pensions received reach the doctor's own part of the contributions by the age of {value baevBreakEven67}[] in the Versorgungsanstalt and {value grvBreakEven67}[] in the statutory pension. In the Versorgungsanstalt the return on the own part is highest at a start at {value baevBestStart}[].

:::figure comparisonTable
The physician of the example in both schemes, at four starts: the pension a month at the start, gross and net, in euros of 2026; the expected pensions, own and a survivor's, undiscounted, and their value today; the age by which the pensions received reach the doctor's own part of the contributions; and the internal rates of return. The statutory pension cannot start at 62. The last six rows are the doctor at 67 on three pairings of assumptions: each scheme by its own record of 2000 to 2025, both with prices, and both with wages. That last pairing is not fully symmetric: the Punktwert follows wages alone, the Rentenwert wages times the projected pension level, which falls, so it works against the statutory pension.
:::

:::figure comparisonReturns
The physician's return on the own part of the contributions, gross, by the age the pension starts, in both schemes on three pairings of assumptions: each by its own record of 2000 to 2025, both with prices, and both with wages. That last pairing is not fully symmetric: the Punktwert follows wages alone, the Rentenwert wages times the projected pension level, which falls, so it works against the statutory pension. The returns after tax are in the table.
:::

:::figure comparisonSums
The physician's expected pensions, own and a survivor's, by the age the pension starts, summed undiscounted and valued today, in both schemes.
:::

The default pairing is not like for like. Over the same years the Rentenwert did not follow wages either: it went from {value rentenwert2000Q}[] (48.58 DM) in July 2000 to {value rentenwert2025Q}[] in July 2025, {value rentenwertNominalQ}[] a year, or {value rentenwertRealQ}[] a year above prices, against the Punktwert's {value pointRealFineQ}[]. Read by each scheme's own record of {value historyFromQ}[] to {value historyToQ}[], the doctor's return on the own part is {value baevReturn67}[] in the Versorgungsanstalt and {value grvReturnOwn67}[] in the statutory pension: {value ownRecordWords}[], and the expected pensions are {value baevLifetime67}[] against {value grvLifetimeOwn67}[]. With both keeping up with prices it is {value baevReturnFlat67}[] against {value grvReturnPrices67}[], {value pricesWords}[], and the Versorgungsanstalt's expected pensions are {value baevLifetimeFlat67}[]; with both following wages, {value baevReturnWages67}[] against {value grvReturn67}[], {value wagesWords}[]. This last pairing is not fully symmetric: the Punktwert follows wages alone, while the Rentenwert follows wages times the projected pension level, its default, which falls. The asymmetry works against the statutory pension. The last rows of the table give the three pairings at {value baevNormalQ}[], the figure by start; the statutory pension's choice is in the calculator, under the assumptions. So the sign of the comparison depends on how the assumptions of the two schemes are paired, not on the Punktwert alone. The record depends on the window too: with the rise of July 2026, the Punktwert grew {value pointNominal2026Q}[] a year from {value historyFromQ}[] to 2026, against {value pointNominalFineQ}[] to {value historyToQ}[], and the scheme's reports give no yearly changes before 2000. None of these paths is a forecast. Four differences between the schemes are not in these numbers and point in different directions:

1. *The mortality pool.* Both are computed with the life tables of the whole population. Doctors, like others with long education and high incomes, probably live longer than the average, but the model has no table of their own. The Versorgungsanstalt prices its pensions with tables of the members of professional schemes, the berufsständische Richttafeln of Heubeck ({value mortalityTable}[]), so its Punktwert is already set for long-lived members; the statutory pension's pool includes those who die early, whose contributions pay for those who live long, so a long-lived group gains in it. Longer lives raise both returns about equally and leave the gap nearly unchanged: with the life table of women standing in for a longer-lived group, which the calculator's "Woman" switch shows, the doctor's return is {value baevReturnWoman67}[] in the Versorgungsanstalt and {value grvReturnWoman67}[] in the statutory pension, and the gap moves by {value longerLivesGap}[].
2. *Financing.* The statutory pension is paid as it goes, from the contributions of the year. The Versorgungsanstalt is financed in an open Deckungsplan: it holds a reserve, {value reserveQ}[] at the end of 2025, against levies of {value leviesQ}[] and benefits of {value benefitsQ}[] that year, and computes the Punktwert so that levies and reserve, with interest at {value technicalRateQ}[], cover the benefits; the Punktwert still comes to more than {value payAsYouGoQ}[] from the levies of later members. Its pensions depend on the return on the reserve and on new members, the statutory pension's on wages and the number of contributors.
3. *Indexation.* The statutory Rentenwert follows wages by law, slowed by the sustainability factor; the Punktwert follows the scheme's accounts. From {value historyFromQ}[] to {value historyToQ}[] the Punktwert fell behind prices and the Rentenwert about kept up with them. A change of the Satzung can raise or lower pensions already running.
4. *Benefits.* The Versorgungsanstalt pays a survivor {value baevWidowQ}[] without an income test, the statutory pension {value widowShareQ}[] less {value offsetQ}[] of the survivor's income above an allowance; for a doctor whose spouse has a pension of their own, that favours the Versorgungsanstalt, and so does its Kinderzuschlag, {value kinderzuschlagQ}[] of the pension for each child under 18, or under 25 in training (§ 25a, § 28 Abs. 2 of the Satzung), which the statutory pension does not pay and the model leaves out. Its pension for those unable to practise asks whether one can work as a doctor, the statutory one whether one can work at all; the model leaves both out. The statutory pension pays half the health contribution of a pensioner, or a subsidy to a private insurance; the Versorgungsanstalt pays neither.

# What this shows, and what it does not

For the example, a man {value exampleText}[], the pension a month is {value gross63}[] gross if it starts at {value earliestAgeQ}[] and {value gross70}[] at {value latestAgeQ}[]; net of health insurance and tax {value net63}[] and {value net67}[] at {value earliestAgeQ}[] and {value regularAge}[]. His expected pensions are highest if he starts at {value bestLifetimeStart}[], and so is his return ({value bestReturnStart}[]); starting later raises the pension a month but, for a man with the average life expectancy of his cohort, not what he gets in all. His return on his own half of the contributions is about {value returnEmployee67}[] a year above prices, on the whole contribution {value returnFull67}[], given the growth of wages of {value indexationQ}[] a year the model assumes and the government's projection of the rate and the pension level. These are the numbers of his cohort; for younger cohorts, whose pensions are paid beyond the projection, the model's returns are upper bounds.

For the doctor of the second example, the same contributions buy a {value higherAtStart}[] pension a month at the start in the Versorgungsanstalt ({value baevGross67}[] against {value grvGross67}[] from {value baevNormalQ}[]). Which scheme pays more over a life depends on how each is assumed to grow after 2026, and on how the assumptions of the two are paired. Read by each scheme's own record of {value historyFromQ}[] to {value historyToQ}[], the returns on the own part are {value ownRecordWords}[] ({value baevReturn67}[] and {value grvReturnOwn67}[]); with both keeping up with prices they are {value baevReturnFlat67}[] and {value grvReturnPrices67}[], and with both following wages {value baevReturnWages67}[] and {value grvReturn67}[], where the Rentenwert also carries the projected fall of the pension level, which works against the statutory pension. The calculator's default reads the Punktwert by its past and the Rentenwert by its projection; on that pairing, which is not like for like, the returns are {value baevReturn67}[] and {value grvReturn67}[], {value defaultWords}[], and the expected pensions are {value lifetimeCompare67}[] in the Versorgungsanstalt. Beyond these paths, the comparison depends on what the model leaves out: longer lives, which raise both returns about equally; the survivor's pension without an income test and the Kinderzuschlag, which favour the Versorgungsanstalt; and the different financing. A doctor usually cannot choose between them.

What the calculator does not do is as important:

1. It is not advice for a person. The pension of a person is set by the Deutsche Rentenversicherung from the insurance account; the Renteninformation and the Rentenauskunft are authoritative, and its advice centres answer questions about one's own case. The model's earnings points are a stylised working life, the same multiple of the average every year. It computes without the legal rounding steps (earnings points and factors to four decimals, § 121 SGB VI, amounts to cents, § 123 SGB VI), so its "gross pension a month" is close to, but not, the amount the Deutsche Rentenversicherung pays. For the Versorgungsanstalt, its yearly statement of entitlements is authoritative.
2. Life expectancy is the average of a cohort and sex. Health, education, income and occupation make it differ from person to person, and the return with it. Survivors' pensions assume that the spouses die independently of each other. The Versorgungsanstalt's members are described by the same tables of the whole population, though doctors probably live longer and the scheme prices its pensions with tables of the members of professional schemes; longer lives raise both returns about equally.
3. The model takes the rules of 2026 as lasting: the tax tariff (assumed to rise with prices) and the rules of the start and of survivors. The contribution rate and the pension level follow the government's projection to 2040 and keep its values of 2040 after it, which overstates the return for pensions paid long after 2040. The model's Rentenwert is wages times the projected level over its value of 2026; but the level is measured on wages and pensions net of social contributions, and as the employee's half of the pension contribution rises, net wages fall behind gross wages, so that this overstates the pensions of 2040 by about {value netLevelOverstatement}[], in the same direction. Laws not yet in the Federal Law Gazette are left out: the income tax reform proposed for 2027, and the Pflegeneuordnungsgesetz, which the Bundestag passed and the Bundesrat let through in December 2026 but which has not been promulgated. It raises the surcharge for the childless to {value childlessNewQ}[] from 2027, which would take another {value childlessNewEffect}[] a month from the example's pension. The past is taxed with the tariff of 2026 in euros of 2026, and contributions before 2005 are counted without tax relief, an approximation of the old caps.
4. The Versorgungsanstalt's Punktwert after 2026 is an assumption, its real growth of {value historyFromQ}[] to {value historyToQ}[] by default; the scheme promises none, and the Satzung of 1 January 2021 is taken to be in force, which the scheme's reports confirm to 2025 and which could not be checked in the Staatsanzeiger for 2026. Its levy is computed on the income of the same year, not of the year before last (§ 23 Abs. 1), which changes nothing for the employed doctor of the example, whose levy is the statutory contribution of the year. For a member whose levy is {value levyRateQ}[] of the income, a self-employed one in particular, the Satzung sets the levy on the income of two years earlier against the Durchschnittsabgabe of the year itself, so that the Jahresleistungszahlen, and the pension a month, are about {value yearBeforeLastQ}[] lower than the model's at the same income, at the default growth of wages and prices; the levy is lower by as much, and the return about the same. The factor of the Durchschnittsabgabe of the Satzung of 2021 is applied to every past year; it matches the amounts the scheme published for 2014, 2017 and 2019, but not every earlier year could be checked.
5. Left out are pensions for reduced earning capacity, orphans' pensions, survivors' pensions after a death before the start, the Grundrente, remarriage, and income other than pensions in taxes and in a voluntary health insurance. The points for raising children are capped at the contribution ceiling on the assumption that the parent earned the stated multiple while raising them. The age from which a survivor without a child under 18 gets the larger pension is taken as 47 for all years, its value for deaths from 2029. A spouse's tax and health insurance are taken to be the person's. In the Versorgungsanstalt the model leaves out the Berufsunfähigkeitsrente, orphans' pensions and the Kinderzuschlag, voluntary extra contributions, partial pensions (it refuses a start before the Altersgrenze without giving up practising), the Öffnungsklausel of the income tax (§ 22 Nr. 1 Satz 3 a bb Satz 2 EStG), which taxes the part of a pension from levies above the statutory maximum paid for at least ten years before 2005 at the lower Ertragsanteil and so concerns self-employed doctors on high incomes, and the cut of a survivor's pension for a spouse more than 15 years younger without a child of the marriage. It charges the reduced levy between the end of work and the vorgezogene Altersgrenze and none after it, on its reading of § 22 (without the application the Mindestabgabe would be owed); it takes the survivor's pension as {value baevWidowQ}[] of the pension as cut or raised for its start; and it assumes that the marriage was made before the pension started, since one made later gives no survivor's pension. A private premium is taken to be for basic cover only and deductible in full; the spouse's premium is left out.
6. The return compares expected money in and out, for someone alive today, with the contributions already paid counted as paid. It does not price the insurance the scheme gives, against a long life, disability and the death of a spouse, nor the risk that the law changes.
7. The models are written once and evaluated twice: in Lean for this text and in the browser for the calculator, from TypeScript generated from it. Tests check that both give the same numbers.
