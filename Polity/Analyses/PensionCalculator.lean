import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# The statutory pension by the age it starts

The analysis of the pension calculator: the calculator itself, as a figure the website runs with
the TypeScript generated from the model, and a worked example computed in Lean from the same
model. Every number is the model evaluated on stated inputs (`Polity.Lang.Fn.calc`), so that its
trace lists the steps, rules and tables it used.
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

/-- An age in months as words: `63`, `63 and 3 months`. -/
def ageText (months : Float) : String :=
  let y := (months / 12).floor
  let m := months - 12 * y
  if m == 0 then formatNumber y 0 else s!"{formatNumber y 0} and {formatNumber m 0} months"

def modelStep (what : String) : Calc Unit :=
  Calc.uses Models.pensionCalculator s!"Evaluated the pension calculator's model: {what}."

/-- The value of a function of the model on the example with a start and changes. -/
def evalAt (f : Fn) (start : Float) (changes : List (String × Float) := []) : Calc Float := do
  modelStep s!"{f.name}, starting at {ageText start}"
  f.calcNum (exampleInputs start changes)

/-- A quantity of the model on the example. -/
def quantity (f : Fn) (start : Float) (changes : List (String × Float) := [])
    (decimals : Nat := 0) (unit : String := " €") : Calc Quantity := do
  return { value := ← evalAt f start changes, decimals, unit }

/-- A quantity in euros, rounded to hundreds. -/
def hundreds (f : Fn) (start : Float) (changes : List (String × Float) := []) : Calc Quantity := do
  let v ← evalAt f start changes
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

/-- A parameter of the model, cited. -/
def param (p : Param) (decimals : Nat) (unit : String) (scale : Float := 1) : Calc Quantity := do
  Calc.cite ⟨s!"{p.description}: {p.source.label}", p.source.url⟩
  return { value := p.value * scale, decimals, unit }

/-- A year as written: `1964`. -/
def yearText (y : Float) : String := toString y.toUInt64

/-- A result that is a text. -/
def textQ (text : String) : Quantity := { value := 0, text }

/-! ## The example -/

/-- The example in words, from its inputs. -/
def exampleText : Calc Quantity := do
  let d (i : Input) := formatNumber i.default 0
  Calc.step "Described the example from the defaults of the calculator's inputs."
  return textQ s!"born in {yearText birthYear.default}, single, who paid contributions from {d careerStart} for \
    {d contributionYears} years on the average earnings of all insured, and so has \
    {d contributionYears} earnings points"

def regularAge : Calc Quantity := do
  Calc.cite ⟨s!"{normalAge.description}: {normalAge.source.label}", normalAge.source.url⟩
  Calc.step s!"Looked up the Regelaltersgrenze of the birth year {formatNumber birthYear.default 0}."
  return textQ (ageText (normalAge.at #[birthYear.default]))

def longServiceAgeQ : Calc Quantity := do
  Calc.cite ⟨s!"{longServiceAge.description}: {longServiceAge.source.label}", longServiceAge.source.url⟩
  Calc.step s!"Looked up the age without deductions after 45 years for the birth year \
    {formatNumber birthYear.default 0}."
  return textQ (ageText (longServiceAge.at #[birthYear.default]))

def earliestAgeQ : Calc Quantity := do
  Calc.cite ⟨s!"{earliestAge.description}: {earliestAge.source.label}", earliestAge.source.url⟩
  return textQ (ageText earliestAge.value)

def latestAgeQ : Calc Quantity := do
  Calc.step "The calculator lets the pension start up to this age."
  return textQ (ageText startAge.max)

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

/-- The pensioner's share of the health contribution at the average additional contribution. -/
def healthShareQ : Calc Quantity := do
  Calc.cite ⟨s!"{healthRate.description}: {healthRate.source.label}", healthRate.source.url⟩
  Calc.cite ⟨s!"{averageTopUp.description}: {averageTopUp.source.label}", averageTopUp.source.url⟩
  Calc.step "Half the general rate plus half the average additional contribution."
    (some "(14.6 % + 2.9 %) ÷ 2")
  return { value := (healthRate.value + averageTopUp.value) / 2, decimals := 2, unit := "%" }

/-- The taxable share for a pension starting in the year the example reaches the
Regelaltersgrenze. -/
def taxableShareQ : Calc Quantity := do
  let year := birthYear.default + normalAge.at #[birthYear.default] / 12
  Calc.cite ⟨s!"{taxableShare.description}: {taxableShare.source.label}", taxableShare.source.url⟩
  Calc.step s!"Looked up the taxable share of a pension starting in {formatNumber year 0}."
  return { value := taxableShare.at #[year], decimals := 1, unit := "%" }

def startYearQ : Calc Quantity := do
  Calc.step "The birth year plus the Regelaltersgrenze."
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
  Calc.step "The calculator's default assumption."
  return { value := indexation.default, decimals := 1, unit := "%" }
def discountQ : Calc Quantity := do
  Calc.step "The calculator's default assumption."
  return { value := discount.default, decimals := 0, unit := "%" }

/-- The start, among every quarter from 63 to 70, at which a function of the example is highest. -/
def bestStart (f : Fn) (changes : List (String × Float) := []) : Calc Float := do
  modelStep s!"{f.name} for every quarter of a year from 63 to 70, and took the highest"
  let vals := curveStarts.map fun m => (m, (f.eval (exampleInputs m changes)).1.toFloat)
  let best := vals.foldl (init := (0, -1e300)) fun acc (m, v) => if v > acc.2 then (m, v) else acc
  return best.1

def bestLifetimeStart : Calc Quantity := do
  return textQ (ageText (← bestStart Grv.expectedLifetime))

def bestReturnStartWoman : Calc Quantity := do
  return textQ (ageText (← bestStart Grv.returnEmployee woman))

/-! ## Figures -/

/-- The cells of a row of the example's table. -/
def exampleRow (start : Float) : Calc (Array Cell) := do
  let i := exampleInputs start
  let v (f : Fn) := (f.eval i).1.toFloat
  let cell (x : Float) (d : Nat) : Cell := { text := formatNumber x d, value := some x }
  return #[{ text := ageText start }, cell (v Grv.grossMonthly) 0, cell (v Grv.netMonthly) 0,
    cell (v Grv.expectedYears) 1, cell (v Grv.expectedLifetime) 0, cell (v Grv.pensionWealth) 0,
    cell (v Grv.returnEmployee) 2, cell (v Grv.returnEmployeeNet) 2, cell (v Grv.returnFull) 2,
    cell (v Grv.returnFullNet) 2]

def exampleColumns : Array String :=
  #["Start", "Gross a month, €", "Net a month, €", "Expected years", "Expected pensions, €",
    "Value today, €", "Return, employee's half, %", "after tax, %", "Return, whole contribution, %",
    "after tax, %"]

/-- The calculator, run by the website; its table is the worked example, computed in Lean. -/
def calculator : Calc Figure := do
  modelStep "every number of the example at the starts of the table"
  let _ ← Grv.grossMonthly.calc (exampleInputs 804)
  let rows ← exampleStarts.mapM exampleRow
  return { title := "The pension calculator", kind := .custom, component := "pensionCalculator",
           payload := Lean.Json.mkObj [("scheme", Lean.Json.str grv.id),
             ("schemes", Lean.Json.arr (schemes.map (Lean.Json.str ·.id)))], columns := exampleColumns,
           cells := rows }

/-- The example's numbers at four starts, as a table. -/
def exampleTable : Calc Figure := do
  modelStep "every number of the example at 63, 65, 67 and 70"
  let _ ← Grv.returnFullNet.calc (exampleInputs 804)
  return { title := "The example at four starts", kind := .table, columns := exampleColumns,
           cells := ← exampleStarts.mapM exampleRow }

/-- A line of a function of the example by start age. -/
def curve (f : Fn) (id name color : String) (changes : List (String × Float) := [])
    (scale : Float := 1) : Line :=
  { id, name, color := some color,
    points := curveStarts.filterMap fun m =>
      let v := (f.eval (exampleInputs m changes)).1.toFloat
      if v.isNaN then none else some { t := m / 12, v := v * scale, period := ageText m } }

def returnsByStart : Calc Figure := do
  modelStep "the internal rates of return of the example for every quarter from 63 to 70"
  let _ ← Grv.returnFullNet.calc (exampleInputs 804)
  return { title := "The return by the age the pension starts", kind := .line, decimals := 2,
           xUnit := "age the pension starts", yUnit := "% a year, real",
           lines := #[curve Grv.returnEmployee "e" "Employee's half, gross" "--cat-1",
             curve Grv.returnEmployeeNet "en" "Employee's half, after tax" "--cat-2",
             curve Grv.returnFull "f" "Whole contribution, gross" "--cat-3",
             curve Grv.returnFullNet "fn" "Whole contribution, after tax" "--cat-4",
             curve Grv.returnEmployee "w" "Employee's half, gross, a woman" "--cat-5" woman] }

def sumsByStart : Calc Figure := do
  modelStep "the expected pensions of the example for every quarter from 63 to 70"
  let _ ← Grv.expectedLifetime.calc (exampleInputs 804)
  Calc.note "Expected pensions are summed in euros of 2026 without discounting; the value today \
    discounts them at the real rate of the calculator's default."
  return { title := "Expected pensions by the age the pension starts", kind := .line, decimals := 0,
           xUnit := "age the pension starts", yUnit := "thousand € of 2026",
           lines := #[curve Grv.expectedLifetime "g" "Expected pensions, gross" "--cat-1" [] 0.001,
             curve Grv.expectedLifetimeNet "n" "Expected pensions, net" "--cat-2" [] 0.001,
             curve Grv.pensionWealth "w" "Value today, gross" "--cat-3" [] 0.001] }

/-- Fail the build if a claim of the text no longer holds on the model. -/
def holds (claim : String) (ok : Bool) : Calc Unit := do
  unless ok do throw s!"the text claims that {claim}, which no longer holds"
  Calc.step s!"Checked that {claim}."

def bestReturnStart : Calc Quantity := do
  let best ← bestStart Grv.returnEmployee
  holds "the return on the employee's half is highest at the earliest age without deductions"
    (best == longServiceAge.at #[birthYear.default])
  holds "the expected pensions are highest at the same start"
    (best == (← bestStart Grv.expectedLifetime))
  return textQ (ageText best)

/-- Whether the return after tax is above or below the return before, and why: the text follows
the model. -/
def afterTaxComparison : Calc Quantity := do
  let gross ← evalAt Grv.returnEmployee 804
  let net ← evalAt Grv.returnEmployeeNet 804
  Calc.cite ⟨s!"{deductibleShare.description}: {deductibleShare.source.label}", deductibleShare.source.url⟩
  if net < gross then
    Calc.step "Checked that the return on the employee's half is lower after tax than before."
    return textQ "lower than before: the example's contributions saved little tax, none in the \
      model before 2005 and only part of it up to 2022, while the pension is taxed on most of \
      its amount; the taxable share below 100 % is the transition's compensation for the \
      contributions that were not deductible"
  else
    Calc.step "Checked that the return on the employee's half is not lower after tax than before."
    return textQ "higher than before: the contributions saved tax at the rate of a working life, \
      and the pension is taxed at the lower rate of a smaller income"


def coupleText : Calc Quantity := do
  let v (n : String) := ((couple.lookup n).getD 0)
  Calc.step "Described the couple of the example from its inputs."
  return textQ s!"a woman born in {yearText (v "spouseBirthYear")} with her own pension of \
    {formatNumber (v "spousePension") 0} € a month"

def fastGrowthQ : Calc Quantity := do
  Calc.step "The growth of the alternative assumption."
  return { value := 1.5, decimals := 1, unit := "%" }

def widowAgeQ : Calc Quantity := param widowAge 0 ""

def oldWidowShareQ : Calc Quantity := param oldWidowShare 0 "%" 100

/-- A year that a parameter gives, cited. -/
def yearParam (p : Param) : Calc Quantity := do
  Calc.cite ⟨s!"{p.description}: {p.source.label}", p.source.url⟩
  return textQ (yearText p.value)

def oldLawMarriageQ : Calc Quantity := yearParam oldLawMarriage
def oldLawBirthQ : Calc Quantity := yearParam oldLawBirth
def holdLineEndQ : Calc Quantity := yearParam holdLineEnd

def firstBirthYearQ : Calc Quantity := do
  Calc.step "The earliest birth year the calculator takes: a start at 63 is then in 2026 or later."
  return textQ (yearText birthYear.min)

/-! ## The projection of the rate and the pension level -/

/-- A value of a table of the projection in a year, cited. -/
def tableAt (t : Table) (year : Float) (decimals : Nat) (unit : String) : Calc Quantity := do
  Calc.cite ⟨s!"{t.description}: {t.source.label}", t.source.url⟩
  Calc.step s!"Looked up {t.name} in {yearText year}."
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
    Calc.cite ⟨s!"{p.description}: {p.source.label}", p.source.url⟩
  Calc.cite ⟨s!"{projectedRate.description}: {projectedRate.source.label}", projectedRate.source.url⟩
  let others := (healthRate.value + averageTopUp.value + careRate.value + unemploymentRate.value) / 2
  let share (year : Float) := (others + projectedRate.at #[year] / 2) / 100
  Calc.step "The employee's social contributions as a share of the wage, 2026 and 2040: half the \
    health contribution at the average additional contribution, half the care contribution, half \
    the unemployment contribution, and half the projected pension contribution; the ratio of net \
    wages of 2026 to those of 2040, less one."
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
  Calc.step "Compared the two returns."
  return textQ (if new < old then "lower than" else "higher than")

/-- The year the example's pension starts, checked to be the last year of the hold line. -/
def startYearHoldLineQ : Calc Quantity := do
  let year := birthYear.default + normalAge.at #[birthYear.default] / 12
  holds "the example's pension starts in the last year of the hold line" (year == holdLineEnd.value)
  return textQ (yearText year)

/-! ## Later starts, and a law not yet promulgated -/

def aktivrenteQ : Calc Quantity := do
  Calc.cite ⟨"Wages earned after the Regelaltersgrenze, tax-free up to 24 000 € a year (Aktivrente): \
    § 3 Nr. 21 EStG", "https://www.gesetze-im-internet.de/estg/__3.html"⟩
  return { value := 24000, decimals := 0, unit := " €" }

def childlessNewQ : Calc Quantity := param childlessSurchargeNew 1 "%"

/-- What the higher surcharge of the Pflegeneuordnungsgesetz would take from the example's
pension a month from 67: 0.3 points of the gross. -/
def childlessNewEffect : Calc Quantity := do
  let g ← evalAt Grv.grossMonthly 804
  Calc.cite ⟨s!"{childlessSurchargeNew.description}: {childlessSurchargeNew.source.label}",
    childlessSurchargeNew.source.url⟩
  Calc.step "The gross pension from 67 times the rise of the surcharge." (some "gross × (0.9 % − 0.6 %)")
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

def baevStep (what : String) : Calc Unit :=
  Calc.uses Models.versorgungsanstalt s!"Evaluated the model of the Versorgungsanstalt: {what}."

/-- The physician's inputs in a scheme, with the start and some inputs changed. -/
def doctorInputs (sc : Scheme) (start : Float) (changes : List (String × Float) := []) : Inputs :=
  inputsWith sc (doctor ++ [("startAge", start)] ++ changes)

/-- A function of a scheme on the physician, recorded with the scheme's model. -/
def evalDoctor (sc : Scheme) (f : Fn) (start : Float) (changes : List (String × Float) := []) :
    Calc Float := do
  if sc.id == baev.id then baevStep s!"{f.name}, starting at {ageText start}"
  else modelStep s!"{f.name} for the physician, starting at {ageText start}"
  f.calcNum (doctorInputs sc start changes)

def doctorQ (sc : Scheme) (f : Fn) (start : Float) (changes : List (String × Float) := [])
    (decimals : Nat := 0) (unit : String := " €") : Calc Quantity := do
  return { value := ← evalDoctor sc f start changes, decimals, unit }

def doctorHundreds (sc : Scheme) (f : Fn) (start : Float) : Calc Quantity := do
  let v ← evalDoctor sc f start
  return { value := (v / 100).round * 100, decimals := 0, unit := " €" }

def doctorText : Calc Quantity := do
  let v (n : String) := (doctor.lookup n).getD 0
  let first := v "birthYear" + v "careerStart"
  let years := (List.range (v "contributionYears").toUInt64.toNat).map fun k => first + k.toFloat
  let below := years.filter fun y => ceilingRatio.at #[y] > v "earnings"
  let above := years.filter fun y => ceilingRatio.at #[y] <= v "earnings"
  let some firstAbove := above.head? | throw "the physician's earnings are never above the ceiling"
  holds "the physician's earnings are below the ceiling up to a year and above it after"
    (below.all (· < firstAbove) && above.all (· >= firstAbove))
  Calc.cite ⟨s!"{ceilingRatio.description}: {ceilingRatio.source.label}", ceilingRatio.source.url⟩
  Calc.step "Described the physician from the inputs of the example, and counted the years in \
    which twice the average earnings were below the contribution ceiling."
  return textQ s!"born in {yearText (v "birthYear")}, employed from {formatNumber (v "careerStart") 0} \
    for {formatNumber (v "contributionYears") 0} years on twice the average earnings, about the \
    contribution ceiling (below it in {below.length} of the {years.length} years, and just above \
    it from {yearText firstAbove}), and privately insured"

def levyRateQ : Calc Quantity := param levyRate 0 "%"
def maxLevyQ : Calc Quantity := param maxLevy 0 "%" 100
def minLevyQ : Calc Quantity := param minLevy 0 "%" 100
def pointValueQ : Calc Quantity := param pointValue 2 " €"
def quitDeductionQ : Calc Quantity := do
  Calc.cite ⟨s!"{quitDeduction.description}: {quitDeduction.source.label}", quitDeduction.source.url⟩
  return { value := quitDeduction.at #[1961], decimals := 2, unit := "%" }
def practiceDeductionQ : Calc Quantity := param practiceDeduction 2 "%"
def baevLateQ : Calc Quantity := param baevLateIncrease 2 "%"
def baevWidowQ : Calc Quantity := param baevWidowShare 0 "%" 100
def deathGrantQ : Calc Quantity := param deathGrant 0 ""
def technicalRateQ : Calc Quantity := param technicalRate 2 "%"
def ceilingQ : Calc Quantity := param ceiling 0 " €"
def averageLevyFactorQ : Calc Quantity := param averageLevyFactor 3 ""

def baevAgeQ (t : Table) : Calc Quantity := do
  Calc.cite ⟨s!"{t.description}: {t.source.label}", t.source.url⟩
  Calc.step "Looked up the birth year 1961 and later."
  return textQ (ageText (t.at #[1961]))

def baevNormalQ : Calc Quantity := baevAgeQ baevNormalAge
def baevEarlyQ : Calc Quantity := baevAgeQ baevEarlyAge

/-- The Durchschnittsabgabe of 2026, from the Satzung's formula. -/
def averageLevy2026 : Calc Quantity := do
  baevStep "the Durchschnittsabgabe of 2026"
  return { value := ← Baev.averageLevy.calcNum [] #[.num 2026], decimals := 0, unit := " €" }

/-- The Jahresleistungszahl of a year's statutory maximum contribution. -/
def jlzAtCeiling (year : Float) : Calc Quantity := do
  baevStep s!"the Jahresleistungszahl of the statutory maximum contribution in {yearText year}"
  -- Earnings of 2.5 times the average are above the ceiling in every year.
  let v ← Baev.yearPoints.calcNum (inputsWith baev [("earnings", earnings.max)]) #[.num year]
  return { value := 100 * v, decimals := 2, unit := "%" }

def jlz2026Q : Calc Quantity := jlzAtCeiling 2026
def jlz2019Q : Calc Quantity := jlzAtCeiling 2019
def jlz2040Q : Calc Quantity := jlzAtCeiling 2040

/-- The earnings, as a multiple of the ceiling, above which an employee's levy is 12 % of the
whole income: the statutory rate over 12 %. -/
def levyKinkQ : Calc Quantity := do
  Calc.cite ⟨s!"{contributionRate.description}: {contributionRate.source.label}", contributionRate.source.url⟩
  Calc.cite ⟨s!"{levyRate.description}: {levyRate.source.label}", levyRate.source.url⟩
  Calc.step "The statutory rate of 2026 over the levy rate." (some "18.6 % ÷ 12 %")
  return { value := rateByYear.at #[2026] / levyRate.value, decimals := 2, unit := "" }

def pointAt (year : Float) : Calc Quantity := do
  Calc.cite ⟨s!"{pointHistory.description}: {pointHistory.source.label}", pointHistory.source.url⟩
  Calc.step s!"Looked up the Punktwert of {yearText year}."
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
  Calc.step "The Punktwert's growth a year, 2000 to 2025." (some "(P₂₀₂₅ ÷ P₂₀₀₀)^(1/25) − 1")
  let g := annualGrowth (pointHistory.at #[historyFrom]) (pointHistory.at #[historyTo]) (historyTo - historyFrom)
  return { value := g, decimals := 1, unit := "%" }

/-- The growth of consumer prices a year, 2000 to 2025, from the stored index. -/
def priceGrowth : Calc Float := do
  let s ← Calc.series "DE" "cpi"
  let some a := s.annualValue? historyFrom.toUInt64.toNat | throw "no CPI for 2000"
  let some b := s.annualValue? historyTo.toUInt64.toNat | throw "no CPI for 2025"
  Calc.step "Consumer prices' growth a year, 2000 to 2025." (some "(CPI₂₀₂₅ ÷ CPI₂₀₀₀)^(1/25) − 1")
  return annualGrowth a b (historyTo - historyFrom)

def priceGrowthQ : Calc Quantity := do
  return { value := ← priceGrowth, decimals := 1, unit := "%" }

/-- The Punktwert's real growth a year, 2000 to 2025; the calculator's default is this, rounded. -/
def pointRealQ : Calc Quantity := do
  let p ← priceGrowth
  let nominal := annualGrowth (pointHistory.at #[historyFrom]) (pointHistory.at #[historyTo])
    (historyTo - historyFrom)
  let real := 100 * ((1 + nominal / 100) / (1 + p / 100) - 1)
  holds "the default growth of the Punktwert is its real growth from 2000 to 2025, rounded"
    ((real * 10).round / 10 == Baev.pointGrowth.default)
  Calc.step "The nominal growth over the growth of prices." (some "(1 + g) ÷ (1 + π) − 1")
  return { value := real, decimals := 1, unit := "%" }

/-- The physician's contributions are the same in both schemes: the employee's levy is the
statutory contribution, below 1.55 times the ceiling. -/
def sameContributions : Calc Quantity := do
  let a := (Baev.contributionFlows.eval (doctorInputs baev 804) #[.bool true, .bool false]).1.toVec
  let b := (Grv.contributionFlows.eval (doctorInputs grv 804) #[.bool true, .bool false]).1.toVec
  let total (v : Array Float) := v.foldl (· + ·) 0
  holds "the physician's levy is the contribution the statutory pension would charge"
    (Float.abs (total a - total b) < 1e-6 * total b)
  baevStep "the physician's expected contributions to both schemes"
  return { value := (total a / 100).round * 100, decimals := 0, unit := " €" }

def doctorPointsQ : Calc Quantity := do
  return { value := ← evalDoctor baev Baev.points 804, decimals := 1, unit := "" }

/-- Which of the schemes gives more on a measure, for the text. -/
def moreIn (f g : Fn) (start : Float) (more less : String) : Calc Quantity := do
  let a ← evalDoctor baev f start
  let b ← evalDoctor grv g start
  Calc.step "Compared the two schemes."
  return textQ (if a > b then more else less)

def grossCompare67 : Calc Quantity :=
  moreIn Baev.grossMonthly Grv.grossMonthly 804 "more" "less"
def lifetimeCompare67 : Calc Quantity :=
  moreIn Baev.expectedLifetime Grv.expectedLifetime 804 "more" "less"
def returnCompare67 : Calc Quantity :=
  moreIn Baev.returnEmployee Grv.returnEmployee 804 "higher" "lower"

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
  Calc.step "The Rentenwert's growth a year, 2000 to 2025." (some "(R₂₀₂₅ ÷ R₂₀₀₀)^(1/25) − 1")
  return { value := annualGrowth pensionValue2000.value pensionValue2025.value (historyTo - historyFrom),
           decimals := 1, unit := "%" }

/-- The Rentenwert's real growth a year, 2000 to 2025, against the stored price index; the model's
choice "at its real growth of 2000 to 2025" uses the same, with the price growth as a parameter
checked here against the index. -/
def rentenwertRealQ : Calc Quantity := do
  let p ← priceGrowth
  holds "the model's price growth of 2000 to 2025 is that of the stored index"
    (Float.abs (p - priceGrowthHistory.value) < 0.0005)
  let nominal := annualGrowth pensionValue2000.value pensionValue2025.value (historyTo - historyFrom)
  let real := 100 * ((1 + nominal / 100) / (1 + p / 100) - 1)
  let model := (Grv.historyGrowth.eval (inputsWith grv [])).1.toFloat
  holds "the model's real growth of the Rentenwert is the one computed here"
    (Float.abs (real - model) < 0.001)
  Calc.step "The nominal growth over the growth of prices." (some "(1 + g) ÷ (1 + π) − 1")
  return { value := real, decimals := 2, unit := "%" }

def pointRealFineQ : Calc Quantity := do
  let q ← pointRealQ
  return { q with decimals := 2 }

/-- The Punktwert's growth a year from 2000 to 2026, to show how much the window matters. -/
def pointNominal2026Q : Calc Quantity := do
  let _ ← pointAt historyFrom
  let _ ← pointAt 2026
  Calc.step "The Punktwert's growth a year, 2000 to 2026." (some "(P₂₀₂₆ ÷ P₂₀₀₀)^(1/26) − 1")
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
of a point. -/
def pairWords (baevChanges grvChanges : List (String × Float)) : Calc Quantity := do
  let a ← evalDoctor baev Baev.returnEmployee 804 baevChanges
  let b ← evalDoctor grv Grv.returnEmployee 804 grvChanges
  Calc.step "Compared the two returns: level if within 0.05 points."
  return textQ (if Float.abs (a - b) < 0.05 then "level"
    else if a > b then "ahead in the Versorgungsanstalt" else "ahead in the statutory pension")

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
  holds "longer lives raise both returns about equally" (Float.abs change < 0.1)
  holds "longer lives raise both returns" (bw > b && gw > g)
  Calc.step "The change of the gap between the returns." (some "(GRV − BWVA) as a woman − (GRV − BWVA)")
  return { value := Float.abs change, decimals := 2, unit := " points" }

/-- The effect of the year-before-last rule on a self-employed member's pension: two years of
nominal wage growth, at the calculator's default real growth and inflation. -/
def yearBeforeLastQ : Calc Quantity := do
  Calc.cite ⟨s!"{levyRate.description}: {levyRate.source.label}", levyRate.source.url⟩
  Calc.step "Two years of nominal wage growth, at the default real growth and inflation."
    (some "1 − ((1 + g)(1 + π))^−2")
  let g := (1 + indexation.default / 100) * (1 + inflation.default / 100)
  return { value := 100 * (1 - g ^ (-2 : Float)), decimals := 0, unit := "%" }

/-- The Höchstabgabe, as a multiple of the average earnings a self-employed member reaches it at
in 2026. -/
def hoechstEarningsQ : Calc Quantity := do
  Calc.cite ⟨s!"{maxLevy.description}: {maxLevy.source.label}", maxLevy.source.url⟩
  baevStep "the earnings at which 12 % of them reach the Höchstabgabe in 2026"
  let avg ← Baev.averageLevy.calcNum [] #[.num 2026]
  return { value := maxLevy.value * avg / (levyRate.value / 100) / averageEarnings.value,
           decimals := 1, unit := "" }

def mortalityTable : Calc Quantity := do
  Calc.cite ⟨"Versorgungsanstalt, Versorgungsbrief Juni 2026, p. 29: the Punktwert of 2026 computed \
    with the Berufsständische Richttafeln nach Klaus Heubeck / ABV (bRT 2006 P)",
    "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/11_VB-75_Juni2026.pdf"⟩
  return textQ "bRT 2006 P"

def kinderzuschlagQ : Calc Quantity := do
  Calc.cite ⟨"Satzung der Versorgungsanstalt, § 28 Abs. 2, § 25a (Fassung vom 1. Januar 2021): the \
    Kinderzuschlag to the Ruhegeld, 10 % of the sum of the Jahresleistungszahlen per child up to \
    18, or 25 in training",
    "https://www.bwva.de/fileadmin/user_upload/download_files/BWVA-Satzung-Gesetz2023.pdf"⟩
  return { value := 10, decimals := 0, unit := "%" }

def reducedLevyQ : Calc Quantity := param reducedLevy 0 "%" 100

/-- The claim of the closing section: a higher pension a month at the start, from a Punktwert
assumed to fall behind prices. -/
def higherAtStart : Calc Quantity := do
  let a ← evalDoctor baev Baev.grossMonthly 804
  let b ← evalDoctor grv Grv.grossMonthly 804
  holds "the Versorgungsanstalt pays the doctor more a month at the start" (a > b)
  holds "the default Punktwert falls behind prices" (Baev.pointGrowth.default < 0)
  return textQ "higher"

def grvEarliestDoctor : Calc Quantity := do
  return textQ (ageText (← evalDoctor grv Grv.earliestStart 804))

/-- The start among every quarter from 62 to 70 at which the physician's return on the own part
is highest in the Versorgungsanstalt. -/
def baevBestStart : Calc Quantity := do
  baevStep "the physician's return for every quarter from 62 to 70, and took the highest"
  let vals := doctorCurveStarts.map fun m => (m, (Baev.returnEmployee.eval (doctorInputs baev m)).1.toFloat)
  let best := vals.foldl (init := (0, -1e300)) fun acc (m, v) => if v > acc.2 then (m, v) else acc
  return textQ (ageText best.1)

def longWaitingQ : Calc Quantity := param longWaiting 0 ""
def historyFromQ : Calc Quantity := do
  Calc.step "The first year of the Punktwert's history used."
  return textQ (yearText historyFrom)
def historyToQ : Calc Quantity := do
  Calc.step "The last full year of the Punktwert's history used."
  return textQ (yearText historyTo)

def indexationText : Calc Quantity := do
  Calc.step "The calculator's default real growth of wages."
  return { value := indexation.default, decimals := 1, unit := "%" }

/-- The scheme's accounts of 2025. -/
def accounts (what : String) (value : Float) (decimals : Nat) (unit : String) (page : String) :
    Calc Quantity := do
  Calc.cite ⟨s!"Versorgungsanstalt, Versorgungsbrief Juni 2026 (Geschäftsbericht 2025), {page}: {what}",
    "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/11_VB-75_Juni2026.pdf"⟩
  return { value, decimals, unit }

def membersQ : Calc Quantity := accounts "active members at the end of 2025" 68806 0 "" "p. 39"
def recipientsQ : Calc Quantity := accounts "recipients of benefits at the end of 2025" 28786 0 "" "p. 45"
def reserveQ : Calc Quantity := accounts "Deckungsstock at the end of 2025, in billion euros" 17.547 1 " billion €" "p. 61"
def leviesQ : Calc Quantity := accounts "levies of 2025, in billion euros" 1.131 2 " billion €" "p. 42"
def benefitsQ : Calc Quantity := accounts "benefits paid in 2025, in billion euros" 0.921 2 " billion €" "p. 48"
def payAsYouGoQ : Calc Quantity := do
  Calc.cite ⟨"Versorgungsanstalt, Versorgungsbrief 2024, p. 7: \"Der Punktwert speist sich dabei \
    aktuell zu über 60 % aus der Umlage und nur zu knapp 40 % aus der Kapitalanlage.\"",
    "https://www.bwva.de/fileadmin/user_upload/download_files/versorgungsbrief/versorgungsbrief_internet_01_2024.pdf"⟩
  return { value := 60, decimals := 0, unit := "%" }

/-! ### Figures of the comparison -/

def comparisonColumns : Array String :=
  #["Start", "Scheme", "Gross a month, €", "Net a month, €", "Expected pensions, €",
    "Value today, €", "Own part back by age", "Return, own part, %", "after tax, %",
    "Return, whole contribution, %", "after tax, %"]

def comparisonRow (sc : Scheme) (start : Float) (changes : List (String × Float) := [])
    (variant : String := "") : Array Cell :=
  let i := doctorInputs sc start changes
  let v (f : Fn) := (f.eval i).1.toFloat
  let cell (x : Float) (d : Nat) : Cell :=
    if x.isNaN then { text := "none" } else { text := formatNumber x d, value := some x }
  let name := if variant.isEmpty then sc.shortName.en else s!"{sc.shortName.en}, {variant}"
  let head : Array Cell := #[{ text := ageText start }, { text := name }]
  if !(sc.startAllowed.eval i).1.toBool then
    head ++ #[{ text := s!"cannot start before {ageText (v sc.earliestStart)}" }] ++
      (List.replicate 8 ({ text := "–" } : Cell)).toArray
  else head ++ #[cell (v sc.grossMonthly) 0, cell (v sc.netMonthly) 0, cell (v sc.expectedLifetime) 0,
    cell (v sc.pensionWealth) 0, cell (v sc.breakEvenEmployee) 0, cell (v sc.returnEmployee) 2,
    cell (v sc.returnEmployeeNet) 2, cell (v sc.returnFull) 2, cell (v sc.returnFullNet) 2]

def comparisonTable : Calc Figure := do
  baevStep "every number of the physician at 62, 65, 67 and 70"
  modelStep "every number of the physician at 62, 65, 67 and 70, in the statutory pension"
  let _ ← Baev.returnFullNet.calc (doctorInputs baev 804)
  let _ ← Grv.returnFullNet.calc (doctorInputs grv 804)
  let _ ← Grv.returnEmployee.calc (doctorInputs grv 804 ownRecord)
  let _ ← Baev.returnEmployee.calc (doctorInputs baev 804 [("pointGrowth", 0)])
  let normal := baevNormalAge.at #[1961]
  let variants : Array (Array Cell) :=
    #[comparisonRow baev normal [] "Punktwert as from 2000 to 2025 (the default)",
      comparisonRow grv normal ownRecord "Rentenwert as from 2000 to 2025",
      comparisonRow baev normal [("pointGrowth", 0)] "Punktwert with prices",
      comparisonRow grv normal rentenwertPrices "Rentenwert with prices",
      comparisonRow baev normal [("pointGrowth", indexation.default)] "Punktwert with wages",
      comparisonRow grv normal [] "Rentenwert with wages and the projected level (the default)"]
  return { title := "The physician in both schemes, at four starts, and at 67 on three pairings of assumptions",
           kind := .table, columns := comparisonColumns,
           cells := doctorStarts.flatMap (fun m => #[comparisonRow baev m, comparisonRow grv m]) ++ variants }

/-- A line of a scheme's function for the physician by start age, where the start is allowed. -/
def doctorCurve (sc : Scheme) (f : Fn) (id name color : String) (changes : List (String × Float) := [])
    (scale : Float := 1) : Line :=
  { id, name, color := some color,
    points := doctorCurveStarts.filterMap fun m =>
      let i := doctorInputs sc m changes
      let v := (f.eval i).1.toFloat
      if v.isNaN || !(sc.startAllowed.eval i).1.toBool then none
      else some { t := m / 12, v := v * scale, period := ageText m } }

def comparisonReturns : Calc Figure := do
  baevStep "the physician's returns for every quarter from 62 to 70"
  modelStep "the physician's returns for every quarter from 63 to 70, in the statutory pension"
  let _ ← Baev.returnEmployee.calc (doctorInputs baev 804)
  let _ ← Grv.returnEmployee.calc (doctorInputs grv 804 ownRecord)
  return { title := "The physician's return on the own part in both schemes by the age the pension starts, on three pairings of assumptions",
           kind := .line, decimals := 2, xUnit := "age the pension starts", yUnit := "% a year, real",
           lines := #[
             doctorCurve baev Baev.returnEmployee "be" "Versorgungsanstalt, Punktwert as from 2000 to 2025 (default)" "--cat-1",
             doctorCurve grv Grv.returnEmployee "go" "Statutory pension, Rentenwert as from 2000 to 2025" "--cat-2"
               ownRecord,
             doctorCurve baev Baev.returnEmployee "bf" "Versorgungsanstalt, Punktwert with prices" "--cat-3"
               [("pointGrowth", 0)],
             doctorCurve grv Grv.returnEmployee "gp" "Statutory pension, Rentenwert with prices" "--cat-4"
               rentenwertPrices,
             doctorCurve baev Baev.returnEmployee "bw" "Versorgungsanstalt, Punktwert with wages" "--cat-5"
               [("pointGrowth", indexation.default)],
             doctorCurve grv Grv.returnEmployee "ge" "Statutory pension, Rentenwert with wages and the projected level (default)"
               "--cat-6"] }

def comparisonSums : Calc Figure := do
  baevStep "the physician's expected pensions for every quarter from 62 to 70"
  modelStep "the physician's expected pensions for every quarter from 63 to 70, in the statutory pension"
  let _ ← Baev.expectedLifetime.calc (doctorInputs baev 804)
  return { title := "The physician's expected pensions in both schemes by the age the pension starts",
           kind := .line, decimals := 0, xUnit := "age the pension starts", yUnit := "thousand € of 2026",
           lines := #[doctorCurve baev Baev.expectedLifetime "bg" "Versorgungsanstalt, gross" "--cat-1" [] 0.001,
             doctorCurve baev Baev.pensionWealth "bw" "Versorgungsanstalt, value today" "--cat-2" [] 0.001,
             doctorCurve grv Grv.expectedLifetime "gg" "Statutory pension, gross" "--cat-3" [] 0.001,
             doctorCurve grv Grv.pensionWealth "gw" "Statutory pension, value today" "--cat-4" [] 0.001] }

end Polity.Analyses.PensionCalculator

open Polity Polity.Doc Polity.Analyses.PensionCalculator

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
