import Polity.Models.PensionCalc.Common

/-!
# The statutory pension of one person

The model of the calculator, in the model language (`Polity.Lang`): from a person's birth year,
earnings, years of contributions, children, spouse, health insurance and the age the pension
starts, the gross and net pension, and what it is worth in expectation, given the cohort life
tables. Everything is in euros of 2026, real: wages are assumed to rise by `indexation` a year
above prices, the tax tariff with prices, and the Rentenwert with wages times the change of the
pension level the government projects to 2040; the contribution rate follows the same projection.
The amounts are computed without the legal rounding steps (§§ 121, 123 SGB VI).

The time grid is the person's age in whole years, `a = 0 … 101`; a payment in the year of age `a`
is made, on average, at `a + ½`, and weighted by the probability of being alive then, given that
the person is alive today (the age reached in 2026, or the start of the career if later).

The functions every scheme gives (`Scheme` in `Polity.Models.PensionCalc`): the contributions by
age, the own and the survivors' benefits by age, gross and net. The statistics (expected sums,
internal rates of return, break-even ages) are computed from these.
-/

namespace Polity.PensionCalc.Grv

open Polity Polity.Lang

/-! ## The rules of the pension -/

/-- The contribution rate of a year, in %: the rates in force to 2026, then the government's
projection (the rate of 2026 if the projection is not chosen). -/
model_fn rateAt (year : num) : num :=
  if projection && year > baseYear then projectedRate[year] else rateByYear[year]

/-- The pension level of a year over that of 2026: how far the Rentenwert falls behind wages under
the sustainability factor once the hold line ends (always 1 if the projection is not chosen). -/
model_fn levelFactor (year : num) : num :=
  if projection then pensionLevel[year] / pensionLevel[baseYear] else 1

/-- The real growth of the Rentenwert a year from 2000 to 2025, in %: its own record, deflated by
consumer prices. -/
model_fn historyGrowth : num :=
  100 * ((pensionValue2025 / pensionValue2000) ^ (1 / 25) / (1 + priceGrowthHistory / 100) - 1)

/-- The Rentenwert in the year of age `a` (of calendar year `year`) over that of 2026, real: by
default with wages times the projected pension level; or at its real growth of 2000 to 2025, or
with prices, as the reader chooses. -/
model_fn valueFactor (a : num) (year : num) : num :=
  if rentenwertPath == 1 then (1 + historyGrowth() / 100) ^ (birthYear + a - baseYear)
  else if rentenwertPath == 2 then 1
  else growth(a) * levelFactor(year)

/-- The year the pension starts. -/
model_fn startYear : num :=
  birthYear + startAge / 12

/-- The years of contributions made by the start of the pension. -/
model_fn yearsPaid : num :=
  max(0, min(contributionYears, startAge / 12 - careerStart))

/-- The years counted for the waiting periods by the start: those with contributions and the
further years without earnings. -/
model_fn waitingYears : num :=
  yearsPaid() + creditedYears

/-- The share of the year of age `a` with contributions. -/
model_fn contributionShare (a : num) : num :=
  let stop := min(careerStart + contributionYears, startAge / 12)
  if a < careerStart then 0 else min(1, max(0, stop - a))

/-- The earnings points from contributions: each year the earnings, capped at the ceiling of that
year (from 1.47 to 2.14 times the average since 1957). -/
model_fn workPoints : num :=
  sum a in [0 : 102] => contributionShare(a) * min(earnings, ceilingRatio[birthYear + a])

/-- The contribution of the year of age `a`, the employee's half, in euros of 2026, at the rate
and ceiling of that year. -/
model_fn halfContribution (a : num) : num :=
  let year := birthYear + a
  rateAt(year) / 200 * min(earnings, ceilingRatio[year]) * averageEarnings * growth(a)
    * contributionShare(a)

/-- The age, in months, the person can draw a pension from: the age at which the years of
contributions and the further years credited reach 35, but not before 63, else the
Regelaltersgrenze. -/
model_fn earliestStart : num :=
  let normal := normalAge[birthYear]
  let reached := careerStart + max(0, longWaiting - creditedYears)
  if contributionYears + creditedYears >= longWaiting then min(normal, max(earliestAge, 12 * reached))
  else normal

/-- Whether the pension can start at `startAge`: from the Regelaltersgrenze, or from 63 after 35
years. -/
model_fn startAllowed : bool :=
  startAge >= normalAge[birthYear] || (waitingYears() >= longWaiting && startAge >= earliestAge)

/-- The Rentenzugangsfaktor: 0.3 % less for each month drawn before the Regelaltersgrenze, unless
45 years entitle to a pension without deductions, and 0.5 % more for each month after it. -/
model_fn accessFactor : num :=
  step normal "Regelaltersgrenze" "months" := normalAge[birthYear]
  step waiting "Years counted for the waiting periods by the start" "years" := waitingYears()
  let free := waiting >= veryLongWaiting && startAge >= longServiceAge[birthYear]
  step early "Months drawn before the Regelaltersgrenze, with deductions" "months" :=
    if free then 0 else max(0, normal - startAge)
  step late "Months drawn after the Regelaltersgrenze" "months" := max(0, startAge - normal)
  step factor "Rentenzugangsfaktor" := 1 - earlyDeduction * early + lateIncrease * late
  factor

/-- The earnings points: from contributions, the earnings capped at the ceiling, and for
raising children. The points for raising a child are added to those of the same years' earnings
only up to the ceiling (§ 70 Abs. 2 SGB VI): the model takes the parent to have earned the stated
multiple while raising the child, and the ceiling of 2026. -/
model_fn points : num :=
  step work "Earnings points from contributions" "EP" := workPoints()
  step room "Earnings points a year left below the ceiling for raising children" "EP" :=
    min(1, max(0, ceiling / averageEarnings - earnings))
  step children "Earnings points for raising children" "EP" :=
    if childCredit then (childrenBefore1992 * childPointsBefore1992
      + childrenSince1992 * childPointsSince1992) * room else 0
  work + children

/-- The gross pension a month at the start, in euros of 2026: points × access factor ×
Rentenwert, the Rentenwert grown to the start with wages and the projected pension level (or
as the reader chooses). -/
model_fn grossMonthly : num :=
  step ep "Earnings points" "EP" := points()
  step zf "Rentenzugangsfaktor" := accessFactor()
  step value "Rentenwert at the start, in euros of 2026" "€" :=
    pensionValue * valueFactor(startAge / 12 - 0.5, startYear())
  step monthly "Gross pension a month at the start" "€" := ep * zf * value
  monthly

/-- The share of the year of age `a` in which the pension is paid. -/
model_fn paidShare (a : num) : num :=
  min(1, max(0, a + 1 - startAge / 12))

/-- The gross pension in the year of age `a`, in euros of 2026, if the person is alive. -/
model_fn grossAt (monthly : num) (a : num) : num :=
  12 * monthly * paidShare(a) * valueFactor(a, birthYear + a)
    / valueFactor(startAge / 12 - 0.5, startYear())

/-- The taxable part of the own pension of a year: the pension less the allowance fixed in euros
at the start, worth less each year by inflation. -/
model_fn taxablePart (monthly : num) (gross : num) (a : num) : num :=
  let share := taxableShare[birthYear + startAge / 12] / 100
  let fixed := (1 - share) * 12 * monthly * paidShare(a)
  let years := max(0, a + 0.5 - startAge / 12)
  max(0, gross - fixed / (1 + inflation / 100) ^ years)

/-- The tax the own pension adds in the year of age `a`: while the spouse is alive, the joint tax
on both incomes less the joint tax on the spouse's alone (a married couple is assessed jointly
with or without the pension); after the spouse's death, the tax on the pension alone. A private
premium is deductible with or without the pension, less the tax-free subsidy (in the health cost);
the spouse's own premium is left out. -/
model_fn ownTax (monthly : num) (gross : num) (a : num) (spouseAlive : num) : num :=
  let own := max(0, taxablePart(monthly, gross, a) - pensionAllowance - healthCost(gross)) - specialAllowance
  let partner := spouseTaxable(a) - specialAllowance
  let premium := premiumDeduction()
  let alone := taxes(max(0, own - premium), false)
  let together := taxes(max(0, own + partner - premium), true) - taxes(max(0, partner - premium), true)
  if married then spouseAlive * together + (1 - spouseAlive) * alone else alone

/-! ## Benefits and contributions by age -/

/-- The expected own pension by age, gross or net of health insurance and tax. -/
model_fn ownFlows (net : bool) : vec :=
  let monthly := grossMonthly()
  let alive := ownSurvival()
  let spouse := spouseSurvival()
  tabulate a in [0 : 102] =>
    let gross := grossAt(monthly, a)
    let value := if net && gross > 0
      then gross - healthCost(gross) - ownTax(monthly, gross, a, midYear(spouse, a))
      else gross
    midYear(alive, a) * value

/-- Whether the old law of survivors' pensions applies: married before 2002, one spouse born
before 1962 (§ 255 Abs. 1, § 242a Abs. 1 SGB VI). -/
model_fn oldLaw : bool :=
  married && marriedBefore2002 && min(birthYear, spouseBirthYear) < oldLawBirth

/-- The survivor's pension a year for a death in or before the year of age `a`: 55 % of the
pension (60 % under the old law; 25 % for a survivor below 47, for two years, or without limit
under the old law), less 40 % of the survivor's income above the allowance. -/
model_fn survivorPension (monthly : num) (a : num) (share : num) : num :=
  let gross := grossAt(monthly, a) / max(paidShare(a), 0.000001)
  let income := pensionNetShare * spouseGross(a)
  let allowance := 12 * survivorAllowance * pensionValue * valueFactor(a, birthYear + a)
  max(0, share * gross - survivorOffset * max(0, income - allowance))

/-- The expected survivor's pension by the deceased's age, gross or net, from deaths after the
start of the pension; in the year of death the full pension for three months. The survivor's tax
is that the pension adds to the spouse's own, at the deceased's taxable share and without the
spouse's own allowance for a follow-on pension. -/
model_fn survivorFlows (net : bool) : vec :=
  let monthly := grossMonthly()
  let alive := ownSurvival()
  let spouse := spouseSurvival()
  let start := floor(startAge / 12)
  let old := oldLaw()
  tabulate a in [0 : 102] =>
    let spouseAge := a + birthYear - spouseBirthYear
    let big := spouseAge >= widowAge
    let share := if big then (if old then oldWidowShare else widowShare) else smallWidowShare
    let deadFrom := if big || old then start else max(start, a - smallWidowMonths / 12)
    let dead := max(0, alive[deadFrom] - midYear(alive, a))
    let dying := max(0, alive[a] - alive[a + 1])
    let pension := survivorPension(monthly, a, share)
    let quarter := deathQuarter / 12 * (grossAt(monthly, a) / max(paidShare(a), 0.000001) - pension)
    let gross := if married && a >= start then
      midYear(spouse, a) * (dead * pension + dying * quarter) else 0
    let partner := spouseTaxable(a)
    let added := taxes(max(0, partner + pension * taxableShare[birthYear + startAge / 12] / 100
      - healthCost(pension)), false) - taxes(max(0, partner), false)
    if net && gross > 0 then gross * (1 - (healthCost(pension) + added) / max(pension, 1)) else gross

/-- The contributions by age, expected: the employee's half or the whole, before or after
the income tax they save. The employee's half was deductible in the share the law of each year
allowed (none before 2005, in the model's approximation; all from 2023); the employer's half would
be taxed as wages if paid out. The tax is the tariff of 2026 in euros of 2026 for every year, on
the wage less the employee's health, care and unemployment contributions. -/
model_fn contributionFlows (full : bool) (net : bool) : vec :=
  let alive := ownSurvival()
  let childless := childrenBefore1992 + childrenSince1992 == 0
  tabulate a in [0 : 102] =>
    let year := birthYear + a
    let share := contributionShare(a)
    let wage := earnings * averageEarnings * growth(a)
    let insured := min(earnings, ceilingRatio[year]) * averageEarnings * growth(a)
    let half := halfContribution(a) / max(share, 0.000001)
    let care := careRate / 2 + (if childless then childlessSurcharge else 0)
    let others := min(wage, healthCeiling * growth(a)) * ((healthRate + topUp) / 2 + care) / 100
      + insured * unemploymentRate / 200
    let base := max(0, wage - workAllowance - specialAllowance - others)
    let income := max(0, base - deductibleShare[year] / 100 * half)
    let saved := taxes(base, false) - taxes(income, false)
    let wageTax := taxes(income + half, false) - taxes(income, false)
    let paid := if full then (if net then 2 * half - saved - wageTax else 2 * half)
      else (if net then half - saved else half)
    if share > 0 then midYear(alive, a) * share * paid else 0

/-! ## Statistics -/

/-- Benefits less contributions, by age. -/
model_fn netFlows (net : bool) (full : bool) : vec :=
  let own := ownFlows(net)
  let surv := survivorFlows(net)
  let paid := contributionFlows(full, net)
  tabulate a in [0 : 102] => own[a] + surv[a] - paid[a]

/-- The expected pensions of the person and the survivor, by age. -/
model_fn benefitFlows (net : bool) : vec :=
  let own := ownFlows(net)
  let surv := survivorFlows(net)
  tabulate a in [0 : 102] => own[a] + surv[a]

/-- The first age by which the pensions received, summed in euros of 2026, reach the
contributions paid, for a person who lives that long; not a number if never by 101. -/
model_fn breakEven (full : bool) : num :=
  let monthly := grossMonthly()
  let times := if full then 2 else 1
  let balance := scan acc := 0 for a in [0 : 102] =>
    acc + grossAt(monthly, a) - times * halfContribution(a)
  fold found := 0 / 0 for a in [0 : 102] =>
    if found >= 0 then found
    else if balance[a] >= 0 && a >= startAge / 12 then a + 1 else found

/-! ## The numbers the calculator shows -/

/-- The net pension a month in the first full year, after health and care insurance and the tax
it adds (jointly assessed if married). -/
model_fn netMonthly : num :=
  step gross "Gross pension a month at the start" "€" := grossMonthly()
  let a := floor(startAge / 12) + 1
  let annual := 12 * gross
  step health "Health and care insurance a month" "€" := healthCost(annual) / 12
  step tax "Income tax, surcharge and church tax the pension adds, a month" "€" :=
    ownTax(gross, annual, a, if married then 1 else 0) / 12
  gross - health - tax

/-- The expected years of drawing the own pension, given alive today. -/
model_fn expectedYears : num :=
  let alive := ownSurvival()
  sum a in [0 : 102] => midYear(alive, a) * paidShare(a)

/-- The expected sum of all pensions, own and survivor's, gross, in euros of 2026, undiscounted. -/
model_fn expectedLifetime : num :=
  let flows := benefitFlows(false)
  step total "Expected pensions, own and survivor's, gross, undiscounted" "€" :=
    sum a in [0 : len(flows)] => flows[a]
  total

/-- The expected sum of all pensions, net of health insurance and tax. -/
model_fn expectedLifetimeNet : num :=
  let flows := benefitFlows(true)
  sum a in [0 : len(flows)] => flows[a]

/-- The value today of the expected pensions, gross, at the real discount rate. -/
model_fn pensionWealth : num :=
  step rate "Real discount rate" "%" := discount
  presentValue(benefitFlows(false), rate / 100, conditionAge())

/-- Whether the returns shown are an upper bound: the law of 2026 is held fixed, or the pension
starts after the hold line of 2031 ends, so that most of it is paid after 2040, where the projection
ends and its values are held while the population keeps ageing. -/
model_fn upperBound : bool :=
  !projection || startYear() > holdLineEnd

/-- Whether the pension starts after the hold line under the projection: most of it is paid
after 2040, where the projection ends. -/
model_fn afterHoldLine : bool :=
  projection && startYear() > holdLineEnd

/-- Whether the law of 2026 is held fixed instead of the projection, with a Rentenwert that
follows wages. -/
model_fn frozenLaw : bool :=
  !projection && rentenwertPath == 0

/-- The internal rate of return on the employee's half of the contributions, gross. -/
model_fn returnEmployee : num :=
  step irr "Internal rate of return on the employee's contributions, gross" "%" :=
    internalRate(netFlows(false, false), conditionAge())
  irr

/-- The internal rate of return on the whole contribution, gross. -/
model_fn returnFull : num :=
  step irr "Internal rate of return on the whole contribution, gross" "%" :=
    internalRate(netFlows(false, true), conditionAge())
  irr

/-- The internal rate of return on the employee's half after tax: net pensions against the
contributions less the tax they save. -/
model_fn returnEmployeeNet : num :=
  step irr "Internal rate of return on the employee's contributions, after tax and health insurance" "%" :=
    internalRate(netFlows(true, false), conditionAge())
  irr

/-- The internal rate of return on the whole contribution after tax. -/
model_fn returnFullNet : num :=
  step irr "Internal rate of return on the whole contribution, after tax and health insurance" "%" :=
    internalRate(netFlows(true, true), conditionAge())
  irr

/-- The age by which the gross pensions received reach the employee's contributions. -/
model_fn breakEvenEmployee : num := breakEven(false)

/-- The age by which the gross pensions received reach the whole contributions. -/
model_fn breakEvenFull : num := breakEven(true)

end Polity.PensionCalc.Grv
