import Polity.Models.PensionCalc.Grv
import Polity.Models.PensionCalc.BaevParams

/-!
# The pension of one member of the Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte

The second scheme of the calculator, in the model language: the professional pension of
physicians, dentists and veterinarians in Baden-Württemberg, under its Satzung of 2021. A member
who is employed, and exempt from the statutory pension under § 6 SGB VI, pays at least what the
statutory pension would charge, half of it paid by the employer (§ 172a SGB VI); a self-employed
member pays 12 % of the income from the profession, alone. Each year's levy over that year's
Durchschnittsabgabe is the Jahresleistungszahl, whatever the age at which it is paid; the pension
a month is their sum times the Punktwert, cut for each month before the Altersgrenze and raised
for each month after it.

The time grid, survival, tax and present values are those of the statutory pension
(`Polity.Models.PensionCalc.Common`); so are the inputs the two schemes share. Everything is in
euros of 2026, real: wages and contributions grow with `indexation`, the Punktwert with
`pointGrowth`, an assumption, since the scheme sets it each year from its accounts and promises
no indexation. The contribution rate of the statutory pension, which sets an employee's levy,
follows the government's projection if it is chosen.

A pension before the Altersgrenze is computed only for a member who gives up practising for good;
without that, only a partial pension could start early, which the model does not compute. Between
the end of work and the start, a member owes a levy while no full pension can be claimed
(§ 22 Abs. 1, 3): the model charges the reduced levy of a member who no longer practises, 10 % of
the Durchschnittsabgabe (§ 23 Abs. 3), up to the vorgezogene Altersgrenze for a member who gives
up practising, else up to the Altersgrenze, and credits its Jahresleistungszahl.

Left out: the Berufsunfähigkeitsrente, orphans' pensions and the Kinderzuschlag, voluntary extra
contributions, partial pensions, the Öffnungsklausel of the income tax (§ 22 Nr. 1 Satz 3 a bb
Satz 2 EStG), and the cut of a survivor's pension for a spouse more than 15
years younger without a child of the marriage (§ 27 Abs. 3).
-/

namespace Polity.PensionCalc.Baev

open Polity Polity.Lang

/-! ## The inputs of this scheme only -/

/-- The earnings, with the range of this scheme: in the Versorgungsanstalt the whole income from
the profession counts, up to the Höchstabgabe. -/
def earnings : Input :=
  let hoechst := maxLevy.value * averageLevyFactor.value * ceiling.value / (levyRate.value / 100) / averageEarnings.value
  { PensionCalc.earnings with
    max := 5.5,
    description := s!"Gross income from the profession as a multiple of the average earnings of all \
      insured ({formatNumber averageEarnings.value 0} € in 2026). In the Versorgungsanstalt all of it \
      counts: the levy is {formatNumber levyRate.value 0} % of it, for an employee at least the \
      statutory contribution, up to the Höchstabgabe, which {formatNumber hoechst 1} times the \
      average reaches in 2026. The statutory pension counts earnings only up to its contribution \
      ceiling, {formatNumber (ceiling.value / averageEarnings.value) 2} times the average in 2026." }

def selfEmployed : Input :=
  { name := "selfEmployed", ty := .bool, label := "Self-employed", default := 0,
    description := "In the Versorgungsanstalt: self-employed members pay 12 % of their income from \
      the profession, alone; employed members exempt from the statutory pension pay at least what \
      it would charge, and the employer pays half of that." }

def giveUpPractice : Input :=
  { name := "giveUpPractice", ty := .bool, label := "Gives up practising for good at the start",
    default := 1,
    description := "In the Versorgungsanstalt: a full pension before the Altersgrenze needs this, \
      and is then cut by 0.34 % a month (born from 1961). Without it, only a partial pension can \
      start before the Altersgrenze, which the calculator does not compute: the pension then starts \
      at the Altersgrenze at the earliest." }

def pointGrowth : Input :=
  { name := "pointGrowth", label := "Real growth of the Punktwert a year", default := -0.9,
    min := -3, max := 2.5, step := 0.1, unit := "%",
    description := "The Versorgungsanstalt raises its Punktwert, for pensions and entitlements \
      alike, as its accounts allow. From 2000 to 2025 it rose 0.9 % a year less than prices; \
      the analysis computes this from the published values." }

def startAge : Input :=
  { name := "startAge", label := "Age the pension starts", default := 804, min := 744, max := 840,
    unit := "months",
    description := "From 62, the earliest age in the Versorgungsanstalt for those born from 1961, \
      or 63 in the statutory pension, to 70, by month." }

/-- The inputs of the scheme, in the order the calculator shows them: the shared ones of
`Common` and the three of this scheme. -/
def inputs : Array Input :=
  #[birthYear, female, earnings, careerStart, contributionYears, selfEmployed, childrenBefore1992,
    childrenSince1992, startAge, giveUpPractice, married, spouseBirthYear, spouseFemale,
    spousePension, insurance, topUp, privatePremium, churchTax, churchRate, projection, indexation,
    pointGrowth, inflation, discount]

/-! ## Contributions and Jahresleistungszahlen -/

/-- The Durchschnittsabgabe of a year, in euros of that year: 0.172 times the contribution
ceiling, rounded up to euros divisible by twelve. -/
model_fn averageLevy (year : num) : num :=
  12 * (0 - floor(0 - averageLevyFactor * bbgByYear[year] / 12))

/-- The levy of a year over its Durchschnittsabgabe: the Jahresleistungszahl of a full year
(1 is 100 %). The levy is 12 % of the income, for an employee at least the contribution the
statutory pension would charge on the wage up to the ceiling, never below the Mindestabgabe or
above the Höchstabgabe. The income is that of the same year. The Satzung takes the income of the
year before last (§ 23 Abs. 1) but sets the levy against the Durchschnittsabgabe of the year
itself (§ 28 Abs. 3), which moves with that year's ceiling: for a member whose levy is 12 % of the
income, the model's points are higher by about two years' nominal wage growth, some 5 %, and so is
the levy; for an employee whose levy is the statutory contribution of the year, nothing changes. -/
model_fn yearPoints (year : num) : num :=
  let income := earnings * averageByYear[year]
  let average := averageLevy(year)
  let statutory := if selfEmployed then 0 else Grv.rateAt(year) / 100 * min(income, bbgByYear[year])
  let levy := max(max(levyRate / 100 * income, statutory), minLevy * average)
  min(levy, maxLevy * average) / average

/-- The levy on the work in the year of age `a`, in euros of 2026: the year's points times the
Durchschnittsabgabe, valued like wages. -/
model_fn workLevyAt (a : num) : num :=
  let year := birthYear + a
  yearPoints(year) * averageLevy(year) / averageByYear[year] * averageEarnings * growth(a)
    * Grv.contributionShare(a)

/-- The share of the year of age `a` after the end of work and before the start in which a levy is
owed, because no full pension can yet be claimed (§ 22 Abs. 1, 3): up to the vorgezogene
Altersgrenze for a member who gives up practising for good, up to the Altersgrenze for one who
does not. Reading the Satzung, a member past the vorgezogene Altersgrenze who has given up
practising can claim a full pension, cut for the months before the Altersgrenze, and so owes
none; the model takes this reading. A member still practising has no such claim before the
Altersgrenze (`earliestStart`). -/
model_fn gapShare (a : num) : num :=
  let ended := careerStart + contributionYears
  let claim := if giveUpPractice then baevEarlyAge[birthYear] else baevNormalAge[birthYear]
  let stop := min(startAge, claim) / 12
  if a < careerStart then 0 else max(0, min(a + 1, stop) - max(a, ended))

/-- The levy of the year of age `a` between the end of work and the start, in euros of 2026: the
reduced levy of a member who does not practise, on application (§ 23 Abs. 3), paid alone. -/
model_fn gapLevyAt (a : num) : num :=
  let year := birthYear + a
  gapShare(a) * reducedLevy * averageLevy(year) / averageByYear[year] * averageEarnings * growth(a)

/-- The whole levy in the year of age `a`, in euros of 2026. -/
model_fn levyAt (a : num) : num :=
  workLevyAt(a) + gapLevyAt(a)

/-- The employer's part in the year of age `a`: half the contribution the statutory pension would
charge (§ 172a SGB VI), none for the self-employed. -/
model_fn employerAt (a : num) : num :=
  if selfEmployed then 0 else Grv.halfContribution(a)

/-- The sum of the Jahresleistungszahlen from contributions, of the work and of the years between
the end of work and the start (1 is 100 %). -/
model_fn points : num :=
  sum a in [0 : 102] => Grv.contributionShare(a) * yearPoints(birthYear + a) + gapShare(a) * reducedLevy

/-- The difference, summed over the years and in euros of 2026, between the levy and the
contribution the statutory pension would charge for the same work, both whole; with the levy
between the end of work and the start, which the statutory pension does not charge. -/
model_fn contributionGap : num :=
  sum a in [0 : 102] =>
    let levy := workLevyAt(a)
    let statutory := 2 * Grv.halfContribution(a)
    max(levy - statutory, statutory - levy) + gapLevyAt(a)

/-- Whether the member pays the same into the Versorgungsanstalt as into the statutory pension:
an employee whose levy is the statutory contribution every year (below 1.55 times the ceiling and
above the Mindestabgabe) and who owes no levy after the end of work. -/
model_fn sameContributions : bool :=
  contributionGap() < 1

/-- Whether the contributions to the two schemes differ. -/
model_fn otherContributions : bool :=
  contributionGap() >= 1

/-! ## When the pension starts, and how much it is -/

/-- The age, in months, the pension can start from: the vorgezogene Altersgrenze for a member who
gives up practising for good, else the Altersgrenze (before it, only a partial pension, which the
model does not compute); but not before 2026, the year of the rules. -/
model_fn earliestStart : num :=
  let first := if giveUpPractice then baevEarlyAge[birthYear] else baevNormalAge[birthYear]
  max(first, 12 * (baseYear - birthYear))

/-- Whether the pension can start at `startAge`. There is no waiting period and no upper age. -/
model_fn startAllowed : bool :=
  startAge >= earliestStart()

/-- The factor on the sum of the Jahresleistungszahlen: cut for each month before the Altersgrenze,
0.34 % after giving up practising (born from 1961), and 0.45 % more for each month after it. (The
cut of 0.45 % for a member still practising applies to a partial pension, which the model does not
start before the Altersgrenze.) -/
model_fn accessFactor : num :=
  step normal "Altersgrenze of the Versorgungsanstalt" "months" := baevNormalAge[birthYear]
  step early "Months drawn before the Altersgrenze" "months" := max(0, normal - startAge)
  step late "Months drawn after the Altersgrenze" "months" := max(0, startAge - normal)
  step cut "Cut per month drawn early" "%" := if giveUpPractice then quitDeduction[birthYear] else practiceDeduction
  step factor "Factor on the sum of the Jahresleistungszahlen" := 1 - cut / 100 * early + baevLateIncrease / 100 * late
  factor

/-- The Punktwert in the middle of the year of age `a` over that of mid-2026, real. -/
model_fn pointFactor (a : num) : num :=
  (1 + pointGrowth / 100) ^ (birthYear + a - baseYear)

/-- The pension a month at the start for a sum of Jahresleistungszahlen, in euros of 2026. -/
model_fn ruhegeld (sumPoints : num) : num :=
  sumPoints * accessFactor() * pointValue * pointFactor(startAge / 12 - 0.5)

/-- The gross pension a month at the start, in euros of 2026: the sum of the Jahresleistungszahlen
times the factor times the Punktwert, grown to the start by the assumed real growth. -/
model_fn grossMonthly : num :=
  step jlz "Sum of the Jahresleistungszahlen" := points()
  step zf "Factor for the start" := accessFactor()
  step value "Punktwert at the start, in euros of 2026" "€" := pointValue * pointFactor(startAge / 12 - 0.5)
  step monthly "Gross pension a month at the start" "€" := jlz * zf * value
  monthly

/-- The gross pension in the year of age `a`, in euros of 2026, if the member is alive. -/
model_fn pensionAt (monthly : num) (a : num) : num :=
  12 * monthly * Grv.paidShare(a) * pointFactor(a) / pointFactor(startAge / 12 - 0.5)

/-! ## Health insurance and tax -/

/-- The health and care contributions on a pension of the scheme a year. In the statutory health
insurance, compulsory (KVdR, which needs a statutory pension and nine tenths of the second half of
working life insured) or voluntary, the member pays the whole general rate, the fund's additional
contribution and the care contribution alone (§§ 229, 237, 248, 250 SGB V; §§ 57, 59 SGB XI),
up to the ceiling; a voluntary member pays on other income too, which the model leaves out. A
private insurance takes a premium that does not depend on the pension, and the scheme pays no
subsidy towards it. -/
model_fn memberHealthCost (gross : num) : num :=
  let base := min(gross, healthCeiling)
  let care := careRate + (if childrenBefore1992 + childrenSince1992 == 0 then childlessSurcharge else 0)
  if insurance == 2 then 0 else base * (healthRate + topUp + care) / 100

/-- The spouse's taxable income a year from the spouse's own pension, as in
`Polity.PensionCalc.spouseTaxable`, but with the member's health insurance under the rules of this
scheme. -/
model_fn spouseIncome (a : num) : num :=
  let gross := spouseGross(a)
  let share := taxableShare[spouseBirthYear + normalAge[spouseBirthYear] / 12] / 100
  max(0, gross * share - pensionAllowance - memberHealthCost(gross))

/-- The tax the pension adds in the year of age `a`, as for the statutory pension: the same
taxable share by the year of the start (§ 22 Nr. 1 Satz 3 a aa EStG), jointly assessed while the
spouse lives; a private premium is deductible, and the scheme pays no subsidy to subtract from it
(§ 10 Abs. 1 Nr. 3 EStG). The Öffnungsklausel, which taxes the part of a pension from levies above
the statutory maximum paid for ten years before 2005 at the lower Ertragsanteil, is left out. -/
model_fn ownTax (monthly : num) (gross : num) (a : num) (spouseAlive : num) : num :=
  let own := max(0, Grv.taxablePart(monthly, gross, a) - pensionAllowance - memberHealthCost(gross)) - specialAllowance
  let partner := spouseIncome(a) - specialAllowance
  let premium := premiumDeduction()
  let alone := taxes(max(0, own - premium), false)
  let together := taxes(max(0, own + partner - premium), true) - taxes(max(0, partner - premium), true)
  if married then spouseAlive * together + (1 - spouseAlive) * alone else alone

/-! ## Benefits and contributions by age -/

/-- The expected own pension by age, gross or net. -/
model_fn ownFlows (net : bool) : vec :=
  let monthly := grossMonthly()
  let alive := ownSurvival()
  let spouse := spouseSurvival()
  tabulate a in [0 : 102] =>
    let gross := pensionAt(monthly, a)
    let value := if net && gross > 0
      then gross - memberHealthCost(gross) - ownTax(monthly, gross, a, midYear(spouse, a))
      else gross
    midYear(alive, a) * value

/-- The expected survivor's pension by the deceased's age: 60 % of the pension from the month
after the death (of the pension as cut or raised for its start: the Satzung says 60 % "der Summe
der Jahresleistungszahlen", § 28 Abs. 2, and the scheme's website "des zugrundeliegenden
Ruhegeldes"; the model's reading is an assumption), at any age of the spouse and without an income test, and the Sterbegeld of two
monthly pensions in the year of death; for deaths after the start, of a marriage made before it
(one made while drawing the pension gives no survivor's pension, § 27 Abs. 2 Nr. 2). The tax is
that the pension adds to the spouse's own, at the deceased's taxable share. -/
model_fn survivorFlows (net : bool) : vec :=
  let monthly := grossMonthly()
  let alive := ownSurvival()
  let spouse := spouseSurvival()
  let start := floor(startAge / 12)
  tabulate a in [0 : 102] =>
    let full := pensionAt(monthly, a) / max(Grv.paidShare(a), 0.000001)
    let pension := baevWidowShare * full
    let dead := max(0, alive[start] - midYear(alive, a))
    let dying := max(0, alive[a] - alive[a + 1])
    let grant := deathGrant / 12 * full
    let gross := if married && a >= start then midYear(spouse, a) * (dead * pension + dying * grant) else 0
    let partner := spouseIncome(a)
    let added := taxes(max(0, partner + pension * taxableShare[birthYear + startAge / 12] / 100
      - memberHealthCost(pension)), false) - taxes(max(0, partner), false)
    if net && gross > 0 then gross * (1 - (memberHealthCost(pension) + added) / max(pension, 1)) else gross

/-- The contributions by age, expected: the member's part (the levy less the employer's half of
the statutory contribution) or the whole levy, before or after the income tax. The levy is
deductible as a basic pension contribution in the share of each year's law, less the tax-free
employer's part (§ 10 Abs. 1 Nr. 2 a, Abs. 3 EStG; none before 2005 in the model's approximation);
the employer's part would be taxed as wages if paid out. The levy between the end of work and the
start is paid alone, from no income, and saves no tax. The tax is that of 2026 on the income
less the lump sums and the employee's health, care and (if employed) unemployment contributions. -/
model_fn contributionFlows (full : bool) (net : bool) : vec :=
  let alive := ownSurvival()
  let childless := childrenBefore1992 + childrenSince1992 == 0
  tabulate a in [0 : 102] =>
    let year := birthYear + a
    let share := Grv.contributionShare(a)
    let total := workLevyAt(a) / max(share, 0.000001)
    let employer := employerAt(a) / max(share, 0.000001)
    let wage := earnings * averageEarnings * growth(a)
    let insured := min(earnings, ceilingRatio[year]) * averageEarnings * growth(a)
    let care := careRate / 2 + (if childless then childlessSurcharge else 0)
    let others := min(wage, healthCeiling * growth(a)) * ((healthRate + topUp) / 2 + care) / 100
      + (if selfEmployed then 0 else insured * unemploymentRate / 200)
    let base := max(0, wage - (if selfEmployed then 0 else workAllowance) - specialAllowance - others)
    let deductible := max(0, provisionShare[year] / 100 * total - employer)
    let income := max(0, base - deductible)
    let saved := taxes(base, false) - taxes(income, false)
    let wageTax := taxes(income + employer, false) - taxes(income, false)
    let paid := if full then (if net then total - saved - wageTax else total)
      else (if net then total - employer - saved else total - employer)
    midYear(alive, a) * ((if share > 0 then share * paid else 0) + gapLevyAt(a))

/-! ## Statistics -/

model_fn netFlows (net : bool) (full : bool) : vec :=
  let own := ownFlows(net)
  let surv := survivorFlows(net)
  let paid := contributionFlows(full, net)
  tabulate a in [0 : 102] => own[a] + surv[a] - paid[a]

model_fn benefitFlows (net : bool) : vec :=
  let own := ownFlows(net)
  let surv := survivorFlows(net)
  tabulate a in [0 : 102] => own[a] + surv[a]

/-- The first age by which the pensions received reach the contributions paid, the member's part
or the whole, for a member who lives that long; not a number if never by 101. -/
model_fn breakEven (full : bool) : num :=
  let monthly := grossMonthly()
  let balance := scan acc := 0 for a in [0 : 102] =>
    acc + pensionAt(monthly, a) - (if full then levyAt(a) else levyAt(a) - employerAt(a))
  fold found := 0 / 0 for a in [0 : 102] =>
    if found >= 0 then found
    else if balance[a] >= 0 && a >= startAge / 12 then a + 1 else found

/-! ## The numbers the calculator shows -/

/-- The net pension a month in the first full year, after health and care insurance and tax. -/
model_fn netMonthly : num :=
  step gross "Gross pension a month at the start" "€" := grossMonthly()
  let a := floor(startAge / 12) + 1
  let annual := 12 * gross
  step health "Health and care insurance a month" "€" := memberHealthCost(annual) / 12
  step tax "Income tax, surcharge and church tax the pension adds, a month" "€" :=
    ownTax(gross, annual, a, if married then 1 else 0) / 12
  gross - health - tax

model_fn expectedYears : num :=
  let alive := ownSurvival()
  sum a in [0 : 102] => midYear(alive, a) * Grv.paidShare(a)

model_fn expectedLifetime : num :=
  let flows := benefitFlows(false)
  step total "Expected pensions, own and survivor's, gross, undiscounted" "€" :=
    sum a in [0 : len(flows)] => flows[a]
  total

model_fn expectedLifetimeNet : num :=
  let flows := benefitFlows(true)
  sum a in [0 : len(flows)] => flows[a]

model_fn pensionWealth : num :=
  step rate "Real discount rate" "%" := discount
  presentValue(benefitFlows(false), rate / 100, conditionAge())

/-- The returns are not bounds of a projection here: the Punktwert is an assumption the reader sets. -/
model_fn upperBound : bool := false

/-- Always: the Punktwert after 2026 is an assumption. -/
model_fn always : bool := true

model_fn returnEmployee : num :=
  step irr "Internal rate of return on the member's part of the levy, gross" "%" :=
    internalRate(netFlows(false, false), conditionAge())
  irr

model_fn returnFull : num :=
  step irr "Internal rate of return on the whole levy, gross" "%" :=
    internalRate(netFlows(false, true), conditionAge())
  irr

model_fn returnEmployeeNet : num :=
  step irr "Internal rate of return on the member's part of the levy, after tax and health insurance" "%" :=
    internalRate(netFlows(true, false), conditionAge())
  irr

model_fn returnFullNet : num :=
  step irr "Internal rate of return on the whole levy, after tax and health insurance" "%" :=
    internalRate(netFlows(true, true), conditionAge())
  irr

model_fn breakEvenEmployee : num := breakEven(false)

model_fn breakEvenFull : num := breakEven(true)

end Polity.PensionCalc.Baev
