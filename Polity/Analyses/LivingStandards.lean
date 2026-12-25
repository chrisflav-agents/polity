import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Living standards

The figures of the analysis, then its text. Pay, prices and incomes are compared with the base
year `base`.
-/

namespace Polity.Analyses.LivingStandards

open Polity

def focus : String := "DE"

/-- The year pay, prices and incomes are compared with. -/
def base : Nat := 2005

def capitalise (s : String) : String :=
  match s.toList with
  | c :: cs => String.ofList (c.toUpper :: cs)
  | [] => s

/-- Take-home pay against the prices of what it buys, both rebased to `base`. -/
def payPrices : Calc Figure := do
  let chain := s!"index:{base}"
  let pay ← Calc.need "take-home pay" (← Models.transformedLine focus "net-earnings"
    "Take-home pay" chain (some "--cat-1") base)
  let prices := #[("cpi", "Consumer prices", "--cat-2", "all prices"),
    ("rent-prices", "Rents", "--cat-3", "rents"),
    ("energy-prices", "Household energy", "--cat-4", "household energy"),
    ("food-prices", "Food", "", "food")]
  let lines ← prices.filterMapM fun (id, name, color, _) =>
    Models.transformedLine focus id name chain (if color.isEmpty then none else some color) base
  let all := #[pay] ++ lines
  let ends := all.filterMap fun l => (l.years.back?)
  let fin := ends.foldl min (ends[0]?.getD base)
  Calc.step s!"Divided take-home pay in {fin} by each price index in {fin}: what a year's pay \
    bought, compared with {base}." (some "change = (pay index ÷ price index − 1) × 100")
  let stats := (prices.zip lines).filterMap fun ((_, _, _, against), l) => do
    let e ← pay.valueIn fin
    let v ← l.valueIn fin
    return { label := s!"Bought in {fin}, measured in {against}", value := (e / v - 1) * 100,
             decimals := 1, unit := "%" }
  return { title := "Pay and prices", kind := .line, decimals := 1,
           yUnit := s!"index, {base} = 100",
           -- Food is in the figures, not drawn: four lines are enough.
           lines := all.filter (·.name != "Food"), stats }

/-- A family of percentiles in today's prices, with the real change of each and the spread. -/
def distribution (title family : String) (charted : Array String) : Calc Figure := do
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let ids := fam.members ++ fam.total.toArray
  let tones := #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  let step := if charted.size == 3 then 2 else 1
  let name (id : String) := capitalise (((Catalog.indicator? id).bind (·.group)).getD id)
  let all ← ids.filterMapM fun id => Models.transformedLine focus id (name id) "real"
  if all.isEmpty then throw s!"no series of {family}"
  let common := all.foldl (init := all[0]!.years) fun acc l => acc.filter l.years.contains
  let start := (common.find? (· ≥ base)).getD (common[0]?.getD base)
  let fin := common.back?.getD start
  Calc.step s!"Took the change after inflation of each percentile from {start} to {fin}, the \
    years all have." (some "change = (value(end) ÷ value(start) − 1) × 100")
  let changes := all.filterMap fun l => do
    let a ← l.valueIn start
    let b ← l.valueIn fin
    return ({ label := l.name, value := (b / a - 1) * 100, decimals := 1, unit := "%" } : Stat)
  let bottom := all[0]!
  let top := all.find? (·.id == charted.back!)
  let ratio (y : Nat) : Option Float := do
    let b ← bottom.valueIn y
    let t ← (← top).valueIn y
    if b > 0 then some (t / b) else none
  let spread : Array Stat := match top, ratio start, ratio fin with
    | some t, some r0, some r1 =>
      #[{ label := s!"{t.name} to {bottom.name.toLower}, {fin} (in {start}: {formatNumber r0})",
          value := r1, decimals := 1, unit := " times" }]
    | _, _, _ => #[]
  unless spread.isEmpty do
    Calc.step "Divided the top percentile drawn by the bottom one: how many times as much."
  let lines := charted.zipIdx.filterMap fun (id, i) =>
    (all.find? (·.id == id)).map fun l => { l with color := some tones[i * step]! }
  let unit := ((Catalog.indicator? all[0]!.id).map (·.unit)).getD ""
  return { title, kind := .line, decimals := 0, yUnit := s!"{unit}, today's prices", lines,
           stats := changes ++ spread }

def incomes : Calc Figure :=
  distribution "Incomes, bottom to top" "income-distribution"
    #["income-p10", "income-p25", "median-income", "income-p75", "income-p90"]

def earnings : Calc Figure :=
  distribution "Earnings, bottom to top" "earnings-distribution"
    #["earnings-p10", "earnings-p50", "earnings-p90"]

/-- The median income after inflation, its change since `base`. -/
def medianChange : Calc Quantity := do
  let l ← Calc.need "median income" (← Models.transformedLine focus "median-income" "Median" "real")
  let ys := l.years
  let start := (ys.find? (· ≥ base)).getD base
  let fin := ys.back?.getD start
  let a ← Calc.need s!"median income in {start}" (l.valueIn start)
  let b ← Calc.need s!"median income in {fin}" (l.valueIn fin)
  Calc.step s!"Took the change of the median income after inflation from {start} to {fin}."
    (some "(value(end) ÷ value(start) − 1) × 100")
  return { value := (b / a - 1) * 100, unit := "%" }

/-- The guaranteed minimum against the poverty threshold, in today's prices. -/
def minimum : Calc Figure := do
  let charted := #[("standard-rate", "Basic benefit", "--cat-1"),
    ("minimum-income-single", "Basic benefit with housing", "--cat-2"),
    ("poverty-threshold", "Poverty threshold", "--cat-3")]
  let lines ← charted.filterMapM fun (id, name, color) =>
    Models.transformedLine focus id name "real" (some color)
  if lines.size < 3 then throw "the series of the minimum are missing"
  let fin := lines.foldl (init := 3000) fun m l => min m (l.years.back?.getD 0)
  let family ← Models.transformedLine focus "minimum-income-family" "Couple with two \
    children" "real"
  let familyLine ← Models.transformedLine focus "poverty-threshold-family"
    "Threshold, couple with two children" "real"
  let valueAt (l : Line) (y : Nat) := l.valueIn y
  let euro (label : String) (v : Option Float) : Option Stat :=
    v.map fun v => { label, value := v, decimals := 0, unit := " €" }
  let share := do
    let a ← valueAt lines[1]! fin
    let b ← valueAt lines[2]! fin
    return a / b * 100
  Calc.step s!"Took the amounts per month in {fin}, and the minimum with housing as a share of \
    the poverty threshold."
  let familyStats : Array Stat := match family, familyLine with
    | some f, some t =>
      let y := min (f.years.back?.getD 0) (t.years.back?.getD 0)
      (#[euro s!"Couple with two children, {y}" (valueAt f y),
        euro s!"Their poverty threshold, {y}" (valueAt t y)]).filterMap id
    | _, _ => #[]
  let amounts := #[euro s!"Basic benefit, {fin}" (valueAt lines[0]! fin),
    euro s!"With housing, {fin}" (valueAt lines[1]! fin),
    euro s!"Poverty threshold, single adult, {fin}" (valueAt lines[2]! fin)]
  let shareStat : Array Stat := match share with
    | some v => #[{ label := "With housing, share of the threshold", value := v, decimals := 0,
                    unit := "%" }]
    | none => #[]
  return { title := "The minimum the state guarantees", kind := .line, decimals := 0,
           yUnit := "€ a month, today's prices", lines,
           stats := amounts.filterMap id ++ shareStat ++ familyStats }

def adequacy : Calc Figure := do
  let f ← Calc.seriesFigure "The minimum against the median"
    focus #[("minimum-income-adequacy", "Share of the median")] 0
  return f.withLatest "%"

/-- A family with members in ramp tones and the total as a dashed line. -/
def familyChart (title family total : String) (tones : Array String) : Calc Figure := do
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let name (id : String) := capitalise (((Catalog.indicator? id).bind (·.group)).getD id)
  let members ← (fam.members.filter (· != total)).zipIdx.filterMapM fun (id, i) =>
    Models.transformedLine focus id (name id) "" (tones[i]?)
  let t ← Models.transformedLine focus total (name total) "" (kind := .trend)
  let lines := members ++ t.toArray
  if lines.isEmpty then throw s!"no series of {family}"
  let unit := ((Catalog.indicator? total).map (·.unit)).getD ""
  let fig : Figure := { title, kind := .line, decimals := 1, yUnit := unit, lines }
  return fig.withLatest "%"

def housingShare : Calc Figure :=
  familyChart "Housing costs as a share of income" "housing-cost-share" "housing-cost-share"
    #["--seq-2", "--seq-5"]

def overburden : Calc Figure := do
  let f ← familyChart "Who spends over 40% of income on housing" "housing-overburden"
    "housing-cost-overburden" #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  return { f with stats := #[] }

end Polity.Analyses.LivingStandards

open Polity Polity.Doc Polity.Analyses.LivingStandards

def Polity.Analyses.LivingStandards.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Living standards" =>
%%%
slug := "living-standards"
date := "2026-12-18"
summary := "What work pays against what living costs; how incomes changed at the bottom, the middle and the top; the minimum the state guarantees; and what housing costs."
tags := #["incomes", "prices", "housing", "Germany"]
%%%

What work pays against what living costs; how incomes changed at the bottom, the middle and the top; the minimum the state guarantees; and what housing costs. Amounts of money are {model "real-prices"}[in today's prices], and pay and prices are compared with 2005.

# Pay and prices

Where pay rises faster than a price, the same work buys more.

:::figure payPrices
Take-home pay of a single worker on the average wage, against the prices of what it buys, with 2005 = 100. The figures above the chart say how much more or less a year's pay bought at the end than in 2005, measured in each price.
:::

# Incomes and earnings

After inflation, the median income changed by {value medianChange}[] since 2005.

:::figure incomes
Income after tax and benefits, adjusted for household size, in today's prices. Each line marks an income that a given share of people fall below: a tenth below the 10th percentile, half below the median, the middle value. The figures and the data also show the 95th and 99th percentiles.
:::

:::figure earnings
Monthly pay before tax of full-time employees, in today's prices, from the Structure of Earnings Survey, held every four years.
:::

# The guaranteed minimum

:::figure minimum
What the state guarantees an adult without work, per month in today's prices. The basic benefit should pay for food, clothes, household electricity, transport, communication and a little social life; the job centre pays rent and heating on top, at what they cost, where it thinks them reasonable. The OECD assumes a typical housing cost. The benefit was called Sozialhilfe until 2004, Arbeitslosengeld II from 2005 and Bürgergeld from 2023.
:::

:::figure adequacy
The minimum income of a single adult without work, housing included, as a share of the median household income after tax and benefits.
:::

# Housing

:::figure housingShare
Rent or mortgage interest, heating, water and other housing costs, less housing benefit, as a share of household income after tax and benefits. The dashed line is everyone.
:::

:::figure overburden
Share of people in each fifth of incomes, from the poorest to the richest, whose household spends more than 40% of its income after tax and benefits on housing. The dashed line is everyone.
:::
