import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Living standards

The figures of the analysis, then its text. Pay, prices and incomes are compared with the base
year `base`. Where a provider flags a break in a series (`b`), the comparison ends before it or
is made within the stretches between breaks, and the break is named in a note.
-/

namespace Polity.Analyses.LivingStandards

open Polity

def focus : String := "DE"

/-- The year pay, prices and incomes are compared with: the first year of Arbeitslosengeld II and
of EU-SILC. -/
def base : Nat := 2005

def capitalise (s : String) : String :=
  match s.toList with
  | c :: cs => String.ofList (c.toUpper :: cs)
  | [] => s

/-- Years in words: `2020`, `2005 and 2020`, `2005, 2020 and 2023`. -/
def yearWords (ys : Array Nat) : String :=
  match ys.toList.reverse with
  | [] => ""
  | [y] => toString y
  | y :: rest => ", ".intercalate (rest.reverse.map toString) ++ s!" and {y}"

/-- A year quoted in the text. -/
def yearQ (y : Nat) : Quantity := { value := y.toFloat, decimals := 0, text := toString y }

def pct (v : Float) (decimals : Nat := 1) : Quantity := { value := v, decimals, unit := "%" }

/-- The change from `a` to `b`, in percent. -/
def change (a b : Float) : Float := (b / a - 1) * 100

/-- The years from `since` in which the provider flags a break in the series (flag `b`). -/
def breakYears (id : String) (since : Nat := 0) : Calc (Array Nat) := do
  let some s ← Calc.series? focus id | return #[]
  return s.observations.filterMap fun o =>
    if o.flag.any (·.contains 'b') && o.period.year ≥ since then some o.period.year else none

/-- The breaks of several series, each year once, in order. -/
def breakYearsOf (ids : Array String) (since : Nat := 0) : Calc (Array Nat) := do
  let mut out : Array Nat := #[]
  for id in ids do
    for y in ← breakYears id since do
      unless out.contains y do out := out.push y
  return out.qsort (· < ·)

/-- The value of a series as published, in a year. -/
def published (id : String) (y : Nat) : Calc (Option Float) := do
  return (← Calc.series? focus id).bind (·.yearValue? y)

/-- The year of the prices that `real-prices` converts to: the last year of the deflator. -/
def priceYear : Calc Nat := do
  let s ← Calc.series focus Catalog.deflatorId
  Calc.need "consumer prices" (s.observations.back?.map (·.period.year))

/-- Comparable stretches between breaks: from `start` to the year before the first break, and
from the year after a break to the next one or to `fin`. The year of a break is left out of the
stretch after it, as the first year of a new method. -/
def stretches (start fin : Nat) (breaks : Array Nat) : Array (Nat × Nat) := Id.run do
  let mut out : Array (Nat × Nat) := #[]
  let mut a := start
  for b in breaks do
    if b > a && b ≤ fin then
      if b - 1 > a then out := out.push (a, b - 1)
      a := b + 1
  if fin > a then out := out.push (a, fin)
  return out

/-! ## Sources outside the series -/

def netEarningsMeta : Link :=
  { label := "Eurostat, Net earnings and tax rates (earn_net_esms), reference metadata, 6.1",
    url := "https://ec.europa.eu/eurostat/cache/metadata/en/earn_net_esms.htm" }

def silcRedesign : Link :=
  { label := "Destatis, Die Neugestaltung von EU-SILC ab 2020",
    url := "https://www.destatis.de/DE/Themen/Gesellschaft-Umwelt/Einkommen-Konsum-Lebensbedingungen/Lebensbedingungen-Armutsgefaehrdung/Methoden/meth-auswirkungen-corona-EU-SILC.html" }

def sesMeta : Link :=
  { label := "Eurostat, Structure of earnings survey 2022 (earn_ses2022_esms), reference metadata",
    url := "https://ec.europa.eu/eurostat/cache/metadata/en/earn_ses2022_esms.htm" }

def hartzBill : Link :=
  { label := "Deutscher Bundestag, Drucksache 15/1516: draft of the law that created \
      Arbeitslosengeld II, § 20 and explanatory memorandum",
    url := "https://dserver.bundestag.de/btd/15/015/1501516.pdf" }

def eastAlignment : Link :=
  { label := "Deutscher Bundestag, Drucksache 16/99: draft of the law that raised the eastern \
      standard rate to the western one",
    url := "https://dserver.bundestag.de/btd/16/000/1600099.pdf" }

/-- The standard rate of Arbeitslosengeld II for a single adult in the new Länder, € a month,
from 2005 until it was raised to the western rate in 2006 (Drucksache 15/1516, § 20 (2);
Drucksache 16/99). -/
def eastRateValue : Float := 331

def eastRate : Calc Quantity := do
  Calc.cite hartzBill
  Calc.cite eastAlignment
  Calc.step "Took the eastern standard rate from the law that created Arbeitslosengeld II."
  return { value := eastRateValue, decimals := 0, unit := " €" }

/-! ## Pay and prices -/

/-- The price indices take-home pay is set against: id, line name, colour, and what the
statistic says it is measured in. All are Eurostat's harmonised index (HICP) or its parts. -/
def prices : Array (String × String × String × String) :=
  #[("hicp", "All consumer prices", "--cat-2", "all consumer prices"),
    ("rent-prices", "Rents", "--cat-3", "rents"),
    ("energy-prices", "Household energy", "--cat-4", "household energy"),
    ("food-prices", "Food", "--cat-5", "food")]

structure PayComparison where
  start : Nat
  /-- The last year before a break in the pay series, or the last year all lines have. -/
  fin : Nat
  /-- The last year all lines have. -/
  last : Nat
  /-- The breaks in the pay series after `start`. -/
  breaks : Array Nat
  pay : Line
  /-- Each price drawn, with what it is measured in. -/
  lines : Array (String × Line)

/-- What a year's pay bought in a year, measured in a price, against `start`: both lines are
indices with `start` = 100. -/
def PayComparison.bought (c : PayComparison) (price : Line) (y : Nat) : Option Float := do
  let e ← c.pay.valueIn y
  let v ← price.valueIn y
  return (e / v - 1) * 100

def PayComparison.boughtIn (c : PayComparison) (id : String) (y : Nat) : Option Float := do
  let (_, l) ← c.lines.find? (·.2.id == id)
  c.bought l y

/-- Take-home pay and the prices, rebased to `base`; the comparison ends in the last year before
Eurostat's take-home pay breaks. -/
def payComparison : Calc PayComparison := do
  let chain := s!"index:{base}"
  let pay ← Calc.need "take-home pay" (← Models.transformedLine focus "net-earnings"
    "Take-home pay, single worker" chain (some "--cat-1") base)
  let lines ← prices.filterMapM fun (id, name, color, against) => do
    return (← Models.transformedLine focus id name chain (some color) base).map (against, ·)
  let ends := (#[pay] ++ lines.map (·.2)).filterMap (·.years.back?)
  let last := ends.foldl min (ends[0]?.getD base)
  let start := pay.years[0]?.getD base
  let breaks ← breakYears "net-earnings" (start + 1)
  let fin := match breaks[0]? with
    | some b => min last (b - 1)
    | none => last
  Calc.step s!"Divided take-home pay in {fin} by each price index in {fin}: what a year's pay \
    bought, compared with {start}. {fin} is the last year before the break in take-home pay."
    (some "change = (pay index ÷ price index − 1) × 100")
  return { start, fin, last, breaks, pay, lines }

def payPrices : Calc Figure := do
  let c ← payComparison
  let stats : Array Stat := c.lines.filterMap fun (against, l) => do
    let v ← c.bought l c.fin
    return { label := s!"Bought in {c.fin}, measured in {against}", value := v, decimals := 1,
             unit := "%" }
  let across : Array Stat := match c.breaks[0]?, c.boughtIn "hicp" c.last with
    | some _, some v =>
      let label := s!"Bought in {c.last}, across the break, measured in all consumer prices"
      #[{ label, value := v, decimals := 1, unit := "%" }]
    | _, _ => #[]
  -- A one-earner couple with two children, against all consumer prices.
  let family ← Models.transformedLine focus "net-earnings-family" "Couple" s!"index:{base}"
  let familyStat : Array Stat := match family, c.lines.find? (·.2.id == "hicp") with
    | some f, some (_, h) => (do
        let e ← f.valueIn c.fin
        let v ← h.valueIn c.fin
        let label := s!"One-earner couple with two children, bought in {c.fin}, measured in \
          all consumer prices"
        return #[({ label, value := (e / v - 1) * 100, decimals := 1, unit := "%" } : Stat)]).getD #[]
    | _, _ => #[]
  unless familyStat.isEmpty do
    Calc.step s!"Did the same for the take-home pay of a one-earner couple with two children."
  if let some b := c.breaks[0]? then
    Calc.cite netEarningsMeta
    let fall := match ← published "net-earnings" (b - 1), ← published "net-earnings" b with
      | some a, some v => s!"; nominal take-home pay changes by {formatNumber (change a v)}% \
          that year for that reason"
      | _, _ => ""
    let fb ← breakYears "net-earnings-family" (c.start + 1)
    let familyBreaks := if fb.isEmpty then "" else
      s!" The take-home pay of the couple breaks in {yearWords fb}."
    Calc.note s!"Eurostat's take-home pay has a break in series in {b}: the OECD estimated it \
      until {b - 1}, the JRC (Euromod) from {b}{fall}. The figures above therefore end in \
      {c.fin}, the last year before the break.{familyBreaks}"
  -- The national index, which converts amounts to today's prices elsewhere in the analysis.
  let cpi ← Models.transformedLine focus Catalog.deflatorId "National consumer prices"
    s!"index:{base}"
  let cpiText := match cpi.bind (c.bought · c.fin) with
    | some v => s!" Measured in it, pay bought {formatNumber v}% more in {c.fin} than in \
        {c.start}."
    | none => ""
  Calc.note s!"All prices here are Eurostat's harmonised index (HICP) and its parts, so that \
    the lines are of one family. Amounts in today's prices elsewhere in this analysis use the \
    national consumer price index (World Bank).{cpiText}"
  return { title := "Pay and prices", kind := .line, decimals := 1,
           yUnit := s!"index, {c.start} = 100", lines := #[c.pay] ++ c.lines.map (·.2),
           stats := stats ++ across ++ familyStat }

def payStart : Calc Quantity := return yearQ (← payComparison).start
def payEnd : Calc Quantity := return yearQ (← payComparison).fin
def payBreak : Calc Quantity := do
  return yearQ (← Calc.need "a break in take-home pay" (← payComparison).breaks[0]?)

def payBought (id : String) : Calc Quantity := do
  let c ← payComparison
  return pct (← Calc.need s!"pay against {id}" (c.boughtIn id c.fin))

def payAll : Calc Quantity := payBought "hicp"
def payRents : Calc Quantity := payBought "rent-prices"
def payEnergy : Calc Quantity := payBought "energy-prices"
def payFood : Calc Quantity := payBought "food-prices"

/-! ## Incomes and earnings -/

/-- The percentiles of a family after inflation, from `base`, with the breaks of its headline
series and the comparable stretches between them. -/
structure Distribution where
  lines : Array Line
  start : Nat
  fin : Nat
  /-- The breaks after `start`. -/
  breaks : Array Nat
  stretches : Array (Nat × Nat)

/-- The change of a line from year `a` to year `b`, in percent. -/
def lineChange (l : Line) (a b : Nat) : Option Float := do
  return change (← l.valueIn a) (← l.valueIn b)

def distributionData (family : String) : Calc Distribution := do
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let ids := fam.members ++ fam.total.toArray
  let name (id : String) := capitalise (((Catalog.indicator? id).bind (·.group)).getD id)
  let lines ← ids.filterMapM fun id => Models.transformedLine focus id (name id) "real" (since := base)
  if lines.isEmpty then throw s!"no series of {family}"
  let common := lines.foldl (init := lines[0]!.years) fun acc l => acc.filter l.years.contains
  let start := (common.find? (· ≥ base)).getD (common[0]?.getD base)
  let fin := common.back?.getD start
  let breaks ← breakYearsOf ids (start + 1)
  return { lines, start, fin, breaks, stretches := stretches start fin breaks }

/-- The spread between the top percentile drawn and the bottom one, year by year. -/
structure Spread where
  top : Line
  bottom : Line
  ratio : Nat → Option Float
  /-- The largest rise from one observation to the next that does not cross a break: the years
  and the two ratios. -/
  jump : Option (Nat × Nat × Float × Float)
  /-- The change across each break: the years and the two ratios. -/
  acrossBreaks : Array (Nat × Nat × Float × Float)

def Distribution.spread (d : Distribution) (topId : String) : Option Spread := do
  let bottom ← d.lines[0]?
  let top ← d.lines.find? (·.id == topId)
  let ratio (y : Nat) : Option Float := do
    let b ← bottom.valueIn y
    let t ← top.valueIn y
    if b > 0 then some (t / b) else none
  let years := (bottom.years.filter top.years.contains).filter (· ≥ d.start)
  let steps := (years.zip (years.extract 1 years.size)).filterMap fun (a, b) => do
    return (a, b, ← ratio a, ← ratio b)
  let jump := (steps.filter fun (_, b, _, _) => !d.breaks.contains b).foldl (init := none)
    fun best s => match best with
      | some (_, _, q0, q1) => if s.2.2.2 - s.2.2.1 > q1 - q0 then some s else best
      | none => some s
  return { top, bottom, ratio, jump,
           acrossBreaks := steps.filter fun (_, b, _, _) => d.breaks.contains b }

/-- A family of percentiles in today's prices, with the real change of each, the spread and,
where the series break, the spread within comparable stretches. -/
def distribution (title family : String) (charted : Array String) : Calc Figure := do
  let d ← distributionData family
  let tones := #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  let step := if charted.size == 3 then 2 else 1
  Calc.step s!"Took the change after inflation of each percentile from {d.start} to {d.fin}, \
    the years all have." (some "change = (value(end) ÷ value(start) − 1) × 100")
  let changes := d.lines.filterMap fun l => do
    return ({ label := l.name, value := ← lineChange l d.start d.fin, decimals := 1,
              unit := "%" } : Stat)
  let spreadStats : Array Stat := match d.spread charted.back! with
    | none => #[]
    | some s =>
      let name := s!"{s.top.name} to {s.bottom.name.toLower}"
      let between (a b : Nat) (what : String) : Option Stat := do
        let r0 ← s.ratio a
        let r1 ← s.ratio b
        return { label := s!"{name}, {b}{what} (in {a}: {formatNumber r0})", value := r1,
                 decimals := 1, unit := " times" }
      let full := (between d.start d.fin "").toArray
      if d.breaks.isEmpty then full else Id.run do
        let parts := d.stretches.filterMap fun (a, b) => between a b ", within a stretch"
        let jump := s.jump.toArray.map fun (a, b, r0, r1) =>
          let label := s!"{name}, {b}, the largest rise between two years without a break \
            (in {a}: {formatNumber r0})"
          { label, value := r1, decimals := 1, unit := " times" }
        let across := s.acrossBreaks.map fun (a, b, r0, r1) =>
          { label := s!"{name}, {b}, across the break (in {a}: {formatNumber r0})", value := r1,
            decimals := 1, unit := " times" }
        return full ++ parts ++ jump ++ across
  unless spreadStats.isEmpty do
    Calc.step "Divided the top percentile drawn by the bottom one: how many times as much."
  let lines := charted.zipIdx.filterMap fun (id, i) =>
    (d.lines.find? (·.id == id)).map fun l => { l with color := some tones[i * step]! }
  let unit := ((Catalog.indicator? d.lines[0]!.id).map (·.unit)).getD ""
  return { title, kind := .line, decimals := 0, yUnit := s!"{unit}, {← priceYear} prices",
           lines, stats := changes ++ spreadStats }

/-- The notes on EU-SILC every income figure carries: its breaks and its years. -/
def silcNotes (id : String) : Calc Unit := do
  let breaks ← breakYears id base
  unless breaks.isEmpty do
    Calc.cite silcRedesign
    Calc.note s!"Eurostat flags breaks in the German EU-SILC series in {yearWords breaks}. \
      {base} is the first year of EU-SILC in Germany; in {breaks.back!} Destatis moved the \
      survey into the Mikrozensus, with a larger sample, compulsory answers and new methods, and \
      its fieldwork fell in the first lockdown. Changes across a break mix real change with a \
      change of method, so changes are also given within the stretches between breaks, leaving \
      out the year of the break."
  Calc.note "Years are survey years; the incomes are those of the year before."

def incomes : Calc Figure := do
  let f ← distribution "Incomes, bottom to top" "income-distribution"
    #["income-p10", "income-p25", "median-income", "income-p75", "income-p90"]
  silcNotes "median-income"
  return f

/-- The real change of each income percentile over the whole span, within each comparable
stretch, and from the year after the first. -/
def incomeStretches : Calc Figure := do
  let d ← distributionData "income-distribution"
  let next := d.start + 1
  let spans := #[(d.start, d.fin)] ++ d.stretches ++ #[(next, d.fin)]
  Calc.step s!"Took the change after inflation of each percentile over the whole span, within \
    each stretch between breaks, and from {next}, the year after the first survey."
    (some "change = (value(end) ÷ value(start) − 1) × 100")
  silcNotes "median-income"
  let cell (v : Option Float) : Cell := { text := formatOpt v 1 ++ (if v.isSome then "%" else ""),
                                          value := v }
  return { title := "Incomes after inflation, within comparable stretches", kind := .table,
           columns := #["Percentile"] ++ spans.map fun (a, b) => s!"{a}–{b}",
           cells := d.lines.map fun l =>
             #[{ text := l.name }] ++ spans.map fun (a, b) => cell (lineChange l a b) }

def earnings : Calc Figure := do
  let f ← distribution "Earnings, bottom to top" "earnings-distribution"
    #["earnings-p10", "earnings-p50", "earnings-p90"]
  Calc.cite sesMeta
  Calc.note "The Structure of Earnings Survey covered firms with ten or more employees until \
    2018; from 2022 Germany's survey covers all firms."
  return f

def earningsStart : Calc Quantity := return yearQ (← distributionData "earnings-distribution").start

/-- The real change of an income percentile: over the whole span (`span = 0`), or within the
first (`1`) or last (`2`) comparable stretch. -/
def incomeChange (id : String) (span : Nat := 0) : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let l ← Calc.need s!"income {id}" (d.lines.find? (·.id == id))
  let (a, b) ← match span with
    | 0 => pure (d.start, d.fin)
    | 1 => Calc.need "a stretch" d.stretches[0]?
    | _ => Calc.need "a stretch" d.stretches.back?
  Calc.step s!"Took the change after inflation of {l.name.toLower} from {a} to {b}."
    (some "(value(end) ÷ value(start) − 1) × 100")
  return pct (← Calc.need s!"{l.name} in {a} and {b}" (lineChange l a b))

def medianChange : Calc Quantity := incomeChange "median-income"
def medianBefore : Calc Quantity := incomeChange "median-income" 1
def medianAfter : Calc Quantity := incomeChange "median-income" 2
def p10Change : Calc Quantity := incomeChange "income-p10"
def p90Change : Calc Quantity := incomeChange "income-p90"
def p10Before : Calc Quantity := incomeChange "income-p10" 1
def p90Before : Calc Quantity := incomeChange "income-p90" 1
def p10After : Calc Quantity := incomeChange "income-p10" 2
def p90After : Calc Quantity := incomeChange "income-p90" 2

def incomeStart : Calc Quantity := return yearQ (← distributionData "income-distribution").start
def incomeFin : Calc Quantity := return yearQ (← distributionData "income-distribution").fin
def incomeNext : Calc Quantity := return yearQ ((← distributionData "income-distribution").start + 1)
def beforeEnd : Calc Quantity := do
  return yearQ (← Calc.need "a stretch" (← distributionData "income-distribution").stretches[0]?).2
def afterStart : Calc Quantity := do
  return yearQ (← Calc.need "a stretch" (← distributionData "income-distribution").stretches.back?).1
def silcBreak : Calc Quantity := do
  return yearQ (← Calc.need "a break" (← distributionData "income-distribution").breaks.back?)

/-- The change of the median from the year after the first survey: a check of the base year. -/
def medianFromNext : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let l ← Calc.need "median income" (d.lines.find? (·.id == "median-income"))
  Calc.step s!"Took the change after inflation of the median from {d.start + 1} to {d.fin}."
  return pct (← Calc.need "median income" (lineChange l (d.start + 1) d.fin))

/-- The change of the median income as published into a year: the year after the first survey
(`0`), the year of the last break (`1`) or the year after it (`2`). -/
def medianAround (which : Nat) : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let b ← Calc.need "a break" d.breaks.back?
  let y := match which with
    | 0 => d.start + 1
    | 1 => b
    | _ => b + 1
  let a ← Calc.need s!"median income in {y - 1}" (← published "median-income" (y - 1))
  let v ← Calc.need s!"median income in {y}" (← published "median-income" y)
  Calc.step s!"Took the change of the median income, as published, from {y - 1} to {y}."
  return pct (change a v)

def medianFirstFall : Calc Quantity := medianAround 0
def medianBreakRise : Calc Quantity := medianAround 1
def medianBreakFall : Calc Quantity := medianAround 2

def spreadOf : Calc Spread := do
  let d ← distributionData "income-distribution"
  Calc.need "the spread of incomes" (d.spread "income-p90")

def ratioQ (v : Float) : Quantity := { value := v, decimals := 1, unit := " times" }

def spreadAt (start : Bool) : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let y := if start then d.start else d.fin
  Calc.step "Divided the 90th percentile by the 10th."
  return ratioQ (← Calc.need s!"the spread in {y}" ((← spreadOf).ratio y))

def spreadStart : Calc Quantity := spreadAt true
def spreadFin : Calc Quantity := spreadAt false

/-- The largest rise of the spread between two years without a break (`0` the first year, `1`
the second, `2` its size), or the rise across the last break (`3`). -/
def spreadStep (what : Nat) : Calc Quantity := do
  let s ← spreadOf
  Calc.step "Divided the 90th percentile by the 10th, year by year, and took the largest rise \
    between two years without a break, and the rise across the break."
  let (a, b, r0, r1) ← Calc.need "a rise of the spread" s.jump
  match what with
  | 0 => return yearQ a
  | 1 => return yearQ b
  | 2 => return { value := r1 - r0, decimals := 2 }
  | _ =>
    let (_, _, q0, q1) ← Calc.need "a break" s.acrossBreaks.back?
    return { value := q1 - q0, decimals := 2 }

def jumpFrom : Calc Quantity := spreadStep 0
def jumpTo : Calc Quantity := spreadStep 1
def jumpSize : Calc Quantity := spreadStep 2
def breakStep : Calc Quantity := spreadStep 3

def spreadRise : Calc Quantity := do
  let s ← spreadOf
  let d ← distributionData "income-distribution"
  Calc.step "Divided the 90th percentile by the 10th, and took the rise of the ratio."
  return { value := (← Calc.need "the spread" (s.ratio d.fin)) -
                    (← Calc.need "the spread" (s.ratio d.start)), decimals := 2 }

/-- Whether the largest rise without a break and the rise across the break add up to more than
the whole rise of the spread. -/
def jumpsAgainstRise : Calc Quantity := do
  let rise := (← spreadRise).value
  let parts := (← jumpSize).value + (← breakStep).value
  return { value := parts - rise, text := if parts > rise then "more than" else "less than" }

/-! ## The guaranteed minimum -/

structure Minimum where
  lines : Array Line
  fin : Nat
  start : Nat
  median : Line

def minimumData : Calc Minimum := do
  let charted := #[("standard-rate", "Basic benefit", "--cat-1", 0),
    ("minimum-income-single", "Basic benefit with housing", "--cat-2", 0),
    ("poverty-threshold", "Poverty threshold", "--cat-3", base)]
  let lines ← charted.filterMapM fun (id, name, color, since) =>
    Models.transformedLine focus id name "real" (some color) since
  if lines.size < 3 then throw "the series of the minimum are missing"
  let fin := lines.foldl (init := 3000) fun m l => min m (l.years.back?.getD 0)
  let median ← Calc.need "median income"
    (← Models.transformedLine focus "median-income" "Median income" "real")
  return { lines, fin, start := base, median }

/-- The minimum with housing as a share of the EU-SILC median income, per month. -/
def Minimum.shareOfMedian (m : Minimum) (y : Nat) : Option Float := do
  let a ← m.lines[1]!.valueIn y
  let b ← m.median.valueIn y
  return a / (b / 12) * 100

/-- The guaranteed minimum against the poverty threshold and the median, in today's prices. -/
def minimum : Calc Figure := do
  let m ← minimumData
  let fin := m.fin
  let lines := m.lines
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
    the poverty threshold and of the median income (a twelfth of the yearly median)."
  let familyStats : Array Stat := match family, familyLine with
    | some f, some t =>
      let y := min (f.years.back?.getD 0) (t.years.back?.getD 0)
      (#[euro s!"Couple with two children, {y}" (valueAt f y),
        euro s!"Their poverty threshold, {y}" (valueAt t y)]).filterMap id
    | _, _ => #[]
  let amounts := #[euro s!"Basic benefit, {fin}" (valueAt lines[0]! fin),
    euro s!"With housing, {fin}" (valueAt lines[1]! fin),
    euro s!"Poverty threshold, single adult, {fin}" (valueAt lines[2]! fin)]
  let shareStat (label : String) (v : Option Float) : Array Stat :=
    v.toArray.map fun v => { label, value := v, decimals := 0, unit := "%" }
  let changes := lines.extract 0 2 |>.filterMap fun l => do
    return ({ label := s!"{l.name}, change after inflation since {m.start}",
              value := change (← l.valueIn m.start) (← l.valueIn fin), decimals := 1,
              unit := "%" } : Stat)
  Calc.cite hartzBill
  Calc.cite eastAlignment
  Calc.note s!"From {base}, the basic benefit takes in one-off payments, for clothes or household \
    goods, that Sozialhilfe paid separately: part of the step from {base - 1} to {base} is a \
    change of definition. The rate drawn is the western one; the eastern rate was \
    {formatNumber eastRateValue 0} € until it was raised to the western one in {base + 1}."
  return { title := "The minimum the state guarantees", kind := .line, decimals := 0,
           yUnit := s!"€ a month, {← priceYear} prices", lines,
           stats := amounts.filterMap id ++ shareStat "With housing, share of the threshold" share ++
             shareStat s!"With housing, share of the median income, {fin}" (m.shareOfMedian fin) ++
             shareStat s!"With housing, share of the median income, {m.start}"
               (m.shareOfMedian m.start) ++
             changes ++ familyStats }

def minimumFin : Calc Quantity := return yearQ (← minimumData).fin

def minimumAmount (i : Nat) : Calc Quantity := do
  let m ← minimumData
  let l ← Calc.need "a line of the minimum" m.lines[i]?
  return { value := ← Calc.need s!"{l.name} in {m.fin}" (l.valueIn m.fin), decimals := 0,
           unit := " €" }

def benefitFin : Calc Quantity := minimumAmount 0
def withHousingFin : Calc Quantity := minimumAmount 1
def thresholdFin : Calc Quantity := minimumAmount 2

def minimumChange (i : Nat) : Calc Quantity := do
  let m ← minimumData
  let l ← Calc.need "a line of the minimum" m.lines[i]?
  Calc.step s!"Took the change after inflation of {l.name.toLower} from {m.start} to {m.fin}."
  return pct (change (← Calc.need "a start" (l.valueIn m.start))
    (← Calc.need "an end" (l.valueIn m.fin)))

def benefitChange : Calc Quantity := minimumChange 0
def withHousingChange : Calc Quantity := minimumChange 1

def shareOfThreshold : Calc Quantity := do
  let m ← minimumData
  Calc.step s!"Divided the minimum with housing by the poverty threshold, in {m.fin}."
  let t ← Calc.need "threshold" (m.lines[2]!.valueIn m.fin)
  let v ← Calc.need "minimum" (m.lines[1]!.valueIn m.fin)
  return pct (v / t * 100) 0

def shareOfMedian (atStart : Bool) : Calc Quantity := do
  let m ← minimumData
  let y := if atStart then m.start else m.fin
  Calc.step s!"Divided the minimum with housing by a twelfth of the median income, in {y}."
  return pct (← Calc.need "the share of the median" (m.shareOfMedian y)) 0

def medianShareStart : Calc Quantity := shareOfMedian true
def medianShareFin : Calc Quantity := shareOfMedian false

/-- The OECD's share, and the same minimum against the EU-SILC median of the same year. -/
def adequacyData : Calc (Nat × Float × Float) := do
  let s ← Calc.series focus "minimum-income-adequacy"
  let last ← Calc.need "the OECD's share" s.observations.back?
  let y := last.period.year
  let a ← Calc.need s!"minimum income in {y}" (← published "minimum-income-single" y)
  let b ← Calc.need s!"median income in {y}" (← published "median-income" y)
  Calc.step s!"Divided the minimum with housing in {y} by a twelfth of the EU-SILC median income \
    of {y}."
  return (y, last.value, a / (b / 12) * 100)

def adequacy : Calc Figure := do
  let f ← Calc.seriesFigure "The minimum against the median (OECD)"
    focus #[("minimum-income-adequacy", "Share of the median")] 0
  let (y, _, silc) ← adequacyData
  Calc.note s!"The OECD measures against its own estimate of the median, not the EU-SILC median \
    behind the poverty threshold; against the EU-SILC median of {y} the same minimum is \
    {formatNumber silc 0}%."
  Calc.note "The OECD's minimum is that of a model household: a single adult without work who \
    claims everything they are entitled to, with a housing cost the OECD assumes. It is not what \
    claimants receive on average."
  return f.withLatest "%"

def adequacyLatest : Calc Quantity := return pct (← adequacyData).2.1 0
def adequacySilc : Calc Quantity := return pct (← adequacyData).2.2 0

/-! ## Housing -/

/-- A note on the breaks of a family's series, with the change of its total across each. -/
def housingBreakNote (ids : Array String) (total : String) (since : Nat) : Calc Unit := do
  let breaks ← breakYearsOf ids since
  if breaks.isEmpty then return
  let mut parts : Array String := #[]
  for b in breaks do
    if let (some a, some v) := (← published total (b - 1), ← published total b) then
      parts := parts.push s!"from {formatNumber a}% in {b - 1} to {formatNumber v}% in {b}"
  Calc.cite silcRedesign
  Calc.note s!"Eurostat flags breaks in these series in {yearWords breaks}; in \
    {breaks[0]!} Destatis moved EU-SILC into the Mikrozensus. The line for everyone goes \
    {" and ".intercalate parts.toList}: changes across a break mix real change with a change of \
    method."

/-- A family with members in ramp tones and the total as a dashed line, from `since`. -/
def familyChart (title family total : String) (tones : Array String) (since : Nat := 0) :
    Calc Figure := do
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let name (id : String) := capitalise (((Catalog.indicator? id).bind (·.group)).getD id)
  let members ← (fam.members.filter (· != total)).zipIdx.filterMapM fun (id, i) =>
    Models.transformedLine focus id (name id) "" (tones[i]?) since
  let t ← Models.transformedLine focus total (name total) "" (since := since) (kind := .trend)
  let lines := members ++ t.toArray
  if lines.isEmpty then throw s!"no series of {family}"
  housingBreakNote (fam.members.push total) total (since + 1)
  let unit := ((Catalog.indicator? total).map (·.unit)).getD ""
  let fig : Figure := { title, kind := .line, decimals := 1, yUnit := unit, lines }
  return fig.withLatest "%"

/-- The first year of the housing share drawn: the year after `base`, because the share jumps
from `base` to the next year in every group without a flag. -/
def housingStart : Nat := base + 1

def housingShare : Calc Figure := do
  let f ← familyChart "Housing costs as a share of income" "housing-cost-share"
    "housing-cost-share" #["--seq-2", "--seq-5"] housingStart
  let later ← Calc.series focus "housing-cost-share"
  let ys := (later.observations.filter (·.period.year ≥ housingStart)).map (·.value)
  let largest := (ys.zip (ys.extract 1 ys.size)).foldl (init := 0) fun m (a, b) =>
    max m (b - a).abs
  if let (some a, some v) := (← published "housing-cost-share" base,
      ← published "housing-cost-share" housingStart) then
    Calc.note s!"The lines start in {housingStart}: from {base} to {housingStart} the share for \
      everyone jumps from {formatNumber a}% to {formatNumber v}%, in the second year of the \
      survey and without a flag. The largest change in a year after it, the break included, is \
      {formatNumber largest} points."
  return f

def overburden : Calc Figure := do
  let f ← familyChart "Who spends over 40% of income on housing" "housing-overburden"
    "housing-cost-overburden" #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  return { f with stats := #[] }

def housingBreaks : Calc Quantity := do
  let ys ← breakYearsOf #["housing-cost-share", "housing-cost-share-poor",
    "housing-cost-share-others"] housingStart
  return { value := 0, text := yearWords ys }

def overburdenBreaks : Calc Quantity := do
  let fam ← Calc.need "family housing-overburden" (Catalog.family? "housing-overburden")
  let ys ← breakYearsOf (fam.members.push "housing-cost-overburden") 1
  return { value := 0, text := yearWords ys }

def latestOf (id : String) : Calc Quantity := do
  let s ← Calc.series focus id
  let o ← Calc.need s!"{id}" s.observations.back?
  Calc.step s!"Took the latest value, {o.period}."
  return pct o.value

def housingFin : Calc Quantity := do
  let s ← Calc.series focus "housing-cost-share"
  return yearQ (← Calc.need "housing share" s.observations.back?).period.year

def shareAll : Calc Quantity := latestOf "housing-cost-share"
def sharePoor : Calc Quantity := latestOf "housing-cost-share-poor"
def shareOthers : Calc Quantity := latestOf "housing-cost-share-others"
def overburdenAll : Calc Quantity := latestOf "housing-cost-overburden"
def overburdenPoorest : Calc Quantity := latestOf "housing-overburden-q1"
def overburdenRichest : Calc Quantity := latestOf "housing-overburden-q5"

end Polity.Analyses.LivingStandards

open Polity Polity.Doc Polity.Analyses.LivingStandards

def Polity.Analyses.LivingStandards.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Living standards" =>
%%%
slug := "living-standards"
date := "2026-12-26"
summary := "Has the standard of living in Germany risen since 2005, and for whom: workers on the average wage, households across the income distribution, people on the minimum? Pay against prices, incomes from bottom to top, the minimum the state guarantees, and what housing costs."
tags := #["incomes", "prices", "housing", "Germany"]
%%%

Has the standard of living in Germany risen since {value incomeStart}[], and for whom: for a worker on the average wage, for households across the income distribution, for people on the minimum the state guarantees? The analysis answers from what a year's pay buys, from incomes after tax and benefits at the bottom, the middle and the top, from the guaranteed minimum, and from what housing costs.

It covers Germany alone, because the minimum it follows is Germany's own system of benefits. It starts in {value incomeStart}[]: the year Arbeitslosengeld II replaced Sozialhilfe for people able to work, and the first year of the EU survey of incomes and living conditions (EU-SILC) in Germany. The incomes are those of people in private households; people in institutions are not surveyed. Amounts of money are {model "real-prices"}[in today's prices], converted with the national consumer price index. Several series change their method on the way; each figure names the breaks in its notes, and the comparisons are made before them or within the stretches between them.

# Pay outran rents and prices in general, not food or energy

Where pay rises faster than a price, the same work buys more. Eurostat changed the source of its take-home pay in {value payBreak}[], so the comparison ends in {value payEnd}[], the year before. From {value payStart}[] to {value payEnd}[], what a year's take-home pay on the average wage bought changed by {value payAll}[] measured in all consumer prices, by {value payRents}[] measured in rents, by {value payFood}[] measured in food and by {value payEnergy}[] measured in household energy.

:::figure payPrices
Take-home pay of a single worker on the average wage, against the harmonised consumer prices of what it buys, with {value payStart}[] = 100. The figures above the chart say how much more or less a year's pay bought in {value payEnd}[] than in {value payStart}[], measured in each price, and the same for a couple with two children and one earner. Take-home pay has a break in {value payBreak}[], when Eurostat's source changed from the OECD to the JRC: the comparison ends the year before.
:::

# Incomes rose before the survey changed, not after

After inflation, the median income was {value medianChange}[] higher in {value incomeFin}[] than in {value incomeStart}[]. Much of the rise came before {value silcBreak}[], and the survey changed in {value silcBreak}[], so the change across that year is uncertain. From {value incomeStart}[] to {value beforeEnd}[], within one survey, the median rose by {value medianBefore}[]; from {value afterStart}[] to {value incomeFin}[] it changed by {value medianAfter}[]. In {value silcBreak}[] itself the median as published changed by {value medianBreakRise}[] and in the year after by {value medianBreakFall}[]: the comparison leaves the break year out. The first year matters too: from {value incomeStart}[] to {value incomeNext}[] the median changed by {value medianFirstFall}[], and counted from {value incomeNext}[] its rise to {value incomeFin}[] is {value medianFromNext}[].

At the bottom and the top, the 10th percentile changed by {value p10Change}[] over the whole span and the 90th by {value p90Change}[]; before the break by {value p10Before}[] and {value p90Before}[], after it by {value p10After}[] and {value p90After}[]. The 90th percentile was {value spreadStart}[] the 10th in {value incomeStart}[] and {value spreadFin}[] in {value incomeFin}[], a rise of {value spreadRise}[] in all. From {value jumpFrom}[] to {value jumpTo}[] alone, a year without a flagged break, it rose by {value jumpSize}[], and across the break of {value silcBreak}[] by {value breakStep}[]: together {value jumpsAgainstRise}[] the whole rise.

:::figure incomes
Income after tax and benefits, adjusted for household size, in today's prices, from {value incomeStart}[]. Each line marks an income that a given share of people fall below: a tenth below the 10th percentile, half below the median, the middle value. The figures and the data also show the 95th and 99th percentiles. Years are survey years; incomes are those of the year before. EU-SILC breaks in {value incomeStart}[] (its first year) and {value silcBreak}[] (its move into the Mikrozensus); the figures above give the spread over the whole span and within the stretches between breaks.
:::

:::figure incomeStretches
The change after inflation of each percentile over the whole span, within each stretch between breaks of EU-SILC, leaving out the year of the break, and from {value incomeNext}[], the year after the first survey.
:::

:::figure earnings
Monthly pay before tax of full-time employees, in today's prices, from the Structure of Earnings Survey, held every four years. It is compared from {value earningsStart}[], the first survey after {value incomeStart}[]. Until 2018 the survey covered firms with ten or more employees, from 2022 all firms.
:::

# The minimum kept pace with prices, not with incomes

In {value minimumFin}[] the basic benefit for a single adult without work was {value benefitFin}[] a month, and with housing {value withHousingFin}[]: {value shareOfThreshold}[] of the poverty threshold of {value thresholdFin}[]. After inflation the basic benefit changed by {value benefitChange}[] since {value incomeStart}[], and the minimum with housing by {value withHousingChange}[]. Against the median income, the minimum with housing went from {value medianShareStart}[] in {value incomeStart}[] to {value medianShareFin}[] in {value minimumFin}[].

:::figure minimum
What the state guarantees an adult without work, per month in today's prices. The basic benefit should pay for food, clothes, household electricity, transport, communication and a little social life; the job centre pays rent and heating on top, at what they cost, where it thinks them reasonable. The OECD assumes a typical housing cost. The poverty threshold is 60% of the median income after tax and benefits, adjusted for household size: the statistics count a single adult with less as at risk of poverty. The benefit was called Sozialhilfe until 2004, Arbeitslosengeld II from 2005 and Bürgergeld from 2023. From 2005 it takes in one-off payments that Sozialhilfe paid separately, so part of the step that year is a change of definition; the rate drawn is the western one, and the eastern rate was {value eastRate}[] until 2006. The figures above also give the minimum and the threshold for a couple without work with two children.
:::

The OECD puts the same minimum at {value adequacyLatest}[] of the median, not {value adequacySilc}[], because it measures against its own estimate of the median, not the EU-SILC median behind the poverty threshold.

:::figure adequacy
The minimum income of a single adult without work, housing included, as a share of the median household income after tax and benefits, as the OECD estimates the median. The minimum is that of the OECD's model household, which claims all it is entitled to.
:::

# Housing costs weigh far more on the poor

In {value housingFin}[] housing took {value shareAll}[] of the income of everyone, {value sharePoor}[] of the income of people at risk of poverty and {value shareOthers}[] of the income of people above the threshold. {value overburdenPoorest}[] of the poorest fifth spent more than 40% of their income on housing, against {value overburdenRichest}[] of the richest fifth and {value overburdenAll}[] of everyone.

:::figure housingShare
Rent or mortgage interest, heating, water and other housing costs, less housing benefit, as a share of household income after tax and benefits. The dashed line is everyone. The lines start the year after a jump without a flag, and they break in {value housingBreaks}[], when EU-SILC moved into the Mikrozensus: the fall that year mixes real change with a change of method.
:::

:::figure overburden
Share of people in each fifth of incomes, from the poorest to the richest, whose household spends more than 40% of its income after tax and benefits on housing. The dashed line is everyone. The series break in {value overburdenBreaks}[]; a change across a break mixes real change with a change of method.
:::

# What this shows, and what it does not

The standard of living rose, but not for everyone alike and not all the way. A single worker on the average wage could buy {value payAll}[] more with a year's take-home pay in {value payEnd}[] than in {value payStart}[], measured in all consumer prices; measured in rents the change was {value payRents}[], in food {value payFood}[] and in household energy {value payEnergy}[]. The median income after inflation rose by {value medianBefore}[] up to {value beforeEnd}[] and changed by {value medianAfter}[] from {value afterStart}[] to {value incomeFin}[]. Before the break, the 90th percentile gained {value p90Before}[] and the 10th {value p10Before}[]; after it, {value p90After}[] and {value p10After}[]. The guaranteed minimum with housing kept its value after inflation, changing by {value withHousingChange}[], while it fell from {value medianShareStart}[] to {value medianShareFin}[] of the median income. People at risk of poverty spend {value sharePoor}[] of their income on housing.

The numbers carry the limits of their sources. Take-home pay breaks in {value payBreak}[], EU-SILC in {value incomeStart}[] and {value silcBreak}[], the housing overburden in {value overburdenBreaks}[], and the earnings survey covers all firms only from 2022: a change across a break mixes real change with a change of method, and a large part of the rise in the spread of incomes comes from one year, {value jumpFrom}[] to {value jumpTo}[], whose cause the data do not tell. EU-SILC asks about the income of the year before the survey, so its years lag a year behind those of prices and pay. One consumer price index converts all amounts, but households that spend more on rent, energy or food, as poorer ones do, faced prices that rose differently, as the comparison of pay shows. And the OECD's minimum incomes are those of model households, with an assumed rent and full take-up: they are not what claimants actually receive. The analysis does not compare Germany with other countries, and it does not say why incomes or prices moved as they did.
