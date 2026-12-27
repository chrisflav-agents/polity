import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# Living standards

The figures of the analysis, then its text. Pay, prices and incomes are compared with the base
year `base`. Where a provider flags a break in a series (`b`), the comparison ends before it or
is made within the stretches between breaks, and the break is named in a note. Each computation
writes its words in English and German (`Calc.locale`); the numbers are the same in both.
-/

namespace Polity.Analyses.LivingStandards

open Polity

def focus : String := "DE"

/-- The year pay, prices and incomes are compared with: the first year of Arbeitslosengeld II and
of EU-SILC. -/
def base : Nat := 2005

def capitalise (s : String) : String :=
  match s.toList with
  | c :: cs => String.ofList ((if c == 'ä' then 'Ä' else c.toUpper) :: cs)
  | [] => s

/-- Years in words: `2020`, `2005 and 2020`, `2005, 2020 and 2023`. -/
def yearWords (ys : Array Nat) : String :=
  match ys.toList.reverse with
  | [] => ""
  | [y] => toString y
  | y :: rest => ", ".intercalate (rest.reverse.map toString) ++ s!" and {y}"

/-- Years in German words: `2020`, `2005 und 2020`, `2005, 2020 und 2023`. -/
def yearWordsDe (ys : Array Nat) : String := wordListIn .de (ys.map toString)

/-- Years in German as an adverbial: `im Jahr 2020`, `in den Jahren 2020 und 2023`. -/
def inYearsDe (ys : Array Nat) : String :=
  if ys.size == 1 then s!"im Jahr {ys[0]!}" else s!"in den Jahren {yearWordsDe ys}"

/-- A number as German writes it. -/
def fmtDe (v : Float) (decimals : Nat := 1) : String := formatNumberIn .de v decimals

/-- The unit of a ratio: `3.0 times` in English; German names the ratio (`Verhältnis … 3,0`). -/
def timesQ (l : Locale) : String := if l == Locale.de then "" else " times"

def timesStat (l : Locale) : String := timesQ l

/-- A formula in the language. -/
def formulaIn (l : Locale) (en de : String) : Option String :=
  some (if l == Locale.de then de else en)

/-- The formula of a change after inflation. -/
def changeFormula (l : Locale) : Option String :=
  formulaIn l "change = (value(end) ÷ value(start) − 1) × 100"
    "Veränderung = (Wert(Ende) ÷ Wert(Anfang) − 1) × 100"

/-- An indicator's words in the language. -/
def indicatorIn (l : Locale) (id : String) : Option Indicator :=
  (Catalog.indicator? id).map fun i => (Catalog.localize l i).1

/-- A year quoted in the text. -/
def yearQ (y : Nat) : Quantity := { value := y.toFloat, decimals := 0, text := toString y }

def pct (v : Float) (decimals : Nat := 1) : Quantity := { value := v, decimals, unit := "%" }

/-- The change from `a` to `b`, in percent. -/
def change (a b : Float) : Float := (b / a - 1) * 100

/-- Fail unless a claim the text makes in words still holds on the data, so that a refresh of the
data cannot leave the text wrong without the build failing. -/
def holds (claim : LText) (ok : Bool) : Calc Unit := do
  unless ok do throw s!"the text says that {claim.en}, and the data no longer show it"
  Calc.step (tr s!"Checked that {claim.en}." s!"Geprüft, dass {claim.de}.")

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

/-- The year the eastern standard rate was raised to the western one (Drucksache 16/99). -/
def eastRateUntil : Nat := 2006

/-- Record a source whose label has English words, with its German label. -/
def citeDe (link : Link) (de : String) : Calc Unit := Calc.citeText (tr link.label de) link.url

def citeHartzBill : Calc Unit :=
  citeDe hartzBill "Deutscher Bundestag, Drucksache 15/1516: Entwurf des Gesetzes, das das \
    Arbeitslosengeld II einführte, § 20 und Begründung"

def citeEastAlignment : Calc Unit :=
  citeDe eastAlignment "Deutscher Bundestag, Drucksache 16/99: Entwurf des Gesetzes, das den \
    Regelbedarf Ost auf den Regelbedarf West anhob"

def eastRate : Calc Quantity := do
  citeHartzBill
  citeEastAlignment
  Calc.step (tr "Took the eastern standard rate from the law that created Arbeitslosengeld II."
    "Den Regelbedarf Ost aus dem Gesetz entnommen, das das Arbeitslosengeld II einführte.")
  return { value := eastRateValue, decimals := 0, unit := " €" }

/-! ## Pay and prices -/

/-- The price indices take-home pay is set against: id, line name, colour, and what the
statistic says it is measured in. All are Eurostat's harmonised index (HICP) or its parts. -/
def prices : Array (String × LText × String × LText) :=
  #[("hicp", tr "All consumer prices" "Alle Verbraucherpreise", "--cat-2",
      tr "all consumer prices" "allen Verbraucherpreisen"),
    ("rent-prices", tr "Rents" "Mieten", "--cat-3", tr "rents" "den Mieten"),
    ("energy-prices", tr "Household energy" "Haushaltsenergie", "--cat-4",
      tr "household energy" "der Haushaltsenergie"),
    ("food-prices", tr "Food" "Nahrungsmittel", "--cat-5", tr "food" "Nahrungsmitteln")]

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
  lines : Array (LText × Line)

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
  let l ← Calc.locale
  let chain := s!"index:{base}"
  let pay ← Calc.need "take-home pay" (← Models.transformedLine focus "net-earnings"
    ((tr "Take-home pay, single worker" "Nettoverdienst, alleinstehende Person").get l) chain
    (some "--cat-1") base)
  let lines ← prices.filterMapM fun (id, name, color, against) => do
    return (← Models.transformedLine focus id (name.get l) chain (some color) base).map (against, ·)
  let ends := (#[pay] ++ lines.map (·.2)).filterMap (·.years.back?)
  let last := ends.foldl min (ends[0]?.getD base)
  let start := pay.years[0]?.getD base
  let breaks ← breakYears "net-earnings" (start + 1)
  let fin := match breaks[0]? with
    | some b => min last (b - 1)
    | none => last
  Calc.step (tr s!"Divided take-home pay in {fin} by each price index in {fin}: what a year's pay \
    bought, compared with {start}. {fin} is the last year before the break in take-home pay."
    s!"Den Nettoverdienst {fin} durch jeden Preisindex {fin} geteilt: was der Verdienst eines \
    Jahres kaufte, verglichen mit {start}. {fin} ist das letzte Jahr vor dem Bruch im \
    Nettoverdienst.")
    (formulaIn l "change = (pay index ÷ price index − 1) × 100"
      "Veränderung = (Verdienstindex ÷ Preisindex − 1) × 100")
  return { start, fin, last, breaks, pay, lines }

def payPrices : Calc Figure := do
  let l ← Calc.locale
  let c ← payComparison
  let stats : Array Stat := c.lines.filterMap fun (against, line) => do
    let v ← c.bought line c.fin
    return { label := (tr s!"Bought in {c.fin}, measured in {against.en}"
               s!"Kaufkraft {c.fin}, gemessen an {against.de}").get l, value := v, decimals := 1,
             unit := "%" }
  let across : Array Stat := match c.breaks[0]?, c.boughtIn "hicp" c.last with
    | some _, some v =>
      let label := (tr s!"Bought in {c.last}, across the break, measured in all consumer prices"
        s!"Kaufkraft {c.last}, über den Bruch hinweg, gemessen an allen Verbraucherpreisen").get l
      #[{ label, value := v, decimals := 1, unit := "%" }]
    | _, _ => #[]
  -- A one-earner couple with two children, against all consumer prices.
  let family ← Models.transformedLine focus "net-earnings-family" ((tr "Couple" "Paar").get l)
    s!"index:{base}"
  let familyStat : Array Stat := match family, c.lines.find? (·.2.id == "hicp") with
    | some f, some (_, h) => (do
        let e ← f.valueIn c.fin
        let v ← h.valueIn c.fin
        let label := (tr s!"One-earner couple with two children, bought in {c.fin}, measured in \
          all consumer prices" s!"Paar mit zwei Kindern und einem Verdiener, Kaufkraft {c.fin}, \
          gemessen an allen Verbraucherpreisen").get l
        return #[({ label, value := (e / v - 1) * 100, decimals := 1, unit := "%" } : Stat)]).getD #[]
    | _, _ => #[]
  unless familyStat.isEmpty do
    Calc.step (tr s!"Did the same for the take-home pay of a one-earner couple with two children."
      "Ebenso für den Nettoverdienst eines Paares mit zwei Kindern und einem Verdiener berechnet.")
  if let some b := c.breaks[0]? then
    citeDe netEarningsMeta "Eurostat, Net earnings and tax rates (earn_net_esms), \
      Referenz-Metadaten, 6.1"
    let (fall, fallDe) := match ← published "net-earnings" (b - 1), ← published "net-earnings" b with
      | some a, some v => (s!"; nominal take-home pay changes by {formatNumber (change a v)}% \
          that year for that reason",
          s!"; der nominale Nettoverdienst ändert sich deshalb in diesem Jahr um \
          {fmtDe (change a v)} %")
      | _, _ => ("", "")
    let fb ← breakYears "net-earnings-family" (c.start + 1)
    let familyBreaks := if fb.isEmpty then "" else
      s!" The take-home pay of the couple breaks in {yearWords fb}."
    let familyBreaksDe := if fb.isEmpty then "" else
      s!" Der Nettoverdienst des Paares hat {if fb.size == 1 then "einen Bruch" else "Brüche"} \
        {inYearsDe fb}."
    Calc.note (tr s!"Eurostat's take-home pay has a break in series in {b}: the OECD estimated it \
      until {b - 1}, the JRC (Euromod) from {b}{fall}. The figures above therefore end in \
      {c.fin}, the last year before the break.{familyBreaks}"
      s!"Der Nettoverdienst von Eurostat hat im Jahr {b} einen Reihenbruch: Bis {b - 1} schätzte \
      ihn die OECD, ab {b} die Gemeinsame Forschungsstelle der EU (JRC, Euromod){fallDe}. Die \
      Zahlen oben enden daher {c.fin}, im letzten Jahr vor dem Bruch.{familyBreaksDe}")
  -- The national index, which converts amounts to today's prices elsewhere in the analysis.
  let cpi ← Models.transformedLine focus Catalog.deflatorId
    ((tr "National consumer prices" "Nationale Verbraucherpreise").get l) s!"index:{base}"
  let (cpiText, cpiTextDe) := match cpi.bind (c.bought · c.fin) with
    | some v => (s!" Measured in it, pay bought {formatNumber v}% more in {c.fin} than in \
        {c.start}.", s!" Daran gemessen kaufte der Verdienst {c.fin} um {fmtDe v} % mehr als \
        {c.start}.")
    | none => ("", "")
  Calc.note (tr s!"All prices here are Eurostat's harmonised index (HICP) and its parts, so that \
    the lines are of one family. Amounts in today's prices elsewhere in this analysis use the \
    national consumer price index (World Bank).{cpiText}"
    s!"Alle Preise hier sind der Harmonisierte Verbraucherpreisindex von Eurostat (HVPI) und seine \
    Teile, damit die Linien zu einer Familie gehören. Beträge in heutigen Preisen rechnet die \
    Analyse an anderer Stelle mit dem nationalen Verbraucherpreisindex (Weltbank) um.{cpiTextDe}")
  -- The title of the section.
  let bought (id : String) := Calc.need s!"pay against {id}" (c.boughtIn id c.fin)
  holds (tr s!"pay bought more in {c.fin} than in {c.start} measured in rents and in all consumer \
    prices, and less measured in food and in household energy"
    s!"der Verdienst {c.fin} gemessen an den Mieten und an allen Verbraucherpreisen mehr kaufte \
    als {c.start} und gemessen an Nahrungsmitteln und an der Haushaltsenergie weniger")
    ((← bought "rent-prices") > 0 && (← bought "hicp") > 0 && (← bought "food-prices") < 0 &&
      (← bought "energy-prices") < 0)
  return { title := (tr "Pay and prices" "Verdienst und Preise").get l, kind := .line, decimals := 1,
           yUnit := (tr s!"index, {c.start} = 100" s!"Index, {c.start} = 100").get l,
           lines := #[c.pay] ++ c.lines.map (·.2),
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
  let l ← Calc.locale
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let ids := fam.members ++ fam.total.toArray
  let name (id : String) := capitalise (((indicatorIn l id).bind (·.group)).getD id)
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

def spreadOf : Calc Spread := do
  let d ← distributionData "income-distribution"
  Calc.need "the spread of incomes" (d.spread "income-p90")

def ratioQ (l : Locale) (v : Float) : Quantity := { value := v, decimals := 1, unit := timesQ l }

def ratioStep : LText :=
  tr "Divided the 90th percentile by the 10th." "Das 90. Perzentil durch das 10. geteilt."

/-- The years of the largest rise of the spread of incomes without a break. -/
def jumpYears : Calc (Nat × Nat) := do
  let (a, b, _, _) ← Calc.need "a rise of the spread" (← spreadOf).jump
  return (a, b)

/-- The first comparable stretch of incomes, counted from the second year of the largest rise of
the spread without a break: the stretch without that step. -/
def afterJump : Calc (Nat × Nat) := do
  let d ← distributionData "income-distribution"
  let (a, b) ← Calc.need "a stretch" d.stretches[0]?
  let (_, j) ← jumpYears
  unless a < j && j < b do
    throw s!"the largest rise of the spread, into {j}, is not inside the stretch {a}–{b}"
  Calc.step (tr s!"Took the first stretch from {j}, the second year of the largest rise of the \
    spread without a break: {j} to {b}." s!"Den ersten Abschnitt ab {j} herangezogen, dem zweiten \
    Jahr des größten Anstiegs der Spreizung ohne Bruch: {j} bis {b}.")
  return (j, b)

/-- The last comparable stretch of incomes. -/
def lastStretch : Calc (Nat × Nat) := do
  Calc.need "a stretch" (← distributionData "income-distribution").stretches.back?

/-- The name of the spread between two percentiles: `90th percentile to 10th percentile`. -/
def spreadName (l : Locale) (s : Spread) : String :=
  if l == Locale.de then s!"Verhältnis {s.top.name} zu {s.bottom.name}"
  else s!"{s.top.name} to {s.bottom.name.toLower}"

/-- A family of percentiles in today's prices, with the real change of each, the spread and,
where the series break, the spread within comparable stretches. -/
def distribution (title : LText) (family : String) (charted : Array String) : Calc Figure := do
  let lo ← Calc.locale
  let de := lo == Locale.de
  let d ← distributionData family
  let tones := #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  let step := if charted.size == 3 then 2 else 1
  Calc.step (tr s!"Took the change after inflation of each percentile from {d.start} to {d.fin}, \
    the years all have." s!"Die Veränderung jedes Perzentils nach Inflation von {d.start} bis \
    {d.fin} herangezogen, den Jahren, die alle haben.") (changeFormula lo)
  let changes := d.lines.filterMap fun l => do
    return ({ label := l.name, value := ← lineChange l d.start d.fin, decimals := 1,
              unit := "%" } : Stat)
  let fmt (v : Float) := formatNumberIn lo v
  let times := timesStat lo
  let spreadStats : Array Stat := match d.spread charted.back! with
    | none => #[]
    | some s =>
      let name := spreadName lo s
      let between (a b : Nat) (what : String) : Option Stat := do
        let r0 ← s.ratio a
        let r1 ← s.ratio b
        return { label := if de then s!"{name}, {b}{what} ({a}: {fmt r0})"
                   else s!"{name}, {b}{what} (in {a}: {fmt r0})", value := r1,
                 decimals := 1, unit := times }
      let full := (between d.start d.fin "").toArray
      if d.breaks.isEmpty then full else Id.run do
        let parts := d.stretches.filterMap fun (a, b) =>
          between a b (if de then ", innerhalb eines Abschnitts" else ", within a stretch")
        let jump := s.jump.toArray.map fun (a, b, r0, r1) =>
          let label := if de then s!"{name}, {b}, der größte Anstieg zwischen zwei Jahren ohne \
            Bruch ({a}: {fmt r0})"
            else s!"{name}, {b}, the largest rise between two years without a break \
            (in {a}: {fmt r0})"
          { label, value := r1, decimals := 1, unit := times }
        let across := s.acrossBreaks.map fun (a, b, r0, r1) =>
          { label := if de then s!"{name}, {b}, über den Bruch hinweg ({a}: {fmt r0})"
              else s!"{name}, {b}, across the break (in {a}: {fmt r0})", value := r1,
            decimals := 1, unit := times }
        return full ++ parts ++ jump ++ across
  unless spreadStats.isEmpty do
    Calc.step (tr "Divided the top percentile drawn by the bottom one: how many times as much."
      "Das oberste gezeichnete Perzentil durch das unterste geteilt: das Wievielfache.")
  let lines := charted.zipIdx.filterMap fun (id, i) =>
    (d.lines.find? (·.id == id)).map fun l => { l with color := some tones[i * step]! }
  let unit := ((indicatorIn lo d.lines[0]!.id).map (·.unit)).getD ""
  let y ← priceYear
  return { title := title.get lo, kind := .line, decimals := 0,
           yUnit := (tr s!"{unit}, {y} prices" s!"{unit.replace "EUR" "€"}, Preise von {y}").get lo,
           lines, stats := changes ++ spreadStats }

/-- The notes on EU-SILC every income figure carries: its breaks and its years. -/
def silcNotes (id : String) : Calc Unit := do
  let breaks ← breakYears id base
  unless breaks.isEmpty do
    Calc.cite silcRedesign
    Calc.note (tr s!"Eurostat flags breaks in the German EU-SILC series in {yearWords breaks}. \
      {base} is the first year of EU-SILC in Germany; in {breaks.back!} Destatis moved the \
      survey into the Mikrozensus, with a larger sample, compulsory answers and new methods, and \
      its fieldwork fell in the first lockdown. Changes across a break mix real change with a \
      change of method, so changes are also given within the stretches between breaks, leaving \
      out the year of the break."
      s!"Eurostat kennzeichnet Brüche in den deutschen Reihen von EU-SILC {inYearsDe breaks}. \
      {base} ist das erste Jahr von EU-SILC in Deutschland; {breaks.back!} hat Destatis die \
      Erhebung in den Mikrozensus überführt, mit größerer Stichprobe, Auskunftspflicht und neuen \
      Methoden, und ihre Feldarbeit fiel in den ersten Lockdown. Veränderungen über einen Bruch \
      hinweg vermischen echte Veränderung mit einem Methodenwechsel; daher werden Veränderungen \
      auch innerhalb der Abschnitte zwischen den Brüchen angegeben, ohne das Jahr des Bruchs.")
  Calc.note (tr "Years are survey years; the incomes are those of the year before."
    "Die Jahre sind Erhebungsjahre; die Einkommen sind die des Vorjahres.")

def incomes : Calc Figure := do
  let lo ← Calc.locale
  let f ← distribution (tr "Incomes, bottom to top" "Einkommen, von unten bis oben")
    "income-distribution"
    #["income-p10", "income-p25", "median-income", "income-p75", "income-p90"]
  silcNotes "median-income"
  let d ← distributionData "income-distribution"
  let s ← spreadOf
  let (jf, j) ← jumpYears
  let (a, b) ← afterJump
  let r0 ← Calc.need s!"the spread in {a}" (s.ratio a)
  let r1 ← Calc.need s!"the spread in {b}" (s.ratio b)
  Calc.step (tr s!"Took the change after inflation of each percentile from {a} to {b}, and the \
    spread in both years: the first stretch without the step from {jf} to {j}."
    s!"Die Veränderung jedes Perzentils nach Inflation von {a} bis {b} berechnet und die \
    Spreizung in beiden Jahren: der erste Abschnitt ohne den Schritt von {jf} auf {j}.")
    (changeFormula lo)
  let within := d.lines.filterMap fun l => do
    return ({ label := s!"{l.name}, {a}–{b}", value := ← lineChange l a b, decimals := 1,
              unit := "%" } : Stat)
  let label := if lo == Locale.de then s!"{spreadName lo s}, {b}, ab {a}, ohne den größten \
      Anstieg ({a}: {fmtDe r0})"
    else s!"{s.top.name} to {s.bottom.name.toLower}, {b}, from {a}, leaving out the \
    largest rise (in {a}: {formatNumber r0})"
  let spread : Stat := { label, value := r1, decimals := 1, unit := timesStat lo }
  -- The title of the section and its "much of the rise".
  let line (id : String) := Calc.need s!"income {id}" (d.lines.find? (·.id == id))
  let median ← line "median-income"
  let (s0, s1) ← Calc.need "a stretch" d.stretches[0]?
  let (t0, t1) ← lastStretch
  let before ← Calc.need "the median before the break" (lineChange median s0 s1)
  let after ← Calc.need "the median after the break" (lineChange median t0 t1)
  let whole ← Calc.need "the median" (lineChange median d.start d.fin)
  let since ← Calc.need "the median after the step" (lineChange median a b)
  holds (tr s!"the median rose from {s0} to {s1}, also from {a}, and did not rise from {t0} to {t1}"
      s!"der Median von {s0} bis {s1} stieg, auch ab {a}, und von {t0} bis {t1} nicht stieg")
    (before > 0 && since > 0 && after ≤ 0)
  holds (tr s!"the rise of the median from {s0} to {s1} is at least half its rise from {d.start} to \
    {d.fin}" s!"der Anstieg des Medians von {s0} bis {s1} mindestens halb so groß ist wie sein \
    Anstieg von {d.start} bis {d.fin}") (before ≥ whole / 2)
  return { f with stats := f.stats ++ within.push spread }

/-- The real change of each income percentile over the whole span, within each comparable
stretch, and from the year after the first. -/
def incomeStretches : Calc Figure := do
  let lo ← Calc.locale
  let d ← distributionData "income-distribution"
  let next := d.start + 1
  let (jf, j) ← jumpYears
  let spans := #[(d.start, d.fin)] ++ d.stretches ++ #[← afterJump, (next, d.fin)]
  Calc.step (tr s!"Took the change after inflation of each percentile over the whole span, within \
    each stretch between breaks, within the first stretch from {j}, without the step from {jf} \
    to {j}, and from {next}, the year after the first survey."
    s!"Die Veränderung jedes Perzentils nach Inflation berechnet: über den ganzen Zeitraum, \
    innerhalb jedes Abschnitts zwischen den Brüchen, innerhalb des ersten Abschnitts ab {j}, \
    ohne den Schritt von {jf} auf {j}, und ab {next}, dem Jahr nach der ersten Erhebung.")
    (changeFormula lo)
  silcNotes "median-income"
  let cell (v : Option Float) : Cell :=
    if lo == Locale.de then
      { text := ((v.map (fmtDe · 1)).getD "–") ++ (if v.isSome then " %" else ""), value := v }
    else { text := formatOpt v 1 ++ (if v.isSome then "%" else ""),
                                          value := v }
  return { title := (tr "Incomes after inflation, within comparable stretches"
             "Preisbereinigtes Einkommen, innerhalb vergleichbarer Abschnitte").get lo, kind := .table,
           columns := #[(tr "Percentile" "Perzentil").get lo] ++ spans.map fun (a, b) => s!"{a}–{b}",
           cells := d.lines.map fun l =>
             #[{ text := l.name }] ++ spans.map fun (a, b) => cell (lineChange l a b) }

def earnings : Calc Figure := do
  let f ← distribution (tr "Earnings, bottom to top" "Verdienste, von unten bis oben")
    "earnings-distribution" #["earnings-p10", "earnings-p50", "earnings-p90"]
  citeDe sesMeta "Eurostat, Structure of earnings survey 2022 (earn_ses2022_esms), \
    Referenz-Metadaten"
  Calc.note (tr "The Structure of Earnings Survey covered firms with ten or more employees until \
    2018; from 2022 Germany's survey covers all firms." "Die Verdienststrukturerhebung erfasste \
    bis 2018 Betriebe mit zehn und mehr Beschäftigten; ab 2022 erfasst die deutsche Erhebung alle \
    Betriebe.")
  return f

def earningsStart : Calc Quantity := return yearQ (← distributionData "earnings-distribution").start

/-- The real change of an income percentile: over the whole span (`span = 0`), within the first
(`1`) or last (`2`) comparable stretch, within the first from the year after the largest rise of
the spread (`3`), or in that rise (`4`). -/
def incomeChange (id : String) (span : Nat := 0) : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let l ← Calc.need s!"income {id}" (d.lines.find? (·.id == id))
  let (a, b) ← match span with
    | 0 => pure (d.start, d.fin)
    | 1 => Calc.need "a stretch" d.stretches[0]?
    | 2 => lastStretch
    | 3 => afterJump
    | _ => jumpYears
  Calc.step (tr s!"Took the change after inflation of {l.name.toLower} from {a} to {b}."
      s!"Die Veränderung nach Inflation beim {l.name} von {a} bis {b} berechnet.")
    (formulaIn (← Calc.locale) "(value(end) ÷ value(start) − 1) × 100"
      "(Wert(Ende) ÷ Wert(Anfang) − 1) × 100")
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
def medianSinceJump : Calc Quantity := incomeChange "median-income" 3
def p10SinceJump : Calc Quantity := incomeChange "income-p10" 3
def p90SinceJump : Calc Quantity := incomeChange "income-p90" 3
def medianJumpStep : Calc Quantity := incomeChange "median-income" 4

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
  Calc.step (tr s!"Took the change after inflation of the median from {d.start + 1} to {d.fin}."
    s!"Die Veränderung des Medians nach Inflation von {d.start + 1} bis {d.fin} berechnet.")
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
  Calc.step (tr s!"Took the change of the median income, as published, from {y - 1} to {y}."
    s!"Die Veränderung des Medianeinkommens wie veröffentlicht von {y - 1} auf {y} berechnet.")
  return pct (change a v)

def medianFirstFall : Calc Quantity := medianAround 0
def medianBreakRise : Calc Quantity := medianAround 1
def medianBreakFall : Calc Quantity := medianAround 2

def spreadAt (start : Bool) : Calc Quantity := do
  let d ← distributionData "income-distribution"
  let y := if start then d.start else d.fin
  Calc.step ratioStep
  return ratioQ (← Calc.locale) (← Calc.need s!"the spread in {y}" ((← spreadOf).ratio y))

def spreadStart : Calc Quantity := spreadAt true
def spreadFin : Calc Quantity := spreadAt false

/-- The largest rise of the spread between two years without a break (`0` the first year, `1`
the second, `2` its size), or the rise across the last break (`3`). -/
def spreadStep (what : Nat) : Calc Quantity := do
  let s ← spreadOf
  Calc.step (tr "Divided the 90th percentile by the 10th, year by year, and took the largest rise \
    between two years without a break, and the rise across the break." "Das 90. Perzentil Jahr \
    für Jahr durch das 10. geteilt und den größten Anstieg zwischen zwei Jahren ohne Bruch sowie \
    den Anstieg über den Bruch hinweg ermittelt.")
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
  Calc.step (tr "Divided the 90th percentile by the 10th, and took the rise of the ratio."
    "Das 90. Perzentil durch das 10. geteilt und den Anstieg des Verhältnisses ermittelt.")
  return { value := (← Calc.need "the spread" (s.ratio d.fin)) -
                    (← Calc.need "the spread" (s.ratio d.start)), decimals := 2 }

/-- The spread within the first stretch, from the year after the largest rise without a break:
in its first year (`true`) or its last. -/
def spreadSinceJumpAt (first : Bool) : Calc Quantity := do
  let (a, b) ← afterJump
  let y := if first then a else b
  Calc.step ratioStep
  return ratioQ (← Calc.locale) (← Calc.need s!"the spread in {y}" ((← spreadOf).ratio y))

def spreadJumpStart : Calc Quantity := spreadSinceJumpAt true
def spreadStretchEnd : Calc Quantity := spreadSinceJumpAt false

/-- Whether the spread narrowed or widened within the first stretch without the largest rise. -/
def spreadSinceJump : Calc Quantity := do
  let r0 := (← spreadJumpStart).value
  let r1 := (← spreadStretchEnd).value
  let t := if r1 < r0 then tr "narrowed" "verringerte sich"
    else if r1 > r0 then tr "widened" "vergrößerte sich" else tr "stayed" "blieb gleich"
  return { value := r1 - r0, decimals := 2, text := t.get (← Calc.locale) }

/-- Whether the 10th percentile rose faster than the 90th within the first stretch without the
largest rise of the spread; both must have risen for the words to fit. -/
def bottomAgainstTop : Calc Quantity := do
  let p10 := (← p10SinceJump).value
  let p90 := (← p90SinceJump).value
  holds (tr "the 10th and the 90th percentile both rose in the first stretch without the step"
      "das 10. und das 90. Perzentil im ersten Abschnitt ohne den Schritt beide stiegen")
    (p10 > 0 && p90 > 0)
  let t := if p10 > p90 then tr "faster than" "schneller als" else tr "more slowly than" "langsamer als"
  return { value := p10 - p90, text := t.get (← Calc.locale) }

/-- Whether which of the 10th and the 90th percentile gained more within the first stretch
depends on the largest rise of the spread: it does when leaving that step out changes the
order. -/
def leadDependsOnJump : Calc Quantity := do
  let topBefore := (← p90Before).value > (← p10Before).value
  let topSince := (← p90SinceJump).value > (← p10SinceJump).value
  let t := if topBefore != topSince then tr "depends on" "entscheidet"
    else tr "does not depend on" "entscheidet nicht"
  return { value := if topBefore != topSince then 1 else 0, text := t.get (← Calc.locale) }

/-- The rise of the spread within the first comparable stretch. -/
def stretchRise : Calc Quantity := do
  let s ← spreadOf
  let (a, b) ← Calc.need "a stretch" (← distributionData "income-distribution").stretches[0]?
  Calc.step (tr s!"Divided the 90th percentile by the 10th, and took the rise of the ratio from {a} \
    to {b}." s!"Das 90. Perzentil durch das 10. geteilt und den Anstieg des Verhältnisses von {a} \
    bis {b} ermittelt.")
  return { value := (← Calc.need "the spread" (s.ratio b)) -
                    (← Calc.need "the spread" (s.ratio a)), decimals := 2 }

/-- Whether the largest rise without a break is more or less than the whole rise of the spread
within the first stretch, which contains it. -/
def jumpAgainstStretch : Calc Quantity := do
  let rise := (← stretchRise).value
  let jump := (← jumpSize).value
  let t := if jump > rise then tr "more than" "mehr als" else tr "less than" "weniger als"
  return { value := jump - rise, text := t.get (← Calc.locale) }

/-- Whether the largest rise without a break and the rise across the break add up to more than
the whole rise of the spread. -/
def jumpsAgainstRise : Calc Quantity := do
  let rise := (← spreadRise).value
  let parts := (← jumpSize).value + (← breakStep).value
  let t := if parts > rise then tr "more than" "mehr als" else tr "less than" "weniger als"
  return { value := parts - rise, text := t.get (← Calc.locale) }

/-! ## The guaranteed minimum -/

structure Minimum where
  lines : Array Line
  fin : Nat
  start : Nat
  median : Line

def minimumData : Calc Minimum := do
  let lo ← Calc.locale
  let charted := #[("standard-rate", tr "Basic benefit" "Regelbedarf", "--cat-1", 0),
    ("minimum-income-single", tr "Basic benefit with housing" "Regelbedarf mit Unterkunft",
      "--cat-2", 0),
    ("poverty-threshold", tr "Poverty threshold" "Armutsgefährdungsschwelle", "--cat-3", base)]
  let lines ← charted.filterMapM fun (id, name, color, since) =>
    Models.transformedLine focus id (name.get lo) "real" (some color) since
  if lines.size < 3 then throw "the series of the minimum are missing"
  let fin := lines.foldl (init := 3000) fun m l => min m (l.years.back?.getD 0)
  let median ← Calc.need "median income"
    (← Models.transformedLine focus "median-income" ((tr "Median income" "Medianeinkommen").get lo)
      "real")
  return { lines, fin, start := base, median }

/-- The minimum with housing as a share of the EU-SILC median income, per month. -/
def Minimum.shareOfMedian (m : Minimum) (y : Nat) : Option Float := do
  let a ← m.lines[1]!.valueIn y
  let b ← m.median.valueIn y
  return a / (b / 12) * 100

/-- The guaranteed minimum against the poverty threshold and the median, in today's prices. -/
def minimum : Calc Figure := do
  let lo ← Calc.locale
  let t (en de : String) := (tr en de).get lo
  let m ← minimumData
  let fin := m.fin
  let lines := m.lines
  let family ← Models.transformedLine focus "minimum-income-family" (t "Couple with two \
    children" "Paar mit zwei Kindern") "real"
  let familyLine ← Models.transformedLine focus "poverty-threshold-family"
    (t "Threshold, couple with two children" "Schwelle, Paar mit zwei Kindern") "real"
  let valueAt (l : Line) (y : Nat) := l.valueIn y
  let euro (label : String) (v : Option Float) : Option Stat :=
    v.map fun v => { label, value := v, decimals := 0, unit := " €" }
  let share := do
    let a ← valueAt lines[1]! fin
    let b ← valueAt lines[2]! fin
    return a / b * 100
  Calc.step (tr s!"Took the amounts per month in {fin}, and the minimum with housing as a share of \
    the poverty threshold and of the median income (a twelfth of the yearly median)."
    s!"Die Monatsbeträge {fin} herangezogen und das Minimum mit Unterkunft als Anteil an der \
    Armutsgefährdungsschwelle und am Medianeinkommen (einem Zwölftel des Jahresmedians).")
  let familyStats : Array Stat := match family, familyLine with
    | some f, some th =>
      let y := min (f.years.back?.getD 0) (th.years.back?.getD 0)
      (#[euro (t s!"Couple with two children, {y}" s!"Paar mit zwei Kindern, {y}") (valueAt f y),
        euro (t s!"Their poverty threshold, {y}" s!"Seine Armutsgefährdungsschwelle, {y}")
          (valueAt th y)]).filterMap id
    | _, _ => #[]
  let amounts := #[euro (t s!"Basic benefit, {fin}" s!"Regelbedarf, {fin}") (valueAt lines[0]! fin),
    euro (t s!"With housing, {fin}" s!"Mit Unterkunft, {fin}") (valueAt lines[1]! fin),
    euro (t s!"Poverty threshold, single adult, {fin}"
      s!"Armutsgefährdungsschwelle, alleinlebende Person, {fin}") (valueAt lines[2]! fin)]
  let shareStat (label : String) (v : Option Float) : Array Stat :=
    v.toArray.map fun v => { label, value := v, decimals := 0, unit := "%" }
  let changes := lines.extract 0 2 |>.filterMap fun l => do
    return ({ label := t s!"{l.name}, change after inflation since {m.start}"
                s!"{l.name}, preisbereinigte Veränderung seit {m.start}",
              value := change (← l.valueIn m.start) (← l.valueIn fin), decimals := 1,
              unit := "%" } : Stat)
  let (jf, j) ← jumpYears
  let (_, b) ← afterJump
  let (t0, t1) ← lastStretch
  let silc ← breakYears "median-income" (base + 1)
  let shareAt (y : Nat) := Calc.need s!"the share of the median in {y}" (m.shareOfMedian y)
  Calc.step (tr s!"Took the minimum with housing as a share of the median income within the \
    stretches of EU-SILC, {j} to {b} and {t0} to {t1}, and from {jf} to {j}."
    s!"Das Minimum mit Unterkunft als Anteil am Medianeinkommen innerhalb der Abschnitte von \
    EU-SILC herangezogen, {j} bis {b} und {t0} bis {t1}, sowie von {jf} bis {j}.")
  let within := (#[j, b, t0, t1].filter (fun y => y != m.start && y != fin)).map fun y =>
    shareStat (t s!"With housing, share of the median income, {y}"
      s!"Mit Unterkunft, Anteil am Medianeinkommen, {y}") (m.shareOfMedian y)
  let fall := (← shareAt m.start) - (← shareAt fin)
  let step := (← shareAt jf) - (← shareAt j)
  let sj ← shareAt j
  let sb ← shareAt b
  let st0 ← shareAt t0
  let st1 ← shareAt t1
  Calc.note (tr s!"Against the median, the change from {m.start} to {fin} crosses the break of \
    EU-SILC in {yearWords silc}, and {formatNumber step} of its {formatNumber fall} points come \
    from one year, {jf} to {j}. Within the stretches the share went from \
    {formatNumber sj 0}% to {formatNumber sb 0}% ({j}–{b}) and from \
    {formatNumber st0 0}% to {formatNumber st1 0}% ({t0}–{t1})."
    s!"Gegenüber dem Median überspannt die Veränderung von {m.start} bis {fin} den Bruch von \
    EU-SILC {inYearsDe silc}, und {fmtDe step} ihrer {fmtDe fall} Prozentpunkte stammen aus einem \
    einzigen Jahr, {jf} bis {j}. Innerhalb der Abschnitte ging der Anteil von {fmtDe sj 0} % auf \
    {fmtDe sb 0} % zurück ({j}–{b}) und von {fmtDe st0 0} % auf {fmtDe st1 0} % ({t0}–{t1}).")
  -- The title of the section, and the closing's "kept its value".
  let withHousing ← Calc.need "the minimum with housing" (do
    return change (← lines[1]!.valueIn m.start) (← lines[1]!.valueIn fin))
  holds (tr s!"the minimum with housing kept its value after inflation from {m.start} to {fin}"
      s!"das Minimum mit Unterkunft von {m.start} bis {fin} preisbereinigt seinen Wert hielt")
    (withHousing ≥ 0)
  holds (tr s!"the minimum with housing fell against the median income within each stretch, {j} to \
    {b} and {t0} to {t1}" s!"das Minimum mit Unterkunft gegenüber dem Medianeinkommen in jedem \
    Abschnitt sank, {j} bis {b} und {t0} bis {t1}") ((← shareAt b) < (← shareAt j) && (← shareAt t1) < (← shareAt t0))
  citeHartzBill
  citeEastAlignment
  Calc.note (tr s!"From {base}, the basic benefit takes in one-off payments, for clothes or household \
    goods, that Sozialhilfe paid separately: part of the step from {base - 1} to {base} is a \
    change of definition. The rate drawn is the western one; the eastern rate was \
    {formatNumber eastRateValue 0} € until it was raised to the western one in {eastRateUntil}."
    s!"Ab {base} enthält der Regelbedarf einmalige Leistungen für Kleidung oder Hausrat, die die \
    Sozialhilfe gesondert zahlte: Ein Teil des Schritts von {base - 1} auf {base} ist eine \
    Änderung der Abgrenzung. Gezeichnet ist der Regelbedarf West; der Regelbedarf Ost betrug \
    {fmtDe eastRateValue 0} €, bis er {eastRateUntil} auf den Regelbedarf West angehoben wurde.")
  return { title := t "The minimum the state guarantees" "Das Minimum, das der Staat garantiert",
           kind := .line, decimals := 0,
           yUnit := t s!"€ a month, {← priceYear} prices" s!"€ im Monat, Preise von {← priceYear}",
           lines,
           stats := amounts.filterMap id ++
             shareStat (t "With housing, share of the threshold" "Mit Unterkunft, Anteil an der Schwelle") share ++
             shareStat (t s!"With housing, share of the median income, {fin}"
               s!"Mit Unterkunft, Anteil am Medianeinkommen, {fin}") (m.shareOfMedian fin) ++
             shareStat (t s!"With housing, share of the median income, {m.start}"
               s!"Mit Unterkunft, Anteil am Medianeinkommen, {m.start}")
               (m.shareOfMedian m.start) ++
             within.foldl (· ++ ·) #[] ++ changes ++ familyStats }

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
  Calc.step (tr s!"Took the change after inflation of {l.name.toLower} from {m.start} to {m.fin}."
    s!"Die Veränderung nach Inflation beim {l.name} von {m.start} bis {m.fin} berechnet.")
  return pct (change (← Calc.need "a start" (l.valueIn m.start))
    (← Calc.need "an end" (l.valueIn m.fin)))

def benefitChange : Calc Quantity := minimumChange 0
def withHousingChange : Calc Quantity := minimumChange 1

def shareOfThreshold : Calc Quantity := do
  let m ← minimumData
  Calc.step (tr s!"Divided the minimum with housing by the poverty threshold, in {m.fin}."
    s!"Das Minimum mit Unterkunft durch die Armutsgefährdungsschwelle geteilt, für {m.fin}.")
  let t ← Calc.need "threshold" (m.lines[2]!.valueIn m.fin)
  let v ← Calc.need "minimum" (m.lines[1]!.valueIn m.fin)
  return pct (v / t * 100) 0

def shareStep (y : Nat) : LText :=
  tr s!"Divided the minimum with housing by a twelfth of the median income, in {y}."
    s!"Das Minimum mit Unterkunft durch ein Zwölftel des Medianeinkommens geteilt, für {y}."

def shareOfMedian (atStart : Bool) : Calc Quantity := do
  let m ← minimumData
  let y := if atStart then m.start else m.fin
  Calc.step (shareStep y)
  return pct (← Calc.need "the share of the median" (m.shareOfMedian y)) 0

def medianShareStart : Calc Quantity := shareOfMedian true
def medianShareFin : Calc Quantity := shareOfMedian false

/-- The minimum with housing as a share of the median income in a year of the stretches. -/
def shareIn (year : Calc Nat) : Calc Quantity := do
  let y ← year
  let m ← minimumData
  Calc.step (shareStep y)
  return pct (← Calc.need s!"the share of the median in {y}" (m.shareOfMedian y)) 0

def shareJumpFrom : Calc Quantity := shareIn (return (← jumpYears).1)
def shareJumpTo : Calc Quantity := shareIn (return (← jumpYears).2)
def shareStretchEnd : Calc Quantity := shareIn (return (← afterJump).2)
def shareAfterStart : Calc Quantity := shareIn (return (← lastStretch).1)
def shareAfterEnd : Calc Quantity := shareIn (return (← lastStretch).2)

/-- Whether the step from the first to the second year of the largest rise of the spread is
most of the fall of the minimum against the median from the start to the end, or a part. -/
def shareFallPart : Calc Quantity := do
  let fall := (← medianShareStart).value - (← medianShareFin).value
  let step := (← shareJumpFrom).value - (← shareJumpTo).value
  holds (tr "the minimum with housing fell against the median income"
    "das Minimum mit Unterkunft gegenüber dem Medianeinkommen sank") (fall > 0)
  let t := if step > fall / 2 then tr "Most" "Der größte Teil" else tr "Part" "Ein Teil"
  return { value := step / fall * 100, text := t.get (← Calc.locale) }

/-- The OECD's share, and the same minimum against the EU-SILC median of the same year. -/
def adequacyData : Calc (Nat × Float × Float) := do
  let s ← Calc.series focus "minimum-income-adequacy"
  let last ← Calc.need "the OECD's share" s.observations.back?
  let y := last.period.year
  let a ← Calc.need s!"minimum income in {y}" (← published "minimum-income-single" y)
  let b ← Calc.need s!"median income in {y}" (← published "median-income" y)
  Calc.step (tr s!"Divided the minimum with housing in {y} by a twelfth of the EU-SILC median income \
    of {y}." s!"Das Minimum mit Unterkunft {y} durch ein Zwölftel des Medianeinkommens von EU-SILC \
    {y} geteilt.")
  return (y, last.value, a / (b / 12) * 100)

def adequacy : Calc Figure := do
  let lo ← Calc.locale
  let f ← Calc.seriesFigure ((tr "The minimum against the median (OECD)"
      "Das Minimum im Verhältnis zum Median (OECD)").get lo)
    focus #[("minimum-income-adequacy", (tr "Share of the median" "Anteil am Median").get lo)] 0
  let (y, _, silc) ← adequacyData
  Calc.note (tr s!"The OECD measures against its own estimate of the median, not the EU-SILC median \
    behind the poverty threshold; against the EU-SILC median of {y} the same minimum is \
    {formatNumber silc 0}%." s!"Die OECD misst an ihrer eigenen Schätzung des Medians, nicht am \
    Median von EU-SILC, auf dem die Armutsgefährdungsschwelle beruht; gemessen am Median von \
    EU-SILC {y} beträgt dasselbe Minimum {fmtDe silc 0} %.")
  Calc.note (tr "The OECD's minimum is that of a model household: a single adult without work who \
    claims everything they are entitled to, with a housing cost the OECD assumes. It is not what \
    claimants receive on average." "Das Minimum der OECD ist das eines Modellhaushalts: einer \
    alleinstehenden Person ohne Arbeit, die alles beantragt, worauf sie Anspruch hat, mit \
    Wohnkosten, die die OECD annimmt. Es ist nicht das, was Leistungsbezieher im Durchschnitt \
    erhalten.")
  return f.withLatest "%"

def adequacyLatest : Calc Quantity := return pct (← adequacyData).2.1 0
def adequacySilc : Calc Quantity := return pct (← adequacyData).2.2 0

/-! ## Housing -/

def latestOf (id : String) : Calc Quantity := do
  let s ← Calc.series focus id
  let o ← Calc.need s!"{id}" s.observations.back?
  Calc.step (tr s!"Took the latest value, {o.period}." s!"Den jüngsten Wert herangezogen, {o.period}.")
  return pct o.value

/-- A note on the breaks of a family's series, with the change of its total across each. -/
def housingBreakNote (ids : Array String) (total : String) (since : Nat) : Calc Unit := do
  let breaks ← breakYearsOf ids since
  if breaks.isEmpty then return
  let mut parts : Array String := #[]
  let mut partsDe : Array String := #[]
  for b in breaks do
    if let (some a, some v) := (← published total (b - 1), ← published total b) then
      parts := parts.push s!"from {formatNumber a}% in {b - 1} to {formatNumber v}% in {b}"
      partsDe := partsDe.push s!"von {fmtDe a} % im Jahr {b - 1} auf {fmtDe v} % im Jahr {b}"
  Calc.cite silcRedesign
  Calc.note (tr s!"Eurostat flags breaks in these series in {yearWords breaks}; in \
    {breaks[0]!} Destatis moved EU-SILC into the Mikrozensus. The line for everyone goes \
    {" and ".intercalate parts.toList}: changes across a break mix real change with a change of \
    method." s!"Eurostat kennzeichnet Brüche in diesen Reihen {inYearsDe breaks}; {breaks[0]!} \
    hat Destatis EU-SILC in den Mikrozensus überführt. Die Linie für alle geht \
    {" und ".intercalate partsDe.toList}: Veränderungen über einen Bruch hinweg vermischen echte \
    Veränderung mit einem Methodenwechsel.")

/-- A family with members in ramp tones and the total as a dashed line, from `since`. -/
def familyChart (title : LText) (family total : String) (tones : Array String)
    (since : Nat := 0) : Calc Figure := do
  let lo ← Calc.locale
  let fam ← Calc.need s!"family {family}" (Catalog.family? family)
  let name (id : String) := capitalise (((indicatorIn lo id).bind (·.group)).getD id)
  let members ← (fam.members.filter (· != total)).zipIdx.filterMapM fun (id, i) =>
    Models.transformedLine focus id (name id) "" (tones[i]?) since
  let t ← Models.transformedLine focus total (name total) "" (since := since) (kind := .trend)
  let lines := members ++ t.toArray
  if lines.isEmpty then throw s!"no series of {family}"
  housingBreakNote (fam.members.push total) total (since + 1)
  let unit := ((indicatorIn lo total).map (·.unit)).getD ""
  let fig : Figure := { title := title.get lo, kind := .line, decimals := 1, yUnit := unit, lines }
  return fig.withLatest "%"

/-- The first year of the housing share drawn: the year after `base`, because the share jumps
from `base` to the next year in every group without a flag. -/
def housingStart : Nat := base + 1

def housingShare : Calc Figure := do
  let f ← familyChart (tr "Housing costs as a share of income" "Wohnkosten als Anteil am Einkommen")
    "housing-cost-share"
    "housing-cost-share" #["--seq-2", "--seq-5"] housingStart
  let later ← Calc.series focus "housing-cost-share"
  let ys := (later.observations.filter (·.period.year ≥ housingStart)).map (·.value)
  let largest := (ys.zip (ys.extract 1 ys.size)).foldl (init := 0) fun m (a, b) =>
    max m (b - a).abs
  if let (some a, some v) := (← published "housing-cost-share" base,
      ← published "housing-cost-share" housingStart) then
    Calc.note (tr s!"The lines start in {housingStart}: from {base} to {housingStart} the share for \
      everyone jumps from {formatNumber a}% to {formatNumber v}%, in the second year of the \
      survey and without a flag. The largest change in a year after it, the break included, is \
      {formatNumber largest} points." s!"Die Linien beginnen {housingStart}: Von {base} auf \
      {housingStart} springt der Anteil für alle von {fmtDe a} % auf {fmtDe v} %, im zweiten Jahr \
      der Erhebung und ohne Kennzeichnung. Die größte Veränderung in einem Jahr danach, den Bruch \
      eingeschlossen, beträgt {fmtDe largest} Prozentpunkte.")
  -- The title of the section.
  let poor ← latestOf "housing-cost-share-poor"
  let others ← latestOf "housing-cost-share-others"
  holds (tr "housing takes at least half as much again of the income of people at risk of poverty \
    as of the income of others" "das Wohnen bei armutsgefährdeten Menschen mindestens anderthalbmal \
    so viel vom Einkommen beansprucht wie bei den anderen") (poor.value ≥ 1.5 * others.value)
  return f

def overburden : Calc Figure := do
  let f ← familyChart (tr "Who spends over 40% of income on housing"
      "Wer über 40 % des Einkommens für das Wohnen ausgibt") "housing-overburden"
    "housing-cost-overburden" #["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"]
  holds (tr "more of the poorest fifth than of the richest spend over 40% of income on housing"
    "im ärmsten Fünftel mehr Menschen über 40 % des Einkommens für das Wohnen ausgeben als im \
    reichsten")
    ((← latestOf "housing-overburden-q1").value > (← latestOf "housing-overburden-q5").value)
  return { f with stats := #[] }

def housingBreaks : Calc Quantity := do
  let ys ← breakYearsOf #["housing-cost-share", "housing-cost-share-poor",
    "housing-cost-share-others"] housingStart
  return { value := 0, text := (tr (yearWords ys) (inYearsDe ys)).get (← Calc.locale) }

def overburdenBreaks : Calc Quantity := do
  let fam ← Calc.need "family housing-overburden" (Catalog.family? "housing-overburden")
  let ys ← breakYearsOf (fam.members.push "housing-cost-overburden") 1
  return { value := 0, text := (tr (yearWords ys) (inYearsDe ys)).get (← Calc.locale) }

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

-- The analysis in German: the same values and figures as the English `doc` below, which, written
-- with `#doc`, has to end the file.
#docs (Analysis) Polity.Analyses.LivingStandards.docDe "Lebensstandard" :=
:::::::
%%%
slug := "living-standards"
date := "2026-12-26"
summary := "Ist der Lebensstandard in Deutschland seit 2005 gestiegen, und für wen: für Beschäftigte mit dem Durchschnittslohn, für Haushalte über die ganze Einkommensverteilung, für Menschen auf dem Existenzminimum? Verdienste und Preise, Einkommen von unten bis oben, das Minimum, das der Staat garantiert, und was das Wohnen kostet."
tags := #["Einkommen", "Preise", "Wohnen", "Deutschland"]
%%%

Ist der Lebensstandard in Deutschland seit {value incomeStart}[] gestiegen, und für wen: für Beschäftigte mit dem Durchschnittslohn, für Haushalte über die ganze Einkommensverteilung, für Menschen, die von dem Minimum leben, das der Staat garantiert? Die Analyse antwortet mit dem, was der Verdienst eines Jahres kauft, mit den Einkommen nach Steuern und Sozialleistungen unten, in der Mitte und oben, mit dem garantierten Minimum und mit dem, was das Wohnen kostet.

Sie betrachtet nur Deutschland, weil das Minimum, dem sie folgt, das deutsche System der Sozialleistungen ist. Sie beginnt {value incomeStart}[]: in dem Jahr, in dem das Arbeitslosengeld II für Erwerbsfähige die Sozialhilfe ablöste, und dem ersten Jahr der EU-Gemeinschaftsstatistik über Einkommen und Lebensbedingungen (EU-SILC) in Deutschland. Die Einkommen sind die von Menschen in privaten Haushalten; Menschen in Einrichtungen werden nicht befragt. Geldbeträge sind {model "real-prices"}[in heutigen Preisen] angegeben, umgerechnet mit dem nationalen Verbraucherpreisindex. Mehrere Reihen ändern im Zeitverlauf ihre Methode; jede Abbildung nennt die Brüche in ihren Anmerkungen, und die Vergleiche werden vor den Brüchen oder innerhalb der Abschnitte zwischen ihnen gezogen.

# Die Verdienste stiegen schneller als die Mieten und die Preise insgesamt, aber nicht schneller als Nahrungsmittel und Energie
%%%
anchor := "pay-outran-rents-and-prices-in-general-not-food-or-energy"
%%%

Wo der Verdienst schneller steigt als ein Preis, kauft dieselbe Arbeit mehr. Eurostat hat {value payBreak}[] die Quelle seines Nettoverdiensts gewechselt, deshalb endet der Vergleich {value payEnd}[], im Jahr davor. Von {value payStart}[] bis {value payEnd}[] veränderte sich, was der Nettoverdienst eines Jahres bei Durchschnittslohn kaufte, gemessen an allen Verbraucherpreisen um {value payAll}[], gemessen an den Mieten um {value payRents}[], gemessen an Nahrungsmitteln um {value payFood}[] und gemessen an der Haushaltsenergie um {value payEnergy}[].

:::figure payPrices
Der Nettoverdienst einer alleinstehenden Person bei Durchschnittslohn im Vergleich zu den harmonisierten Verbraucherpreisen dessen, was sie davon kauft, mit {value payStart}[] = 100. Die Zahlen über dem Diagramm geben an, wie viel mehr oder weniger der Verdienst eines Jahres {value payEnd}[] kaufte als {value payStart}[], gemessen an jedem Preis, und dasselbe für ein Paar mit zwei Kindern und einem Verdiener. Der Nettoverdienst hat {value payBreak}[] einen Bruch, als Eurostat die Quelle von der OECD zur Gemeinsamen Forschungsstelle (JRC) wechselte: Der Vergleich endet im Jahr davor.
:::

# Die Einkommen stiegen, bevor sich die Erhebung änderte, nicht danach
%%%
anchor := "incomes-rose-before-the-survey-changed-not-after"
%%%

Preisbereinigt war das Medianeinkommen {value incomeFin}[] um {value medianChange}[] höher als {value incomeStart}[]. Ein großer Teil des Anstiegs lag vor {value silcBreak}[], und die Erhebung änderte sich {value silcBreak}[], deshalb ist die Veränderung über dieses Jahr hinweg unsicher. Von {value incomeStart}[] bis {value beforeEnd}[], innerhalb einer Erhebung, stieg der Median um {value medianBefore}[], davon {value medianJumpStep}[] in einem einzigen Jahr, von {value jumpFrom}[] auf {value jumpTo}[]; von {value jumpTo}[] bis {value beforeEnd}[] stieg er um {value medianSinceJump}[]. Von {value afterStart}[] bis {value incomeFin}[] veränderte er sich um {value medianAfter}[]. Im Jahr {value silcBreak}[] selbst veränderte sich der Median wie veröffentlicht um {value medianBreakRise}[] und im Jahr danach um {value medianBreakFall}[]: Der Vergleich lässt das Jahr des Bruchs aus. Auch das erste Jahr zählt: Von {value incomeStart}[] auf {value incomeNext}[] veränderte sich der Median um {value medianFirstFall}[], und von {value incomeNext}[] an gerechnet beträgt sein Anstieg {value medianFromNext}[] bis {value incomeFin}[].

Unten und oben veränderte sich das 10. Perzentil über den ganzen Zeitraum um {value p10Change}[] und das 90. um {value p90Change}[]; vor dem Bruch um {value p10Before}[] und {value p90Before}[], danach um {value p10After}[] und {value p90After}[]. Das Verhältnis des 90. zum 10. Perzentil betrug {value spreadStart}[] im Jahr {value incomeStart}[] und {value spreadFin}[] im Jahr {value incomeFin}[], ein Anstieg um {value spreadRise}[] insgesamt. Allein von {value jumpFrom}[] auf {value jumpTo}[], ein Jahr ohne gekennzeichneten Bruch, stieg es um {value jumpSize}[] und über den Bruch von {value silcBreak}[] hinweg um {value breakStep}[]: zusammen {value jumpsAgainstRise}[] der ganze Anstieg. Innerhalb einer Erhebung, von {value incomeStart}[] bis {value beforeEnd}[], stieg die Spreizung um {value stretchRise}[]; der Schritt von {value jumpFrom}[] auf {value jumpTo}[] ist also {value jumpAgainstStretch}[] dieser ganze Anstieg. Lässt man dieses Jahr aus, veränderte sich von {value jumpTo}[] bis {value beforeEnd}[] das 10. Perzentil um {value p10SinceJump}[] und das 90. um {value p90SinceJump}[]; das untere Ende stieg also {value bottomAgainstTop}[] das obere, und die Spreizung {value spreadSinceJump}[], von {value spreadJumpStart}[] auf {value spreadStretchEnd}[]. Was von {value jumpFrom}[] auf {value jumpTo}[] geschah, sagen die Daten nicht; keine der beiden Lesarten der Jahre vor dem Bruch ist daher vorzuziehen.

:::figure incomes
Einkommen nach Steuern und Sozialleistungen, nach der Haushaltsgröße gewichtet, in heutigen Preisen, ab {value incomeStart}[]. Jede Linie markiert ein Einkommen, unter dem ein bestimmter Anteil der Menschen liegt: ein Zehntel unter dem 10. Perzentil, die Hälfte unter dem Median, dem mittleren Wert. Die Zahlen und die Daten zeigen auch das 95. und das 99. Perzentil. Die Jahre sind Erhebungsjahre; die Einkommen sind die des Vorjahres. EU-SILC hat Brüche in den Jahren {value incomeStart}[] (sein erstes Jahr) und {value silcBreak}[] (seine Überführung in den Mikrozensus); die Zahlen über dem Diagramm geben die Spreizung über den ganzen Zeitraum und innerhalb der Abschnitte zwischen den Brüchen an.
:::

:::figure incomeStretches
Die preisbereinigte Veränderung jedes Perzentils über den ganzen Zeitraum, innerhalb jedes Abschnitts zwischen den Brüchen von EU-SILC ohne das Jahr des Bruchs, innerhalb des ersten Abschnitts ab {value jumpTo}[], ohne den Schritt von {value jumpFrom}[], und ab {value incomeNext}[], dem Jahr nach der ersten Erhebung.
:::

:::figure earnings
Bruttomonatsverdienste der Vollzeitbeschäftigten, in heutigen Preisen, aus der Verdienststrukturerhebung, die alle vier Jahre stattfindet. Verglichen wird ab {value earningsStart}[], der ersten Erhebung nach {value incomeStart}[]. Bis 2018 erfasste die Erhebung Betriebe mit zehn und mehr Beschäftigten, ab 2022 alle Betriebe.
:::

# Das Minimum hielt mit den Preisen Schritt, nicht mit den Einkommen
%%%
anchor := "the-minimum-kept-pace-with-prices-not-with-incomes"
%%%

Im Jahr {value minimumFin}[] betrug der Regelbedarf (früher Regelsatz) für eine alleinstehende Person ohne Arbeit {value benefitFin}[] im Monat, mit den Kosten der Unterkunft {value withHousingFin}[]: {value shareOfThreshold}[] der Armutsgefährdungsschwelle von {value thresholdFin}[]. Preisbereinigt hat sich der Regelbedarf seit {value incomeStart}[] um {value benefitChange}[] und das Minimum mit Unterkunft um {value withHousingChange}[]. Gemessen am Medianeinkommen ging das Minimum mit Unterkunft von {value medianShareStart}[] im Jahr {value incomeStart}[] auf {value medianShareFin}[] im Jahr {value minimumFin}[] zurück, über den Bruch von EU-SILC {value silcBreak}[] hinweg. {value shareFallPart}[] dieses Rückgangs entfiel auf ein einziges Jahr, von {value shareJumpFrom}[] im Jahr {value jumpFrom}[] auf {value shareJumpTo}[] im Jahr {value jumpTo}[]. Innerhalb der Abschnitte der Erhebung sank der Anteil von {value shareJumpTo}[] im Jahr {value jumpTo}[] auf {value shareStretchEnd}[] im Jahr {value beforeEnd}[] und von {value shareAfterStart}[] im Jahr {value afterStart}[] auf {value shareAfterEnd}[] im Jahr {value incomeFin}[].

:::figure minimum
Was der Staat einem Erwachsenen ohne Arbeit garantiert, im Monat, in heutigen Preisen. Der Regelbedarf soll Ernährung, Kleidung, Haushaltsstrom, Verkehr, Kommunikation und ein wenig Teilhabe am gesellschaftlichen Leben bezahlen; das Jobcenter übernimmt zusätzlich Miete und Heizung in tatsächlicher Höhe, soweit es sie für angemessen hält. Die OECD nimmt typische Wohnkosten an. Die Armutsgefährdungsschwelle liegt bei 60 % des Medians der Einkommen nach Steuern und Sozialleistungen, nach der Haushaltsgröße gewichtet: Eine alleinlebende Person mit weniger zählt die Statistik als armutsgefährdet. Die Leistung hieß bis 2004 Sozialhilfe, ab 2005 Arbeitslosengeld II und ab 2023 Bürgergeld. Ab 2005 enthält sie einmalige Leistungen, die die Sozialhilfe gesondert zahlte; ein Teil des Schritts in diesem Jahr ist daher eine Änderung der Abgrenzung. Gezeichnet ist der Regelbedarf West; der Regelbedarf Ost betrug bis 2006 {value eastRate}[]. Die Zahlen über dem Diagramm geben das Minimum und die Schwelle auch für ein Paar ohne Arbeit mit zwei Kindern an.
:::

Die OECD setzt dasselbe Minimum mit {value adequacyLatest}[] des Medians an, nicht mit {value adequacySilc}[], weil sie an ihrer eigenen Schätzung des Medians misst, nicht am Median von EU-SILC, auf dem die Armutsgefährdungsschwelle beruht.

:::figure adequacy
Das Mindesteinkommen einer alleinstehenden Person ohne Arbeit, einschließlich der Unterkunft, als Anteil am Median des Haushaltseinkommens nach Steuern und Sozialleistungen, wie die OECD den Median schätzt. Das Minimum ist das des Modellhaushalts der OECD, der alles beantragt, worauf er Anspruch hat.
:::

# Die Wohnkosten belasten die Armen weit stärker
%%%
anchor := "housing-costs-weigh-far-more-on-the-poor"
%%%

Im Jahr {value housingFin}[] beanspruchte das Wohnen {value shareAll}[] des Einkommens aller, {value sharePoor}[] des Einkommens armutsgefährdeter Menschen und {value shareOthers}[] des Einkommens der Menschen über der Schwelle. {value overburdenPoorest}[] der Menschen im ärmsten Fünftel gaben mehr als 40 % ihres Einkommens für das Wohnen aus, gegenüber {value overburdenRichest}[] im reichsten Fünftel und {value overburdenAll}[] aller.

:::figure housingShare
Miete oder Hypothekenzinsen, Heizung, Wasser und andere Wohnkosten, abzüglich des Wohngelds, als Anteil am Haushaltseinkommen nach Steuern und Sozialleistungen. Die gestrichelte Linie steht für alle. Die Linien beginnen im Jahr nach einem Sprung ohne Kennzeichnung, und sie haben einen Bruch {value housingBreaks}[], als EU-SILC in den Mikrozensus überführt wurde: Der Rückgang in diesem Jahr vermischt echte Veränderung mit einem Methodenwechsel.
:::

:::figure overburden
Anteil der Menschen in jedem Fünftel der Einkommen, vom ärmsten bis zum reichsten, deren Haushalt mehr als 40 % seines Einkommens nach Steuern und Sozialleistungen für das Wohnen ausgibt. Die gestrichelte Linie steht für alle. Die Reihen haben Brüche {value overburdenBreaks}[]; eine Veränderung über einen Bruch hinweg vermischt echte Veränderung mit einem Methodenwechsel.
:::

# Was das zeigt und was nicht
%%%
anchor := "what-this-shows-and-what-it-does-not"
%%%

Der Lebensstandard ist gestiegen, aber nicht für alle gleich und nicht durchgehend. Eine alleinstehende Person mit dem Durchschnittslohn konnte mit dem Nettoverdienst eines Jahres {value payEnd}[] um {value payAll}[] mehr kaufen als {value payStart}[], gemessen an allen Verbraucherpreisen; gemessen an den Mieten betrug die Veränderung {value payRents}[], an Nahrungsmitteln {value payFood}[] und an der Haushaltsenergie {value payEnergy}[]. Das Medianeinkommen stieg preisbereinigt von {value incomeStart}[] bis {value beforeEnd}[] um {value medianBefore}[] und ab {value jumpTo}[] um {value medianSinceJump}[] und veränderte sich von {value afterStart}[] bis {value incomeFin}[] um {value medianAfter}[]. Von {value incomeStart}[] bis {value beforeEnd}[] gewann das 90. Perzentil {value p90Before}[] und das 10. {value p10Before}[]; ohne das eine Jahr von {value jumpFrom}[] auf {value jumpTo}[], von {value jumpTo}[] bis {value beforeEnd}[], gewann das 10. {value p10SinceJump}[] und das 90. {value p90SinceJump}[]: Das untere Ende stieg {value bottomAgainstTop}[] das obere, und die Spreizung {value spreadSinceJump}[]. Nach dem Bruch veränderte sich das 90. Perzentil um {value p90After}[] und das 10. um {value p10After}[]. Das garantierte Minimum mit Unterkunft hielt preisbereinigt seinen Wert, mit einer Veränderung um {value withHousingChange}[], während es gemessen am Medianeinkommen in jedem Abschnitt der Erhebung sank, von {value shareJumpTo}[] auf {value shareStretchEnd}[] ({value jumpTo}[]–{value beforeEnd}[]) und von {value shareAfterStart}[] auf {value shareAfterEnd}[] ({value afterStart}[]–{value incomeFin}[]). Armutsgefährdete Menschen geben {value sharePoor}[] ihres Einkommens für das Wohnen aus.

Die Zahlen unterliegen den Grenzen ihrer Quellen. Der Nettoverdienst hat einen Bruch {value payBreak}[], EU-SILC {value incomeStart}[] und {value silcBreak}[], die Überbelastung durch Wohnkosten {value overburdenBreaks}[], und die Verdienststrukturerhebung erfasst erst ab 2022 alle Betriebe: Eine Veränderung über einen Bruch hinweg vermischt echte Veränderung mit einem Methodenwechsel. Auch innerhalb einer Erhebung hob ein einziges Jahr, von {value jumpFrom}[] auf {value jumpTo}[], dessen Ursache die Daten nicht nennen, die Spreizung der Einkommen um {value jumpSize}[], {value jumpAgainstStretch}[] ihr ganzer Anstieg um {value stretchRise}[] von {value incomeStart}[] bis {value beforeEnd}[]; ob das obere Ende vor {value silcBreak}[] mehr gewann als das untere, {value leadDependsOnJump}[] dieses Jahr. EU-SILC fragt nach dem Einkommen des Jahres vor der Erhebung, deshalb liegen seine Jahre ein Jahr hinter denen der Preise und Verdienste. Ein einziger Verbraucherpreisindex rechnet alle Beträge um, aber Haushalte, die mehr für Miete, Energie oder Nahrungsmittel ausgeben, wie ärmere es tun, hatten es mit anders steigenden Preisen zu tun, wie der Vergleich der Verdienste zeigt. Und die Mindesteinkommen der OECD sind die von Modellhaushalten, mit angenommener Miete und voller Inanspruchnahme: Sie sind nicht das, was Leistungsbezieher tatsächlich erhalten. Die Analyse vergleicht Deutschland nicht mit anderen Ländern, und sie sagt nicht, warum sich Einkommen oder Preise so bewegten, wie sie es taten.
:::::::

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

After inflation, the median income was {value medianChange}[] higher in {value incomeFin}[] than in {value incomeStart}[]. Much of the rise came before {value silcBreak}[], and the survey changed in {value silcBreak}[], so the change across that year is uncertain. From {value incomeStart}[] to {value beforeEnd}[], within one survey, the median rose by {value medianBefore}[], of which {value medianJumpStep}[] in one year, from {value jumpFrom}[] to {value jumpTo}[]; from {value jumpTo}[] to {value beforeEnd}[] it rose by {value medianSinceJump}[]. From {value afterStart}[] to {value incomeFin}[] it changed by {value medianAfter}[]. In {value silcBreak}[] itself the median as published changed by {value medianBreakRise}[] and in the year after by {value medianBreakFall}[]: the comparison leaves the break year out. The first year matters too: from {value incomeStart}[] to {value incomeNext}[] the median changed by {value medianFirstFall}[], and counted from {value incomeNext}[] its rise to {value incomeFin}[] is {value medianFromNext}[].

At the bottom and the top, the 10th percentile changed by {value p10Change}[] over the whole span and the 90th by {value p90Change}[]; before the break by {value p10Before}[] and {value p90Before}[], after it by {value p10After}[] and {value p90After}[]. The 90th percentile was {value spreadStart}[] the 10th in {value incomeStart}[] and {value spreadFin}[] in {value incomeFin}[], a rise of {value spreadRise}[] in all. From {value jumpFrom}[] to {value jumpTo}[] alone, a year without a flagged break, it rose by {value jumpSize}[], and across the break of {value silcBreak}[] by {value breakStep}[]: together {value jumpsAgainstRise}[] the whole rise. Within one survey, from {value incomeStart}[] to {value beforeEnd}[], the spread rose by {value stretchRise}[], so the step from {value jumpFrom}[] to {value jumpTo}[] is {value jumpAgainstStretch}[] all of it. Leave that year out: from {value jumpTo}[] to {value beforeEnd}[] the 10th percentile changed by {value p10SinceJump}[] and the 90th by {value p90SinceJump}[], so the bottom rose {value bottomAgainstTop}[] the top, and the spread {value spreadSinceJump}[], from {value spreadJumpStart}[] to {value spreadStretchEnd}[]. The data do not tell what happened from {value jumpFrom}[] to {value jumpTo}[], so neither reading of the years before the break can be preferred.

:::figure incomes
Income after tax and benefits, adjusted for household size, in today's prices, from {value incomeStart}[]. Each line marks an income that a given share of people fall below: a tenth below the 10th percentile, half below the median, the middle value. The figures and the data also show the 95th and 99th percentiles. Years are survey years; incomes are those of the year before. EU-SILC breaks in {value incomeStart}[] (its first year) and {value silcBreak}[] (its move into the Mikrozensus); the figures above give the spread over the whole span and within the stretches between breaks.
:::

:::figure incomeStretches
The change after inflation of each percentile over the whole span, within each stretch between breaks of EU-SILC, leaving out the year of the break, within the first stretch from {value jumpTo}[], without the step from {value jumpFrom}[], and from {value incomeNext}[], the year after the first survey.
:::

:::figure earnings
Monthly pay before tax of full-time employees, in today's prices, from the Structure of Earnings Survey, held every four years. It is compared from {value earningsStart}[], the first survey after {value incomeStart}[]. Until 2018 the survey covered firms with ten or more employees, from 2022 all firms.
:::

# The minimum kept pace with prices, not with incomes

In {value minimumFin}[] the basic benefit for a single adult without work was {value benefitFin}[] a month, and with housing {value withHousingFin}[]: {value shareOfThreshold}[] of the poverty threshold of {value thresholdFin}[]. After inflation the basic benefit changed by {value benefitChange}[] since {value incomeStart}[], and the minimum with housing by {value withHousingChange}[]. Against the median income, the minimum with housing went from {value medianShareStart}[] in {value incomeStart}[] to {value medianShareFin}[] in {value minimumFin}[], across the break of EU-SILC in {value silcBreak}[]. {value shareFallPart}[] of that fall came in one year, from {value shareJumpFrom}[] in {value jumpFrom}[] to {value shareJumpTo}[] in {value jumpTo}[]. Within the stretches of the survey the share fell from {value shareJumpTo}[] in {value jumpTo}[] to {value shareStretchEnd}[] in {value beforeEnd}[], and from {value shareAfterStart}[] in {value afterStart}[] to {value shareAfterEnd}[] in {value incomeFin}[].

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

The standard of living rose, but not for everyone alike and not all the way. A single worker on the average wage could buy {value payAll}[] more with a year's take-home pay in {value payEnd}[] than in {value payStart}[], measured in all consumer prices; measured in rents the change was {value payRents}[], in food {value payFood}[] and in household energy {value payEnergy}[]. The median income after inflation rose by {value medianBefore}[] from {value incomeStart}[] to {value beforeEnd}[], and by {value medianSinceJump}[] from {value jumpTo}[], and changed by {value medianAfter}[] from {value afterStart}[] to {value incomeFin}[]. From {value incomeStart}[] to {value beforeEnd}[], the 90th percentile gained {value p90Before}[] and the 10th {value p10Before}[]; without the one year from {value jumpFrom}[] to {value jumpTo}[], from {value jumpTo}[] to {value beforeEnd}[], the 10th gained {value p10SinceJump}[] and the 90th {value p90SinceJump}[]: the bottom rose {value bottomAgainstTop}[] the top and the spread {value spreadSinceJump}[]. After the break, the 90th percentile changed by {value p90After}[] and the 10th by {value p10After}[]. The guaranteed minimum with housing kept its value after inflation, changing by {value withHousingChange}[], while against the median income it fell within each stretch of the survey, from {value shareJumpTo}[] to {value shareStretchEnd}[] ({value jumpTo}[]–{value beforeEnd}[]) and from {value shareAfterStart}[] to {value shareAfterEnd}[] ({value afterStart}[]–{value incomeFin}[]). People at risk of poverty spend {value sharePoor}[] of their income on housing.

The numbers carry the limits of their sources. Take-home pay breaks in {value payBreak}[], EU-SILC in {value incomeStart}[] and {value silcBreak}[], the housing overburden in {value overburdenBreaks}[], and the earnings survey covers all firms only from 2022: a change across a break mixes real change with a change of method. Within one survey, too, one year, {value jumpFrom}[] to {value jumpTo}[], whose cause the data do not tell, raised the spread of incomes by {value jumpSize}[], {value jumpAgainstStretch}[] its whole rise of {value stretchRise}[] from {value incomeStart}[] to {value beforeEnd}[]; whether the top gained more than the bottom before {value silcBreak}[] {value leadDependsOnJump}[] that year. EU-SILC asks about the income of the year before the survey, so its years lag a year behind those of prices and pay. One consumer price index converts all amounts, but households that spend more on rent, energy or food, as poorer ones do, faced prices that rose differently, as the comparison of pay shows. And the OECD's minimum incomes are those of model households, with an assumed rent and full take-up: they are not what claimants actually receive. The analysis does not compare Germany with other countries, and it does not say why incomes or prices moved as they did.
