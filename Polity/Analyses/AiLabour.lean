import Polity.Doc.Genre
import Polity.Models.Catalog

/-!
# AI and the labour market

The figures of the analysis, then its text. The analysis presents the study chrisflav/ai-and-society:
its model runs here (`Polity.AiLabour`), on the calibrated scenarios of `Polity.AiLabour.Scenarios`,
and the data it is calibrated and tested on are series of the store, so that every figure's trace
names the scenario, the model and the series it uses.
-/

namespace Polity.Analyses.AiLabour

open Polity Polity.AiLabour

def us : String := "US"

/-- The study, and the files the scenarios of the analysis are copied from. -/
def studyLink : Link :=
  { label := "AI and society: model, calibration and scenarios",
    url := "https://github.com/chrisflav/ai-and-society" }

def scenarioFiles : Link :=
  { label := "AI and society: the scenario files",
    url := "https://github.com/chrisflav/ai-and-society/tree/main/scenarios" }

def calibrationReport : Link :=
  { label := "AI and society: calibration report, United States 2025",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration/us-2025.md" }

def backtestReport : Link :=
  { label := "AI and society: back-test on computerisation, 1980–2024",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration/\
      us-1980-backtest.md" }

def valueChainScenarios : Link :=
  { label := "AI and society: the value-chain scenario files",
    url := "https://github.com/chrisflav/ai-and-society/tree/main/scenarios/value-chain" }

def calibrationMethod : Link :=
  { label := "AI and society: calibration method, §2",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md#2-method" }

def calibrationSummary : Link :=
  { label := "AI and society: baseline calibration and its sensitivity, §3",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md\
      #3-baseline-calibration-united-states-2025" }

def backtestSummary : Link :=
  { label := "AI and society: back-test on computerisation, §5",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md\
      #5-back-test-computerisation-in-the-united-states-19802024" }

def sensitivityReport : Link :=
  { label := "AI and society: calibration report, United States 2025, sensitivity",
    url := "https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration/\
      us-2025.md#sensitivity" }

/-! The literature the text refers to. -/

def katzMurphy : Link :=
  { label := "Katz, L. and Murphy, K. (1992). Changes in relative wages, 1963–1987: supply and \
      demand factors. Quarterly Journal of Economics 107(1)",
    url := "https://doi.org/10.2307/2118323" }

def acemogluAutor : Link :=
  { label := "Acemoglu, D. and Autor, D. (2011). Skills, tasks and technologies: implications for \
      employment and earnings. Handbook of Labor Economics 4B",
    url := "https://doi.org/10.1016/S0169-7218%2811%2902410-5" }

def eloundou : Link :=
  { label := "Eloundou, T., Manning, S., Mishkin, P. and Rock, D. (2024). GPTs are GPTs: labor \
      market impact potential of LLMs. Science 384(6702)",
    url := "https://doi.org/10.1126/science.adj0998" }

def creponKramarz : Link :=
  { label := "Crépon, B. and Kramarz, F. (2002). Employed 40 hours or not employed 39: lessons \
      from the 1982 mandatory reduction of the workweek. Journal of Political Economy 110(6)",
    url := "https://doi.org/10.1086/342807" }

def hunt : Link :=
  { label := "Hunt, J. (1999). Has work-sharing worked in Germany? Quarterly Journal of \
      Economics 114(1)",
    url := "https://doi.org/10.1162/003355399555963" }

/-! ## Running the model -/

/-- A scenario run, recorded as a step of the model. -/
def run (id : String) : Calc (Scenario × Run) := do
  let sc ← Calc.need s!"scenario {id}" (scenario? id)
  Calc.uses Models.aiLabourMarket s!"Ran the scenario “{sc.name}”: {sc.description}"
    (some s!"{sc.params.simulation.years} years from {sc.params.simulation.startYear}, \
      {sc.params.simulation.stepsPerYear} steps a year")
  Calc.cite scenarioFiles
  return (sc, simulate sc.params)

/-- The baseline without new AI: capability stays at its level of 2025, so no task becomes newly
automatable and AI makes no one more productive; AI capital keeps getting cheaper. -/
def withoutNewAi : Params :=
  { baseline with capability := { baseline.capability with steepness := 0 } }

def runWithoutNewAi : Calc Run := do
  Calc.uses Models.aiLabourMarket "Ran the baseline without new AI: capability frozen at its \
    level of 2025, the price of AI capital still falling at the measured rate."
    (some "k = 0")
  return simulate withoutNewAi

/-- A parameter set that is not one of the study's scenarios: a change to one of them, to
separate what it assumes. -/
structure Variant where
  id : String
  name : String
  /-- What it changes, in a sentence. -/
  description : String
  params : Params
  /-- Where the study reports the same run, if it does. -/
  source : Option Link := none

/-- Fast AI with other labour-market parameters. -/
def fastAiWith (f : LabourMarket → LabourMarket) : Params :=
  { fastAi with labourMarket := f fastAi.labourMarket }

/-- The variants the analysis runs beside the scenarios. -/
def variants : Array Variant := #[
  { id := "fast-speed", name := "Fast arrival only",
    description := "The baseline with the capability path and the adoption speed of fast AI; the \
      ceilings of AI and the decline of its price stay those of the baseline.",
    params := { baseline with capability := fastAi.capability, adoption := fastAi.adoption } },
  { id := "fast-extent", name := "Wide reach only",
    description := "The baseline with the ceilings of fast AI, the share of each group's tasks AI \
      can eventually do; its capability path, adoption speed and price decline stay those of \
      the baseline.",
    params := baseline.mapGroups fun i g =>
      { g with maxAutomation := (fastAi.groups[i]!).maxAutomation } },
  { id := "fast-displacement-low", name := "Fast AI, fewer displaced lose their jobs",
    description := "Fast AI with half the displacement intensity χ.",
    params := fastAiWith fun m => { m with displacementIntensity := 0.25 },
    source := some sensitivityReport },
  { id := "fast-displacement-high", name := "Fast AI, more displaced lose their jobs",
    description := "Fast AI with one and a half times the displacement intensity χ.",
    params := fastAiWith fun m => { m with displacementIntensity := 0.75 },
    source := some sensitivityReport },
  { id := "fast-retraining-slow", name := "Fast AI, slower retraining",
    description := "Fast AI with half the rate ρ_M at which displaced workers finish retraining.",
    params := fastAiWith fun m => { m with retrainingRate := 0.25 },
    source := some sensitivityReport },
  { id := "fast-retraining-fast", name := "Fast AI, faster retraining",
    description := "Fast AI with twice the rate ρ_M at which displaced workers finish retraining.",
    params := fastAiWith fun m => { m with retrainingRate := 1.0 },
    source := some sensitivityReport },
  { id := "fast-ceilings-swapped", name := "Fast AI, ceilings swapped",
    description := "Fast AI with the ceilings of the two groups swapped, so that AI can \
      eventually do more of the tasks of workers with a degree than of those without one.",
    params := fastAi.mapGroups fun i g =>
      { g with maxAutomation := (fastAi.groups[1 - i]!).maxAutomation } }]

/-- A run of a variant, recorded as a step of the model. -/
def runVariant (id : String) : Calc (Variant × Run) := do
  let v ← Calc.need s!"variant {id}" (variants.find? (·.id == id))
  Calc.uses Models.aiLabourMarket s!"Ran the variant “{v.name}”: {v.description}"
  Calc.cite scenarioFiles
  if let some l := v.source then Calc.cite l
  return (v, simulate v.params)

/-- The record of a year, if the run reaches it. -/
def _root_.Polity.AiLabour.Run.at? (r : Run) (year : Nat) : Option YearRecord :=
  r.records.find? fun x => x.year.toUInt64.toNat == year

def _root_.Polity.AiLabour.Run.at (r : Run) (year : Nat) : Calc YearRecord :=
  Calc.need s!"the year {year} in the run" (r.at? year)

def _root_.Polity.AiLabour.Run.first (r : Run) : YearRecord := r.records[0]!
def _root_.Polity.AiLabour.Run.last (r : Run) : YearRecord := r.records.back!

/-- The record in which a measure is highest. -/
def _root_.Polity.AiLabour.Run.peak (r : Run) (f : YearRecord → Float) : YearRecord :=
  r.records.foldl (fun best x => if f x > f best then x else best) r.first

/-- Average growth a year between the first and the last record, in percent. -/
def growth (first last : YearRecord) (f : YearRecord → Float) : Float :=
  ((f last / f first) ^ (1 / (last.year - first.year)) - 1) * 100

def yearText (r : YearRecord) : String := toString r.year.toUInt64.toNat

/-- A path of the model as a line, from the records of a run. -/
def path (id name : String) (r : Run) (f : YearRecord → Float) (color : Option String := none)
    (kind : LineKind := .data) (upTo : Nat := 3000) : Line :=
  { id, name, kind, color,
    points := (r.records.filter (·.year.toUInt64.toNat ≤ upTo)).map fun x =>
      { t := x.year + 0.5, v := f x, period := yearText x } }

def wageRoutine (x : YearRecord) : Float := x.wageByGroup[0]!
def wageNonroutine (x : YearRecord) : Float := x.wageByGroup[1]!
def premium (x : YearRecord) : Float := wageNonroutine x / wageRoutine x

/-! ## The data -/

/-- The economies of the Penn World Table extract. -/
def labourShareCountries : Array (String × String) := #[("US", "United States"), ("DE", "Germany"),
  ("FR", "France"), ("GB", "United Kingdom"), ("JP", "Japan")]

/-- The change of the labour share from 1970 to the last year all economies have, by economy, with
the economies that have no series. -/
def labourShareChanges : Calc (Array (String × String × Float) × Array String × Nat) := do
  let found ← labourShareCountries.filterMapM fun (c, name) => do
    return (← Calc.series? c "labour-share").map fun s => (c, name, s)
  let missing := (labourShareCountries.filter fun (c, _) => !found.any (·.1 == c)).map (·.2)
  let last := found.foldl (fun m (_, _, s) =>
    min m ((s.observations.back?.map (·.period.year)).getD 0)) 3000
  let changes ← found.filterMapM fun (c, name, s) => do
    return match s.yearValue? 1970, s.yearValue? last with
      | some a, some b => some (c, name, b - a)
      | _, _ => none
  Calc.step s!"Took the change of each economy's labour share from 1970 to {last}, the last year \
    all of them have." (some s!"change = share({last}) − share(1970)")
  return (changes, missing, last)

/-- The labour share in the five economies of the Penn World Table extract. -/
def labourShareHistory : Calc Figure := do
  let lines ← labourShareCountries.zipIdx.filterMapM fun ((c, name), i) => do
    return (← Calc.series? c "labour-share").map fun s =>
      Line.ofSeries s name (id := c) (since := 1970)
        (color := some (if c == us then "--series" else s!"--cat-{i + 1}"))
  Calc.step "Drew the labour share of each economy as the Penn World Table publishes it."
  let (_, missing, _) ← labourShareChanges
  if !missing.isEmpty then
    Calc.note s!"No labour share is stored for {", ".intercalate missing.toList}."
  Calc.note "The Penn World Table counts part of the income of the self-employed as labour \
    income, and imputes it by methods that differ between countries: compare changes over time \
    rather than levels across countries. Other measures of the US labour share are lower: \
    compensation of employees is about 52% of GDP (BEA), the ILO's adjusted share about 56%, \
    as the study's calibration method gives them."
  Calc.cite calibrationMethod
  return ({ title := "The labour share since 1970", kind := .line, decimals := 1,
            yUnit := "% of GDP", lines } : Figure).withLatest "%"

/-- The college premium and the share of earners with a degree. -/
def premiumHistory : Calc Figure := do
  let p ← Calc.series us "college-premium"
  let d ← Calc.series us "degree-share-earners"
  Calc.step "Drew the ratio of the mean earnings of workers with a degree to those without one."
  let first ← Calc.need "the premium of 1980" (p.yearValue? 1980)
  let last ← Calc.need "the premium of 2015" (p.yearValue? 2015)
  let d0 ← Calc.need "the share with a degree in 1980" (d.yearValue? 1980)
  let d1 ← Calc.need "the share with a degree in 2015" (d.yearValue? 2015)
  return { title := "The college wage premium in the United States", kind := .line, decimals := 2,
           yUnit := "ratio of mean earnings", lines := #[Line.ofSeries p "College premium"],
           stats := #[{ label := "Premium, 1980", value := first },
             { label := "Premium, 2015", value := last },
             { label := "Earners with a degree, 1980", value := d0, decimals := 0, unit := "%" },
             { label := "Earners with a degree, 2015", value := d1, decimals := 0, unit := "%" }] }

/-- The mean of a series over some years. -/
def meanOver (s : Series) (years : List Nat) : Calc Float := do
  let vs := years.filterMap s.yearValue?
  if vs.isEmpty then throw s!"no {s.indicator} in the years asked"
  return vs.foldl (· + ·) 0 / vs.length.toFloat

def range (a b : Nat) : List Nat := (List.range (b + 1 - a)).map (a + ·)

/-- The statistics the baseline is calibrated to: name, years of the data, data, model, years of
the model and decimals. -/
def calibrationRows : Calc (Array (String × String × Float × Float × String × Nat)) := do
  let (_, r) ← run "baseline"
  let cf ← runWithoutNewAi
  let first := r.first
  let s2035 ← cf.at 2035
  let ls ← Calc.series us "labour-share"
  let ict ← Calc.series us "ict-capital"
  let prem ← Calc.series us "college-premium"
  let inv ← Calc.series us "gross-investment-share"
  let gdp ← Calc.series us "gdp-per-capita-chained"
  let uNo ← Calc.series us "unemployment-rate-no-degree"
  let uDeg ← Calc.series us "unemployment-rate-degree"
  let calm := range 2015 2019 ++ range 2022 2024
  Calc.uses Models.aiLabourCalibration "Took the mean of each series over the years the \
    calibration uses, and the same statistic of the model in its first year; growth and the \
    change of wealth over output from the run without new AI over 2025–2035."
    (some "growth = (y(2035) ÷ y(2025))^(1/10) − 1,  change = Ω(2035) − Ω(2025)")
  Calc.cite calibrationReport
  let g0 ← Calc.need "GDP per person in 2000" (gdp.yearValue? 2000)
  let g1 ← Calc.need "GDP per person in 2024" (gdp.yearValue? 2024)
  let noAi := "2025–2035, without new AI"
  return #[
    ("Labour share (% of GDP)", "2015–2023", ← meanOver ls (range 2015 2023),
      first.laborShare * 100, "2025", 1),
    ("ICT capital (% of GDP)", "2015–2024", ← meanOver ict (range 2015 2024),
      first.aiCapitalToOutput * 100, "2025", 1),
    ("College premium (ratio)", "2015–2024", ← meanOver prem (range 2015 2024), premium first,
      "2025", 2),
    ("Investment (% of GDP)", "2015–2024", ← meanOver inv (range 2015 2024),
      first.investmentShare * 100, "2025", 1),
    ("Growth of output per person (% a year)", "2000–2024",
      ((g1 / g0) ^ (1 / 24.0) - 1) * 100, growth cf.first s2035 (·.gdpPerAdult), noAi, 2),
    ("Unemployment without a degree (%)", "2015–19, 2022–24", ← meanOver uNo calm,
      first.unemploymentRateByGroup[0]! * 100, "2025", 1),
    ("Unemployment with a degree (%)", "2015–19, 2022–24", ← meanOver uDeg calm,
      first.unemploymentRateByGroup[1]! * 100, "2025", 2),
    ("Change of wealth ÷ output over ten years", "no change", 0,
      s2035.wealthToOutput - cf.first.wealthToOutput, noAi, 2)]

/-- The statistics the baseline is calibrated to, from the data and from the model. -/
def calibrationTable : Calc Figure := do
  let rows ← calibrationRows
  Calc.note "The model's growth is that of output per adult in a run without new AI, since the \
    years of the data had no AI beyond ICT. Mean earnings by education are for earners of 18 and \
    over, unemployment by education for people of 25 and over."
  Calc.note s!"Wealth over output is targeted to stay the same, also in the run without new AI: \
    the capital stock of 2025 should be close to its level on a path of balanced growth. In the \
    Penn World Table it is {formatNumber baseline.production.wealthToOutput 1} times GDP in \
    2015–2023 (the value the baseline is set to), and 3.3 to 3.6 times since 1990, as the \
    study's calibration report gives it."
  return { title := "What the baseline is calibrated to", kind := .table,
           columns := #["Statistic", "Years of the data", "Data", "Model", "Years of the model"],
           cells := rows.map fun (n, y, d, m, ym, dec) =>
             #[{ text := n }, { text := y }, { text := formatNumber d dec, value := some d },
               { text := formatNumber m dec, value := some m }, { text := ym }] }

/-- How many statistics the baseline is calibrated to. -/
def calibrationMoments : Calc Quantity := do
  let rows ← calibrationRows
  Calc.step "Counted the statistics of the table of the calibration."
  return { value := rows.size.toFloat, decimals := 0 }

/-! ## The baseline -/

def unemploymentBaseline : Calc Figure := do
  let (_, r) ← run "baseline"
  Calc.step "Split unemployment into frictional, the rate the current flows of hiring and \
    separation would sustain, and structural, the displaced workers still retraining."
    (some "frictional = Σ_g L_g s_g ÷ (s_g + f_g) ÷ L,  structural = Σ_g M_g ÷ L")
  let pk := r.peak (·.unemploymentRate)
  return { title := "Unemployment in the baseline", kind := .line, decimals := 1,
           yUnit := "% of the labour force",
           lines := #[path "total" "All unemployed" r (·.unemploymentRate * 100) (some "--series"),
             path "frictional" "Frictional" r (·.frictionalUnemploymentRate * 100) (some "--cat-2"),
             path "structural" "Structural" r (·.structuralUnemploymentRate * 100) (some "--cat-3")],
           stats := #[
             { label := s!"Peak, in {yearText pk}", value := pk.unemploymentRate * 100,
               unit := "%" },
             { label := "Structural at the peak", value := pk.structuralUnemploymentRate * 100,
               unit := "%" }] }

def wagesBaseline : Calc Figure := do
  let (_, r) ← run "baseline"
  Calc.step "Drew the annual wage per employed worker of each group, in units of the output per \
    adult of 2025."
  let l := r.last
  return { title := "Wages in the baseline", kind := .line, decimals := 2,
           yUnit := "output per adult of 2025",
           lines := #[path "routine" "Without a degree (routine)" r wageRoutine (some "--cat-1"),
             path "nonroutine" "With a degree (non-routine)" r wageNonroutine (some "--cat-2"),
             path "gdp" "Output per adult" r (·.gdpPerAdult) (some "--marker")],
           stats := #[
             { label := "Wage without a degree, 2075 ÷ 2025",
               value := wageRoutine l / wageRoutine r.first },
             { label := "Wage with a degree, 2075 ÷ 2025",
               value := wageNonroutine l / wageNonroutine r.first },
             { label := "College premium, 2075", value := premium l }] }

/-- The technology scenarios, with their colours. -/
def technology : Array (String × String) := #[("baseline", "--series"),
  ("fast-ai", "--cat-1"), ("slow-adoption", "--cat-2"), ("new-tasks", "--cat-3")]

def policies : Array (String × String) := #[("fast-ai", "--cat-1"),
  ("fast-ai-retraining", "--cat-2"), ("fast-ai-ai-tax-ubi", "--cat-3"),
  ("fast-ai-working-time", "--cat-4")]

/-- One measure across scenarios. -/
def across (title unit : String) (ids : Array (String × String)) (f : YearRecord → Float)
    (decimals : Nat := 1) : Calc Figure := do
  let lines ← ids.mapM fun (id, color) => do
    let (sc, r) ← run id
    return path id sc.name r f (some color)
  return { title, kind := .line, decimals, yUnit := unit, lines }

/-- The variants that separate how fast fast AI arrives from how far it goes, with their colours. -/
def speedAndExtent : Array (String × String) :=
  #[("fast-speed", "--cat-4"), ("fast-extent", "--cat-5")]

def unemploymentScenarios : Calc Figure := do
  let fig ← across "Unemployment by scenario" "% of the labour force" technology
    (·.unemploymentRate * 100)
  let extra ← speedAndExtent.mapM fun (id, color) => do
    let (v, r) ← runVariant id
    return path id v.name r (·.unemploymentRate * 100) (some color) .trend
  return { fig with lines := fig.lines ++ extra }

/-- The variants of fast AI with other values of displacement and retraining. -/
def labourMarketVariants : Array String := #["fast-displacement-low", "fast-displacement-high",
  "fast-retraining-slow", "fast-retraining-fast"]

/-- The unemployment peak of fast AI for other values of the parameters no data fix. -/
def fastPeakSensitivity : Calc Figure := do
  let (sc, f) ← run "fast-ai"
  let vs ← labourMarketVariants.mapM fun id => do
    let (v, r) ← runVariant id
    return (v.name, v.params, r)
  Calc.step "Took the highest unemployment rate of each run, and the labour share of 2075."
  let rows := #[(sc.name, sc.params, f)] ++ vs
  let cell (v : Float) (d : Nat) (unit := "") : Cell :=
    { text := formatNumber v d ++ unit, value := some v }
  let cells ← rows.mapM fun (name, p, r) => do
    let pk := r.peak (·.unemploymentRate)
    return #[{ text := name }, cell p.labourMarket.displacementIntensity 2,
      cell p.labourMarket.retrainingRate 2,
      { text := s!"{formatNumber (pk.unemploymentRate * 100) 1}% ({yearText pk})",
        value := some (pk.unemploymentRate * 100) },
      cell ((← r.at 2075).laborShare * 100) 0 "%"]
  return { title := "Fast AI: the unemployment peak for other values of displacement and \
             retraining", kind := .table,
           columns := #["Run", "Displacement χ", "Retraining ρ_M (a year)", "Peak unemployment",
             "Labour share 2075"],
           cells }

def automationScenarios : Calc Figure :=
  across "Automated share of the tasks of workers without a degree" "% of their tasks" technology
    (·.automation[0]! * 100) 0

def labourShareScenarios : Calc Figure :=
  across "The labour share by scenario" "% of output" technology (·.laborShare * 100)

def gdpScenarios : Calc Figure := do
  let fig ← across "Output per adult" "output per adult of 2025"
    (technology.filter (·.1 != "fast-ai")) (·.gdpPerAdult) 2
  let cf ← runWithoutNewAi
  return { fig with lines := fig.lines.push (path "without-ai" "Without new AI" cf (·.gdpPerAdult)
    (some "--marker")) }

def consumptionScenarios : Calc Figure :=
  across "Consumption per adult" "output per adult of 2025"
    (technology.filter (·.1 != "fast-ai")) (·.consumptionPerAdult) 2

/-- The main results of every scenario, side by side. -/
def scenarioTable : Calc Figure := do
  let rows ← scenarios.mapM fun sc => do
    let (_, r) ← run sc.id
    let f := r.first
    let l ← r.at 2075
    let ls2050 := (← r.at 2050).laborShare
    let r75 : Run := { r with records := r.records.filter (·.year.toUInt64.toNat ≤ 2075) }
    let pk := r75.peak (·.unemploymentRate)
    let ir := r75.peak (·.interestRate)
    let cell (v : Float) (d : Nat) (unit := "") : Cell :=
      { text := formatNumber v d ++ unit, value := some v }
    return #[{ text := sc.name }, cell (ls2050 * 100) 0 "%", cell (l.laborShare * 100) 0 "%",
      { text := s!"{formatNumber (pk.unemploymentRate * 100) 1}% ({yearText pk})",
        value := some (pk.unemploymentRate * 100) },
      cell (growth f l (·.gdpPerAdult)) 1 "%", cell (wageRoutine l / wageRoutine f) 1,
      cell (premium l) 2, cell (l.gini) 2, cell (ir.interestRate * 100) 0 "%"]
  Calc.step "Took for each scenario the labour share in 2050 and 2075, the highest unemployment, \
    the growth of output per adult over 2025–2075, the wage without a degree in 2075 against \
    2025, the college premium and the Gini coefficient in 2075, and the highest net return on \
    capital, both over 2025–2075." (some "growth = (y(2075) ÷ y(2025))^(1/50) − 1")
  Calc.note "The full-automation run lasts 75 years; its figures here, the peaks included, are \
    those of the years up to 2075 too."
  return { title := "The scenarios side by side", kind := .table,
           columns := #["Scenario", "Labour share 2050", "2075", "Peak unemployment",
             "Growth a year", "Wage without degree, ×", "Premium 2075", "Gini 2075",
             "Peak return"],
           cells := rows }

/-! ## Policy -/

def policyUnemployment : Calc Figure :=
  across "Unemployment with fast AI, by policy" "% of the labour force" policies
    (·.unemploymentRate * 100)

def policyGini : Calc Figure :=
  across "Inequality of disposable income with fast AI, by policy" "Gini coefficient" policies
    (·.gini) 3

def fullAutomationFigure : Calc Figure := do
  let (_, r) ← run "full-automation"
  Calc.step "Drew the labour share, a share of output, and the unemployment rate, a share of the \
    labour force."
  return { title := "The limiting case: full automation", kind := .line, decimals := 1,
           yUnit := "% of output (labour share), % of the labour force (unemployment)",
           lines := #[path "labour-share" "Labour share (% of output)" r (·.laborShare * 100)
               (some "--series"),
             path "unemployment" "Unemployment (% of the labour force)" r
               (·.unemploymentRate * 100) (some "--cat-1")],
           stats := #[
             { label := "Labour share, 2050", value := (← r.at 2050).laborShare * 100,
               unit := "%" },
             { label := s!"Unemployment, {yearText r.last}",
               value := r.last.unemploymentRate * 100, unit := "%" }] }

/-! ## The back-test -/

/-- The back-test runs, with and without the trend of college productivity. -/
def backtest (skillBias : Bool := false) : Calc Run := do
  if skillBias then
    Calc.uses Models.aiLabourCalibration "Ran the back-test with a productivity trend of its own \
      for workers with a degree, estimated to match the college premium of 2015."
  else
    Calc.uses Models.aiLabourCalibration "Ran the back-test: the model from 1980, with ICT capital \
      as the AI capital, calibrated to the economy of 1980, the path of ICT capital, the growth \
      of output per worker and the share of graduates in 2015."
  Calc.cite backtestReport
  return simulate (if skillBias then computerisationSkillBias else computerisation)

def backtestPremium : Calc Figure := do
  let s ← Calc.series us "college-premium"
  let r ← backtest
  let r' ← backtest true
  return { title := "Back-test: the college premium", kind := .line, decimals := 2,
           yUnit := "ratio of mean earnings",
           lines := #[Line.ofSeries s "Data" (since := 1980) (color := some "--series"),
             path "model" "Model" r premium (some "--cat-1") .trend,
             path "model-trend" "Model with a college trend" r' premium (some "--cat-2") .trend] }

def backtestLabourShare : Calc Figure := do
  let s ← Calc.series us "labour-share"
  let r ← backtest
  return { title := "Back-test: the labour share", kind := .line, decimals := 1,
           yUnit := "% of GDP",
           lines := #[Line.ofSeries s "Data (Penn World Table)" (since := 1980)
               (color := some "--series"),
             path "model" "Model" r (·.laborShare * 100) (some "--cat-1") .trend] }

/-- A series and a model path as indexes, 1980 = 100. -/
def indexLine (l : Line) : Line :=
  match l.points.find? (·.period == "1980") with
  | some b => { l with points := l.points.map fun p => { p with v := p.v / b.v * 100 } }
  | none => l

def backtestWages : Calc Figure := do
  let no ← Calc.series us "earnings-no-degree"
  let deg ← Calc.series us "earnings-degree"
  let r ← backtest
  Calc.step "Rebased the real earnings of the data and the wages of the model to 1980 = 100."
    (some "index(t) = value(t) ÷ value(1980) × 100")
  Calc.note "The model's wages are in units of output, the data's are deflated by consumer \
    prices, which rose about 0.15 log points more than the GDP deflator over 1980–2015, as the \
    study's back-test gives it."
  Calc.cite backtestSummary
  return { title := "Back-test: real wages", kind := .line, decimals := 0,
           yUnit := "index, 1980 = 100",
           lines := #[indexLine (Line.ofSeries no "Data, without a degree" (since := 1980)
               (color := some "--cat-1")),
             indexLine (Line.ofSeries deg "Data, with a degree" (since := 1980)
               (color := some "--cat-2")),
             indexLine (path "model-no" "Model, without a degree" r wageRoutine (some "--cat-1")
               .trend),
             indexLine (path "model-deg" "Model, with a degree" r wageNonroutine (some "--cat-2")
               .trend)] }

def backtestUnemployment : Calc Figure := do
  let s ← Calc.series us "unemployment-rate-cps"
  let r ← backtest
  return { title := "Back-test: unemployment", kind := .line, decimals := 1,
           yUnit := "% of the labour force",
           lines := #[Line.ofSeries s "Data" (since := 1980) (color := some "--series"),
             path "model" "Model" r (·.unemploymentRate * 100) (some "--cat-1") .trend] }

def backtestIct : Calc Figure := do
  let s ← Calc.series us "ict-capital"
  let r ← backtest
  return { title := "Back-test: ICT capital, a target", kind := .line, decimals := 1,
           yUnit := "% of GDP",
           lines := #[Line.ofSeries s "Data (BEA)" (since := 1980) (color := some "--series"),
             path "model" "Model" r (·.aiCapitalToOutput * 100) (some "--cat-1") .trend] }

/-- The mean unemployment rate of a run over 1990–2015, in percent. -/
def meanUnemployment1990 (r : Run) : Float :=
  let xs := r.records.filter fun x => x.year ≥ 1990 && x.year ≤ 2015
  xs.foldl (· + ·.unemploymentRate) 0 / xs.size.toFloat * 100

/-- The back-test, 1980 to 2015, against the data. -/
def backtestTable : Calc Figure := do
  let r ← backtest
  let r' ← backtest true
  let ls ← Calc.series us "labour-share"
  let prem ← Calc.series us "college-premium"
  let no ← Calc.series us "earnings-no-degree"
  let deg ← Calc.series us "earnings-degree"
  let u ← Calc.series us "unemployment-rate-cps"
  let v (s : Series) (y : Nat) := Calc.need s!"{s.indicator} in {y}" (s.yearValue? y)
  let m0 ← r.at 1980
  let m1 ← r.at 2015
  let n0 ← r'.at 1980
  let n1 ← r'.at 2015
  Calc.step "Compared the change from 1980 to 2015 in the data and in the two runs; wages as log \
    changes." (some "log change = ln(value(2015) ÷ value(1980))")
  let rows : Array (String × Float × Float × Float × Nat) := #[
    ("Labour share, change in points", (← v ls 2015) - (← v ls 1980),
      (m1.laborShare - m0.laborShare) * 100, (n1.laborShare - n0.laborShare) * 100, 1),
    (s!"College premium in 2015 (1980: {formatNumber (← v prem 1980) 2})", ← v prem 2015,
      premium m1, premium n1, 2),
    ("Real wage without a degree, log change", Float.log ((← v no 2015) / (← v no 1980)),
      Float.log (wageRoutine m1 / wageRoutine m0), Float.log (wageRoutine n1 / wageRoutine n0), 2),
    ("Real wage with a degree, log change", Float.log ((← v deg 2015) / (← v deg 1980)),
      Float.log (wageNonroutine m1 / wageNonroutine m0),
      Float.log (wageNonroutine n1 / wageNonroutine n0), 2),
    ("Unemployment, mean 1990–2015 (%)", ← meanOver u (range 1990 2015), meanUnemployment1990 r,
      meanUnemployment1990 r', 1)]
  return { title := "The back-test against the data, 1980 to 2015", kind := .table,
           columns := #["", "Data", "Model", "Model with a college trend"],
           cells := rows.map fun (n, d, m, m', dec) =>
             #[{ text := n }, { text := formatNumber d dec, value := some d },
               { text := formatNumber m dec, value := some m },
               { text := formatNumber m' dec, value := some m' }] }

/-! ## The value chain -/

def vcRun (id : String) : Calc (ValueChain.Scenario × ValueChain.Run) := do
  let vs ← Calc.need s!"value-chain scenario {id}" (ValueChain.scenario? id)
  let sc ← Calc.need s!"scenario {vs.economy}" (scenario? vs.economy)
  Calc.uses Models.aiLabourMarket s!"Ran the economy “{sc.name}” and the same economy without AI \
    progress: nothing beyond today's automation becomes possible, and AI makes no one more \
    productive."
  Calc.uses Models.aiValueChain s!"Priced AI services through the chain of the value-chain \
    scenario “{vs.name}” and split the gain."
    (some "S = ΔY* − DWL − F = workers + compute + providers + intermediaries + owners + consumers")
  Calc.cite valueChainScenarios
  return (vs, ValueChain.simulate sc.params vs.params)

def parts : Array (String × String × (ValueChain.Summary → Float)) := #[
  ("Workers", "--cat-1", (·.workersShare)), ("Compute and energy", "--cat-4", (·.computeShare)),
  ("Model providers", "--cat-5", (·.providersShare)),
  ("Intermediaries", "--cat-6", (·.intermediariesShare)),
  ("Owners of the firms using AI", "--cat-3", (·.ownersShare)),
  ("Consumers", "--cat-2", (·.consumersShare))]

def vcShown : Array String := #["central", "central-baseline", "concentrated-providers",
  "commoditised-models", "compute-bottleneck", "platform-intermediaries", "strong-pass-through",
  "weak-pass-through", "automation-central", "automation-monopoly-provider",
  "automation-concentrated-chain", "central-linear-demand", "concentrated-providers-linear-demand",
  "automation-monopoly-provider-linear-demand"]

/-- Who gets the present value of the gain from AI, by value-chain scenario. -/
def valueChainShares : Calc Figure := do
  let rows ← vcShown.mapM fun id => do
    let (vs, r) ← vcRun id
    return (vs, r.summary)
  Calc.step s!"Took the present value of each part over the horizon, discounted at \
    {formatNumber (ValueChain.central.discountRate * 100) 0}% a year, as a share of the present \
    value of the whole surplus." (some "share = PV(part) ÷ PV(S)")
  if rows.any fun (_, s) => parts.any fun (_, _, f) => f s < 0 then
    Calc.note "A negative share, where providers' margins do not cover their fixed costs, is \
      drawn as zero; the table of the figure gives it."
  return { title := "Who gets the gain from AI", kind := .bars, decimals := 0, max := some 100,
           xUnit := "% of the present value of the gain",
           segments := parts.map fun (n, c, _) => { name := n, color := c },
           rows := rows.map fun (vs, s) =>
             { id := vs.id, label := vs.name,
               values := parts.map fun (_, _, f) => max 0 (f s * 100),
               note := some s!"workers {formatNumber (s.workersShare * 100) 0}%, chain \
                 {formatNumber ((s.computeShare + s.providersShare + s.intermediariesShare) * 100) 0}%",
               emphasis := vs.id == "central" } }

/-- What the three layers of the chain get in a year. -/
def chainPart (x : ValueChain.YearRecord) : Float := x.compute + x.providers + x.intermediaries

/-- The years of the central value chain with a positive surplus, as the figure draws them. -/
def centralYears : Calc (Array ValueChain.YearRecord) := do
  let (_, r) ← vcRun "central"
  return (r.years.filter fun y => y.record.surplus > 0).map (·.record)

/-- The central value chain over time: each part as a share of the year's surplus. -/
def valueChainOverTime : Calc Figure := do
  let (_, r) ← vcRun "central"
  Calc.step "Divided each part of a year by the surplus of that year."
    (some "share(t) = part(t) ÷ S(t)")
  let years := r.years.filter fun y => y.record.surplus > 0
  if years.any fun y => chainPart y.record < 0 then
    Calc.note "In the first years the chain's share is negative: the providers' margins do not \
      yet cover their fixed costs, so the chain makes a loss and the other parts get more than \
      the whole gain."
  let line (id name color : String) (f : ValueChain.YearRecord → Float) : Line :=
    { id, name, color := some color,
      points := years.map fun y =>
        { t := y.record.year + 0.5, v := f y.record / y.record.surplus * 100,
          period := toString y.record.year.toUInt64.toNat } }
  return { title := "The central value chain on fast AI, year by year", kind := .line,
           decimals := 0, yUnit := "% of the year's gain",
           lines := #[line "workers" "Workers" "--cat-1" (·.workers),
             line "chain" "Compute, providers and intermediaries" "--cat-4" chainPart,
             line "owners" "Owners of the firms using AI" "--cat-3" (·.owners),
             line "consumers" "Consumers" "--cat-2" (·.consumers)] }

/-! ## Numbers in the text -/

def pct (v : Float) (decimals : Nat := 1) : Quantity := { value := v * 100, decimals, unit := "%" }

def baselineLabourShare2025 : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct r.first.laborShare 0

def baselineLabourShareTrough : Calc Quantity := do
  let (_, r) ← run "baseline"
  Calc.step "Took the lowest labour share of the run."
  return pct (r.records.foldl (fun m x => min m x.laborShare) 1) 0

def baselineLabourShare2075 : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct (← r.at 2075).laborShare 0

def baselineAutomation2075 : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct (← r.at 2075).automation[0]! 0

def baselineAutomation2025 : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct r.first.automation[0]! 0

def unemploymentStart : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct r.first.unemploymentRate

def peakUnemployment (id : String) : Calc Quantity := do
  let (_, r) ← run id
  Calc.step "Took the highest unemployment rate of the run."
  return pct (r.peak (·.unemploymentRate)).unemploymentRate

def peakYear (id : String) : Calc Quantity := do
  let (_, r) ← run id
  let pk := r.peak (·.unemploymentRate)
  return { value := pk.year, text := yearText pk }

def structuralShareAtPeak (id : String) : Calc Quantity := do
  let (_, r) ← run id
  let pk := r.peak (·.unemploymentRate)
  Calc.step "Divided structural unemployment by all unemployment in the year of the peak."
  return pct (pk.structuralUnemploymentRate / pk.unemploymentRate) 0

def baselinePeak : Calc Quantity := peakUnemployment "baseline"
def baselinePeakYear : Calc Quantity := peakYear "baseline"
def baselineStructuralAtPeak : Calc Quantity := structuralShareAtPeak "baseline"
def fastPeak : Calc Quantity := peakUnemployment "fast-ai"
def fastPeakYear : Calc Quantity := peakYear "fast-ai"
def fastStructuralAtPeak : Calc Quantity := structuralShareAtPeak "fast-ai"
def slowPeak : Calc Quantity := peakUnemployment "slow-adoption"
def retrainingPeak : Calc Quantity := peakUnemployment "fast-ai-retraining"

def growthOf (id : String) : Calc Quantity := do
  let (_, r) ← run id
  Calc.step "Took the average growth of output per adult over 2025–2075."
    (some "(y(2075) ÷ y(2025))^(1/50) − 1")
  return { value := growth r.first (← r.at 2075) (·.gdpPerAdult), decimals := 1, unit := "%" }

def baselineGrowth : Calc Quantity := growthOf "baseline"
def fastGrowth : Calc Quantity := growthOf "fast-ai"

def growthWithoutAi : Calc Quantity := do
  let cf ← runWithoutNewAi
  return { value := growth cf.first (← cf.at 2075) (·.gdpPerAdult), decimals := 1, unit := "%" }

def multipleOf (id : String) : Calc Quantity := do
  let (_, r) ← run id
  return { value := (← r.at 2075).gdpPerAdult / r.first.gdpPerAdult, decimals := 0 }

def baselineMultiple : Calc Quantity := do
  let (_, r) ← run "baseline"
  return { value := (← r.at 2075).gdpPerAdult / r.first.gdpPerAdult, decimals := 1 }

def fastMultiple : Calc Quantity := multipleOf "fast-ai"

def fastLabourShareTrough : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  Calc.step "Took the lowest labour share of the run."
  return pct (r.records.foldl (fun m x => min m x.laborShare) 1) 0

def fastLabourShareTroughYear : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  let t := r.records.foldl (fun b x => if x.laborShare < b.laborShare then x else b) r.first
  return { value := t.year, text := yearText t }

def fastLabourShare2075 : Calc Quantity := do
  let (_, r) ← run "fast-ai"; return pct (← r.at 2075).laborShare 0

def newTasksLabourShare2075 : Calc Quantity := do
  let (_, r) ← run "new-tasks"; return pct (← r.at 2075).laborShare 0

def newTasksOutputLoss : Calc Quantity := do
  let (_, b) ← run "baseline"
  let (_, n) ← run "new-tasks"
  Calc.step "Compared output per adult in 2075 with the baseline's."
    (some "(1 − y_new tasks ÷ y_baseline) × 100")
  return pct (1 - (← n.at 2075).gdpPerAdult / (← b.at 2075).gdpPerAdult) 0

def premiumIn (id : String) (year : Nat) : Calc Quantity := do
  let (_, r) ← run id
  return { value := premium (← r.at year), decimals := 2 }

def premium2025 : Calc Quantity := premiumIn "baseline" 2025
def fastPremium2075 : Calc Quantity := premiumIn "fast-ai" 2075
def retrainingPremium2075 : Calc Quantity := premiumIn "fast-ai-retraining" 2075

def peakReturn (id : String) : Calc Quantity := do
  let (_, r) ← run id
  Calc.step "Took the highest net return on capital of the run." (some "r = MPK − δ_K")
  return pct (r.peak (·.interestRate)).interestRate 0

def fastPeakReturn : Calc Quantity := peakReturn "fast-ai"
def baselinePeakReturn : Calc Quantity := peakReturn "baseline"
def startReturn : Calc Quantity := do
  let (_, r) ← run "baseline"; return pct r.first.interestRate 1

def fastRoutineWageMultiple : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  Calc.step "Divided the wage without a degree in 2075 by that of 2025."
  return { value := wageRoutine (← r.at 2075) / wageRoutine r.first, decimals := 0 }

def baselineRoutineWageMultiple : Calc Quantity := do
  let (_, r) ← run "baseline"
  Calc.step "Divided the wage without a degree in 2075 by that of 2025."
  return { value := wageRoutine (← r.at 2075) / wageRoutine r.first, decimals := 1 }

/-- The lowest ratio, over the years of fast AI after 2025, of the wage without a degree to its
2025 value: above one means it never fell below it. -/
def fastRoutineWageLow : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  Calc.step "Took the lowest wage without a degree over the years after 2025, against its value \
    in 2025." (some "min_{t > 2025} w_r(t) ÷ w_r(2025)")
  let w0 := wageRoutine r.first
  let later := r.records.extract 1 r.records.size
  return { value := later.foldl (fun m x => min m (wageRoutine x / w0)) 10, decimals := 2 }

def giniPeak (id : String) : Calc Quantity := do
  let (_, r) ← run id
  return { value := (r.peak (·.gini)).gini, decimals := 2 }

def fastGiniPeak : Calc Quantity := giniPeak "fast-ai"
def taxUbiGiniPeak : Calc Quantity := giniPeak "fast-ai-ai-tax-ubi"

def taxUbiOutputCost : Calc Quantity := do
  let (_, f) ← run "fast-ai"
  let (_, t) ← run "fast-ai-ai-tax-ubi"
  Calc.step "Took the largest shortfall of output per adult against fast AI without the policy."
    (some "max_t (1 − y_policy(t) ÷ y_fast AI(t))")
  let gaps := (f.records.zip t.records).map fun (a, b) => 1 - b.gdpPerAdult / a.gdpPerAdult
  return pct (gaps.foldl max 0) 1

def workingTimeOutput : Calc Quantity := do
  let (_, f) ← run "fast-ai"
  let (_, w) ← run "fast-ai-working-time"
  Calc.step "Compared output per adult in 2075 with fast AI without the policy."
  return pct (1 - (← w.at 2075).gdpPerAdult / (← f.at 2075).gdpPerAdult) 0

def workingTimePeak : Calc Quantity := do
  Calc.cite creponKramarz
  Calc.cite hunt
  peakUnemployment "fast-ai-working-time"

def fullAutomationLabourShare2050 : Calc Quantity := do
  let (_, r) ← run "full-automation"; return pct (← r.at 2050).laborShare 0

/-- A share of the present value of the gain in a value-chain scenario. -/
def vcShare (id : String) (f : ValueChain.Summary → Float) : Calc Quantity := do
  let (_, r) ← vcRun id
  return pct (f r.summary) 0

def chainShare (s : ValueChain.Summary) : Float :=
  s.computeShare + s.providersShare + s.intermediariesShare

def centralWorkers : Calc Quantity := vcShare "central" (·.workersShare)
def centralChain : Calc Quantity := vcShare "central" chainShare
def automationChain : Calc Quantity := vcShare "automation-central" chainShare
def automationConsumers : Calc Quantity := vcShare "automation-central" (·.consumersShare)
def concentratedProviders : Calc Quantity := vcShare "concentrated-providers" (·.providersShare)
def centralProviders : Calc Quantity := vcShare "central" (·.providersShare)
def monopolyProvider : Calc Quantity := vcShare "automation-monopoly-provider" (·.providersShare)
def monopolyProviderLinear : Calc Quantity :=
  vcShare "automation-monopoly-provider-linear-demand" (·.providersShare)
def concentratedChainShare : Calc Quantity := vcShare "automation-concentrated-chain" chainShare
def strongConsumers : Calc Quantity := vcShare "strong-pass-through" (·.consumersShare)
def weakOwners : Calc Quantity := vcShare "weak-pass-through" (·.ownersShare)

/-! ### Separating how fast AI arrives from how far it goes, and the parameters no data fix -/

def variantPeak (id : String) : Calc Quantity := do
  let (_, r) ← runVariant id
  Calc.step "Took the highest unemployment rate of the run."
  return pct (r.peak (·.unemploymentRate)).unemploymentRate

def variantPeakYear (id : String) : Calc Quantity := do
  let (_, r) ← runVariant id
  let pk := r.peak (·.unemploymentRate)
  return { value := pk.year, text := yearText pk }

def speedOnlyPeak : Calc Quantity := variantPeak "fast-speed"
def speedOnlyPeakYear : Calc Quantity := variantPeakYear "fast-speed"
def extentOnlyPeak : Calc Quantity := variantPeak "fast-extent"
def extentOnlyPeakYear : Calc Quantity := variantPeakYear "fast-extent"

/-- How much a variant or a scenario raises the unemployment peak above the baseline's. -/
def peakRise (r : Run) : Calc Quantity := do
  let (_, b) ← run "baseline"
  Calc.step "Took the highest unemployment rate of the run, less that of the baseline."
    (some "max_t u(t) − max_t u_baseline(t)")
  return { value := ((r.peak (·.unemploymentRate)).unemploymentRate -
    (b.peak (·.unemploymentRate)).unemploymentRate) * 100, decimals := 1, unit := " points" }

def speedOnlyRise : Calc Quantity := do peakRise (← runVariant "fast-speed").2
def extentOnlyRise : Calc Quantity := do peakRise (← runVariant "fast-extent").2
def fastRise : Calc Quantity := do peakRise (← run "fast-ai").2

/-- How much more fast AI raises the peak than its fast arrival and its wide reach do apart. -/
def compoundingExcess : Calc Quantity := do
  let f ← fastRise
  let a ← speedOnlyRise
  let b ← extentOnlyRise
  Calc.step "Took the rise of the peak with fast AI less the rises of the two variants."
    (some "rise_fast AI − rise_fast arrival − rise_wide reach")
  return { f with value := f.value - a.value - b.value }

/-- The peaks of fast AI across the values of displacement and retraining tried. -/
def fastPeaks : Calc (Array Float) := labourMarketVariants.mapM fun id => do
  let (_, r) ← runVariant id
  return (r.peak (·.unemploymentRate)).unemploymentRate

def fastPeakLow : Calc Quantity := do
  let ps ← fastPeaks
  Calc.step "Took the lowest of the unemployment peaks of the four variants."
  return pct (ps.foldl min 1)

def fastPeakHigh : Calc Quantity := do
  let ps ← fastPeaks
  Calc.step "Took the highest of the unemployment peaks of the four variants."
  return pct (ps.foldl max 0)

/-- The college premium of 2075 with fast AI when the ceilings of the two groups are swapped. -/
def swappedPremium2075 : Calc Quantity := do
  let (_, r) ← runVariant "fast-ceilings-swapped"
  return { value := premium (← r.at 2075), decimals := 2 }

/-! ### Claims about the paths -/

/-- The highest public spending on retraining, as a share of output, with fast AI and retraining. -/
def retrainingSpendingPeak : Calc Quantity := do
  let (_, r) ← run "fast-ai-retraining"
  Calc.step "Took the highest public spending on retraining over the run, against output."
    (some "max_t (retraining(t) ÷ Y(t))")
  return pct (r.periods.foldl (fun m x => max m (x.accounts.retraining / x.accounts.output)) 0)

/-- The wage without a degree against output per adult, both relative to 2025. -/
def wageToOutput (r : Run) (x : YearRecord) : Float :=
  (wageRoutine x / wageRoutine r.first) / (x.gdpPerAdult / r.first.gdpPerAdult)

def fastWageToOutputLowRecord : Calc YearRecord := do
  let (_, r) ← run "fast-ai"
  Calc.step "Took the year in which the wage without a degree is lowest against output per adult, \
    both relative to 2025." (some "min_t (w_r(t) ÷ w_r(2025)) ÷ (y(t) ÷ y(2025))")
  return r.records.foldl (fun b x => if wageToOutput r x < wageToOutput r b then x else b) r.first

def fastWageToOutputLow : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  return { value := wageToOutput r (← fastWageToOutputLowRecord), decimals := 2 }

def fastWageToOutputLowYear : Calc Quantity := do
  let x ← fastWageToOutputLowRecord
  return { value := x.year, text := yearText x }

def fastWageToOutput2075 : Calc Quantity := do
  let (_, r) ← run "fast-ai"
  Calc.step "Divided the wage without a degree by output per adult in 2075, both relative to 2025."
    (some "(w_r(2075) ÷ w_r(2025)) ÷ (y(2075) ÷ y(2025))")
  return { value := wageToOutput r (← r.at 2075), decimals := 2 }

/-- The largest gap in the automated share of the tasks without a degree between fast AI with
the AI tax and basic income and fast AI without it. -/
def taxUbiAutomationGap : Calc Quantity := do
  let (_, f) ← run "fast-ai"
  let (_, t) ← run "fast-ai-ai-tax-ubi"
  Calc.step "Took the largest difference in the automated share of the tasks without a degree \
    between the two runs, in any year." (some "max_t |a_policy(t) − a_fast AI(t)|")
  let gaps := (f.records.zip t.records).map fun (a, b) => (b.automation[0]! - a.automation[0]!).abs
  return { value := gaps.foldl max 0.0 * 100, decimals := 2, unit := " points" }

/-- The chain's share of the gain of each year in the central value chain. -/
def chainYearShare (x : ValueChain.YearRecord) : Float := chainPart x / x.surplus

def chainYearExtreme (lowest : Bool) : Calc ValueChain.YearRecord := do
  let ys ← centralYears
  Calc.step s!"Took the year in which the chain's share of the year's gain is \
    {if lowest then "lowest" else "highest"}." (some "share(t) = chain(t) ÷ S(t)")
  let better (a b : ValueChain.YearRecord) :=
    if lowest then chainYearShare a < chainYearShare b else chainYearShare a > chainYearShare b
  Calc.need "a year with a gain" (ys.foldl (fun b x => match b with
    | none => some x
    | some y => some (if better x y then x else y)) none)

def chainYearLow : Calc Quantity := do pure (pct (chainYearShare (← chainYearExtreme true)) 0)
def chainYearLowYear : Calc Quantity := do
  let x ← chainYearExtreme true
  return { value := x.year, text := toString x.year.toUInt64.toNat }
def chainYearPeak : Calc Quantity := do pure (pct (chainYearShare (← chainYearExtreme false)) 0)
def chainYearPeakYear : Calc Quantity := do
  let x ← chainYearExtreme false
  return { value := x.year, text := toString x.year.toUInt64.toNat }

def concentratedChain : Calc Quantity := vcShare "concentrated-providers" chainShare
def concentratedLinearChain : Calc Quantity :=
  vcShare "concentrated-providers-linear-demand" chainShare

/-! ### The data -/

/-- The economy whose labour share fell most since 1970, of those of the figure. -/
def largestFall : Calc (String × Float) := do
  let (cs, _, _) ← labourShareChanges
  Calc.step "Took the economy with the largest fall."
  let (_, name, d) ← Calc.need "a labour share" (cs.foldl (fun b x => match b with
    | none => some x
    | some y => some (if x.2.2 < y.2.2 then x else y)) none)
  return (name, d)

def largestFallCountry : Calc Quantity := do
  let (name, d) ← largestFall
  return { value := d, text := name }

def largestFallPoints : Calc Quantity := do
  let (_, d) ← largestFall
  return { value := -d, decimals := 1, unit := " points" }

/-- The fall of the second economy, to show the margin. -/
def secondFallPoints : Calc Quantity := do
  let (cs, _, _) ← labourShareChanges
  Calc.step "Took the second largest fall."
  let sorted := cs.qsort fun a b => a.2.2 < b.2.2
  let (_, _, d) ← Calc.need "a second economy" sorted[1]?
  return { value := -d, decimals := 1, unit := " points" }

def secondFallCountry : Calc Quantity := do
  let (cs, _, _) ← labourShareChanges
  let sorted := cs.qsort fun a b => a.2.2 < b.2.2
  let (_, name, d) ← Calc.need "a second economy" sorted[1]?
  return { value := d, text := name }

def labourShareLastYear : Calc Quantity := do
  let (_, _, y) ← labourShareChanges
  return { value := y.toFloat, text := toString y }

def degreeShare (year : Nat) : Calc Quantity := do
  let d ← Calc.series us "degree-share-earners"
  return { value := ← Calc.need s!"the share with a degree in {year}" (d.yearValue? year),
           decimals := 0, unit := "%" }

def degreeShare1980 : Calc Quantity := degreeShare 1980
def degreeShare2015 : Calc Quantity := degreeShare 2015

def degreeShareMultiple : Calc Quantity := do
  let d ← Calc.series us "degree-share-earners"
  Calc.step "Divided the share of earners with a degree in 2015 by that of 1980."
  let a ← Calc.need "the share with a degree in 1980" (d.yearValue? 1980)
  let b ← Calc.need "the share with a degree in 2015" (d.yearValue? 2015)
  return { value := b / a, decimals := 1 }

/-- The back-test's change of the labour share over 1980–2015 against the data's. -/
def backtestLabourShareRatio : Calc Quantity := do
  let ls ← Calc.series us "labour-share"
  let r ← backtest
  let d0 ← Calc.need "the labour share of 1980" (ls.yearValue? 1980)
  let d1 ← Calc.need "the labour share of 2015" (ls.yearValue? 2015)
  let m0 ← r.at 1980
  let m1 ← r.at 2015
  Calc.step "Divided the change of the labour share over 1980–2015 in the back-test by that in \
    the data." (some "(Ω_model(2015) − Ω_model(1980)) ÷ (Ω_data(2015) − Ω_data(1980))")
  Calc.cite katzMurphy
  Calc.cite acemogluAutor
  return pct ((m1.laborShare - m0.laborShare) * 100 / (d1 - d0)) 0

/-! ### Numbers of the study's report -/

/-- A number the study reports, from runs not repeated here. -/
def studyNumber (what : String) (link : Link) (value : Float) (decimals : Nat := 0)
    (unit := "") : Calc Quantity := do
  Calc.step s!"Took {what} from the study's report."
  Calc.cite link
  return { value, decimals, unit }

def adoptionTechnologies : Calc Quantity :=
  studyNumber "the number of household technologies whose spread sets the adoption speed"
    calibrationSummary 31
def estimatedParameters : Calc Quantity :=
  studyNumber "the number of parameters the calibration estimates" calibrationSummary 7
def sigmaLow : Calc Quantity :=
  studyNumber "the lowest elasticity between AI and human work of the sensitivity runs"
    sensitivityReport 0.5 1
def sigmaHigh : Calc Quantity :=
  studyNumber "the highest elasticity between AI and human work of the sensitivity runs"
    sensitivityReport 0.9 1
def fastLabourShareSigmaLow : Calc Quantity :=
  studyNumber "the fast-AI labour share of 2075 at an elasticity of 0.5, re-calibrated"
    calibrationSummary 61 0 "%"
def fastLabourShareSigmaHigh : Calc Quantity :=
  studyNumber "the fast-AI labour share of 2075 at an elasticity of 0.9, re-calibrated"
    calibrationSummary 36 0 "%"
def backtestSkillElasticityHigh : Calc Quantity :=
  studyNumber "the elasticity between the groups at the upper end of the estimates" backtestSummary
    2.9 1
def backtestRelativeTrend : Calc Quantity :=
  studyNumber "the relative productivity trend that matches the premium at that elasticity"
    backtestSummary 1.6 1 "%"

/-- The most a monopolist facing constant-elasticity demand can keep of the potential gain. -/
def monopolyBound : Calc Quantity := do
  Calc.step "The share of the potential gain a single price can capture under constant-elasticity \
    demand is at most one over e." (some "1 ÷ e")
  return pct (1 / Float.exp 1) 0

/-! ## Parameters in the text -/

/-- A parameter of a scenario, as a number of the text. -/
def param (name : String) (p : Params) (what : String) (f : Params → Float) (decimals : Nat := 0)
    (unit := "") (scale := 1.0) : Calc Quantity := do
  Calc.step s!"Took {what} from the parameters of the scenario “{name}”."
  Calc.cite scenarioFiles
  return { value := f p * scale, decimals, unit }

def scenarioParam (id what : String) (f : Params → Float) (decimals : Nat := 0) (unit := "")
    (scale := 1.0) : Calc Quantity := do
  let sc ← Calc.need s!"scenario {id}" (scenario? id)
  param sc.name sc.params what f decimals unit scale

/-- A parameter that is a share or a rate, in percent. -/
def shareParam (id what : String) (f : Params → Float) (decimals : Nat := 0) : Calc Quantity :=
  scenarioParam id what f decimals "%" 100

/-- A parameter that is a year. -/
def yearParam (id what : String) (f : Params → Float) : Calc Quantity := do
  let q ← scenarioParam id what f
  return { q with text := toString q.value.round.toUInt64.toNat }

def routine (p : Params) : Group := p.groups[0]!
def nonroutine (p : Params) : Group := p.groups[1]!

def startYear : Calc Quantity :=
  yearParam "baseline" "the first year" (·.simulation.startYear.toFloat)
def horizon : Calc Quantity :=
  scenarioParam "baseline" "the number of years run" (·.simulation.years.toFloat)

def taskElasticity : Calc Quantity :=
  scenarioParam "baseline" "the elasticity of substitution between AI and human work, σ"
    (·.production.taskElasticity) 1
def skillElasticity : Calc Quantity := do
  Calc.cite katzMurphy
  scenarioParam "baseline" "the elasticity of substitution between the two groups, σ_L"
    (·.production.skillElasticity) 1

def baselineMidpoint : Calc Quantity :=
  yearParam "baseline" "the year capability is half way to its ceiling" (·.capability.midpointYear)
def baselineCeilingRoutine : Calc Quantity := do
  Calc.cite eloundou
  shareParam "baseline" "the share of the tasks without a degree AI can eventually do"
    (routine · |>.maxAutomation)
def baselineCeilingNonroutine : Calc Quantity :=
  shareParam "baseline" "the share of the tasks with a degree AI can eventually do"
    (nonroutine · |>.maxAutomation)

def fastMidpoint : Calc Quantity :=
  yearParam "fast-ai" "the year capability is half way to its ceiling" (·.capability.midpointYear)
def fastCeilingRoutine : Calc Quantity :=
  shareParam "fast-ai" "the share of the tasks without a degree AI can eventually do"
    (routine · |>.maxAutomation)
def fastCeilingNonroutine : Calc Quantity :=
  shareParam "fast-ai" "the share of the tasks with a degree AI can eventually do"
    (nonroutine · |>.maxAutomation)
def fastPriceDecline : Calc Quantity :=
  shareParam "fast-ai" "the yearly decline of the price of AI capital" (·.aiCapital.priceDecline)

def fastAdoptionMultiple : Calc Quantity := do
  Calc.step "Divided the adoption speed of fast AI by that of the baseline." (some "κ_fast ÷ κ")
  Calc.cite scenarioFiles
  return { value := fastAi.adoption.speed / baseline.adoption.speed, decimals := 1 }

def newTaskRateBoth : Calc Quantity :=
  shareParam "new-tasks" "the yearly rate of new tasks" (routine · |>.newTaskRate) 1
def baselineNewTaskRoutine : Calc Quantity :=
  shareParam "baseline" "the yearly rate of new tasks without a degree" (routine · |>.newTaskRate) 1
def baselineNewTaskNonroutine : Calc Quantity :=
  shareParam "baseline" "the yearly rate of new tasks with a degree"
    (nonroutine · |>.newTaskRate) 1

def maxSaving : Calc Quantity :=
  shareParam "baseline" "the highest saving rate" (·.savings.maxRate)

def policyStart : Calc Quantity :=
  yearParam "fast-ai-retraining" "the year the policies start" (·.policy.startYear)
def retrainingBoost : Calc Quantity :=
  scenarioParam "fast-ai-retraining" "how many times faster retraining is"
    (·.policy.retrainingBoost)
def aiTaxRate : Calc Quantity :=
  shareParam "fast-ai-ai-tax-ubi" "the tax on the net income of AI capital" (·.policy.aiTax)
def ubiShare : Calc Quantity :=
  shareParam "fast-ai-ai-tax-ubi" "the basic income as a share of output per adult"
    (·.policy.ubiShare)
def hoursReduction : Calc Quantity :=
  shareParam "fast-ai-working-time" "the cut in hours" (·.policy.hoursReduction)

def collegeTrend : Calc Quantity :=
  param "back-test with a college trend" computerisationSkillBias
    "the productivity growth of workers with a degree" (nonroutine · |>.productivityGrowth) 1 "%"
    100
def noCollegeTrend : Calc Quantity :=
  param "back-test with a college trend" computerisationSkillBias
    "the productivity growth of workers without a degree" (routine · |>.productivityGrowth) 1 "%"
    100

def discountRate : Calc Quantity := do
  Calc.step "Took the discount rate of the central value chain."
  Calc.cite valueChainScenarios
  return pct ValueChain.central.discountRate 0

/-- How far the back-test's unemployment is above the data, on average over 1990–2015. -/
def backtestUnemploymentGap : Calc Quantity := do
  let u ← Calc.series us "unemployment-rate-cps"
  let r ← backtest
  Calc.step "Took the mean unemployment rate over 1990–2015 in the back-test and in the data, \
    and their difference." (some "mean(u_model) − mean(u_data)")
  return { value := meanUnemployment1990 r - (← meanOver u (range 1990 2015)), decimals := 1 }

end Polity.Analyses.AiLabour

open Polity Polity.Doc Polity.Analyses.AiLabour

def Polity.Analyses.AiLabour.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "AI and the labour market" =>
%%%
slug := "ai-labour"
date := "2026-12-25"
summary := "What AI may do to jobs, wages and prosperity in a calibrated model of the United States: unemployment, wages by education, the labour share, output and inequality under scenarios of AI and of policy, a test on computerisation since 1980, and who captures the gain."
tags := #["work", "AI", "wages", "United States"]
%%%

What will AI do to work? This analysis presents a model that asks the question in numbers. AI takes over tasks from people; firms adopt it at the speed past technologies spread; workers who lose their tasks lose their jobs, retrain and look again; new tasks keep appearing; the gains are saved, taxed and spent. The model is calibrated to the United States in 2015–2024, the only economy with the flow data it needs, and runs {value horizon}[] years from {value startYear}[].

Its results are quantified mechanisms under stated assumptions, not forecasts. What AI will be able to do, and when, is not in any data: it is a choice of scenario. The data fix how the economy of today works, and the model then says what follows from each choice. A test of the model on the last great wave of automation, computers since 1980, shows where it can be trusted and where it cannot.

The model, its calibration and its scenarios come from the study [AI and society](https://github.com/chrisflav/ai-and-society), which also runs the model in the reader's browser: the [scenario explorer](https://chrisflav.github.io/ai-and-society/) lets anyone move the assumptions and see the results change. Here the same model runs in polity, and each figure's trace lists the scenario, the steps of the model and the data series it uses.

# The model

The economy makes one good from ordinary capital and a range of tasks. Each task is done either by people or, once automated, by AI capital: software, computing power, robots. People come in two groups: workers without a university degree, whose work is more routine, and workers with one. The {model "ai-labour-market"}[model] moves tasks with four forces:

- what AI can do grows along an S-shaped curve of capability, towards a ceiling: the share of each group's tasks AI could ever do;
- firms automate what AI can do at a finite speed, and only where it is cheaper than a worker;
- new tasks, in which people have the advantage, keep appearing and dilute the automated share;
- AI makes workers more productive in the tasks they keep.

Each group has its own labour market, in which firms post vacancies, wages are bargained and people lose and find jobs. A worker whose tasks are automated may lose the job and must then retrain before looking for another: the model calls the people still retraining structurally unemployed, and the rest frictionally. The unemployed drift towards the better-paid group. The state taxes labour, capital and, in some scenarios, AI, and pays benefits, retraining and a basic income.

Two numbers shape everything. Between AI and human work the elasticity of substitution is {value taskElasticity}[], below one: the less work only people can do, the more it is worth. Between the two groups of workers it is {value skillElasticity}[], above one, as estimates of the college wage premium have found since [Katz and Murphy (1992)](https://doi.org/10.2307/2118323).

# What is measured, and what is assumed

:::figure labourShareHistory
The share of GDP paid to labour in five economies, as the Penn World Table measures it. The model is calibrated to the United States. Of the five, the share has fallen most since 1970 in {value largestFallCountry}[], by {value largestFallPoints}[] to {value labourShareLastYear}[]; next comes {value secondFallCountry}[], by {value secondFallPoints}[].
:::

:::figure premiumHistory
What workers with a degree earn, on average, for each dollar of those without one. The share of earners with a degree rose from {value degreeShare1980}[] in 1980 to {value degreeShare2015}[] in 2015, {value degreeShareMultiple}[] times as high, and the premium still rose.
:::

The parameters that have a direct counterpart in the data are set from it: how fast ICT capital wears out and gets cheaper, from the BEA's fixed-asset accounts; how fast the unemployed find work, from the {series "US" "job-finding-rate"}[flows of the household survey]; how fast new technologies spread, from {value adoptionTechnologies}[] household technologies since 1900. The {value estimatedParameters}[] parameters without a counterpart are {model "ai-labour-calibration"}[estimated] so that the model's first years match the {value calibrationMoments}[] statistics of the data in the table.

:::figure calibrationTable
The statistics the baseline is calibrated to, computed here from the data, beside the same statistics of the model. Growth is matched in a run without new AI, since the years of the data had none.
:::

The model matches every statistic. That is what it was built to do, and it does not show that the model is right. Three kinds of assumption are not measured at all. What AI will be able to do and when is a scenario: in the baseline, capability is half way to its ceiling in {value baselineMidpoint}[], and AI can eventually do {value baselineCeilingRoutine}[] of the tasks of workers without a degree and {value baselineCeilingNonroutine}[] of those with one, levels of the order of those that studies of exposure to language models find ([Eloundou and others, 2024](https://doi.org/10.1126/science.adj0998)). The ordering, more for workers without a degree, is the study's choice, and the reverse of what those studies find: exposure to language models rises with wages and education. It matters for the college premium: with the ceilings of fast AI swapped between the groups, the premium of 2075 is {value swappedPremium2075}[] instead of {value fastPremium2075}[]. How many displaced workers lose their jobs, and how long retraining takes, have no counterpart in the data used: they set the height of the unemployment peak. And the elasticity between AI and human work, the number that matters most, fits today's data about equally well anywhere between {value sigmaLow}[] and {value sigmaHigh}[], in the study's [sensitivity runs](https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md#3-baseline-calibration-united-states-2025).

# The baseline

In the baseline, AI takes over tasks slowly. The automated share of the tasks of workers without a degree rises from {value baselineAutomation2025}[] to {value baselineAutomation2075}[] by 2075.

:::figure unemploymentBaseline
Unemployment, frictional and structural, in the baseline.
:::

Unemployment rises from {value unemploymentStart}[] to a peak of {value baselinePeak}[] in {value baselinePeakYear}[], {value baselineStructuralAtPeak}[] of it structural: displaced workers who have not yet retrained.

:::figure wagesBaseline
Wages per worker grow about as fast as output; the wage of workers without a degree grows faster than that of graduates, because the unemployed among them keep moving into the better-paid group.
:::

The labour share falls from {value baselineLabourShare2025}[] to a low of {value baselineLabourShareTrough}[] and ends at {value baselineLabourShare2075}[]. Output per adult grows {value baselineGrowth}[] a year and is {value baselineMultiple}[] times its level of 2025 in 2075. Without new AI, the same economy grows {value growthWithoutAi}[] a year, the trend the calibration matches: the assumption about AI adds the rest.

# Faster AI, slower adoption, more new tasks

The scenario of fast AI puts capability half way to its ceiling in {value fastMidpoint}[], lets AI do in the end {value fastCeilingRoutine}[] of the tasks of workers without a degree and {value fastCeilingNonroutine}[] of those with one, has firms adopt {value fastAdoptionMultiple}[] times as fast, and makes AI capital {value fastPriceDecline}[] cheaper each year. Slow adoption keeps the capability of the baseline but has firms adopt it over decades. The scenario of many new tasks creates them at {value newTaskRateBoth}[] of the tasks a year in both groups, against {value baselineNewTaskRoutine}[] and {value baselineNewTaskNonroutine}[] in the baseline.

:::figure automationScenarios
The automated share of the tasks of workers without a degree.
:::

:::figure unemploymentScenarios
Unemployment by scenario. The dashed lines take fast AI apart: "Fast arrival only" is the baseline with the capability path and adoption speed of fast AI, "Wide reach only" the baseline with its ceilings.
:::

Fast AI compresses the change into the 2030s. Unemployment peaks at {value fastPeak}[] in {value fastPeakYear}[], {value fastStructuralAtPeak}[] of it structural. Slow adoption spreads the same change over decades, and unemployment rises only a little, from {value unemploymentStart}[] to {value slowPeak}[].

Fast AI changes several things at once: how fast AI arrives (its capability path and how fast firms adopt it), how far it goes (the ceilings) and how fast AI capital gets cheaper. Taken apart on the baseline, a fast arrival alone raises the peak to {value speedOnlyPeak}[] in {value speedOnlyPeakYear}[], and a wide reach alone to {value extentOnlyPeak}[] in {value extentOnlyPeakYear}[]: {value speedOnlyRise}[] and {value extentOnlyRise}[] above the baseline's peak of {value baselinePeak}[]. Fast AI, with both and the cheaper AI capital, raises it by {value fastRise}[], {value compoundingExcess}[] more than the two rises together: they compound. How fast AI arrives mainly decides when the peak comes.

How high the peak is depends on two parameters no data used here measure: how many of the workers whose tasks are automated lose their jobs (the displacement intensity χ), and how fast they finish retraining (ρ_M). For half and one and a half times the central χ, and half and twice the central ρ_M, the peak of fast AI lies between {value fastPeakLow}[] and {value fastPeakHigh}[]; the labour share of 2075 hardly moves.

:::figure fastPeakSensitivity
The peak of fast AI and the labour share of 2075 for other values of displacement and retraining, one changed at a time; the first row is fast AI itself. The study reports the same runs in its sensitivity analysis.
:::

:::figure labourShareScenarios
The share of output paid as wages, by scenario.
:::

With fast AI the labour share falls to {value fastLabourShareTrough}[] in {value fastLabourShareTroughYear}[] and then recovers, to {value fastLabourShare2075}[] in 2075. Once AI capital is abundant, the tasks only people do become the scarce factor, and new tasks keep diluting the automated share. Real wages fall behind output during the change: the wage of workers without a degree, against output per adult and both relative to 2025, falls to {value fastWageToOutputLow}[] in {value fastWageToOutputLowYear}[] and is {value fastWageToOutput2075}[] in 2075. But the wage itself never falls below its level of 2025: its lowest after 2025 is {value fastRoutineWageLow}[] times that level. Many new tasks keep the labour share higher, at {value newTasksLabourShare2075}[] in 2075, but lower output by {value newTasksOutputLoss}[], because the model treats new tasks as needing labour, not as being more productive.

The college premium, {value premium2025}[] in 2025, narrows to {value fastPremium2075}[] with fast AI although the tasks of workers without a degree are automated faster: the unemployed keep moving to the better-paid group, and with an elasticity of {value skillElasticity}[] between the groups that shift in supply outweighs the shift in demand.

:::figure gdpScenarios
Output per adult, against a run without new AI. Fast AI is left out: it ends at {value fastMultiple}[] times the level of 2025.
:::

:::figure consumptionScenarios
Consumption per adult.
:::

:::figure fullAutomationFigure
The limiting case, not a forecast: AI can in the end do every task, and no new tasks appear. The two lines share a scale but not a unit: the labour share is in % of output, unemployment in % of the labour force. The labour share goes towards zero; by 2050 it is {value fullAutomationLabourShare2050}[].
:::

# Growth that should not be believed

The fast-AI numbers come with growth far outside anything in history: output per adult grows {value fastGrowth}[] a year and is {value fastMultiple}[] times its level of 2025 by 2075. The net return on capital, what a unit of capital earns in a year after paying for its wear, rises from {value startReturn}[] to {value fastPeakReturn}[] (baseline: {value baselinePeakReturn}[]). Both follow mechanically from the model: cheap AI capital makes the automated tasks nearly free, the remaining tasks and ordinary capital become scarce, and saving cannot rise above {value maxSaving}[] of income to compete the return away. A model with forward-looking saving, costs of adjustment, or a limited supply of energy, land or data would cap these paths. They show what the assumptions on AI prices and capability imply; the labour share and unemployment should be read with that in mind.

:::figure scenarioTable
The main results of each scenario. "Wage without degree, ×" is the wage of 2075 against that of 2025.
:::

# Policy

Three policies are run against fast AI from {value policyStart}[]: retraining that moves the displaced and the unemployed {value retrainingBoost}[] times as fast; a {value aiTaxRate}[] tax on the net income of AI capital that pays a basic income of {value ubiShare}[] of output per adult; and {value hoursReduction}[] shorter hours.

:::figure policyUnemployment
Unemployment with fast AI and each policy.
:::

Retraining cuts the unemployment peak from {value fastPeak}[] to {value retrainingPeak}[]; what the state spends on it is at most {value retrainingSpendingPeak}[] of output in any year. Because it also speeds up moves between the groups, more workers end up with a degree, and the college premium in 2075 falls to {value retrainingPremium2075}[]. Shorter hours lower output by {value workingTimeOutput}[] in 2075 and do not reduce unemployment, whose peak stays at {value workingTimePeak}[]. That follows from how the model makes jobs: in its labour market with search, firms create jobs for the surplus each job brings, not for the amount of work there is to share. Studies of the French and German cuts in hours found no gain in jobs either ([Crépon and Kramarz 2002](https://doi.org/10.1086/342807); [Hunt 1999](https://doi.org/10.1162/003355399555963)).

:::figure policyGini
The Gini coefficient of disposable income, a measure of inequality from 0 (every household has the same income) to 1 (one household has all of it). It is taken across the household types of the model, and is a lower bound of the true one: incomes within each type are equal.
:::

The AI tax with a basic income lowers the peak Gini from {value fastGiniPeak}[] to {value taxUbiGiniPeak}[]. It costs at most {value taxUbiOutputCost}[] of output in any year, in a model in which a basic income does not change how much people work: labour supply does not respond to wages or transfers, which leaves out the cost of a basic income most debated in the literature. The cost comes through less AI investment, not slower automation: the automated share of the tasks without a degree differs from that of fast AI by at most {value taxUbiAutomationGap}[] in any year, because in these scenarios automation is held back by what AI can do, not by what it costs.

# The test on computerisation

Would the model have predicted the last wave of automation? The back-test starts it in 1980, with ICT capital (computers, communication equipment, software) as the AI capital. It is calibrated to the economy of 1980, the path of ICT capital, the growth of output per worker and the share of college graduates in 2015, and nothing else. The labour share, wages by education and unemployment are left free, to be compared with what happened.

:::figure backtestIct
ICT capital relative to GDP, which the back-test is calibrated to follow.
:::

:::figure backtestPremium
The college premium, in the data and in the model. The second model run adds a productivity trend of its own for workers with a degree.
:::

:::figure backtestLabourShare
The labour share, in the data and in the model.
:::

:::figure backtestWages
Real wages by education, in the data and in the model.
:::

:::figure backtestUnemployment
Unemployment, in the data and in the model. The model has no business cycle.
:::

:::figure backtestTable
The changes from 1980 to 2015.
:::

The model gets the targeted paths right and the others wrong. The college premium falls where it rose: the share of earners with a degree rose from {value degreeShare1980}[] to {value degreeShare2015}[], and in the model this rise in supply dominates, because the measured stock of ICT capital allows only a little automation. It is the classic finding of [Katz and Murphy (1992)](https://doi.org/10.2307/2118323) and of [Acemoglu and Autor (2011)](https://doi.org/10.1016/S0169-7218%2811%2902410-5): the premium rose because demand for graduates grew faster than their supply, and here the automation tied to ICT capital explains little of that demand. Wages of workers without a degree then grow far too fast. The labour share falls by only {value backtestLabourShareRatio}[] of what it did: the parts of the decline that studies attribute to market power, housing or trade are not in the model. Unemployment is too high, by {value backtestUnemploymentGap}[] points on average over 1990–2015 and more in calm years: the model has no business cycle.

A productivity trend of its own for workers with a degree fixes the premium, but only with an implausible split: {value collegeTrend}[] a year for graduates and {value noCollegeTrend}[] for the rest, and wages of both groups that grow far faster than in the data. In the study's [sensitivity runs](https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md#5-back-test-computerisation-in-the-united-states-19802024), with an elasticity between the groups at the upper end of the estimates, {value backtestSkillElasticityHigh}[], a relative trend of {value backtestRelativeTrend}[] a year matches the premium without losing the fit, but the labour share still hardly moves.

The lessons for the scenarios are three. The automation channel, as calibrated from the value of ICT capital, is weak: the labour-market effects of the AI scenarios come from their assumption of a much larger frontier, not from anything the past has validated. The scenarios keep the education of new workers fixed, which removes the force that dominated 1980–2015. And the labour share in the model is the part of its movement that comes from automating tasks; other forces as large are not in it.

# Who captures the gain

AI reaches the firms that use it through a chain: compute and energy, the providers of models, and intermediaries that sell applications. Each can add a markup. The {model "ai-value-chain"}[value chain] runs an economy with and without AI progress, prices the difference through the chain, and splits the gain between workers, the three layers of the chain, the owners of the firms using AI, and their customers through lower prices. Its parameters are provisional: set from evidence on margins, prices and market shares, not calibrated.

:::figure valueChainShares
The shares of the present value of the gain from AI in each scenario of the value chain. The present value adds up the gains of all years, each discounted at {value discountRate}[] a year, so that a gain later counts for less than the same gain now. "Full automation" scenarios run on the limiting case, in which workers gain nothing.
:::

In the central case on the fast-AI economy, workers get {value centralWorkers}[] of the gain and the chain {value centralChain}[]; on the full-automation economy the chain gets {value automationChain}[] and consumers {value automationConsumers}[]. Concentration moves rents between the layers: concentrated providers without competition from open-weight models (models whose weights are published, so that anyone can run them) raise the providers' share from {value centralProviders}[] to {value concentratedProviders}[], and a monopoly provider under full automation reaches {value monopolyProvider}[]. Monopolies at every layer take {value concentratedChainShare}[] of a surplus they make much smaller. Between consumers and owners, pass-through decides, the share of a fall in costs that firms pass on in lower prices: with competitive adopters consumers get {value strongConsumers}[], with concentrated ones the owners keep {value weakOwners}[].

These results depend on the shape of demand for AI services, which no evidence fixes. With constant-elasticity demand most of the surplus comes from uses worth far more than their cost, and a monopolist cannot price them all: it can keep less than {value monopolyBound}[] (one over e) of the potential gain. With linear demand the same monopoly provider keeps {value monopolyProviderLinear}[]. The workers' share does not respond to the chain at all, by construction: their gain is taken from the economy without markups, and a model in which higher AI prices slow automation could move it either way.

:::figure valueChainOverTime
The central value chain on fast AI, year by year. In the first years the chain's share is negative, {value chainYearLow}[] in {value chainYearLowYear}[], while providers' margins do not yet cover their fixed costs; it peaks at {value chainYearPeak}[] in {value chainYearPeakYear}[] and then falls as capacity is built and open-weight models close the gap.
:::

# What this shows, and what it does not

Under its assumptions, the model says that both how fast AI arrives and how far it goes raise the unemployment peak, by similar amounts ({value speedOnlyRise}[] and {value extentOnlyRise}[] above the baseline's), and that together they compound; how fast mainly decides when the peak comes. A slow adoption of the baseline's capability raises unemployment little, from {value unemploymentStart}[] to a peak of {value slowPeak}[]. It says that the labour share falls while automation runs ahead and recovers once the work only people do becomes scarce, if AI and human work are poor substitutes. It says that retraining shortens the worst, at a cost to the state of at most {value retrainingSpendingPeak}[] of output a year; that a tax on AI paying a basic income narrows inequality at little cost in output, in a model in which a basic income does not change how much people work; and that shorter hours do not create jobs, which follows from a model that makes jobs depend on the surplus each brings, not on the hours there are to share. And it says that in the central case the companies supplying AI capture a small part of the gain ({value centralChain}[]); concentrated providers raise it to {value concentratedChain}[], and to {value concentratedLinearChain}[] if demand is linear, and monopolies at every layer to {value concentratedChainShare}[] on the full-automation economy: how concentrated the chain is, the shape of demand and the economy all matter.

It does not say what AI will be able to do. It has one good, two groups of workers, a closed economy and saving by rule. Its growth under fast AI is far beyond anything observed. Its central elasticity cannot be pinned down by the data: in the study's [sensitivity runs](https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md#3-baseline-calibration-united-states-2025), each re-calibrated to today's data, moving it from {value sigmaLow}[] to {value sigmaHigh}[] moves the fast-AI labour share in 2075 from {value fastLabourShareSigmaLow}[] to {value fastLabourShareSigmaHigh}[]. The height of the unemployment peak is set by how many displaced workers lose their jobs and how fast they retrain, which no data used here measure: across the values tried, the fast-AI peak lies between {value fastPeakLow}[] and {value fastPeakHigh}[]. And on the computerisation of 1980–2015 it got wages by education and the labour share wrong. The study's [calibration report](https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md) gives the uncertainty of every estimate and the sensitivity of every result.

The equations of the model's accounts are proved in the study, in Lean, for every ordered field: the income shares add up to one, the state's budget balances, consumption, investment and government spending exhaust output, and the automated share of tasks never leaves the range AI can do. A port of the same definitions, in floating point, runs here, and its tests check the identities numerically on every path. The [scenario explorer](https://chrisflav.github.io/ai-and-society/) runs them in the browser, for any assumptions a reader cares to try.
