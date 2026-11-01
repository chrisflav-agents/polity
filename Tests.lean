import Polity

/-!
# Tests

`lake test` runs these: the analyses on series with known answers, the provider parsers on
captured answers, the handlers on the committed store, and the generated TypeScript against the
file the frontend compiles with.
-/

open Lean Polity

structure Suite where
  passed : IO.Ref Nat
  failed : IO.Ref (Array String)

def Suite.check (s : Suite) (name : String) (ok : Bool) (detail : String := "") : IO Unit := do
  if ok then s.passed.modify (· + 1)
  else s.failed.modify (·.push (if detail.isEmpty then name else s!"{name}: {detail}"))

def approx (a b : Float) (eps : Float := 1e-6) : Bool := (a - b).abs ≤ eps

def obs (pts : List (Period × Float)) : Array Observation :=
  pts.toArray.map fun (period, value) => { period, value }

def annualSeries (indicator : String) (pts : List (Nat × Float)) : Series :=
  { country := "DE", indicator, frequency := .annual,
    provenance := { provider := "test", dataset := "test", label := "", url := "",
                    retrievedAt := "" },
    observations := obs (pts.map fun (y, v) => (.annual y, v)) }

def periods (s : Suite) : IO Unit := do
  let cases := [("2015", Period.annual 2015), ("2015-S2", .half 2015 2),
    ("2015-Q3", .quarter 2015 3), ("2015-07", .month 2015 7), ("2015Q3", .quarter 2015 3),
    ("2015M07", .month 2015 7)]
  for (text, p) in cases do
    s.check s!"parse {text}" (Period.parse? text == some p)
  for p in [Period.annual 2015, .half 2015 2, .quarter 2015 3, .month 2015 7] do
    s.check s!"round trip {p}" (Period.parse? p.toString == some p)
  s.check "reject 2015-Q5" (Period.parse? "2015-Q5").isNone
  s.check "reject 15" (Period.parse? "15").isNone
  s.check "midpoint year" (approx (Period.annual 2015).midpoint 2015.5)
  s.check "midpoint Q1" (approx (Period.quarter 2015 1).midpoint 2015.125)
  s.check "order" (Period.annual 2014 < .half 2015 1 && Period.half 2015 1 < .half 2015 2)
  s.check "year before half" (Period.annual 2015 < .half 2015 1)
  s.check "date" ((fractionalYearOfDate? "2015-07-01").map (approx · 2015.5) == some true)
  let sorted :=
    normaliseObservations (obs [(.annual 2016, 2), (.annual 2015, 1), (.annual 2016, 3)])
  s.check "normalise" (sorted.map (·.value) == #[1, 3])

def stats (s : Suite) : IO Unit := do
  let line := (List.range 6).toArray.map fun i => (i.toFloat, 3 + 2 * i.toFloat)
  match Stats.ols? line with
  | none => s.check "ols exact line" false "no fit"
  | some fit =>
    s.check "ols slope" (approx fit.slope 2)
    s.check "ols intercept" (approx fit.intercept 3)
    s.check "ols r2" (approx fit.r2 1)
    s.check "ols exact line has no band" (approx (fit.predictionHalfWidth 10) 0)
  let noisy := #[(0.0, 1.0), (1, 2.5), (2, 2.5), (3, 4.5), (4, 4.5)]
  match Stats.ols? noisy with
  | none => s.check "ols noisy" false "no fit"
  | some fit =>
    s.check "ols noisy slope" (approx fit.slope 0.9)
    s.check "band widens away from the data"
      (fit.predictionHalfWidth 8 > fit.predictionHalfWidth 2)
  s.check "ols needs three points" (Stats.ols? #[(0, 1), (1, 2)]).isNone
  s.check "ols needs distinct t" (Stats.ols? #[(1, 1), (1, 2), (1, 3)]).isNone
  match Stats.constant? #[(0, 1), (1, 3), (2, 2)] with
  | none => s.check "constant fit" false "no fit"
  | some fit =>
    s.check "constant fit is the mean" (approx (fit.predict 10) 2 && fit.slope == 0)
    -- t(2) = 4.303, sd = 1, sqrt(1 + 1/3): the same width at any distance.
    s.check "constant band" (approx (fit.predictionHalfWidth 50) (4.303 * Float.sqrt (4 / 3)))
      s!"{fit.predictionHalfWidth 50}"
  s.check "constant needs two points" (Stats.constant? #[(0, 1)]).isNone

def transforms (s : Suite) : IO Unit := do
  let wage := annualSeries "net-earnings" [(2010, 100), (2011, 110), (2012, 121)]
  let cpi := annualSeries "cpi" [(2010, 100), (2011, 110), (2012, 110)]
  let pop := annualSeries "population" [(2010, 10), (2011, 10), (2012, 11)]
  let env : Transform.Env := { deflator := some cpi, population := some pop }
  let ind : Indicator :=
    { id := "net-earnings", name := "", description := "", category := .income, unit := "EUR",
      nominal := true, sources := #[] }
  let run (chain : String) : Except String (Array Float) := do
    let ts ← Transform.parseChain? chain
    return (← applyTransforms env ind wage ts).observations.map (·.value)
  let expect (chain : String) (want : Array Float) : IO Unit :=
    match run chain with
    | .ok got =>
      s.check s!"transform {chain}" (got.size == want.size && (got.zip want).all fun (a, b) =>
        approx a b) s!"{got}"
    | .error e => s.check s!"transform {chain}" false e
  expect "" #[100, 110, 121]
  expect "pct" #[10, 10]
  expect "diff" #[10, 11]
  expect "index:2011" #[100 / 110 * 100, 100, 110]
  expect "real" #[110, 110, 121]
  expect "real:2010" #[100, 100, 110]
  expect "percapita" #[10, 11, 11]
  expect "real:2010,pct" #[0, 10]
  s.check "unknown transform" (run "log" matches .error _)
  s.check "missing base year" (run "index:1990" matches .error _)
  let realOnReal := applyTransforms env { ind with nominal := false } wage [.real none]
  s.check "real needs a nominal series" (realOnReal matches .error _)

/-- Values for 2010 to 2020, as a series of the kind `measure`. -/
def yearly (f : Nat → Float) (measure : Measure := .level) (bounded := false) : Transformed :=
  { unit := "u", nominal := false, measure, bounded,
    observations := obs ((List.range 11).map fun i => (Period.annual (2010 + i), f (2010 + i))) }

def evaluation (s : Suite) : IO Unit := do
  -- A line with slope 1 until 2014, then 5 above it from 2015.
  let line := yearly fun y => (y - 2000).toFloat + (if y ≥ 2015 then 5 else 0)
  let reform : Reform :=
    { id := "r", country := "DE", title := "", nativeTitle := "", date := "2015-01-01",
      kind := .law, category := .labour, summary := "", indicators := #["x"] }
  let eval (series : Transformed) (model : TrendModel) :=
    evaluate reform "x" "" 5 series .linear (some model) #[reform]
  match eval line .linear with
  | .error e => s.check "evaluate" false e
  | .ok e =>
    -- 2020 lies outside the window: its midpoint 2020.5 is more than five years after 2015.0.
    s.check "evaluate pre/post split" (e.pre.map (·.n) == some 5 && e.postCount == 5)
    s.check "evaluate mean gap" ((e.meanGap.map (approx · 5)) == some true) s!"{e.meanGap}"
    s.check "evaluate trend slope" ((e.preTrend.map (approx ·.fit.slope 1)) == some true)
    s.check "evaluate outside band" (e.outsideBand == 5)
  let other := { reform with id := "s", date := "2017-01-01" }
  let far := { reform with id := "t", date := "2030-01-01" }
  let flagged := { line with observations := line.observations.modify 7 fun o =>
    { o with flag := some "b" } }
  match eval flagged .linear with
  | .ok e => s.check "evaluate notes a break" (e.notes.any (·.startsWith "The provider marks"))
  | .error err => s.check "evaluate notes a break" false err
  s.check "overlapping reforms" (overlappingReforms reform "x" 5 #[reform, other, far] == #["s"])
  -- Steady growth of 5% a year: on track for constant growth, above a straight line.
  let growing := yearly fun y => 100 * Float.pow 1.05 (y - 2010).toFloat
  match eval growing .exponential, eval growing .linear with
  | .ok ex, .ok lin =>
    s.check "exponential fits steady growth"
      ((ex.meanGap.map (approx · 0 1e-6)) == some true && ex.outsideBand == 0) s!"{ex.meanGap}"
    s.check "exponential rate per year" ((ex.preTrend.map (approx ·.perYear 5 1e-6)) == some true)
    s.check "a line falls behind steady growth" (lin.meanGap.any (· > 1))
  | _, _ => s.check "evaluate growth" false
  -- A rate around 2 that moves to around 5.
  let rate := yearly (measure := .growth) fun y =>
    (if y ≥ 2015 then 5 else 2) + (if y % 2 == 0 then 0.5 else -0.5)
  match eval rate .level with
  | .ok e =>
    -- 2.5, 1.5, 2.5, 1.5, 2.5 before; 4.5, 5.5, 4.5, 5.5, 4.5 after.
    let onMean (p : EvalPoint) : Bool := !p.post || p.trend.any (approx · 2.1)
    s.check "level compares with the mean before" (e.points.all onMean)
      s!"{e.points.map (·.trend)}"
    s.check "level gap" ((e.meanGap.map (approx · 2.8 1e-9)) == some true) s!"{e.meanGap}"
    s.check "level notes no R²" (!e.notes.any (·.startsWith "The series did not follow"))
  | .error err => s.check "evaluate level" false err
  -- A share falling by 3 points a year would cross 0 by 2018.
  let share := yearly (measure := .share) (bounded := true) fun y =>
    max 1 (12 - 3 * (y - 2010).toFloat)
  let nonNegative (p : EvalPoint) : Bool := p.trend.all (· ≥ 0) && p.lower.all (· ≥ 0)
  match eval share .linear with
  | .ok e => s.check "bounded trend stops at 0" (e.points.all nonNegative)
  | .error err => s.check "evaluate bounded" false err
  let negative := yearly fun y => (y - 2012).toFloat
  match eval negative .exponential with
  | .ok e =>
    s.check "exponential falls back to a line on values ≤ 0"
      (e.model == .linear && !e.notes.isEmpty)
  | .error err => s.check "evaluate negative" false err
  let ind : Indicator := { id := "x", name := "", description := "", category := .economy,
                           unit := "u", sources := #[] }
  s.check "levels grow" (suggestedTrend ind (yearly Nat.toFloat) == .exponential)
  s.check "a change of a level is a rate"
    (suggestedTrend ind { yearly Nat.toFloat with measure := .growth } == .level)
  s.check "the indicator's choice wins"
    (suggestedTrend { ind with trend := some .linear } (yearly Nat.toFloat) == .linear)

def worldBankFixture : String :=
  "[{\"page\":1,\"pages\":1,\"per_page\":20000,\"total\":3,\"lastupdated\":\"2026-10-08\"},\
  [{\"indicator\":{\"id\":\"SP.DYN.LE00.IN\",\"value\":\"Life expectancy at birth\"},\
  \"date\":\"2024\",\"value\":null,\"obs_status\":\"\"},\
  {\"indicator\":{\"id\":\"SP.DYN.LE00.IN\",\"value\":\"Life expectancy at birth\"},\
  \"date\":\"2023\",\"value\":81.2,\"obs_status\":\"\"},\
  {\"indicator\":{\"id\":\"SP.DYN.LE00.IN\",\"value\":\"Life expectancy at birth\"},\
  \"date\":\"2022\",\"value\":80.7,\"obs_status\":\"E\"}]]"

def eurostatFixture : String :=
  "{\"version\":\"2.0\",\"label\":\"Monthly minimum wages\",\"updated\":\"2026-01-30\",\
  \"value\":{\"0\":1473,\"2\":1584},\"status\":{\"2\":\"p\"},\
  \"id\":[\"freq\",\"currency\",\"geo\",\"time\"],\"size\":[1,1,1,3],\
  \"dimension\":{\"freq\":{\"category\":{\"index\":{\"S\":0}}},\
  \"currency\":{\"category\":{\"index\":{\"EUR\":0}}},\
  \"geo\":{\"category\":{\"index\":{\"DE\":0}}},\
  \"time\":{\"category\":{\"index\":{\"2015-S1\":0,\"2015-S2\":1,\"2016-S1\":2}}}}}"

def oecdFixture : String :=
  "STRUCTURE,STRUCTURE_ID,STRUCTURE_NAME,REF_AREA,Reference area,HOUSEHOLD_TYPE,Household type,\
  TIME_PERIOD,Time period,OBS_VALUE,Observation value,OBS_STATUS,Observation status\r\n\
  DATAFLOW,OECD:DF_IA(1.0),Adequacy of minimum income benefits,DEU,Germany,S_C0,\
  \"Single person, no children\",2024,,12702,,A,Normal value\r\n\
  DATAFLOW,OECD:DF_IA(1.0),Adequacy of minimum income benefits,DEU,Germany,S_C0,\
  \"Single person, no children\",2023,,11970,,E,Estimated\r\n\
  DATAFLOW,OECD:DF_IA(1.0),Adequacy of minimum income benefits,DEU,Germany,S_C0,\
  \"Single person, no children\",2022,,,,M,Missing\r\n"

def parsers (s : Suite) : IO Unit := do
  s.check "csv quotes" (Ingest.Oecd.csvRows "a,\"b, \"\"c\"\"\",d\n1,2,3" ==
    #[#["a", "b, \"c\"", "d"], #["1", "2", "3"]])
  match Ingest.Oecd.parse oecdFixture with
  | .error e => s.check "oecd parse" false e
  | .ok (label, o) =>
    s.check "oecd label" (label == "Adequacy of minimum income benefits")
    s.check "oecd values sorted, empty dropped"
      (o.map (·.period) == #[.annual 2023, .annual 2024] && o.map (·.value) == #[11970, 12702])
    s.check "oecd status as flag" (o.map (·.flag) == #[some "e", none])
  let spec : SourceSpec :=
    { provider := .oecd, dataset := "OECD.ELS.JAI,DF_IA",
      filters := #[{ key := "", value := "GMINISJF" }, { key := "", value := "A" }],
      fromYear := some 2002 }
  s.check "oecd url" (Ingest.Oecd.url "DEU" spec == "https://sdmx.oecd.org/public/rest/data/\
    OECD.ELS.JAI,DF_IA/DEU.GMINISJF.A?format=csvfilewithlabels&startPeriod=2002")
  match Json.parse worldBankFixture >>= Ingest.WorldBank.parse with
  | .error e => s.check "world bank parse" false e
  | .ok (label, updated, o) =>
    s.check "world bank label" (label == "Life expectancy at birth")
    s.check "world bank updated" (updated == some "2026-10-08")
    s.check "world bank nulls dropped and sorted"
      (o.map (·.period) == #[.annual 2022, .annual 2023] && o.map (·.value) == #[80.7, 81.2])
    s.check "world bank flag" (o[0]?.bind (·.flag) == some "E")
  match Json.parse eurostatFixture >>= Ingest.Eurostat.parse with
  | .error e => s.check "eurostat parse" false e
  | .ok (_, _, o) =>
    s.check "eurostat values by time index"
      (o.map (·.period) == #[.half 2015 1, .half 2016 1] && o.map (·.value) == #[1473, 1584])
    s.check "eurostat status" (o[1]?.bind (·.flag) == some "p")
  let open_ := eurostatFixture.replace "\"size\":[1,1,1,3]" "\"size\":[1,2,1,3]"
  s.check "eurostat open dimension rejected"
    ((Json.parse open_ >>= Ingest.Eurostat.parse) matches .error _)

def handlers (s : Suite) : IO Unit := do
  let (store, problems) ← Store.load "data"
  s.check "store parses" problems.isEmpty s!"{problems}"
  s.check "store has every catalog series for DE" (store.series.size == Catalog.indicators.size)
    s!"{store.series.size} of {Catalog.indicators.size}"
  let get (path : List String) (params : List (String × String) := []) :=
    Api.handle store path fun k => (params.find? (·.1 == k)).map (·.2)
  s.check "health" ((get ["health"]).status == 200)
  s.check "unknown country" ((get ["countries", "XX"]).status == 404)
  s.check "unknown route" ((get ["nope"]).status == 404)
  s.check "series" ((get ["countries", "DE", "series", "life-expectancy"]).status == 200)
  s.check "bad transform"
    ((get ["countries", "DE", "series", "cpi"] [("transform", "bogus")]).status == 400)
  s.check "bad window"
    ((get ["countries", "DE", "reforms", "hartz-iv-2005"] [("window", "x")]).status == 400)
  match fromJson? (α := Array Api.SeriesView)
      (get ["countries", "DE", "families", "housing-overburden"]).body with
  | .ok views =>
    s.check "family lists members, then the total"
      (views.map (·.indicator) == #["housing-overburden-q1", "housing-overburden-q2",
        "housing-overburden-q3", "housing-overburden-q4", "housing-overburden-q5",
        "housing-cost-overburden"])
  | .error e => s.check "family decodes" false e
  s.check "family in real terms"
    ((get ["countries", "DE", "families", "income-distribution"] [("transform", "real")]).status
      == 200)
  s.check "unknown family" ((get ["countries", "DE", "families", "nope"]).status == 404)
  s.check "bad model"
    ((get ["countries", "DE", "reforms", "hartz-iv-2005"] [("model", "cubic")]).status == 400)
  let evalModel (params : List (String × String)) :=
    let reply := get ["countries", "DE", "reforms", "covid-19-2020", "evaluation"]
      (("indicator", "government-balance") :: params)
    (fromJson? (α := Evaluation) reply.body).toOption.map fun e => (e.model, e.suggested)
  s.check "budget balance suggests a level" (evalModel [] == some (.level, .level))
  s.check "a model can be asked for"
    (evalModel [("model", "linear")] == some (.linear, .level))
  for r in Catalog.reforms do
    let reply := get ["countries", r.country, "reforms", r.id]
    s.check s!"reform detail {r.id}" (reply.status == 200)
    for i in r.indicators do
      s.check s!"reform {r.id} names a known indicator {i}" (Catalog.indicator? i).isSome
  -- Rates are compared in points, not percent.
  let compare := get ["countries", "DE", "compare"] [("from", "2000"), ("to", "2020")]
  match fromJson? (α := Array Api.YearComparison) compare.body with
  | .error e => s.check "compare decodes" false e
  | .ok rows =>
    let rate := rows.find? (·.indicator == "unemployment-rate")
    s.check "compare rate has no relative change" (rate.any (·.pctChange.isNone))
    let wage := rows.find? (·.indicator == "net-earnings")
    s.check "compare nominal has a real change" (wage.any (·.realPctChange.isSome))

def catalogIntegrity (s : Suite) : IO Unit := do
  let ids := Catalog.indicators.map (·.id)
  s.check "indicator ids unique" (ids.toList.eraseDups.length == ids.size)
  let rids := Catalog.reforms.map fun r => (r.country, r.id)
  s.check "reform ids unique" (rids.toList.eraseDups.length == rids.size)
  for r in Catalog.reforms do
    s.check s!"reform {r.id} has a date" (fractionalYearOfDate? r.date).isSome
    s.check s!"reform {r.id} has a known country" (Catalog.country? r.country).isSome
  for f in Catalog.families do
    let ids := f.members ++ f.total.toArray
    s.check s!"family {f.id} has its headline" (ids.contains f.headline)
    for id in ids do
      let i := Catalog.indicator? id
      s.check s!"family {f.id} member {id} names the family"
        (i.any fun i => i.family == some f.id && i.group.isSome)
  for i in Catalog.indicators do
    if let some f := i.family then
      s.check s!"indicator {i.id} is in its family"
        ((Catalog.family? f).any fun f => (f.members ++ f.total.toArray).contains i.id)

def typeScript (s : Suite) : IO Unit := do
  let path : System.FilePath := "frontend/src/api/types.gen.ts"
  let current ← if ← path.pathExists then IO.FS.readFile path else pure ""
  s.check "frontend types are current (run `lake exe polity gen-ts`)"
    (current == Api.typeScript)

def main : IO UInt32 := do
  let s : Suite := { passed := ← IO.mkRef 0, failed := ← IO.mkRef #[] }
  periods s
  stats s
  transforms s
  evaluation s
  parsers s
  handlers s
  catalogIntegrity s
  typeScript s
  let failed ← s.failed.get
  for f in failed do IO.eprintln s!"FAIL {f}"
  IO.println s!"{← s.passed.get} passed, {failed.size} failed"
  return if failed.isEmpty then 0 else 1
