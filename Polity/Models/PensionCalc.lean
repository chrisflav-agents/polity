import Polity.Models.PensionCalc.Baev
import Polity.Models.Lang.TypeScript
import Polity.Models.PensionCalc.German

/-!
# The pension calculator

A pension scheme of the calculator is a `Scheme`: its inputs and the functions, written in the
model language, that give the numbers the calculator shows. The statutory pension (`grv`) is the
first; a second scheme, such as a physicians' Versorgungswerk, is a second value of the same
structure, with its own rules and flows and the shared functions of
`Polity.Models.PensionCalc.Common`. The website's calculator takes any scheme: the generated
TypeScript of each ends with an object of these functions by role.
-/

namespace Polity.PensionCalc

open Lean Polity Polity.Lang

/-- A pension scheme: what the calculator shows of it, each a function of the model language. -/
structure Scheme where
  id : String
  name : LText
  /-- The name in a column of the comparison. -/
  shortName : LText
  /-- Where its TypeScript is written, relative to the repository. -/
  file : String
  inputs : Array Input
  /-- The earliest age, in months, the pension can start. -/
  earliestStart : Fn
  startAllowed : Fn
  grossMonthly : Fn
  netMonthly : Fn
  expectedYears : Fn
  expectedLifetime : Fn
  expectedLifetimeNet : Fn
  pensionWealth : Fn
  returnEmployee : Fn
  returnFull : Fn
  returnEmployeeNet : Fn
  returnFullNet : Fn
  breakEvenEmployee : Fn
  breakEvenFull : Fn
  /-- Whether the returns shown are an upper bound, for the calculator to say so. -/
  upperBound : Fn
  /-- Why a start is not allowed, in words: the end of the calculator's message "The pension
  cannot start at …:". -/
  startRule : LText
  /-- Notes the calculator shows under the results: each when its function (of type `bool`)
  holds for the inputs. -/
  notes : Array (Fn × LText) := #[]
  /-- A note the calculator shows when this scheme is shown side by side with another. -/
  comparisonNote : LText := ""
  /-- Sentences the calculator adds to `comparisonNote`: each when its function (of type `bool`)
  holds for the inputs. -/
  comparisonNotes : Array (Fn × LText) := #[]
  /-- The words of the model in the languages other than English. -/
  translations : Translations := #[(.de, german)]
  /-- Hand-picked golden cases: a name and the inputs changed from the defaults. -/
  golden : Array (String × List (String × Float)) := #[]

/-- The functions of a scheme by the role the calculator gives them. -/
def Scheme.roles (s : Scheme) : Array (String × Fn) :=
  #[("earliestStart", s.earliestStart), ("startAllowed", s.startAllowed),
    ("grossMonthly", s.grossMonthly), ("netMonthly", s.netMonthly),
    ("expectedYears", s.expectedYears), ("expectedLifetime", s.expectedLifetime),
    ("expectedLifetimeNet", s.expectedLifetimeNet), ("pensionWealth", s.pensionWealth),
    ("returnEmployee", s.returnEmployee), ("returnFull", s.returnFull),
    ("returnEmployeeNet", s.returnEmployeeNet), ("returnFullNet", s.returnFullNet),
    ("breakEvenEmployee", s.breakEvenEmployee), ("breakEvenFull", s.breakEvenFull),
    ("upperBound", s.upperBound)]

def Scheme.module (s : Scheme) : Lang.Module :=
  { title := s!"The pension calculator: {s.name.en}", origin := "Polity/Models/PensionCalc",
    inputs := s.inputs,
    entries := s.roles.map (·.2) ++ s.notes.map (·.1) ++ s.comparisonNotes.map (·.1),
    translations := s.translations }

/-- The scheme as a TypeScript file: the module, and the scheme object the calculator takes,
each text in English and, in `i18n`, in every language it is translated into. -/
def Scheme.typeScript (s : Scheme) : String :=
  let js := TypeScript.jsonString
  let others := Locale.all.filter (· != .en)
  -- `i18n: { de: { name: "…" } }` for the fields that have words in the language.
  let i18n (fields : Array (String × LText)) : String :=
    let parts := others.filterMap fun l =>
      let fs := fields.filter (·.2.has l)
      if fs.isEmpty then none
      else some s!"{l.code}: \{ {", ".intercalate (fs.toList.map fun (k, t) => s!"{k}: {js (t.get l)}")} }"
    s!"i18n: \{ {", ".intercalate parts.toList} }"
  let note (f : Fn) (t : LText) := s!"    \{ when: {f.name}, text: {js t.en}, {i18n #[("text", t)]} },\n"
  s.module.typeScript ++ "\n/** The scheme, its functions by the role the calculator gives them. */\n" ++
    s!"export const scheme = \{\n  id: {js s.id},\n  name: {js s.name.en},\n" ++
    s!"  shortName: {js s.shortName.en},\n  startRule: {js s.startRule.en},\n" ++
    s!"  comparisonNote: {js s.comparisonNote.en},\n" ++
    s!"  {i18n #[("name", s.name), ("shortName", s.shortName), ("startRule", s.startRule),
      ("comparisonNote", s.comparisonNote)]},\n" ++
    "  notes: [\n" ++ String.join (s.notes.toList.map fun (f, t) => note f t) ++ "  ],\n" ++
    "  comparisonNotes: [\n" ++ String.join (s.comparisonNotes.toList.map fun (f, t) => note f t) ++
    "  ],\n" ++
    String.join (s.roles.toList.map fun (r, f) => s!"  {r}: {f.name},\n") ++ "};\n"

/-- The golden cases of the statutory pension: the defaults, and one or two inputs changed from
them each. -/
def grvGolden : Array (String × List (String × Float)) :=
  #[("defaults", []),
    ("start at 63", [("startAge", 756)]),
    ("start at 65", [("startAge", 780)]),
    ("start at 70", [("startAge", 840)]),
    ("start at 63 and 7 months", [("startAge", 763)]),
    ("a woman", [("female", 1)]),
    ("married", [("married", 1), ("spouseBirthYear", 1967), ("spousePension", 900)]),
    ("married to an older man, no own pension",
      [("married", 1), ("female", 1), ("spouseFemale", 0), ("spouseBirthYear", 1958),
        ("spousePension", 0)]),
    ("children before and after 1992", [("childrenBefore1992", 1), ("childrenSince1992", 2)]),
    ("private health insurance", [("insurance", 2), ("privatePremium", 650)]),
    ("Rentenwert at its real growth of 2000 to 2025", [("rentenwertPath", 1)]),
    ("Rentenwert with prices, married", [("rentenwertPath", 2), ("married", 1), ("spousePension", 300)]),
    ("Rentenwert with prices, the law of 2026 held fixed", [("rentenwertPath", 2), ("projection", 0)]),
    ("church tax at 8 %", [("churchTax", 1), ("churchRate", 8)]),
    ("earnings above the ceiling", [("earnings", 2.3)]),
    ("low earnings", [("earnings", 0.5)]),
    ("35 years, start at 63", [("careerStart", 25), ("contributionYears", 38), ("startAge", 756)]),
    ("too few years for 63", [("careerStart", 30), ("contributionYears", 33), ("startAge", 756)]),
    ("born 1963, start at 63 in 2026", [("birthYear", 1963), ("startAge", 756)]),
    ("born 1990", [("birthYear", 1990), ("careerStart", 22), ("contributionYears", 45)]),
    ("born 1990, the law of 2026 held fixed",
      [("birthYear", 1990), ("careerStart", 22), ("contributionYears", 45), ("projection", 0)]),
    ("years without earnings for the 45 years",
      [("contributionYears", 42), ("creditedYears", 3), ("startAge", 780)]),
    ("survivor under the old law",
      [("married", 1), ("marriedBefore2002", 1), ("spouseBirthYear", 1961), ("spousePension", 600)]),
    ("faster growth, higher discount rate", [("indexation", 1.5), ("discount", 3)])]

/-- The statutory pension insurance. -/
def grv : Scheme :=
  { id := "grv",
    name := tr "Statutory pension insurance (gesetzliche Rentenversicherung)"
      "Gesetzliche Rentenversicherung",
    shortName := tr "Statutory pension (GRV)" "Gesetzliche Rente (GRV)",
    file := "frontend/src/models/pension.gen.ts", inputs,
    earliestStart := Grv.earliestStart, startAllowed := Grv.startAllowed,
    grossMonthly := Grv.grossMonthly, netMonthly := Grv.netMonthly,
    expectedYears := Grv.expectedYears, expectedLifetime := Grv.expectedLifetime,
    expectedLifetimeNet := Grv.expectedLifetimeNet, pensionWealth := Grv.pensionWealth,
    returnEmployee := Grv.returnEmployee, returnFull := Grv.returnFull,
    returnEmployeeNet := Grv.returnEmployeeNet, returnFullNet := Grv.returnFullNet,
    breakEvenEmployee := Grv.breakEvenEmployee, breakEvenFull := Grv.breakEvenFull,
    upperBound := Grv.upperBound,
    startRule := tr
      s!"before the Regelaltersgrenze it needs {formatNumber longWaiting.value 0} years \
      counted for the waiting period, years of contributions and the further years credited \
      together, and it cannot start before {formatNumber (earliestAge.value / 12) 0}."
      s!"vor der Regelaltersgrenze setzt sie {formatNumberIn .de longWaiting.value 0} auf die \
      Wartezeit angerechnete Jahre voraus, Beitragsjahre und weitere angerechnete Jahre \
      zusammen, und sie kann nicht vor {formatNumberIn .de (earliestAge.value / 12) 0} \
      beginnen.",
    notes := #[
      (Grv.afterHoldLine, tr s!"Upper bound: the pension starts after the hold line of \
        {formatNumber holdLineEnd.value 0}, and most of it is paid after 2040, where the \
        government's projection ends and the model holds its rate and pension level of 2040 while \
        the population keeps ageing. The returns are likely lower."
        -- A year is written without a separator in German.
        s!"Obergrenze: Die Rente beginnt nach dem Ende der Haltelinie \
        {holdLineEnd.value.toUInt64}, und sie wird überwiegend nach 2040 gezahlt, also \
        nach dem Ende der Vorausberechnung der Bundesregierung, und das Modell hält Beitragssatz \
        und Rentenniveau von 2040 fest, während die Bevölkerung weiter altert. Die Renditen dürften niedriger \
        sein."),
      (Grv.frozenLaw, tr s!"Upper bound: with the law of 2026 held fixed, the contribution rate stays \
        at {formatNumber (rateByYear.at #[baseYear.value]) 1} % and the Rentenwert follows wages \
        for ever, which no law provides. The returns are higher than under the government's \
        projection."
        s!"Obergrenze: Wird das Recht von 2026 festgehalten, bleibt der Beitragssatz bei \
        {formatNumberIn .de (rateByYear.at #[baseYear.value]) 1} %, und der aktuelle Rentenwert \
        folgt für immer den Löhnen, was kein Gesetz vorsieht. Die Renditen sind höher als nach \
        der Vorausberechnung der Bundesregierung.")],
    golden := grvGolden }

/-- The golden cases of the Versorgungsanstalt: the doctor of the analysis and one or two inputs
changed from the defaults each. -/
def baevGolden : Array (String × List (String × Float)) :=
  #[("defaults", []),
    ("start at 62", [("startAge", 744)]),
    ("start at 62, still practising: not allowed", [("startAge", 744), ("giveUpPractice", 0)]),
    ("start at 67, still practising", [("giveUpPractice", 0)]),
    ("start at 65", [("startAge", 780)]),
    ("start at 70", [("startAge", 840)]),
    ("born 1963, too late for 62", [("birthYear", 1963), ("startAge", 744)]),
    ("born 1975, at the ceiling for 35 years, private insurance",
      [("birthYear", 1975), ("earnings", 2), ("careerStart", 30), ("contributionYears", 35),
        ("insurance", 2)]),
    ("self-employed", [("selfEmployed", 1), ("earnings", 2.5)]),
    ("self-employed at the Höchstabgabe", [("selfEmployed", 1), ("earnings", 5)]),
    ("self-employed on low income", [("selfEmployed", 1), ("earnings", 0.3)]),
    ("employed above 1.55 times the ceiling", [("earnings", 3.2)]),
    ("employed at the Höchstabgabe", [("earnings", 5.5)]),
    ("work ends at 50, levy to 62", [("careerStart", 25), ("contributionYears", 25)]),
    ("private insurance with a higher premium", [("insurance", 2), ("privatePremium", 1100)]),
    ("a woman", [("female", 1)]),
    ("married", [("married", 1), ("spouseBirthYear", 1967), ("spousePension", 900)]),
    ("voluntary statutory health insurance", [("insurance", 1)]),
    ("church tax at 8 %", [("churchTax", 1), ("churchRate", 8)]),
    ("Punktwert with prices", [("pointGrowth", 0)]),
    ("the law of 2026 held fixed", [("projection", 0)]),
    ("born 1990", [("birthYear", 1990), ("careerStart", 28), ("contributionYears", 39)])]

/-- The Versorgungsanstalt of physicians, dentists and veterinarians in Baden-Württemberg. -/
def baev : Scheme :=
  { id := "baev",
    name := tr "Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte (Baden-Württemberg)"
      "Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte (Baden-Württemberg)",
    shortName := tr "Versorgungsanstalt BW" "Versorgungsanstalt BW",
    file := "frontend/src/models/baev.gen.ts", inputs := Baev.inputs,
    earliestStart := Baev.earliestStart, startAllowed := Baev.startAllowed,
    grossMonthly := Baev.grossMonthly, netMonthly := Baev.netMonthly,
    expectedYears := Baev.expectedYears, expectedLifetime := Baev.expectedLifetime,
    expectedLifetimeNet := Baev.expectedLifetimeNet, pensionWealth := Baev.pensionWealth,
    returnEmployee := Baev.returnEmployee, returnFull := Baev.returnFull,
    returnEmployeeNet := Baev.returnEmployeeNet, returnFullNet := Baev.returnFullNet,
    breakEvenEmployee := Baev.breakEvenEmployee, breakEvenFull := Baev.breakEvenFull,
    upperBound := Baev.upperBound,
    startRule := tr
      s!"it can start from the vorgezogene Altersgrenze, \
      {formatNumber (baevEarlyAge.at #[1961] / 12) 0} for those born from 1961, for a member who \
      gives up practising for good; otherwise before the Altersgrenze only a partial pension of \
      30, 50 or 70 %, which the calculator does not compute. It takes pensions that start in \
      {formatNumber baseYear.value 0} or later."
      -- A year is written without a separator in German.
      s!"sie kann ab der vorgezogenen Altersgrenze beginnen, \
      {formatNumberIn .de (baevEarlyAge.at #[1961] / 12) 0} für ab 1961 Geborene, wenn das \
      Mitglied die Berufsausübung endgültig aufgibt; sonst vor der Altersgrenze nur eine Teilrente \
      von 30, 50 oder 70 %, die der Rechner nicht berechnet. Er erfasst Renten, die \
      {baseYear.value.toUInt64} oder später beginnen.",
    comparisonNote := tr "A doctor usually cannot choose between these schemes. Membership of the \
      Versorgungsanstalt follows from the profession, with the membership of a chamber in \
      Baden-Württemberg, and an employed doctor is \
      exempted from the statutory pension on application (§ 6 Abs. 1 Nr. 1 SGB VI); a \
      self-employed doctor is not in the statutory pension at all."
      "Ein Arzt kann in der Regel nicht zwischen diesen Systemen wählen. Die Mitgliedschaft in \
      der Versorgungsanstalt folgt aus dem Beruf, mit der Mitgliedschaft in einer Kammer in \
      Baden-Württemberg, und ein angestellter Arzt wird auf Antrag von der gesetzlichen \
      Rentenversicherung befreit (§ 6 Abs. 1 Nr. 1 SGB VI); ein selbständiger Arzt ist in der \
      gesetzlichen Rentenversicherung überhaupt nicht versichert.",
    comparisonNotes := #[
      (Baev.sameContributions, tr "For these inputs the contributions are the same in both: the \
        columns show what the same contributions buy in each, not two options."
        "Bei diesen Eingaben sind die Beiträge in beiden gleich: Die Spalten zeigen, was dieselben \
        Beiträge in jedem System erbringen, nicht zwei Wahlmöglichkeiten."),
      (Baev.otherContributions, tr "For these inputs the contributions differ, as they do for a \
        self-employed member, who pays 12 % of the whole income alone, for an employee above 1.55 \
        times the ceiling, who pays 12 % of the whole income, and for a member who stops work before \
        the start, who owes a levy until a full pension can be claimed. The columns show what each scheme gives for its own \
        contributions, not two options."
        "Bei diesen Eingaben unterscheiden sich die Beiträge, wie bei einem selbständigen \
        Mitglied, das 12 % des gesamten Einkommens allein zahlt, bei einem Angestellten oberhalb \
        des 1,55-Fachen der Beitragsbemessungsgrenze, der 12 % des gesamten Einkommens zahlt, und \
        bei einem Mitglied, das vor dem Rentenbeginn aufhört zu arbeiten und eine Abgabe schuldet, \
        bis es eine volle Rente beanspruchen kann. Die Spalten zeigen, was jedes System für seine \
        eigenen Beiträge leistet, nicht zwei Wahlmöglichkeiten.")],
    notes := #[
      (Baev.always, tr "The Punktwert after 2026 is an assumption, set under the assumptions: the \
        Versorgungsanstalt sets it each year from its accounts and promises no indexation. Its \
        rules can change for pensions already running too (§ 9 Abs. 3 of its Gesetz). Its \
        yearly statement of entitlements is authoritative for a member."
        "Der Punktwert nach 2026 ist eine Annahme, einzustellen unter den Annahmen: Die \
        Versorgungsanstalt setzt ihn jedes Jahr nach ihrem Jahresabschluss fest und sagt keine \
        Anpassung zu. Ihre Regeln können sich auch für bereits laufende Renten ändern (§ 9 Abs. 3 \
        ihres Gesetzes). Für ein Mitglied maßgeblich ist ihre jährliche Mitteilung über die \
        Anwartschaften.")],
    translations := #[(.de, germanBaev)],
    golden := baevGolden }

def schemes : Array Scheme := #[grv, baev]

/-! ## Inputs as Lean values -/

/-- The value of an input as the evaluator takes it. -/
def inputValue (i : Input) (v : Float) : Value :=
  if i.ty == Ty.bool then Value.bool (v != 0) else Value.num v

/-- The default inputs of a scheme with some changed, by name. -/
def inputsWith (s : Scheme) (changes : List (String × Float)) : Inputs :=
  s.inputs.toList.map fun i => (i.name, inputValue i ((changes.lookup i.name).getD i.default))

/-! ## Golden cases

Inputs with the results Lean computes, written next to the generated TypeScript; a test of the
frontend (`pension.test.ts`) checks that the TypeScript gives the same. Besides the hand-picked
cases, 40 input vectors drawn at random from a fixed seed, every input over its whole grid. -/

/-- A seeded linear congruential generator (Knuth's MMIX constants): the next state. -/
def lcgNext (x : UInt64) : UInt64 := x * 6364136223846793005 + 1442695040888963407

/-- The values an input can take on the calculator's grid: its options, or `min, min + step, …`
up to `max`. -/
def inputGrid (i : Input) : Array Float :=
  if i.ty == Ty.bool then #[0, 1]
  else if i.options.size > 0 then i.options.map (·.1)
  else
    let n := ((i.max - i.min) / i.step + 1e-9).floor.toUInt64.toNat + 1
    (List.range n).toArray.map fun k => i.min + k.toFloat * i.step

/-- `n` random input vectors, every input drawn uniformly from its grid, from a fixed seed, so
that the golden file stays the same from run to run. -/
def randomChanges (s : Scheme) (n : Nat) (seed : UInt64 := 20261226) :
    Array (String × List (String × Float)) := Id.run do
  let mut x := seed
  let mut out := #[]
  for k in [0:n] do
    let mut changes := []
    for i in s.inputs do
      x := lcgNext x
      let grid := inputGrid i
      let v := grid[((x >>> 33) % grid.size.toUInt64).toNat]!
      changes := changes ++ [(i.name, v)]
    out := out.push (s!"random {k + 1}", changes)
  return out

def goldenJson (s : Scheme) : Json := Id.run do
  let cases := (s.golden ++ randomChanges s 40).map fun (name, changes) =>
    let inp := inputsWith s changes
    let inputsJson := Json.mkObj (s.inputs.toList.map fun (i : Input) =>
      let v := (changes.lookup i.name).getD i.default
      (i.name, if i.ty == Ty.bool then toJson (v != 0) else exactJson v))
    let results := Json.mkObj (s.roles.toList.map fun ((r, f) : String × Fn) =>
      let v := (f.eval inp).1
      (r, match v with
        | Value.bool b => toJson b
        | .num x => exactJson x
        | .vec _ => Json.null))
    Json.mkObj [("name", toJson name), ("inputs", inputsJson), ("results", results)]
  return Json.mkObj [("scheme", toJson s.id), ("cases", toJson cases)]

/-- The golden file of a scheme, next to its TypeScript. -/
def Scheme.goldenFile (s : Scheme) : String :=
  (s.file.dropEnd ".gen.ts".length).toString ++ ".golden.json"

/-- The generated files: each scheme's TypeScript and golden cases. -/
def generatedFiles : Array (String × String) :=
  schemes.flatMap fun s => #[(s.file, s.typeScript), (s.goldenFile, (goldenJson s).pretty ++ "\n")]

end Polity.PensionCalc
