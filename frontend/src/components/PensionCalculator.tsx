import { useEffect, useMemo, useState } from "preact/hooks";
import { getLocale, messages, sourceLocale, type Locale } from "../i18n";
import { formatNumber, formatYear, isYear } from "../lib/format";
import { LineChart, type Line } from "./LineChart";
import { Figure as Stat } from "./Panels";
import { Untranslated } from "./Untranslated";

/**
 * The interactive pension calculator. Every number it shows comes from a scheme's generated model
 * (`src/models/*.gen.ts`, written by `lake exe polity gen-ts` from the Lean model): the component
 * only sets inputs, calls the scheme's functions and lays out what they return. A second scheme is
 * a second generated module with the same exports.
 *
 * The words of the model (labels, descriptions, units, notes) are in English, and in each other
 * language under `i18n` (`i18n: { de: { … } }`, empty where not translated): `wordsIn` picks the
 * language's, or the English marked as not yet translated.
 */

type Value = number | boolean;
type Inputs = Record<string, Value>;
type Fn<T> = (inp: never, trace?: TraceStep[]) => T;

interface TraceStep {
  fn: string;
  name: string;
  value: number;
}

/** The words of an entry in another language, by the language. */
type Translations<W> = { readonly [L in Locale]?: { readonly [K in keyof W]?: W[K] } };

type InputWords = { label: string; description: string; unit: string; options: readonly string[] };
type StepWords = { description: string; unit: string };
type ParamWords = { description: string; unit: string; source: string };
type TableWords = { description: string; keys: readonly string[]; source: string };
type SchemeWords = { name: string; shortName: string; startRule: string; comparisonNote: string };
type NoteWords = { text: string };

interface Note {
  when: Fn<boolean>;
  text: string;
  i18n?: Translations<NoteWords>;
}

interface InputInfo {
  readonly name: string;
  readonly type: string;
  readonly label: string;
  readonly description: string;
  readonly unit: string;
  readonly min: number;
  readonly max: number;
  readonly step: number;
  readonly options: readonly { readonly value: number; readonly label: string }[];
  readonly i18n?: Translations<InputWords>;
}

/** What every generated scheme module exports. */
export interface SchemeModule {
  defaultInputs: object;
  inputInfo: readonly InputInfo[];
  stepInfo: readonly {
    fn: string;
    name: string;
    description: string;
    unit: string;
    formula: string;
    i18n?: Translations<StepWords>;
  }[];
  paramInfo: readonly {
    name: string;
    value: number;
    unit: string;
    description: string;
    source: string;
    url: string;
    i18n?: Translations<ParamWords>;
  }[];
  tableInfo: readonly {
    name: string;
    keys: readonly string[];
    description: string;
    source: string;
    url: string;
    i18n?: Translations<TableWords>;
  }[];
  functionInfo: readonly { name: string; doc: string; source: string }[];
  scheme: {
    id: string;
    name: string;
    shortName: string;
    /** Why a start is not allowed, in words, for the message the calculator shows. */
    startRule: string;
    /** A note shown when the scheme is shown side by side with another, or empty. */
    comparisonNote: string;
    /** Sentences added to the comparison note when their function holds for the inputs. */
    comparisonNotes: readonly Note[];
    /** Notes shown under the results when their function holds for the inputs. */
    notes: readonly Note[];
    /** The scheme's words in other languages. */
    i18n?: Translations<SchemeWords>;
    earliestStart: Fn<number>;
    startAllowed: Fn<boolean>;
    grossMonthly: Fn<number>;
    netMonthly: Fn<number>;
    expectedYears: Fn<number>;
    expectedLifetime: Fn<number>;
    expectedLifetimeNet: Fn<number>;
    pensionWealth: Fn<number>;
    returnEmployee: Fn<number>;
    returnFull: Fn<number>;
    returnEmployeeNet: Fn<number>;
    returnFullNet: Fn<number>;
    breakEvenEmployee: Fn<number>;
    breakEvenFull: Fn<number>;
    upperBound: Fn<boolean>;
  };
}

/** The generated modules by scheme id, loaded when a calculator is shown. */
const loaders: Record<string, () => Promise<SchemeModule>> = {
  grv: () => import("../models/pension.gen") as Promise<SchemeModule>,
  baev: () => import("../models/baev.gen") as Promise<SchemeModule>,
};

/**
 * The words of an entry in a language: each from its translation where it has one, else the
 * English, and then the entry is marked as not (fully) translated. An empty English text needs no
 * translation; a list counts as translated only with as many entries as the English.
 */
export function wordsIn<W extends Record<string, string | readonly string[]>>(
  english: W,
  i18n: Translations<W> | undefined,
  locale: Locale = getLocale(),
): W & { fallback: boolean } {
  if (locale === sourceLocale) return { ...english, fallback: false };
  const tr = i18n?.[locale];
  const out: Record<string, string | readonly string[]> = {};
  let fallback = false;
  for (const k of Object.keys(english)) {
    const en = english[k];
    const t = tr?.[k];
    const has =
      typeof en === "string"
        ? typeof t === "string" && (t !== "" || en === "")
        : Array.isArray(t) && t.length === en.length;
    if (!has && en.length > 0) fallback = true;
    out[k] = has ? t! : en;
  }
  return { ...(out as W), fallback };
}

const inputWords = (i: InputInfo) =>
  wordsIn<InputWords>(
    { label: i.label, description: i.description, unit: i.unit, options: i.options.map((o) => o.label) },
    i.i18n,
  );

const schemeWords = (m: SchemeModule) =>
  wordsIn<SchemeWords>(
    {
      name: m.scheme.name,
      shortName: m.scheme.shortName,
      startRule: m.scheme.startRule,
      comparisonNote: m.scheme.comparisonNote,
    },
    m.scheme.i18n,
  );

const noteWords = (n: Note) => wordsIn<NoteWords>({ text: n.text }, n.i18n);

/** The `lang` of a text that may be the English in another language's interface. */
const langOf = (fallback: boolean) => (fallback ? sourceLocale : undefined);

/**
 * A unit as the model writes it after a number (`%`, ` €`, ` EP`): in English as it is, in other
 * languages after a space that does not break, before `%` too.
 */
const unitText = (u: string) => (getLocale() === sourceLocale || u === "" ? u : `\u00a0${u.trimStart()}`);

/** The space between a number and its unit: one that does not break, but in English as it always was. */
const space = () => (getLocale() === sourceLocale ? " " : "\u00a0");

/** The groups the controls are shown in; an input not named here goes to the last. */
const groups: { key: keyof ReturnType<typeof messages>["calc"]["groups"]; inputs: string[] }[] = [
  { key: "you", inputs: ["birthYear", "female", "startAge", "giveUpPractice"] },
  { key: "work", inputs: ["earnings", "careerStart", "contributionYears", "creditedYears", "selfEmployed"] },
  { key: "children", inputs: ["childrenBefore1992", "childrenSince1992", "childCredit"] },
  { key: "spouse", inputs: ["married", "marriedBefore2002", "spouseBirthYear", "spouseFemale", "spousePension"] },
  { key: "insurance", inputs: ["insurance", "topUp", "privatePremium", "churchTax", "churchRate"] },
  { key: "assumptions", inputs: ["projection", "indexation", "pointGrowth", "inflation", "discount"] },
];

/** Inputs shown only when another input makes them matter. */
function relevant(name: string, inp: Inputs): boolean {
  if (["marriedBefore2002", "spouseBirthYear", "spouseFemale", "spousePension"].includes(name))
    return inp.married === true;
  if (name === "topUp") return inp.insurance !== 2;
  if (name === "privatePremium") return inp.insurance === 2;
  if (name === "churchRate") return inp.churchTax === true;
  return true;
}

/**
 * An age in months as years and months: `63 years 7 months`, `63 Jahre und 7 Monate`; `dative` for
 * the form after a preposition where the language inflects it (`mit 63 Jahren`).
 */
export function ageText(months: number, dative = false): string {
  const y = Math.floor(months / 12);
  const m = Math.round(months - 12 * y);
  return messages().calc.age(y, m, dative);
}

const euros = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 0)}${space()}€` : "–");
const percent = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 2)}${space()}%` : messages().calc.none);
const age = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 0)}` : messages().calc.after101);

function Control({
  info,
  value,
  min,
  onChange,
}: {
  info: InputInfo;
  value: Value;
  min: number;
  onChange: (v: Value) => void;
}) {
  const id = `calc-${info.name}`;
  const w = inputWords(info);
  const lang = langOf(w.fallback);
  const mark = w.fallback && <Untranslated />;
  // The description is shown under the control and read with it.
  const descId = w.description ? `${id}-desc` : undefined;
  const desc = w.description ? (
    <span class="calc-desc" id={descId} lang={lang}>
      {w.description}
    </span>
  ) : null;
  if (info.type === "bool")
    return (
      <div class="calc-field">
        <label class="calc-check">
          <input
            id={id}
            type="checkbox"
            checked={value === true}
            aria-describedby={descId}
            onChange={(e) => onChange(e.currentTarget.checked)}
          />{" "}
          <span lang={lang}>{w.label}</span>
          {mark}
        </label>
        {desc}
      </div>
    );
  if (info.options.length > 0)
    return (
      <div class="calc-field">
        <label for={id}>
          <span lang={lang}>{w.label}</span>
          {mark}
        </label>
        <select
          id={id}
          value={String(value)}
          aria-describedby={descId}
          onChange={(e) => onChange(Number(e.currentTarget.value))}
        >
          {info.options.map((o, k) => (
            <option key={o.value} value={String(o.value)} lang={lang}>
              {w.options[k]}
            </option>
          ))}
        </select>
        {desc}
      </div>
    );
  const v = Number(value);
  const shown =
    info.name === "startAge"
      ? ageText(v)
      : isYear(info.name, info.unit, info.min)
        ? formatYear(v)
        : `${formatNumber(v, info.step < 1 ? (info.step < 0.1 ? 2 : 1) : 0)}${info.unit && info.unit !== "months" ? `${space()}${w.unit}` : ""}`;
  const set = (x: number) => {
    if (Number.isFinite(x)) onChange(Math.min(info.max, Math.max(min, x)));
  };
  return (
    <div class="calc-field">
      <label for={id}>
        <span lang={lang}>{w.label}</span>: <strong>{shown}</strong>
        {mark}
      </label>
      <span class="calc-slider">
        <input
          id={id}
          type="range"
          min={min}
          max={info.max}
          step={info.step}
          value={v}
          aria-valuetext={shown}
          aria-describedby={descId}
          onInput={(e) => set(Number(e.currentTarget.value))}
        />
        <input
          type="number"
          aria-label={w.label}
          aria-describedby={descId}
          min={min}
          max={info.max}
          step={info.step}
          value={v}
          onChange={(e) => set(Number(e.currentTarget.value))}
        />
      </span>
      {desc}
    </div>
  );
}

/** The calculator's results for one start age. */
interface Point {
  months: number;
  allowed: boolean;
  gross: number;
  net: number;
  years: number;
  lifetime: number;
  lifetimeNet: number;
  wealth: number;
  irrEmployee: number;
  irrFull: number;
  irrEmployeeNet: number;
  irrFullNet: number;
  breakEvenEmployee: number;
  breakEvenFull: number;
  upperBound: boolean;
}

function evaluate(m: SchemeModule, inp: Inputs, trace?: TraceStep[]): Point {
  const s = m.scheme;
  const i = inp as never;
  return {
    months: Number(inp.startAge),
    allowed: s.startAllowed(i, trace),
    gross: s.grossMonthly(i, trace),
    net: s.netMonthly(i, trace),
    years: s.expectedYears(i, trace),
    lifetime: s.expectedLifetime(i, trace),
    lifetimeNet: s.expectedLifetimeNet(i, trace),
    wealth: s.pensionWealth(i, trace),
    irrEmployee: s.returnEmployee(i, trace),
    irrFull: s.returnFull(i, trace),
    irrEmployeeNet: s.returnEmployeeNet(i, trace),
    irrFullNet: s.returnFullNet(i, trace),
    breakEvenEmployee: s.breakEvenEmployee(i, trace),
    breakEvenFull: s.breakEvenFull(i, trace),
    upperBound: s.upperBound(i, trace),
  };
}

function lineOf(id: string, name: string, color: string, points: Point[], f: (p: Point) => number): Line {
  return {
    id,
    name,
    kind: "data",
    color,
    points: points
      .filter((p) => p.allowed && Number.isFinite(f(p)))
      .map((p) => ({ t: p.months / 12, v: f(p), period: ageText(p.months) })),
  };
}

function Legend({ lines }: { lines: Line[] }) {
  return (
    <ul class="legend" aria-label={messages().source.legend}>
      {lines.map((l) => (
        <li key={l.id}>
          <i class="swatch swatch-block" style={{ background: `var(${l.color})` }} /> {l.name}
        </li>
      ))}
    </ul>
  );
}

/** The steps of the computation for the current inputs, with their formulas and values. */
function HowComputed({ m, inp, title }: { m: SchemeModule; inp: Inputs; title?: string }) {
  const [open, setOpen] = useState(false);
  const steps = useMemo(() => {
    if (!open) return [];
    const trace: TraceStep[] = [];
    evaluate(m, inp, trace);
    const seen = new Set<string>();
    return trace.flatMap((t) => {
      const key = `${t.fn}.${t.name}`;
      if (seen.has(key)) return [];
      seen.add(key);
      const d = m.stepInfo.find((s) => s.fn === t.fn && s.name === t.name);
      return d ? [{ ...d, value: t.value }] : [];
    });
  }, [m, inp, open]);
  const what = title ? ` (${title})` : "";
  const t = messages().calc;
  return (
    <div class="calc-how">
      <button class="link-button" onClick={() => setOpen(!open)} aria-expanded={open}>
        {open ? t.hideHow(what) : t.how(what)}
      </button>
      {open && (
        <>
          <p class="source">{t.howIntro}</p>
          <div class="table-wrap">
            <table>
              <thead>
                <tr>
                  <th scope="col">{t.step}</th>
                  <th scope="col" class="num">
                    {t.value}
                  </th>
                  <th scope="col">{t.formula}</th>
                </tr>
              </thead>
              <tbody>
                {steps.map((s) => {
                  const w = wordsIn<StepWords>({ description: s.description, unit: s.unit }, s.i18n);
                  return (
                    <tr key={`${s.fn}.${s.name}`}>
                      <th scope="row">
                        <span lang={langOf(w.fallback)}>{w.description}</span> <span class="muted">({s.fn})</span>
                        {w.fallback && <Untranslated />}
                      </th>
                      <td class="num">
                        {formatNumber(s.value, Math.abs(s.value) < 10 ? 4 : 2)}
                        {s.unit && s.unit !== "%" ? `${space()}${w.unit}` : s.unit && unitText("%")}
                      </td>
                      <td>
                        <code>{s.formula}</code>
                      </td>
                    </tr>
                  );
                })}
              </tbody>
            </table>
          </div>
          <h4>{t.rules}</h4>
          <ul class="calc-sources">
            {m.paramInfo.map((p) => {
              const w = wordsIn<ParamWords>({ description: p.description, unit: p.unit, source: p.source }, p.i18n);
              const decimals = p.value % 1 === 0 ? 0 : 4;
              return (
                <li key={p.name} lang={langOf(w.fallback)}>
                  {w.description}:{" "}
                  <strong>{isYear(p.name, p.unit, p.value) ? formatYear(p.value) : formatNumber(p.value, decimals)}</strong>
                  {unitText(w.unit)} (<code>{p.name}</code>), <a href={p.url}>{w.source}</a>
                  {w.fallback && <Untranslated />}
                </li>
              );
            })}
            {m.tableInfo.map((tb) => {
              const w = wordsIn<TableWords>({ description: tb.description, keys: tb.keys, source: tb.source }, tb.i18n);
              return (
                <li key={tb.name} lang={langOf(w.fallback)}>
                  {w.description} (<code>{tb.name}</code>, {t.byKeys([...w.keys])}), <a href={tb.url}>{w.source}</a>
                  {w.fallback && <Untranslated />}
                </li>
              );
            })}
          </ul>
        </>
      )}
    </div>
  );
}

/** The inputs of the shown schemes, each once, in the order of the schemes. */
function inputsOf(ms: SchemeModule[]): InputInfo[] {
  const out: InputInfo[] = [];
  for (const m of ms)
    for (const i of m.inputInfo) {
      const k = out.findIndex((o) => o.name === i.name);
      // A shared input means the same in every scheme; only the ranges of the start age and the
      // earnings differ, and the widest is shown, with its scheme's description.
      if (k < 0) out.push(i);
      else if (i.min < out[k].min || i.max > out[k].max)
        out[k] = { ...i, min: Math.min(i.min, out[k].min), max: Math.max(i.max, out[k].max) };
    }
  return out;
}

/** The defaults of all schemes: an input shared by schemes takes the first scheme's default. */
function defaultsOf(ms: SchemeModule[]): Inputs {
  const out: Inputs = {};
  for (const m of [...ms].reverse()) Object.assign(out, m.defaultInputs as Inputs);
  return out;
}

interface Row {
  label: string;
  show: (p: Point) => string;
}

/** The rows of the results, each a function of a scheme's results at a start. */
function resultRows(): Row[] {
  const t = messages().calc.results;
  return [
    { label: t.gross, show: (p) => euros(p.gross) },
    { label: t.net, show: (p) => euros(p.net) },
    { label: t.years, show: (p) => formatNumber(p.years, 1) },
    { label: t.lifetime, show: (p) => euros(p.lifetime) },
    { label: t.lifetimeNet, show: (p) => euros(p.lifetimeNet) },
    { label: t.wealth, show: (p) => euros(p.wealth) },
  ];
}

function returnRows(): Row[] {
  const t = messages().calc.returns;
  return [
    { label: t.employee, show: (p) => percent(p.irrEmployee) },
    { label: t.employeeNet, show: (p) => percent(p.irrEmployeeNet) },
    { label: t.full, show: (p) => percent(p.irrFull) },
    { label: t.fullNet, show: (p) => percent(p.irrFullNet) },
    { label: t.breakEvenEmployee, show: (p) => age(p.breakEvenEmployee) },
    { label: t.breakEvenFull, show: (p) => age(p.breakEvenFull) },
  ];
}

/** The results of several schemes side by side, a column each. */
function Comparison({
  ms,
  points,
  rows,
  caption,
}: {
  ms: SchemeModule[];
  points: Point[];
  rows: Row[];
  caption: string;
}) {
  return (
    <div class="table-wrap" aria-live="polite">
      <table class="calc-compare">
        <caption>{caption}</caption>
        <thead>
          <tr>
            <th scope="col" />
            {ms.map((m) => {
              const w = schemeWords(m);
              return (
                <th scope="col" class="num" key={m.scheme.id} lang={langOf(w.fallback)}>
                  {w.shortName}
                </th>
              );
            })}
          </tr>
        </thead>
        <tbody>
          {rows.map((r) => (
            <tr key={r.label}>
              <th scope="row">{r.label}</th>
              {points.map((p, k) => (
                <td class="num" key={ms[k].scheme.id}>
                  {p.allowed ? r.show(p) : "–"}
                </td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/** The colours of the lines of a scheme, by its position among the shown ones: one scheme has
four lines of returns, each of two has three lines of sums and two of returns. */
const palette = [
  ["--cat-1", "--cat-2", "--cat-3", "--cat-4"],
  ["--cat-4", "--cat-5", "--cat-6"],
];

export function Calculator({ modules }: { modules: SchemeModule[] }) {
  const [shown, setShown] = useState<string[]>(() => [modules[0].scheme.id]);
  const [inp, setInp] = useState<Inputs>(() => defaultsOf(modules));
  const ms = modules.filter((m) => shown.includes(m.scheme.id));
  const infos = inputsOf(ms);
  const earliest = Math.min(...ms.map((m) => m.scheme.earliestStart(inp as never)));
  const set = (name: string, v: Value) => setInp((cur) => ({ ...cur, [name]: v }));
  // Keep the start within what the law allows.
  useEffect(() => {
    if (Number(inp.startAge) < earliest) set("startAge", earliest);
  }, [earliest]);
  // Keep every other number within the range of the schemes shown, such as earnings above the
  // statutory pension's range when only it is shown.
  useEffect(() => {
    for (const i of infos)
      if (i.type !== "bool" && i.options.length === 0 && i.name !== "startAge" && Number(inp[i.name]) > i.max)
        set(i.name, i.max);
  }, [shown.join("+")]);
  const current = useMemo(() => ms.map((m) => evaluate(m, inp)), [shown, inp]);
  const curves = useMemo(() => {
    const last = Math.max(...infos.filter((i) => i.name === "startAge").map((i) => i.max), 840);
    const months: number[] = [];
    for (let a = earliest; a <= last; a += 6) months.push(a);
    if (months[months.length - 1] !== last) months.push(last);
    return ms.map((m) => months.map((mo) => evaluate(m, { ...inp, startAge: mo })));
  }, [shown, inp, earliest]);
  const both = ms.length > 1;
  const t = messages().calc;
  const L = t.lines;
  const tag = (m: SchemeModule) => (both ? `${schemeWords(m).shortName}: ` : "");
  const irrLines = ms.flatMap((m, k) => [
    lineOf(`e${k}`, `${tag(m)}${L.employee}`, palette[k][0], curves[k], (p) => p.irrEmployee),
    lineOf(`en${k}`, `${tag(m)}${L.employeeNet}`, palette[k][1], curves[k], (p) => p.irrEmployeeNet),
    ...(both
      ? []
      : [
          lineOf(`f${k}`, L.full, palette[k][2], curves[k], (p) => p.irrFull),
          lineOf(`fn${k}`, L.fullNet, palette[k][3], curves[k], (p) => p.irrFullNet),
        ]),
  ]);
  const sumLines = ms.flatMap((m, k) => [
    lineOf(`g${k}`, `${tag(m)}${L.lifetime}`, palette[k][0], curves[k], (p) => p.lifetime / 1000),
    lineOf(`n${k}`, `${tag(m)}${L.lifetimeNet}`, palette[k][1], curves[k], (p) => p.lifetimeNet / 1000),
    lineOf(`w${k}`, `${tag(m)}${L.wealth}`, palette[k][2], curves[k], (p) => p.wealth / 1000),
  ]);
  const grouped = groups.map((g) => ({
    ...g,
    infos: g.inputs.flatMap((n) => infos.filter((i) => i.name === n)),
  }));
  const named = new Set(groups.flatMap((g) => g.inputs));
  const rest = infos.filter((i) => !named.has(i.name));
  if (rest.length > 0) grouped[grouped.length - 1].infos.push(...rest);
  const choices = [
    ...modules.map((m) => {
      const w = schemeWords(m);
      return { ids: [m.scheme.id], label: w.name, fallback: w.fallback };
    }),
    ...(modules.length > 1 ? [{ ids: modules.map((m) => m.scheme.id), label: t.both, fallback: false }] : []),
  ];
  const results = resultRows();
  const returns = returnRows();
  return (
    <div class="calc">
      <form class="calc-controls" onSubmit={(e) => e.preventDefault()} aria-label={t.inputs}>
        {modules.length > 1 && (
          <fieldset>
            <legend>{t.scheme}</legend>
            {choices.map((c) => (
              <label class="calc-check" key={c.ids.join("+")}>
                <input
                  type="radio"
                  name="calc-scheme"
                  value={c.ids.join("+")}
                  checked={c.ids.join("+") === shown.join("+")}
                  onChange={() => setShown(c.ids)}
                />{" "}
                <span lang={langOf(c.fallback)}>{c.label}</span>
                {c.fallback && <Untranslated />}
              </label>
            ))}
          </fieldset>
        )}
        {grouped
          .filter((g) => g.infos.length > 0)
          .map((g) => (
            <fieldset key={g.key}>
              <legend>{t.groups[g.key]}</legend>
              {g.infos
                .filter((i) => relevant(i.name, inp))
                .map((i) => (
                  <Control
                    key={i.name}
                    info={i}
                    value={inp[i.name]}
                    min={i.name === "startAge" ? earliest : i.min}
                    onChange={(v) => set(i.name, v)}
                  />
                ))}
            </fieldset>
          ))}
        <button type="button" class="link-button" onClick={() => setInp(defaultsOf(modules))}>
          {t.reset}
        </button>
      </form>
      <div class="calc-results">
        <p class="calc-note" role="note">
          {t.advice}
        </p>
        {both &&
          ms
            .filter((m) => m.scheme.comparisonNote)
            .map((m) => {
              const w = schemeWords(m);
              const notes = m.scheme.comparisonNotes.filter((n) => n.when(inp as never)).map(noteWords);
              const fallback = w.fallback || notes.some((n) => n.fallback);
              return (
                <p class="calc-note" role="note" key={`${m.scheme.id}-compare`} lang={langOf(fallback)}>
                  {[w.comparisonNote, ...notes.map((n) => n.text)].join(" ")}
                  {fallback && <Untranslated />}
                </p>
              );
            })}
        {ms.map((m, k) => {
          if (current[k].allowed) return null;
          const w = schemeWords(m);
          return (
            <p class="status status-error" key={m.scheme.id}>
              {tag(m)}
              {t.cannotStart(
                ageText(current[k].months, true),
                w.startRule,
                ageText(m.scheme.earliestStart(inp as never), true),
              )}
              {w.fallback && <Untranslated partly />}
            </p>
          );
        })}
        <h4>{t.startingAt(ageText(Number(inp.startAge), true))}</h4>
        {both ? (
          <>
            <Comparison ms={ms} points={current} rows={results} caption={t.pension} />
            <Comparison ms={ms} points={current} rows={returns} caption={t.returnTitle} />
          </>
        ) : (
          <>
            <dl class="figures" aria-live="polite">
              {results.map((r) => (
                <Stat key={r.label} label={r.label}>
                  {r.show(current[0])}
                </Stat>
              ))}
            </dl>
            <h4>{t.returnTitle}</h4>
            <dl class="figures">
              {returns.map((r) => (
                <Stat key={r.label} label={r.label}>
                  {r.show(current[0])}
                </Stat>
              ))}
            </dl>
          </>
        )}
        {ms.flatMap((m) =>
          m.scheme.notes
            .filter((n) => n.when(inp as never))
            .map((n) => {
              const w = noteWords(n);
              return (
                <p class="calc-note" role="note" key={`${m.scheme.id}-${n.text}`}>
                  {tag(m)}
                  <span lang={langOf(w.fallback)}>{w.text}</span>
                  {w.fallback && <Untranslated />}
                </p>
              );
            }),
        )}
        <p class="source">{t.basis}</p>
        <h4>{t.byStart}</h4>
        <div class="calc-charts">
          <div>
            <Legend lines={irrLines} />
            <LineChart lines={irrLines} decimals={2} unit={t.returnUnit} height={240} label={t.returnLabel} />
          </div>
          <div>
            <Legend lines={sumLines} />
            <LineChart lines={sumLines} decimals={0} unit={t.sumUnit} height={240} label={t.sumLabel} />
          </div>
        </div>
        <p class="source">{t.axis}</p>
        {ms.map((m) => (
          <HowComputed key={m.scheme.id} m={m} inp={inp} title={both ? schemeWords(m).shortName : undefined} />
        ))}
      </div>
    </div>
  );
}

/**
 * The calculator of a scheme, by its id (`grv` for the statutory pension, `baev` for the
 * Versorgungsanstalt), or of several to choose from and compare.
 */
export function PensionCalculator({ scheme, schemes }: { scheme: string; schemes?: string[] }) {
  const ids = schemes && schemes.length > 0 ? [scheme, ...schemes.filter((s) => s !== scheme)] : [scheme];
  const [ms, setMs] = useState<SchemeModule[] | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    const missing = ids.find((id) => !loaders[id]);
    if (missing) {
      setError(messages().calc.noScheme(missing));
      return;
    }
    Promise.all(ids.map((id) => loaders[id]())).then(setMs, (e) => setError(String(e)));
  }, [ids.join("+")]);
  if (error) return <p class="status status-error">{error}</p>;
  if (!ms) return <p class="status">{messages().calc.loading}</p>;
  return <Calculator modules={ms} />;
}
