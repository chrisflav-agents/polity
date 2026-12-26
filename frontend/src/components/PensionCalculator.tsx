import { useEffect, useMemo, useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { LineChart, type Line } from "./LineChart";
import { Figure as Stat } from "./Panels";

/**
 * The interactive pension calculator. Every number it shows comes from a scheme's generated model
 * (`src/models/*.gen.ts`, written by `lake exe polity gen-ts` from the Lean model): the component
 * only sets inputs, calls the scheme's functions and lays out what they return. A second scheme is
 * a second generated module with the same exports.
 */

type Value = number | boolean;
type Inputs = Record<string, Value>;
type Fn<T> = (inp: never, trace?: TraceStep[]) => T;

interface TraceStep {
  fn: string;
  name: string;
  value: number;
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
}

/** What every generated scheme module exports. */
export interface SchemeModule {
  defaultInputs: object;
  inputInfo: readonly InputInfo[];
  stepInfo: readonly { fn: string; name: string; description: string; unit: string; formula: string }[];
  paramInfo: readonly { name: string; value: number; unit: string; description: string; source: string; url: string }[];
  tableInfo: readonly { name: string; keys: readonly string[]; description: string; source: string; url: string }[];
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
    comparisonNotes: readonly { when: Fn<boolean>; text: string }[];
    /** Notes shown under the results when their function holds for the inputs. */
    notes: readonly { when: Fn<boolean>; text: string }[];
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

/** The groups the controls are shown in; an input not named here goes to the last. */
const groups: { title: string; inputs: string[] }[] = [
  { title: "You", inputs: ["birthYear", "female", "startAge", "giveUpPractice"] },
  { title: "Working life", inputs: ["earnings", "careerStart", "contributionYears", "creditedYears", "selfEmployed"] },
  { title: "Children", inputs: ["childrenBefore1992", "childrenSince1992", "childCredit"] },
  { title: "Spouse", inputs: ["married", "marriedBefore2002", "spouseBirthYear", "spouseFemale", "spousePension"] },
  { title: "Health insurance and tax", inputs: ["insurance", "topUp", "privatePremium", "churchTax", "churchRate"] },
  { title: "Assumptions", inputs: ["projection", "indexation", "pointGrowth", "inflation", "discount"] },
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

/** An age in months as years and months: `63 years 7 months`. */
export function ageText(months: number): string {
  const y = Math.floor(months / 12);
  const m = Math.round(months - 12 * y);
  return m === 0 ? `${y} years` : `${y} years ${m} month${m === 1 ? "" : "s"}`;
}

const euros = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 0)} €` : "–");
const percent = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 2)} %` : "none");
const age = (v: number) => (Number.isFinite(v) ? `${formatNumber(v, 0)}` : "after 101");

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
  // The description is shown under the control and read with it.
  const descId = info.description ? `${id}-desc` : undefined;
  const desc = info.description ? (
    <span class="calc-desc" id={descId}>
      {info.description}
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
          {info.label}
        </label>
        {desc}
      </div>
    );
  if (info.options.length > 0)
    return (
      <div class="calc-field">
        <label for={id}>{info.label}</label>
        <select
          id={id}
          value={String(value)}
          aria-describedby={descId}
          onChange={(e) => onChange(Number(e.currentTarget.value))}
        >
          {info.options.map((o) => (
            <option key={o.value} value={String(o.value)}>
              {o.label}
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
      : `${formatNumber(v, info.step < 1 ? (info.step < 0.1 ? 2 : 1) : 0)}${info.unit && info.unit !== "months" ? ` ${info.unit}` : ""}`;
  const set = (x: number) => {
    if (Number.isFinite(x)) onChange(Math.min(info.max, Math.max(min, x)));
  };
  return (
    <div class="calc-field">
      <label for={id}>
        {info.label}: <strong>{shown}</strong>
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
          aria-label={info.label}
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
    <ul class="legend" aria-label="Legend">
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
  return (
    <div class="calc-how">
      <button class="link-button" onClick={() => setOpen(!open)} aria-expanded={open}>
        {open ? `Hide how this is computed${what}` : `How this is computed${what}`}
      </button>
      {open && (
        <>
          <p class="source">
            Each step as the model names it, in the order it is computed for the inputs above. The functions are
            generated from the Lean model; the formulas are written in its model language.
          </p>
          <div class="table-wrap">
            <table>
              <thead>
                <tr>
                  <th scope="col">Step</th>
                  <th scope="col" class="num">
                    Value
                  </th>
                  <th scope="col">Formula</th>
                </tr>
              </thead>
              <tbody>
                {steps.map((s) => (
                  <tr key={`${s.fn}.${s.name}`}>
                    <th scope="row">
                      {s.description} <span class="muted">({s.fn})</span>
                    </th>
                    <td class="num">
                      {formatNumber(s.value, Math.abs(s.value) < 10 ? 4 : 2)}
                      {s.unit && s.unit !== "%" ? ` ${s.unit}` : s.unit}
                    </td>
                    <td>
                      <code>{s.formula}</code>
                    </td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
          <h4>Rules and tables</h4>
          <ul class="calc-sources">
            {m.paramInfo.map((p) => (
              <li key={p.name}>
                {p.description}: <strong>{formatNumber(p.value, p.value % 1 === 0 ? 0 : 4)}</strong>
                {p.unit} (<code>{p.name}</code>), <a href={p.url}>{p.source}</a>
              </li>
            ))}
            {m.tableInfo.map((t) => (
              <li key={t.name}>
                {t.description} (<code>{t.name}</code>, by {t.keys.join(" and ")}), <a href={t.url}>{t.source}</a>
              </li>
            ))}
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

/** The rows of the results, each a function of a scheme's results at a start. */
const resultRows: { label: string; show: (p: Point) => string }[] = [
  { label: "Gross pension a month", show: (p) => euros(p.gross) },
  { label: "Net, after health insurance and tax", show: (p) => euros(p.net) },
  { label: "Expected years of pension", show: (p) => formatNumber(p.years, 1) },
  { label: "Expected pensions, gross", show: (p) => euros(p.lifetime) },
  { label: "Expected pensions, net", show: (p) => euros(p.lifetimeNet) },
  { label: "Value today, gross", show: (p) => euros(p.wealth) },
];

const returnRows: { label: string; show: (p: Point) => string }[] = [
  { label: "Employee's half, gross", show: (p) => percent(p.irrEmployee) },
  { label: "Employee's half, after tax", show: (p) => percent(p.irrEmployeeNet) },
  { label: "Whole contribution, gross", show: (p) => percent(p.irrFull) },
  { label: "Whole contribution, after tax", show: (p) => percent(p.irrFullNet) },
  { label: "Pensions reach the employee's half by age", show: (p) => age(p.breakEvenEmployee) },
  { label: "Pensions reach the whole contribution by age", show: (p) => age(p.breakEvenFull) },
];

/** The results of several schemes side by side, a column each. */
function Comparison({
  ms,
  points,
  rows,
  caption,
}: {
  ms: SchemeModule[];
  points: Point[];
  rows: typeof resultRows;
  caption: string;
}) {
  return (
    <div class="table-wrap" aria-live="polite">
      <table class="calc-compare">
        <caption>{caption}</caption>
        <thead>
          <tr>
            <th scope="col" />
            {ms.map((m) => (
              <th scope="col" class="num" key={m.scheme.id}>
                {m.scheme.shortName}
              </th>
            ))}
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

function Calculator({ modules }: { modules: SchemeModule[] }) {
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
  const tag = (m: SchemeModule) => (both ? `${m.scheme.shortName}: ` : "");
  const irrLines = ms.flatMap((m, k) => [
    lineOf(`e${k}`, `${tag(m)}employee's half, gross`, palette[k][0], curves[k], (p) => p.irrEmployee),
    lineOf(`en${k}`, `${tag(m)}employee's half, after tax`, palette[k][1], curves[k], (p) => p.irrEmployeeNet),
    ...(both
      ? []
      : [
          lineOf(`f${k}`, "Whole contribution, gross", palette[k][2], curves[k], (p) => p.irrFull),
          lineOf(`fn${k}`, "Whole contribution, after tax", palette[k][3], curves[k], (p) => p.irrFullNet),
        ]),
  ]);
  const sumLines = ms.flatMap((m, k) => [
    lineOf(`g${k}`, `${tag(m)}expected pensions, gross`, palette[k][0], curves[k], (p) => p.lifetime / 1000),
    lineOf(`n${k}`, `${tag(m)}expected pensions, net`, palette[k][1], curves[k], (p) => p.lifetimeNet / 1000),
    lineOf(`w${k}`, `${tag(m)}value today, gross`, palette[k][2], curves[k], (p) => p.wealth / 1000),
  ]);
  const grouped = groups.map((g) => ({
    ...g,
    infos: g.inputs.flatMap((n) => infos.filter((i) => i.name === n)),
  }));
  const named = new Set(groups.flatMap((g) => g.inputs));
  const rest = infos.filter((i) => !named.has(i.name));
  if (rest.length > 0) grouped[grouped.length - 1].infos.push(...rest);
  const choices = [
    ...modules.map((m) => ({ ids: [m.scheme.id], label: m.scheme.name })),
    ...(modules.length > 1 ? [{ ids: modules.map((m) => m.scheme.id), label: "Both, side by side" }] : []),
  ];
  return (
    <div class="calc">
      <form class="calc-controls" onSubmit={(e) => e.preventDefault()} aria-label="Inputs">
        {modules.length > 1 && (
          <fieldset>
            <legend>Scheme</legend>
            {choices.map((c) => (
              <label class="calc-check" key={c.ids.join("+")}>
                <input
                  type="radio"
                  name="calc-scheme"
                  value={c.ids.join("+")}
                  checked={c.ids.join("+") === shown.join("+")}
                  onChange={() => setShown(c.ids)}
                />{" "}
                {c.label}
              </label>
            ))}
          </fieldset>
        )}
        {grouped
          .filter((g) => g.infos.length > 0)
          .map((g) => (
            <fieldset key={g.title}>
              <legend>{g.title}</legend>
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
          Reset to the defaults
        </button>
      </form>
      <div class="calc-results">
        <p class="calc-note" role="note">
          An illustration with a stylised working life, not advice for a person. A person's pension is set by the scheme
          from the insurance account: for the statutory pension the Renteninformation or Rentenauskunft of the Deutsche
          Rentenversicherung, for a professional scheme its yearly statement, is authoritative.
        </p>
        {both &&
          ms
            .filter((m) => m.scheme.comparisonNote)
            .map((m) => (
              <p class="calc-note" role="note" key={`${m.scheme.id}-compare`}>
                {[m.scheme.comparisonNote, ...m.scheme.comparisonNotes.filter((n) => n.when(inp as never)).map((n) => n.text)].join(" ")}
              </p>
            ))}
        {ms.map(
          (m, k) =>
            !current[k].allowed && (
              <p class="status status-error" key={m.scheme.id}>
                {tag(m)}The pension cannot start at {ageText(current[k].months)}: {m.scheme.startRule} For these inputs
                it can start from {ageText(m.scheme.earliestStart(inp as never))}.
              </p>
            ),
        )}
        <h4>Starting at {ageText(Number(inp.startAge))}</h4>
        {both ? (
          <>
            <Comparison ms={ms} points={current} rows={resultRows} caption="The pension" />
            <Comparison
              ms={ms}
              points={current}
              rows={returnRows}
              caption="Return on the contributions, real, a year"
            />
          </>
        ) : (
          <>
            <dl class="figures" aria-live="polite">
              {resultRows.map((r) => (
                <Stat key={r.label} label={r.label}>
                  {r.show(current[0])}
                </Stat>
              ))}
            </dl>
            <h4>Return on the contributions, real, a year</h4>
            <dl class="figures">
              {returnRows.map((r) => (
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
            .map((n) => (
              <p class="calc-note" role="note" key={`${m.scheme.id}-${n.text}`}>
                {tag(m)}
                {n.text}
              </p>
            )),
        )}
        <p class="source">
          In euros of 2026, without the legal rounding steps. Expected values for someone of this birth year and sex
          alive today, from the Destatis cohort life tables: the contributions already paid count as paid, so the return
          is that of someone who has lived to today, not what a cohort could expect when it started work. The value
          today is discounted at the real rate set below the assumptions. The break-even ages hold for someone who lives
          that long, undiscounted.
        </p>
        <h4>By the age the pension starts</h4>
        <div class="calc-charts">
          <div>
            <Legend lines={irrLines} />
            <LineChart
              lines={irrLines}
              decimals={2}
              unit="% a year, real"
              height={240}
              label="Internal rate of return by start age"
            />
          </div>
          <div>
            <Legend lines={sumLines} />
            <LineChart
              lines={sumLines}
              decimals={0}
              unit="thousand € of 2026"
              height={240}
              label="Expected pensions by start age"
            />
          </div>
        </div>
        <p class="source">Horizontal axis: age the pension starts, in years.</p>
        {ms.map((m) => (
          <HowComputed key={m.scheme.id} m={m} inp={inp} title={both ? m.scheme.shortName : undefined} />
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
      setError(`No calculator for the scheme ${missing}.`);
      return;
    }
    Promise.all(ids.map((id) => loaders[id]())).then(setMs, (e) => setError(String(e)));
  }, [ids.join("+")]);
  if (error) return <p class="status status-error">{error}</p>;
  if (!ms) return <p class="status">Loading the calculator…</p>;
  return <Calculator modules={ms} />;
}
