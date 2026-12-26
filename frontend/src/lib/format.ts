import type {
  Category,
  CrisisDomain,
  Indicator,
  Observation,
  Polarity,
  Reform,
  ReformStatus,
  TrendModel,
} from "../api/client";
import { getLocale, intlTag, messages, spaceBeforePercent, type Locale } from "../i18n";
import { en } from "../i18n/en";

/** A record whose values are read in the current language each time they are shown. */
function localised<K extends string>(keys: K[], name: (k: K) => string): Record<K, string> {
  const out = {} as Record<K, string>;
  for (const k of keys) Object.defineProperty(out, k, { get: () => name(k), enumerable: true });
  return out;
}

/** The names of the categories in the current language (read when shown). */
export const categoryNames: Record<Category, string> = localised(
  Object.keys(en.categories) as Category[],
  (c) => messages().categories[c],
);

export const categoryOrder: Category[] = [
  "economy",
  "income",
  "socialProtection",
  "labour",
  "prices",
  "housing",
  "publicFinance",
  "demography",
  "health",
  "education",
  "politics",
  "safety",
  "environment",
];

/** The domains of crises in their fixed order, each with its name and its categorical colour. */
export const crisisDomains: { readonly domain: CrisisDomain; readonly name: string; readonly color: string }[] = (
  [
    ["war", "--cat-1"],
    ["economy", "--cat-2"],
    ["pandemic", "--cat-3"],
    ["disaster", "--cat-4"],
    ["terror", "--cat-5"],
    ["refugees", "--cat-6"],
  ] as const
).map(([domain, color]) => ({
  domain,
  color,
  get name() {
    return messages().crisisDomains[domain];
  },
}));

/** Formatters by language and decimals: building an `Intl.NumberFormat` is slow. */
const formats = new Map<string, Intl.NumberFormat>();

function numberFormat(locale: Locale, options: Intl.NumberFormatOptions): Intl.NumberFormat {
  const key = `${locale} ${JSON.stringify(options)}`;
  let f = formats.get(key);
  if (!f) formats.set(key, (f = new Intl.NumberFormat(intlTag(locale), options)));
  return f;
}

/**
 * A number as the language writes it: `1,234.5` in English, `1.234,5` in German; from a million
 * on in compact notation (`1.2M`, `1,2 Mio.`).
 */
export function formatNumber(v: number, decimals: number, locale: Locale = getLocale()): string {
  if (Math.abs(v) >= 1e6) return numberFormat(locale, { notation: "compact", maximumFractionDigits: 1 }).format(v);
  return numberFormat(locale, { minimumFractionDigits: decimals, maximumFractionDigits: decimals }).format(v);
}

/**
 * Whether a number without a unit is a year (`1964`, `2026`): named as one (`birthYear`), or a
 * whole number from 1800 to 2200. A year is an identifier, not a quantity, and is written without
 * a thousands separator in every language.
 */
export function isYear(name: string, unit: string, v: number): boolean {
  if (unit.trim() !== "") return false;
  return /Year$/.test(name) || (Number.isInteger(v) && v >= 1800 && v <= 2200);
}

/** A year as every language writes it, its digits ungrouped: `1964`, not `1,964` or `1.964`. */
export function formatYear(v: number, locale: Locale = getLocale()): string {
  return numberFormat(locale, { useGrouping: false, maximumFractionDigits: 0 }).format(v);
}

/**
 * A unit as written after a number. The unit carries its own space where English wants one
 * (` points`, ` €`); German, as Duden and Destatis write it, also puts a (non-breaking) space
 * before `%`: `12.3%` but `12,3 %`.
 */
export function unitAfter(unit: string, locale: Locale = getLocale()): string {
  if (spaceBeforePercent(locale) && unit.startsWith("%")) return `\u00a0${unit}`;
  return unit;
}

/** A number with its unit: `12.3%`, `12,3 %`, `4.5 points`. */
export function formatQuantity(v: number, decimals: number, unit: string, locale: Locale = getLocale()): string {
  return `${formatNumber(v, decimals, locale)}${unitAfter(unit, locale)}`;
}

/** A change with its sign: `+1.2%`, `−0.4 pp`, `±0.0`; the suffix as in `formatQuantity`. */
export function formatSigned(v: number, decimals: number, suffix = "", locale: Locale = getLocale()): string {
  const s = formatNumber(Math.abs(v), decimals, locale);
  // The sign of the value as shown: −0.04 shown with one decimal is ±0.0, not −0.0.
  const shown = Number(v.toFixed(decimals));
  return `${shown > 0 ? "+" : shown < 0 ? "−" : "±"}${s}${unitAfter(suffix, locale)}`;
}

/** Whether a change of the indicator is expressed relative to the start (percent) or in points. */
export function relativeChange(i: Indicator): boolean {
  return i.measure === "level" || i.measure === "index";
}

/** The suffix of a change that is not relative: percentage points, points, or none for a balance. */
export function pointsUnit(i: Indicator): string {
  if (i.measure === "balance") return "";
  const u = messages().units;
  return i.unit.startsWith("%") ? u.percentagePoints : u.points;
}

export type Verdict = "better" | "worse" | "neutral";

export function verdict(polarity: Polarity, change: number): Verdict {
  if (polarity === "neutral" || change === 0) return "neutral";
  const up = change > 0;
  return up === (polarity === "higherIsBetter") ? "better" : "worse";
}

/** The annual values of observations: sub-annual periods are averaged per year. */
export function annual(obs: Observation[]): { year: number; value: number }[] {
  const byYear = new Map<number, number[]>();
  for (const o of obs) {
    const y = Number(o.period.slice(0, 4));
    byYear.set(y, [...(byYear.get(y) ?? []), o.value]);
  }
  return [...byYear.entries()]
    .sort((a, b) => a[0] - b[0])
    .map(([year, vs]) => ({ year, value: vs.reduce((a, b) => a + b, 0) / vs.length }));
}

/** The middle of a period in fractional years, as the API computes it. */
export function midpoint(period: string): number {
  const y = Number(period.slice(0, 4));
  const rest = period.slice(5);
  if (!rest) return y + 0.5;
  const n = Number(rest.replace(/^[SQ]/, ""));
  if (rest.startsWith("S")) return y + ((n - 1) * 6 + 3) / 12;
  if (rest.startsWith("Q")) return y + ((n - 1) * 3 + 1.5) / 12;
  return y + (n - 1 + 0.5) / 12;
}

export function fractionalYear(date: string): number {
  const [y, m = 1, d = 1] = date.split("-").map(Number);
  return y + (m - 1) / 12 + (d - 1) / 365;
}

/** A date (`2026-12-26`) as the language writes it: `26 December 2026`, `26. Dezember 2026`. */
export function formatDate(date: string, locale: Locale = getLocale()): string {
  return new Date(`${date}T00:00:00Z`).toLocaleDateString(intlTag(locale), {
    day: "numeric",
    month: "long",
    year: "numeric",
    timeZone: "UTC",
  });
}

/** The trend models, as named in the interface. */
export const trendNames: Record<TrendModel, string> = localised(
  Object.keys(en.trends) as TrendModel[],
  (t) => messages().trends[t],
);

/** Decimals for a change in the indicator's own unit: at least one, except for a balance of counts. */
export function changeDecimals(i: Indicator): number {
  return i.measure === "balance" ? i.decimals : Math.max(1, i.decimals);
}

export const statusNames: Record<ReformStatus, string> = localised(
  Object.keys(en.status) as ReformStatus[],
  (s) => messages().status[s],
);

/** Whether a reform has not taken effect yet, by its status or its date. */
export function upcoming(r: Reform): boolean {
  return r.status !== "inForce" || new Date(`${r.date}T00:00:00Z`).getTime() > Date.now();
}

/** Whether a reform's effects are still to be seen: upcoming, or with expectations on record. */
export function underWay(r: Reform): boolean {
  return upcoming(r) || r.expectations.length > 0;
}
