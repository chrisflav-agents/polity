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

export const categoryNames: Record<Category, string> = {
  economy: "Economy",
  prices: "Prices",
  labour: "Work",
  income: "Income and poverty",
  socialProtection: "Social protection",
  publicFinance: "Public finances",
  demography: "Population",
  health: "Health",
  housing: "Housing",
  environment: "Environment",
  education: "Education and access",
  politics: "Democracy and politics",
  safety: "Crime and safety",
};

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
export const crisisDomains: { domain: CrisisDomain; name: string; color: string }[] = [
  { domain: "war", name: "War and military threat", color: "--cat-1" },
  { domain: "economy", name: "Economic crisis", color: "--cat-2" },
  { domain: "pandemic", name: "Pandemic", color: "--cat-3" },
  { domain: "disaster", name: "Disaster", color: "--cat-4" },
  { domain: "terror", name: "Terrorism", color: "--cat-5" },
  { domain: "refugees", name: "Refugee movement", color: "--cat-6" },
];

export function formatNumber(v: number, decimals: number): string {
  if (Math.abs(v) >= 1e6) {
    return new Intl.NumberFormat("en-GB", { notation: "compact", maximumFractionDigits: 1 }).format(v);
  }
  return new Intl.NumberFormat("en-GB", { minimumFractionDigits: decimals, maximumFractionDigits: decimals }).format(v);
}

export function formatSigned(v: number, decimals: number, suffix = ""): string {
  const s = formatNumber(Math.abs(v), decimals);
  // The sign of the value as shown: −0.04 shown with one decimal is ±0.0, not −0.0.
  const shown = Number(v.toFixed(decimals));
  return `${shown > 0 ? "+" : shown < 0 ? "−" : "±"}${s}${suffix}`;
}

/** Whether a change of the indicator is expressed relative to the start (percent) or in points. */
export function relativeChange(i: Indicator): boolean {
  return i.measure === "level" || i.measure === "index";
}

/** The suffix of a change that is not relative: percentage points, points, or none for a balance. */
export function pointsUnit(i: Indicator): string {
  if (i.measure === "balance") return "";
  return i.unit.startsWith("%") ? " pp" : " pts";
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

export function formatDate(date: string): string {
  return new Date(`${date}T00:00:00Z`).toLocaleDateString("en-GB", {
    day: "numeric",
    month: "long",
    year: "numeric",
    timeZone: "UTC",
  });
}

/** The trend models, as named in the interface. */
export const trendNames: Record<TrendModel, string> = {
  linear: "Straight line",
  exponential: "Steady growth",
  level: "Flat line",
};

/** Decimals for a change in the indicator's own unit: at least one, except for a balance of counts. */
export function changeDecimals(i: Indicator): number {
  return i.measure === "balance" ? i.decimals : Math.max(1, i.decimals);
}

export const statusNames: Record<ReformStatus, string> = {
  proposed: "Proposed",
  inParliament: "In parliament",
  enacted: "Passed, not yet in effect",
  inForce: "In force",
};

/** Whether a reform has not taken effect yet, by its status or its date. */
export function upcoming(r: Reform): boolean {
  return r.status !== "inForce" || new Date(`${r.date}T00:00:00Z`).getTime() > Date.now();
}

/** Whether a reform's effects are still to be seen: upcoming, or with expectations on record. */
export function underWay(r: Reform): boolean {
  return upcoming(r) || r.expectations.length > 0;
}
