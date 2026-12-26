import { useState } from "preact/hooks";
import type { ComponentChildren } from "preact";
import type { SeriesView } from "../api/client";
import type { SourceLink } from "../api/client";
import { DataTable } from "./DataTable";
import { LineChart, lineColor } from "./LineChart";
import type { Line, Span } from "./LineChart";
import { annual, formatNumber, midpoint } from "../lib/format";
import { getLocale, messages } from "../i18n";

export const capitalise = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

export function valueIn(s: SeriesView | undefined, year: number): number | undefined {
  return s ? annual(s.observations).find((a) => a.year === year)?.value : undefined;
}

export function years(s: SeriesView): number[] {
  return annual(s.observations).map((a) => a.year);
}

/** A line without its points before `from` (fractional years). */
export function since(l: Line, from: number): Line {
  return { ...l, points: l.points.filter((p) => p.t >= from) };
}

export function toLine(s: SeriesView, name: string, color?: string, kind: Line["kind"] = "data"): Line {
  return {
    id: s.indicator,
    name,
    kind,
    color,
    points: s.observations.map((o) => ({ t: midpoint(o.period), v: o.value, period: o.period })),
  };
}

/** The periods in which a provider marks a break in any of the series. */
export function breaks(views: SeriesView[]): string[] {
  const ps = views.flatMap((v) => v.observations.filter((o) => o.flag?.includes("b")).map((o) => o.period));
  return [...new Set(ps)].sort();
}

export function Legend({ lines }: { lines: Line[] }) {
  return (
    <ul class="legend" aria-label={messages().source.legend}>
      {lines.map((l) => (
        <li key={l.id}>
          <i class={`swatch swatch-${l.kind}`} style={{ borderTopColor: lineColor(l) }} /> {l.name}
        </li>
      ))}
    </ul>
  );
}

/** What several labels have in common, up to a colon or a whole word: `Polls for the Bundestag`. */
function commonLabel(labels: string[]): string {
  let prefix = labels[0] ?? "";
  for (const l of labels) while (!l.startsWith(prefix)) prefix = prefix.slice(0, -1);
  if (labels.every((l) => l === prefix)) return prefix;
  const colon = prefix.lastIndexOf(":");
  return (colon > 0 ? prefix.slice(0, colon) : prefix.slice(0, prefix.lastIndexOf(" "))).trim();
}

/** One citation per dataset, however many of the series come from it. */
function sourcesOf(views: SeriesView[]): { provider: string; label: string; url: string; less: SourceLink | null }[] {
  const groups = new Map<string, SeriesView[]>();
  for (const v of views) {
    const k = `${v.provenance.provider} ${v.provenance.dataset}`;
    groups.set(k, [...(groups.get(k) ?? []), v]);
  }
  return [...groups.values()].map((g) => {
    const p = g[0].provenance;
    return {
      provider: p.provider,
      url: p.url,
      label: commonLabel(g.map((v) => v.provenance.label)) || p.dataset,
      less: p.less ?? null,
    };
  });
}

/** A chart of several series with its legend, sources, breaks and table. */
export function ChartPanel({
  title,
  intro,
  views,
  lines,
  decimals,
  children,
  directLabels,
  spans,
}: {
  title: string;
  intro: ComponentChildren;
  views: SeriesView[];
  lines: Line[];
  decimals: number;
  children?: ComponentChildren;
  /** Label every line at its end, even more than five. */
  directLabels?: boolean;
  /** Stretches of time to shade behind the lines. */
  spans?: Span[];
}) {
  const [showTable, setShowTable] = useState(false);
  const unit = views[0]?.unit ?? "";
  const periods = [...new Set(lines.flatMap((l) => l.points.map((p) => p.period)))].sort();
  const sources = sourcesOf(views);
  const marked = breaks(views);
  const t = messages().source;
  return (
    <section class="panel">
      <h2>{title}</h2>
      <p class="intro">{intro}</p>
      {children}
      <Legend lines={lines} />
      <LineChart
        lines={lines}
        decimals={decimals}
        unit={unit}
        height={320}
        label={`${title}, ${unit}`}
        directLabels={directLabels}
        spans={spans}
      />
      <p class="source">
        {t.source}{" "}
        {sources.map((p, k) => (
          <span key={p.url}>
            {k > 0 && "; "}
            {p.provider}, <a href={p.url}>{p.label}</a>
            {p.less && (
              <>
                {" "}
                {t.less} <a href={p.less.url}>{p.less.label}</a>
              </>
            )}
          </span>
        ))}
        .
      </p>
      {marked.length > 0 && <p class="source">{t.breaks(marked.join(", "))}</p>}
      <button class="link-button" onClick={() => setShowTable(!showTable)} aria-expanded={showTable}>
        {showTable ? t.hideNumbers : t.showNumbers}
      </button>
      {showTable && (
        <DataTable
          caption={`${title}, ${unit}`}
          columns={[messages().explorer.period, ...lines.map((l) => l.name)]}
          rows={periods.map((p) => [p, ...lines.map((l) => l.points.find((x) => x.period === p)?.v ?? null)])}
          decimals={decimals}
        />
      )}
    </section>
  );
}

export function Figure({ label, children }: { label: string; children: ComponentChildren }) {
  return (
    <div>
      <dt>{label}</dt>
      <dd>{children}</dd>
    </div>
  );
}

/** An amount in euros: `€1,234` in English, `1.234 €` in German. */
export const euros = (v: number | undefined) =>
  v === undefined ? "–" : getLocale() === "en" ? `€${formatNumber(v, 0)}` : `${formatNumber(v, 0)}\u00a0€`;

export function Loading({ state, message }: { state: "loading" | "error"; message?: string }) {
  return state === "loading" ? (
    <p class="status">{messages().app.loading}</p>
  ) : (
    <p class="status status-error">{message}</p>
  );
}
