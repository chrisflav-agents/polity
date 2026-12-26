import { useState } from "preact/hooks";
import type { Figure, Model, SeriesUse, Trace } from "../api/client";
import { sourceUrl } from "../lib/config";
import { formatDate } from "../lib/format";
import { href } from "../lib/router";
import { DataTable } from "./DataTable";
import { figureData, toCsv } from "./FigureView";

type Tab = "data" | "sources" | "method";

const tabNames: Record<Tab, string> = { data: "Data", sources: "Sources", method: "Method" };

/** The series a trace read, from the page's table, grouped by indicator. */
function bySeries(trace: Trace, series: SeriesUse[]): { indicator: string; uses: SeriesUse[] }[] {
  const groups: { indicator: string; uses: SeriesUse[] }[] = [];
  for (const k of trace.sources) {
    const u = series.find((s) => s.country === k.country && s.indicator === k.indicator);
    if (!u) continue;
    const g = groups.find((g) => g.indicator === k.indicator);
    if (g) g.uses.push(u);
    else groups.push({ indicator: k.indicator, uses: [u] });
  }
  return groups;
}

export function Sources({ trace, series }: { trace: Trace; series: SeriesUse[] }) {
  const groups = bySeries(trace, series);
  if (groups.length === 0 && trace.references.length === 0)
    return <p class="muted">This figure reads no data: it is computed from the model alone.</p>;
  return (
    <>
      {groups.length > 0 && (
        <ul class="inspector-list">
          {groups.map(({ indicator, uses }) => {
            const first = uses[0];
            return (
              <li key={indicator}>
                <strong>{first.name}</strong> <span class="muted">({first.unit})</span>
                <br />
                {first.provenance.provider}, {first.provenance.label || first.provenance.dataset}(
                <a href={first.provenance.url}>query{uses.length > 1 ? ` for ${first.country}` : ""}</a>)
                {first.provenance.less && (
                  <>
                    {" "}
                    less {first.provenance.less.label} (<a href={first.provenance.less.url}>query</a>)
                  </>
                )}
                , fetched {formatDate(first.provenance.retrievedAt.slice(0, 10))}.
                <br />
                <span class="muted">{uses.length === 1 ? "Country" : `${uses.length} countries`}:</span>{" "}
                {uses.map((u, i) => (
                  <span key={u.country}>
                    {i > 0 && ", "}
                    <a href={href(["data", u.country, u.indicator])} title={`${u.first}–${u.last}`}>
                      {u.country}
                    </a>
                  </span>
                ))}
              </li>
            );
          })}
        </ul>
      )}
      {trace.references.length > 0 && (
        <>
          <h4>Published tables</h4>
          <ul class="inspector-list">
            {trace.references.map((r) => (
              <li key={r.url}>
                <a href={r.url}>{r.label}</a>
              </li>
            ))}
          </ul>
        </>
      )}
    </>
  );
}

export function Method({ trace, models, source }: { trace: Trace; models: Model[]; source: string }) {
  return (
    <>
      <ol class="steps">
        {trace.steps.map((s, i) => (
          <li key={i}>
            {s.description}
            {s.formula && (
              <div>
                <code class="formula">{s.formula}</code>
              </div>
            )}
            {s.model && (
              <div class="muted">
                Model: <a href={href(["models", s.model])}>{models.find((m) => m.id === s.model)?.name ?? s.model}</a>
              </div>
            )}
          </li>
        ))}
      </ol>
      {trace.notes.length > 0 && (
        <ul class="notes">
          {trace.notes.map((n, i) => (
            <li key={i}>{n}</li>
          ))}
        </ul>
      )}
      <p class="source">
        Code: <a href={sourceUrl(source)}>{source}</a>
      </p>
    </>
  );
}

/** What a figure is made of: its numbers, its sources and how it was computed. */
export function Inspector({
  name,
  figure,
  trace,
  source,
  series,
  models,
}: {
  name: string;
  figure: Figure;
  trace: Trace;
  source: string;
  series: SeriesUse[];
  models: Model[];
}) {
  const [tab, setTab] = useState<Tab | null>(null);
  const short = name.split(".").pop() ?? name;
  const data = figureData(figure);
  const download = () => {
    const blob = new Blob([toCsv(data.columns, data.rows)], { type: "text/csv" });
    const a = document.createElement("a");
    a.href = URL.createObjectURL(blob);
    a.download = `${short}.csv`;
    a.click();
    URL.revokeObjectURL(a.href);
  };
  return (
    <div class="inspector">
      <div class="inspector-tabs" role="tablist" aria-label={`About the figure ${figure.title}`}>
        {(Object.keys(tabNames) as Tab[]).map((t) => (
          <button key={t} role="tab" aria-selected={tab === t} onClick={() => setTab(tab === t ? null : t)}>
            {tabNames[t]}
            {t === "sources" && trace.sources.length > 0 && <span class="muted"> {trace.sources.length}</span>}
          </button>
        ))}
      </div>
      {tab && (
        <div class="inspector-body" role="tabpanel">
          {tab === "data" && (
            <>
              <DataTable columns={data.columns} rows={data.rows} decimals={figure.decimals} caption={figure.title} />
              <button class="link-button" onClick={download}>
                Download as CSV
              </button>
            </>
          )}
          {tab === "sources" && <Sources trace={trace} series={series} />}
          {tab === "method" && <Method trace={trace} models={models} source={source} />}
        </div>
      )}
    </div>
  );
}
