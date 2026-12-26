import { useState } from "preact/hooks";
import { site } from "../api/client";
import type { CountryOverview, Indicator } from "../api/client";
import { DataTable } from "../components/DataTable";
import { LineChart } from "../components/LineChart";
import { categoryNames, categoryOrder, fractionalYear, midpoint } from "../lib/format";
import { href, setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

interface View {
  value: string;
  label: string;
}

/** The transforms that make sense for an indicator. */
function viewsFor(i: Indicator): View[] {
  const views: View[] = [{ value: "", label: "As published" }];
  if (i.nominal) views.push({ value: "real", label: "In today's prices" });
  if (i.measure === "level" || i.measure === "index") {
    views.push({ value: "pct", label: "Change from the year before, %" });
    views.push({ value: "index:2015", label: "Index, 2015 = 100" });
    if (i.nominal) views.push({ value: "real,index:2015", label: "Index after inflation, 2015 = 100" });
  } else {
    views.push({ value: "diff", label: "Change from the year before, points" });
  }
  return views;
}

const ranges = [
  { value: "", label: "All years" },
  { value: "1991", label: "Since 1991" },
  { value: "2000", label: "Since 2000" },
  { value: "last10", label: "Last 10 years" },
];

export function Explorer({
  data,
  indicators,
  indicatorId,
  params,
}: {
  data: CountryOverview;
  indicators: Indicator[];
  indicatorId: string;
  params: URLSearchParams;
}) {
  const country = data.country.code;
  const available = indicators.filter((i) => data.series.some((s) => s.indicator === i.id));
  const indicator = available.find((i) => i.id === indicatorId) ?? available[0];
  const views = viewsFor(indicator);
  const transform = views.some((v) => v.value === params.get("transform")) ? params.get("transform")! : "";
  const range = params.get("range") ?? "";
  const allReforms = params.get("reforms") === "all";
  const [showTable, setShowTable] = useState(false);
  const series = useAsync(() => site.series(country, indicator.id, transform), [country, indicator.id, transform]);

  const go = (id: string, p: Record<string, string>) => {
    window.location.hash = href(["data", country, id], { transform, range, reforms: allReforms ? "all" : "", ...p });
  };
  const set = (p: Record<string, string>) =>
    setParams(["data", country, indicator.id], { transform, range, reforms: allReforms ? "all" : "", ...p });

  return (
    <>
      <header class="page-head">
        <h1>{indicator.name}</h1>
        <p class="lede">{indicator.description}</p>
      </header>
      <div class="controls" role="group" aria-label="Chart options">
        <label>
          Indicator
          <select value={indicator.id} onChange={(e) => go((e.target as HTMLSelectElement).value, { transform: "" })}>
            {categoryOrder.map((c) => {
              const inCat = available.filter((i) => i.category === c);
              return inCat.length ? (
                <optgroup key={c} label={categoryNames[c]}>
                  {inCat.map((i) => (
                    <option key={i.id} value={i.id}>
                      {i.name}
                    </option>
                  ))}
                </optgroup>
              ) : null;
            })}
          </select>
        </label>
        <label>
          Show
          <select value={transform} onChange={(e) => set({ transform: (e.target as HTMLSelectElement).value })}>
            {views.map((v) => (
              <option key={v.value} value={v.value}>
                {v.label}
              </option>
            ))}
          </select>
        </label>
        <div class="segmented" role="radiogroup" aria-label="Years">
          {ranges.map((r) => (
            <button key={r.value} role="radio" aria-checked={range === r.value} onClick={() => set({ range: r.value })}>
              {r.label}
            </button>
          ))}
        </div>
        <label class="check">
          <input
            type="checkbox"
            checked={allReforms}
            onChange={(e) => set({ reforms: (e.target as HTMLInputElement).checked ? "all" : "" })}
          />
          All reforms, not only those aimed at this indicator
        </label>
      </div>

      {series.state === "loading" && <p class="status">Loading the series…</p>}
      {series.state === "error" && <p class="status status-error">{series.message}</p>}
      {series.state === "ready" &&
        (() => {
          const s = series.value;
          const points = s.observations.map((o) => ({ t: midpoint(o.period), v: o.value, period: o.period }));
          const lastT = points.length ? points[points.length - 1].t : 0;
          const from = range === "last10" ? lastT - 10.5 : range ? Number(range) : -Infinity;
          const shown = points.filter((p) => p.t >= from);
          const reforms = data.reforms.filter((r) => allReforms || r.indicators.includes(indicator.id));
          const markers = reforms.map((r) => ({
            id: r.id,
            t: fractionalYear(r.date),
            title: `${r.title}, ${r.date.slice(0, 4)}`,
            href: href(["analyses", `reform-${r.id}`]),
          }));
          const decimals = transform && transform !== "real" ? 1 : indicator.decimals;
          return (
            <section class="panel">
              <LineChart
                lines={[{ id: "series", name: indicator.name, points: shown, kind: "data" }]}
                markers={markers}
                decimals={decimals}
                unit={s.unit}
                height={360}
                label={`${indicator.name}, ${s.unit}, ${shown[0]?.period ?? ""} to ${shown[shown.length - 1]?.period ?? ""}`}
              />
              <p class="source">
                Source: {s.provenance.provider},{" "}
                <a href={s.provenance.url}>{s.provenance.label || s.provenance.dataset}</a>
                {s.provenance.updated && <> (updated {s.provenance.updated.slice(0, 10)})</>}
                {s.provenance.less && (
                  <>
                    {" "}
                    less <a href={s.provenance.less.url}>{s.provenance.less.label}</a>
                    {s.provenance.less.updated && <> (updated {s.provenance.less.updated.slice(0, 10)})</>}
                  </>
                )}
                . Circles above the chart mark reforms; select one to see how the series moved around it.
              </p>
              {(() => {
                const breaks = shown.filter((p) =>
                  s.observations.find((o) => o.period === p.period)?.flag?.includes("b"),
                );
                return breaks.length ? (
                  <p class="source">
                    The provider marks a break in the series in {breaks.map((b) => b.period).join(", ")}: values on
                    either side were collected or defined differently.
                  </p>
                ) : null;
              })()}
              <button class="link-button" onClick={() => setShowTable(!showTable)} aria-expanded={showTable}>
                {showTable ? "Hide the numbers" : "Show the numbers"}
              </button>
              {showTable && (
                <DataTable
                  caption={`${indicator.name}, ${s.unit}`}
                  columns={["Period", s.unit, "Flag"]}
                  rows={shown.map((p) => [
                    p.period,
                    p.v,
                    s.observations.find((o) => o.period === p.period)?.flag ?? null,
                  ])}
                  decimals={decimals}
                />
              )}
            </section>
          );
        })()}
    </>
  );
}
