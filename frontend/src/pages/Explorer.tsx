import { useState } from "preact/hooks";
import { site } from "../api/client";
import type { CountryOverview, Indicator } from "../api/client";
import { DataTable } from "../components/DataTable";
import { LineChart } from "../components/LineChart";
import { categoryNames, categoryOrder, fractionalYear, midpoint } from "../lib/format";
import { href, setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";
import { Untranslated } from "../components/Untranslated";
import { getLocale, isFallback, messages, sourceLocale } from "../i18n";

interface View {
  value: string;
  label: string;
}

/** The transforms that make sense for an indicator. */
function viewsFor(i: Indicator): View[] {
  const t = messages().explorer.views;
  const views: View[] = [{ value: "", label: t.published }];
  if (i.nominal) views.push({ value: "real", label: t.real });
  if (i.measure === "level" || i.measure === "index") {
    views.push({ value: "pct", label: t.pct });
    views.push({ value: "index:2015", label: t.index });
    if (i.nominal) views.push({ value: "real,index:2015", label: t.realIndex });
  } else {
    views.push({ value: "diff", label: t.diff });
  }
  return views;
}

function ranges() {
  const t = messages().explorer.ranges;
  return [
    { value: "", label: t.all },
    { value: "1991", label: t.since1991 },
    { value: "2000", label: t.since2000 },
    { value: "last10", label: t.last10 },
  ];
}

/**
 * The unit of a view of a series in the current language. The series files are the same in every
 * language and give it in English (`EUR per year, prices of 2025`); the catalog has the
 * indicator's own unit in the language, and the view adds to it.
 */
export function viewUnit(unit: string, indicator: Indicator, transform: string): string {
  if (getLocale() === sourceLocale) return unit;
  const t = messages().explorer.units;
  const year = (re: RegExp) => unit.match(re)?.[1] ?? "";
  const steps = transform.split(",").filter(Boolean);
  let out = indicator.unit;
  for (const s of steps) {
    if (s === "real") out = t.real(out, year(/prices of (\d{4})/));
    else if (s === "pct") out = t.pct;
    else if (s === "diff") out = t.diff(out);
    else if (s.startsWith("index:")) out = t.index(s.slice(6));
    else return unit;
  }
  return out;
}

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
  const t = messages().explorer;
  const src = messages().source;
  const untranslated = isFallback(indicator);
  const series = useAsync(() => site.series(country, indicator.id, transform), [country, indicator.id, transform]);

  const go = (id: string, p: Record<string, string>) => {
    window.location.hash = href(["data", country, id], { transform, range, reforms: allReforms ? "all" : "", ...p });
  };
  const set = (p: Record<string, string>) =>
    setParams(["data", country, indicator.id], { transform, range, reforms: allReforms ? "all" : "", ...p });

  return (
    <>
      <header class="page-head" lang={untranslated ? sourceLocale : undefined}>
        <h1>
          {indicator.name}
          {untranslated && <Untranslated />}
        </h1>
        <p class="lede">{indicator.description}</p>
      </header>
      <div class="controls" role="group" aria-label={t.options}>
        <label>
          {t.indicator}
          <select value={indicator.id} onChange={(e) => go((e.target as HTMLSelectElement).value, { transform: "" })}>
            {categoryOrder.map((c) => {
              const inCat = available.filter((i) => i.category === c);
              return inCat.length ? (
                <optgroup key={c} label={categoryNames[c]}>
                  {inCat.map((i) => (
                    <option key={i.id} value={i.id} lang={isFallback(i) ? sourceLocale : undefined}>
                      {i.name}
                    </option>
                  ))}
                </optgroup>
              ) : null;
            })}
          </select>
        </label>
        <label>
          {t.show}
          <select value={transform} onChange={(e) => set({ transform: (e.target as HTMLSelectElement).value })}>
            {views.map((v) => (
              <option key={v.value} value={v.value}>
                {v.label}
              </option>
            ))}
          </select>
        </label>
        <div class="segmented" role="radiogroup" aria-label={t.years}>
          {ranges().map((r) => (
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
          {t.allReforms}
        </label>
      </div>

      {series.state === "loading" && <p class="status">{t.loading}</p>}
      {series.state === "error" && <p class="status status-error">{series.message}</p>}
      {series.state === "ready" &&
        (() => {
          const s = series.value;
          const unit = viewUnit(s.unit, indicator, transform);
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
                unit={unit}
                height={360}
                label={t.chartLabel(
                  indicator.name,
                  unit,
                  shown[0]?.period ?? "",
                  shown[shown.length - 1]?.period ?? "",
                )}
              />
              <p class="source">
                {src.source} {s.provenance.provider},{" "}
                <a href={s.provenance.url}>{s.provenance.label || s.provenance.dataset}</a>
                {s.provenance.updated && <> {src.updated(s.provenance.updated.slice(0, 10))}</>}
                {s.provenance.less && (
                  <>
                    {" "}
                    {src.less} <a href={s.provenance.less.url}>{s.provenance.less.label}</a>
                    {s.provenance.less.updated && <> {src.updated(s.provenance.less.updated.slice(0, 10))}</>}
                  </>
                )}
                {t.markers}
              </p>
              {(() => {
                const breaks = shown.filter((p) =>
                  s.observations.find((o) => o.period === p.period)?.flag?.includes("b"),
                );
                return breaks.length ? <p class="source">{t.breaks(breaks.map((b) => b.period).join(", "))}</p> : null;
              })()}
              <button class="link-button" onClick={() => setShowTable(!showTable)} aria-expanded={showTable}>
                {showTable ? src.hideNumbers : src.showNumbers}
              </button>
              {showTable && (
                <DataTable
                  caption={`${indicator.name}, ${unit}`}
                  columns={[t.period, unit, t.flag]}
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
