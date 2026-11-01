import { api } from "../api/client";
import type { CountryOverview, Evaluation, Indicator, TrendModel } from "../api/client";
import { LineChart } from "../components/LineChart";
import type { Line } from "../components/LineChart";
import { ReformRail } from "../components/ReformRail";
import { formatDate, formatNumber, formatSigned, fractionalYear, changeDecimals, trendNames } from "../lib/format";
import { href, setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

const windows = [4, 6, 8, 10, 12];

const models: TrendModel[] = ["linear", "exponential", "level"];

/** What the dashed line is, in the legend. */
const trendLegend: Record<TrendModel, string> = {
  linear: "Straight-line trend before, extended",
  exponential: "Growth trend before, extended",
  level: "Mean before the reform",
};

function headline(e: Evaluation, i: Indicator): string {
  if (!e.preTrend) return "Too few observations before the reform to fit a trend.";
  if (e.postCount === 0) return "No observations after the reform yet.";
  const unitSuffix = e.unit.startsWith("%") ? " percentage points" : ` (${e.unit})`;
  const gap = e.meanGap ?? 0;
  const dir = gap > 0 ? "above" : "below";
  const n = e.pre?.n ?? 0;
  const reference =
    e.model === "level"
      ? `the mean of the ${n} observations before it`
      : `the ${e.model === "linear" ? "straight-line" : "growth"} trend of the ${n} observations before it`;
  return (
    `After the reform, ${i.name.toLowerCase()} was on average ${formatNumber(Math.abs(gap), changeDecimals(i))}` +
    `${unitSuffix} ${dir} ${reference}. ` +
    `${e.outsideBand} of ${e.postCount} observations after it lie outside the range ` +
    `${e.model === "level" ? "that mean" : "that trend"} makes likely.`
  );
}

/** How fast the series moved before and after, in the terms of the model. */
function rates(e: Evaluation, i: Indicator): [string, string][] {
  if (e.model === "level") {
    const mean = (v: number | undefined) => (v !== undefined ? formatNumber(v, i.decimals) : "–");
    return [
      ["Mean before", mean(e.pre?.mean)],
      ["Mean after", mean(e.post?.mean)],
    ];
  }
  const rate = (v: number | undefined) =>
    v === undefined ? "–" : e.model === "exponential" ? formatSigned(v, 1, "%") : formatSigned(v, changeDecimals(i));
  const what = e.model === "exponential" ? "Growth" : "Trend";
  return [
    [`${what} before, per year`, rate(e.preTrend?.perYear)],
    [`${what} after, per year`, rate(e.postTrend?.perYear)],
  ];
}

function EvaluationView({ e, indicator, data }: { e: Evaluation; indicator: Indicator; data: CountryOverview }) {
  const country = data.country.code;
  const actual = e.points.map((p) => ({ t: p.t, v: p.actual, period: p.period }));
  const trend = e.points.filter((p) => p.trend !== null).map((p) => ({ t: p.t, v: p.trend!, period: p.period }));
  const lines: Line[] = [{ id: "actual", name: "Observed", points: actual, kind: "data" }];
  if (trend.length) {
    lines.push({
      id: "trend",
      name: e.model === "level" ? "Mean before" : "Earlier trend",
      points: trend,
      kind: "trend",
    });
  }
  const bandPoints = e.points
    .filter((p) => p.lower !== null && p.upper !== null)
    .map((p) => ({ t: p.t, lo: p.lower!, hi: p.upper! }));
  const reform = data.reforms.find((r) => r.id === e.reform)!;
  const others = data.reforms.filter((r) => e.overlapping.includes(r.id));
  return (
    <section class="panel evaluation">
      <h2>
        <a href={href([country, "explore", indicator.id], { transform: e.transforms })}>{indicator.name}</a>
      </h2>
      <p class="model muted">
        {e.model === e.suggested
          ? `Trend: ${trendNames[e.model].toLowerCase()}, the one that suits this series.`
          : `Trend: ${trendNames[e.model].toLowerCase()}. This series suits a ${trendNames[e.suggested].toLowerCase()} better.`}
      </p>
      <p class="finding">{headline(e, indicator)}</p>
      <ul class="legend" aria-label="Legend">
        <li>
          <i class="swatch swatch-data" /> Observed
        </li>
        {trend.length > 0 && (
          <li>
            <i class="swatch swatch-trend" /> {trendLegend[e.model]}
          </li>
        )}
        {bandPoints.length > 0 && (
          <li>
            <i class="swatch swatch-band" /> 95% range {e.model === "level" ? "around the mean" : "of the trend"}
          </li>
        )}
      </ul>
      <LineChart
        lines={lines}
        band={bandPoints.length ? { name: "95% range", points: bandPoints } : undefined}
        markers={[
          {
            id: reform.id,
            t: e.effectiveAt,
            title: reform.title,
            href: href([country, "reforms", reform.id]),
            emphasis: true,
          },
          ...others.map((r) => ({
            id: r.id,
            t: fractionalYear(r.date),
            title: `${r.title}, ${r.date.slice(0, 4)}`,
            href: href([country, "reforms", r.id]),
          })),
        ]}
        decimals={indicator.decimals}
        unit={e.unit}
        height={300}
        xDomain={[Math.floor(e.effectiveAt - e.window), Math.ceil(e.effectiveAt + e.window)]}
        label={`${indicator.name} around ${reform.title}: observed values and the earlier trend`}
      />
      <dl class="figures">
        <div>
          <dt>{e.model === "level" ? "Gap to the mean before" : "Mean gap to trend"}</dt>
          <dd>{e.meanGap !== null ? formatSigned(e.meanGap, changeDecimals(indicator)) : "–"}</dd>
        </div>
        {e.model !== "level" && (
          <div>
            <dt>Relative to trend</dt>
            <dd>{e.meanGapPct !== null ? formatSigned(e.meanGapPct, 1, "%") : "–"}</dd>
          </div>
        )}
        {rates(e, indicator).map(([label, value]) => (
          <div key={label}>
            <dt>{label}</dt>
            <dd>{value}</dd>
          </div>
        ))}
        {e.model !== "level" && (
          <div>
            <dt>Fit before (R²)</dt>
            <dd>{e.preTrend ? formatNumber(e.preTrend.fit.r2, 2) : "–"}</dd>
          </div>
        )}
      </dl>
      {(e.notes.length > 0 || others.length > 0) && (
        <ul class="notes">
          {e.notes.map((n) => (
            <li key={n}>{n}</li>
          ))}
          {others.length > 0 && (
            <li>
              Also in the window and aimed at this indicator:{" "}
              {others.map((r, k) => (
                <span key={r.id}>
                  {k > 0 && ", "}
                  <a href={href([country, "reforms", r.id])}>{r.title}</a> ({r.date.slice(0, 4)})
                </span>
              ))}
              .
            </li>
          )}
        </ul>
      )}
    </section>
  );
}

export function ReformPage({
  data,
  indicators,
  reformId,
  params,
}: {
  data: CountryOverview;
  indicators: Indicator[];
  reformId: string;
  params: URLSearchParams;
}) {
  const country = data.country.code;
  const span = Number(params.get("window")) || 8;
  const asked = params.get("model");
  const model = models.find((m) => m === asked);
  const detail = useAsync(() => api.reform(country, reformId, span, model), [country, reformId, span, model]);
  const byId = new Map(indicators.map((i) => [i.id, i]));
  const thisYear = new Date().getFullYear();
  if (detail.state === "loading") return <p class="status">Loading the evaluation…</p>;
  if (detail.state === "error") return <p class="status status-error">{detail.message}</p>;
  const { reform, evaluations, missing } = detail.value;
  return (
    <>
      <header class="page-head">
        <p class="crumb">
          <a href={href([country, "reforms"])}>Reforms and events</a>
        </p>
        <h1>{reform.title}</h1>
        <p class="native">
          {reform.nativeTitle}, in effect from <time dateTime={reform.date}>{formatDate(reform.date)}</time>
        </p>
        <p class="lede">{reform.summary}</p>
        {reform.links.length > 0 && (
          <p class="links">
            {reform.links.map((l, k) => (
              <span key={l.url}>
                {k > 0 && ", "}
                <a href={l.url}>{l.label}</a>
              </span>
            ))}
          </p>
        )}
      </header>
      <ReformRail reforms={data.reforms} country={country} from={1985} to={thisYear + 1} current={reform.id} />
      <div class="controls">
        <span class="control-label" id="window-label">
          Years on each side
        </span>
        <div class="segmented" role="radiogroup" aria-labelledby="window-label">
          {windows.map((w) => (
            <button
              key={w}
              role="radio"
              aria-checked={w === span}
              onClick={() => setParams([country, "reforms", reform.id], { window: w, model })}
            >
              {w}
            </button>
          ))}
        </div>
        <label>
          Trend
          <select
            value={model ?? ""}
            onChange={(ev) =>
              setParams([country, "reforms", reform.id], {
                window: span,
                model: (ev.target as HTMLSelectElement).value,
              })
            }
          >
            <option value="">The one that suits each series</option>
            {models.map((m) => (
              <option key={m} value={m}>
                {trendNames[m]}
              </option>
            ))}
          </select>
        </label>
      </div>
      <p class="caveat">
        Each chart extends the trend of the years before the reform and compares it with what was observed. Amounts and
        prices are extended at their earlier rate of growth, shares along a straight line, and rates and balances are
        compared with their earlier mean. Choose another trend to see whether a finding depends on that choice. A gap
        shows that the series changed course, not why: recessions, other reforms and changes in how the data are
        collected can all produce one. Amounts in euros are compared in today's prices.
      </p>
      {evaluations.map((e) => {
        const i = byId.get(e.indicator);
        return i ? <EvaluationView key={e.indicator} e={e} indicator={i} data={data} /> : null;
      })}
      {missing.length > 0 && (
        <p class="status">
          No data yet for{" "}
          {missing
            .map((m) => byId.get(m)?.name ?? m)
            .join(", ")
            .toLowerCase()}
          .
        </p>
      )}
    </>
  );
}
