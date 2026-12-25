import { api } from "../api/client";
import type { Comparison, CountryOverview, Direction, Evaluation, Indicator, Reform, TrendModel } from "../api/client";
import { LineChart } from "../components/LineChart";
import type { Line } from "../components/LineChart";
import { ReformRail } from "../components/ReformRail";
import {
  crisisDomains,
  formatDate,
  formatNumber,
  formatSigned,
  fractionalYear,
  changeDecimals,
  statusNames,
  trendNames,
  upcoming,
} from "../lib/format";
import { href, setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

const windows = [4, 6, 8, 10, 12];

const models: TrendModel[] = ["linear", "exponential", "level"];

/** What the dashed line is, in the legend. */
const trendLegend: Record<TrendModel, string> = {
  linear: "Straight-line trend before the reform, carried forward",
  exponential: "Growth trend before the reform, carried forward",
  level: "Average before the reform",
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
      ? `the average of the ${n} observations before it`
      : `the ${e.model === "linear" ? "straight-line" : "growth"} trend of the ${n} observations before it`;
  return (
    `After the reform, ${i.name.toLowerCase()} was on average ${formatNumber(Math.abs(gap), changeDecimals(i))}` +
    `${unitSuffix} ${dir} ${reference}. ` +
    `${e.outsideBand} of ${e.postCount} observations since then fall outside the range ` +
    `${e.model === "level" ? "that average" : "that trend"} makes likely.`
  );
}

/** How fast the series moved before and after, in the terms of the model. */
function rates(e: Evaluation, i: Indicator): [string, string][] {
  if (e.model === "level") {
    const mean = (v: number | undefined) => (v !== undefined ? formatNumber(v, i.decimals) : "–");
    return [
      ["Average before", mean(e.pre?.mean)],
      ["Average after", mean(e.post?.mean)],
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

/** A comparison presented as an indicator, for the evaluation view. */
function comparisonIndicator(c: Comparison, e: Evaluation): Indicator {
  return {
    id: c.id,
    name: c.label,
    description: c.description,
    category: "income",
    unit: e.unit,
    measure: "share",
    decimals: 1,
    polarity: "neutral",
    nominal: false,
    bounded: false,
    trend: null,
    merge: false,
    family: null,
    group: null,
    sources: [],
  };
}

const directionWords: Record<Direction, [string, string]> = {
  up: ["▲", "Up"],
  down: ["▼", "Down"],
  unclear: ["◆", "Disputed"],
};

/** What the data say so far about one expectation. */
function soFar(x: { direction: Direction }, e: Evaluation | undefined): string {
  if (!e) return "No data for this indicator yet.";
  const last = e.points[e.points.length - 1]?.period;
  if (e.postCount === 0) return `Waiting for data after the reform; the latest is from ${last ?? "–"}.`;
  const outside = `${e.outsideBand} of ${e.postCount} observations outside the range of the trend`;
  if (e.outsideBand === 0 || e.meanGap === null) return `Not clearly off the trend yet (${outside}).`;
  const moved = e.meanGap > 0 ? "up" : "down";
  if (x.direction === "unclear") return `Moved ${moved} from the trend (${outside}).`;
  return x.direction === moved
    ? `As expected so far (${outside}).`
    : `The opposite of what was expected, so far (${outside}).`;
}

function Expectations({
  reform,
  evaluations,
  byId,
}: {
  reform: Reform;
  evaluations: Evaluation[];
  byId: Map<string, Indicator>;
}) {
  const name = (id: string) => byId.get(id)?.name ?? reform.comparisons.find((c) => c.id === id)?.label ?? id;
  const year = Number(reform.date.slice(0, 4));
  return (
    <section class="panel">
      <h2>What is expected</h2>
      <p class="intro">
        Each was written down, with who expects it, before the data could show it, and is checked against the trend as
        new data come in.
      </p>
      <div class="table-wrap">
        <table class="expectations">
          <thead>
            <tr>
              <th scope="col">Indicator</th>
              <th scope="col">Expected</th>
              <th scope="col">By</th>
              <th scope="col">Who says so</th>
              <th scope="col">So far</th>
            </tr>
          </thead>
          <tbody>
            {reform.expectations.map((x) => {
              const [arrow, word] = directionWords[x.direction];
              return (
                <tr key={x.indicator}>
                  <td>{name(x.indicator)}</td>
                  <td>
                    <span aria-hidden="true">{arrow}</span> {word}
                    {x.size && <>, {x.size}</>}
                  </td>
                  <td>{year + x.horizon}</td>
                  <td>
                    {x.claim}
                    {x.source && (
                      <>
                        {" "}
                        <a href={x.source.url}>{x.source.label}</a>
                      </>
                    )}
                  </td>
                  <td>
                    {soFar(
                      x,
                      evaluations.find((e) => e.indicator === x.indicator),
                    )}
                  </td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>
    </section>
  );
}

function EvaluationView({ e, indicator, data }: { e: Evaluation; indicator: Indicator; data: CountryOverview }) {
  const country = data.country.code;
  const actual = e.points.map((p) => ({ t: p.t, v: p.actual, period: p.period }));
  // The trend carries on past the last observation: what the data to come will be read against.
  const trend = [
    ...e.points.filter((p) => p.trend !== null).map((p) => ({ t: p.t, v: p.trend!, period: p.period })),
    ...e.projection.map((p) => ({ t: p.t, v: p.trend, period: String(Math.floor(p.t)) })),
  ];
  const lines: Line[] = [{ id: "actual", name: "Observed", points: actual, kind: "data" }];
  if (trend.length) {
    lines.push({
      id: "trend",
      name: e.model === "level" ? "Average before" : "Trend before the reform",
      points: trend,
      kind: "trend",
    });
  }
  const bandPoints = [
    ...e.points
      .filter((p) => p.lower !== null && p.upper !== null)
      .map((p) => ({ t: p.t, lo: p.lower!, hi: p.upper! })),
    ...e.projection.map((p) => ({ t: p.t, lo: p.lower, hi: p.upper })),
  ];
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
            <i class="swatch swatch-band" /> 95% range {e.model === "level" ? "around the average" : "of the trend"}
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
          ...(e.fittedBefore < e.effectiveAt
            ? [
                {
                  id: "announced",
                  t: e.fittedBefore,
                  title: `Announced, ${reform.announced ?? ""}`,
                  href: href([country, "reforms", reform.id]),
                },
              ]
            : []),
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
        xDomain={[Math.floor(e.fittedBefore - e.window), Math.ceil(e.effectiveAt + e.window)]}
        label={`${indicator.name} around ${reform.title}: observed values and the trend before the reform`}
      />
      <dl class="figures">
        <div>
          <dt>{e.model === "level" ? "Gap to the average before" : "Average gap to the trend"}</dt>
          <dd>{e.meanGap !== null ? formatSigned(e.meanGap, changeDecimals(indicator)) : "–"}</dd>
        </div>
        {e.model !== "level" && (
          <div>
            <dt>Gap as a share of the trend</dt>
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
            <dt>Fit of the trend before (R²)</dt>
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
              Other reforms in these years aimed at this indicator:{" "}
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
  const { reform, evaluations, comparisons, missing } = detail.value;
  return (
    <>
      <header class="page-head">
        <p class="crumb">
          <a href={href([country, "reforms"])}>Reforms and events</a>
        </p>
        <h1>{reform.title}</h1>
        <p class="native">
          {reform.nativeTitle}, {upcoming(reform) ? "takes effect on" : "in effect from"}{" "}
          <time dateTime={reform.date}>{formatDate(reform.date)}</time>
          {reform.announced && (
            <>
              , announced on <time dateTime={reform.announced}>{formatDate(reform.announced)}</time>
            </>
          )}
        </p>
        {upcoming(reform) && <p class="status-line">{statusNames[reform.status]}</p>}
        <p class="lede">{reform.summary}</p>
        {reform.crisis && (
          <p class="status-line">
            Counted as a crisis:{" "}
            <a href={href([country, "crises"])}>
              {crisisDomains.find((c) => c.domain === reform.crisis!.domain)?.name.toLowerCase()}
            </a>
            . {reform.crisis.basis}
          </p>
        )}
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
      <ReformRail
        reforms={data.reforms}
        country={country}
        from={Math.min(1985, Math.floor(Number(reform.date.slice(0, 4)) / 10) * 10)}
        to={thisYear + 1}
        current={reform.id}
      />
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
        Each chart carries the trend of the years before the reform forward and sets it beside what happened. Amounts
        and prices follow their earlier growth rate, shares a straight line, and rates and balances their earlier
        average. Choose another trend to see whether a finding depends on that choice. A gap shows that the series
        changed course, not why: recessions, other reforms and changes in how the data are collected can all cause one.
        Amounts in euros are in today's prices. For a reform that has not yet shown in the data, the trend was fixed in
        advance and is carried forward unchanged, so the data to come are read against a line nobody could fit to them.
      </p>
      {reform.expectations.length > 0 && (
        <Expectations reform={reform} evaluations={[...evaluations, ...comparisons]} byId={byId} />
      )}
      {evaluations.map((e) => {
        const i = byId.get(e.indicator);
        return i ? <EvaluationView key={e.indicator} e={e} indicator={i} data={data} /> : null;
      })}
      {comparisons.length > 0 && (
        <>
          <h2 class="list-head">The group the reform aims at, against a similar one</h2>
          <p class="intro">
            A reform aimed at one group is set against a similar group it leaves alone, so what moves both alike, such
            as a recession or prices, cancels out.
          </p>
          {comparisons.map((e) => {
            const c = reform.comparisons.find((x) => x.id === e.indicator);
            return c ? <EvaluationView key={c.id} e={e} indicator={comparisonIndicator(c, e)} data={data} /> : null;
          })}
        </>
      )}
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
