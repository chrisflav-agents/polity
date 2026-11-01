import { useState } from "preact/hooks";
import type { ComponentChildren } from "preact";
import { api } from "../api/client";
import type { CountryOverview, Indicator, SeriesView } from "../api/client";
import { DataTable } from "../components/DataTable";
import { Delta } from "../components/Delta";
import { LineChart, lineColor } from "../components/LineChart";
import type { Line } from "../components/LineChart";
import { annual, formatNumber, midpoint } from "../lib/format";
import { setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

/** The years pay, prices and incomes can be compared with. */
const bases = [2000, 2005, 2010, 2015, 2020];

const capitalise = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

function valueIn(s: SeriesView | undefined, year: number): number | undefined {
  return s ? annual(s.observations).find((a) => a.year === year)?.value : undefined;
}

function years(s: SeriesView): number[] {
  return annual(s.observations).map((a) => a.year);
}

function toLine(s: SeriesView, name: string, color?: string, kind: Line["kind"] = "data"): Line {
  return {
    id: s.indicator,
    name,
    kind,
    color,
    points: s.observations.map((o) => ({ t: midpoint(o.period), v: o.value, period: o.period })),
  };
}

/** The periods in which a provider marks a break in any of the series. */
function breaks(views: SeriesView[]): string[] {
  const ps = views.flatMap((v) => v.observations.filter((o) => o.flag?.includes("b")).map((o) => o.period));
  return [...new Set(ps)].sort();
}

function Legend({ lines }: { lines: Line[] }) {
  return (
    <ul class="legend" aria-label="Legend">
      {lines.map((l) => (
        <li key={l.id}>
          <i class={`swatch swatch-${l.kind}`} style={{ borderTopColor: lineColor(l) }} /> {l.name}
        </li>
      ))}
    </ul>
  );
}

/** A chart of several series with its legend, sources, breaks and table. */
function ChartPanel({
  title,
  intro,
  views,
  lines,
  decimals,
  children,
}: {
  title: string;
  intro: ComponentChildren;
  views: SeriesView[];
  lines: Line[];
  decimals: number;
  children?: ComponentChildren;
}) {
  const [showTable, setShowTable] = useState(false);
  const unit = views[0]?.unit ?? "";
  const periods = [...new Set(lines.flatMap((l) => l.points.map((p) => p.period)))].sort();
  const sources = [
    ...new Map(views.map((v) => [`${v.provenance.provider} ${v.provenance.label}`, v.provenance])).values(),
  ];
  const marked = breaks(views);
  return (
    <section class="panel">
      <h2>{title}</h2>
      <p class="intro">{intro}</p>
      {children}
      <Legend lines={lines} />
      <LineChart lines={lines} decimals={decimals} unit={unit} height={320} label={`${title}, ${unit}`} />
      <p class="source">
        Source:{" "}
        {sources.map((p, k) => (
          <span key={p.url}>
            {k > 0 && "; "}
            {p.provider}, <a href={p.url}>{p.label || p.dataset}</a>
          </span>
        ))}
        .
      </p>
      {marked.length > 0 && (
        <p class="source">
          The provider marks a break in the series in {marked.join(", ")}: the survey changed, and levels on either side
          are not strictly comparable.
        </p>
      )}
      <button class="link-button" onClick={() => setShowTable(!showTable)} aria-expanded={showTable}>
        {showTable ? "Hide the numbers" : "Show the numbers"}
      </button>
      {showTable && (
        <DataTable
          caption={`${title}, ${unit}`}
          columns={["Period", ...lines.map((l) => l.name)]}
          rows={periods.map((p) => [p, ...lines.map((l) => l.points.find((x) => x.period === p)?.v ?? null)])}
          decimals={decimals}
        />
      )}
    </section>
  );
}

function Figure({ label, children }: { label: string; children: ComponentChildren }) {
  return (
    <div>
      <dt>{label}</dt>
      <dd>{children}</dd>
    </div>
  );
}

const euros = (v: number | undefined) => (v === undefined ? "–" : `€${formatNumber(v, 0)}`);

function Loading({ state, message }: { state: "loading" | "error"; message?: string }) {
  return state === "loading" ? <p class="status">Loading…</p> : <p class="status status-error">{message}</p>;
}

function PayAndPrices({ country, base }: { country: string; base: number }) {
  const pay = { id: "net-earnings", name: "Net pay", color: "--cat-1" };
  const prices = [
    { id: "cpi", name: "Consumer prices", color: "--cat-2", against: "all prices" },
    { id: "rent-prices", name: "Rents", color: "--cat-3", against: "rents" },
    { id: "energy-prices", name: "Household energy", color: "--cat-4", against: "household energy" },
    { id: "food-prices", name: "Food", color: undefined, against: "food" },
  ];
  const loaded = useAsync(
    () => Promise.all([pay, ...prices].map((s) => api.series(country, s.id, `index:${base}`))),
    [country, base],
  );
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const [earnings, ...priceViews] = loaded.value;
  const charted = [pay, ...prices.slice(0, 3)];
  // From the base year on: the consumer price index reaches back to 1960, the others do not.
  const lines = charted.map((s, i) => {
    const l = toLine(loaded.value[i], s.name, s.color);
    return { ...l, points: l.points.filter((p) => p.t >= base) };
  });
  return (
    <ChartPanel
      title="Pay and prices"
      intro={
        <>
          Net pay of a single worker on the average wage, against the prices of what it is spent on, with {base} = 100.
          Where pay rises faster than a price, the same work buys more of it.
        </>
      }
      views={[earnings, ...priceViews.slice(0, 3)]}
      lines={lines}
      decimals={1}
    >
      {(() => {
        const end = Math.min(...[earnings, ...priceViews].map((v) => Math.max(...years(v))));
        return (
          <>
            <p class="figures-head">
              What a year's net pay bought in {end}, compared with {base}
            </p>
            <dl class="figures">
              {prices.map((p, i) => {
                const e = valueIn(earnings, end);
                const v = valueIn(priceViews[i], end);
                return (
                  <Figure key={p.id} label={`Measured in ${p.against}`}>
                    {e !== undefined && v !== undefined ? (
                      <Delta change={(e / v - 1) * 100} decimals={1} suffix="%" polarity="higherIsBetter" />
                    ) : (
                      "–"
                    )}
                  </Figure>
                );
              })}
            </dl>
          </>
        );
      })()}
    </ChartPanel>
  );
}

/** A family of percentiles in today's prices: the chart, real growth of each, and the spread. */
function Distribution({
  country,
  family,
  title,
  intro,
  charted,
  byId,
  base,
}: {
  country: string;
  family: string;
  title: string;
  intro: ComponentChildren;
  /** The members drawn, from the bottom; the others are listed in the figures only. */
  charted: string[];
  byId: Map<string, Indicator>;
  base: number;
}) {
  const loaded = useAsync(() => api.family(country, family, "real"), [country, family]);
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const views = loaded.value;
  const name = (v: SeriesView) => capitalise(byId.get(v.indicator)?.group ?? v.indicator);
  const tones = ["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"];
  const step = charted.length === 3 ? 2 : 1;
  const lines = charted.flatMap((id, i) => {
    const v = views.find((x) => x.indicator === id);
    return v ? [toLine(v, name(v), tones[i * step])] : [];
  });
  const common = views.map(years).reduce((a, b) => a.filter((y) => b.includes(y)));
  const start = common.find((y) => y >= base) ?? common[0];
  const end = common[common.length - 1];
  const bottom = views[0];
  const top = views.find((v) => v.indicator === charted[charted.length - 1]);
  const ratio = (y: number) => {
    const b = valueIn(bottom, y);
    const t = valueIn(top, y);
    return b && t ? t / b : undefined;
  };
  return (
    <ChartPanel title={title} intro={intro} views={views} lines={lines} decimals={0}>
      <p class="figures-head">
        Change in today's prices, {start} to {end}
      </p>
      <dl class="figures">
        {views.map((v) => {
          const a = valueIn(v, start);
          const b = valueIn(v, end);
          return (
            <Figure key={v.indicator} label={name(v)}>
              {a && b ? <Delta change={(b / a - 1) * 100} decimals={1} suffix="%" polarity="higherIsBetter" /> : "–"}
            </Figure>
          );
        })}
        {top && (
          <Figure label={`${name(top)} to ${name(bottom).toLowerCase()}`}>
            {formatNumber(ratio(end) ?? 0, 1)} times, from {formatNumber(ratio(start) ?? 0, 1)}
          </Figure>
        )}
      </dl>
    </ChartPanel>
  );
}

function GuaranteedMinimum({ country }: { country: string }) {
  const charted = [
    { id: "standard-rate", name: "Basic benefit", color: "--cat-1" },
    { id: "minimum-income-single", name: "Basic benefit with housing", color: "--cat-2" },
    { id: "poverty-threshold", name: "Poverty threshold", color: "--cat-3" },
  ];
  const others = ["minimum-income-family", "poverty-threshold-family"];
  const loaded = useAsync(
    () =>
      Promise.all([
        ...[...charted.map((c) => c.id), ...others].map((id) => api.series(country, id, "real")),
        api.series(country, "minimum-income-adequacy"),
      ]),
    [country],
  );
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const [rate, single, threshold, family, familyThreshold, adequacy] = loaded.value;
  const end = Math.min(...[rate, single, threshold].map((v) => Math.max(...years(v))));
  const share = (a?: number, b?: number) => (a && b ? `${formatNumber((a / b) * 100, 0)}%` : "–");
  const familyEnd = Math.min(Math.max(...years(family)), Math.max(...years(familyThreshold)));
  return (
    <>
      <ChartPanel
        title="The guaranteed minimum"
        intro={
          <>
            What the state guarantees an adult without work, per month in today's prices. The basic benefit is meant to
            cover food, clothing, household electricity, transport, communication and a little social life; rent and
            heating are paid on top at their actual cost where the job centre considers them reasonable. The OECD models
            a typical housing cost. Until 2004 the benefit was Sozialhilfe, from 2005 Arbeitslosengeld II, from 2023
            Bürgergeld.
          </>
        }
        views={[rate, single, threshold]}
        lines={charted.map((c, i) => toLine(loaded.value[i], c.name, c.color))}
        decimals={0}
      >
        <p class="figures-head">In {end}, per month</p>
        <dl class="figures">
          <Figure label="Basic benefit">{euros(valueIn(rate, end))}</Figure>
          <Figure label="With housing">{euros(valueIn(single, end))}</Figure>
          <Figure label="Poverty threshold, single adult">{euros(valueIn(threshold, end))}</Figure>
          <Figure label="Floor as a share of the threshold">
            {share(valueIn(single, end), valueIn(threshold, end))}
          </Figure>
          <Figure label={`Couple with two children, ${familyEnd}`}>
            {euros(valueIn(family, familyEnd))} against {euros(valueIn(familyThreshold, familyEnd))} (
            {share(valueIn(family, familyEnd), valueIn(familyThreshold, familyEnd))})
          </Figure>
        </dl>
      </ChartPanel>
      <ChartPanel
        title="The floor against the middle"
        intro="The minimum income of a single adult without work, housing included, as a share of the median disposable household income."
        views={[adequacy]}
        lines={[toLine(adequacy, "Minimum income relative to the median")]}
        decimals={0}
      />
    </>
  );
}

function Housing({ country, byId }: { country: string; byId: Map<string, Indicator> }) {
  const loaded = useAsync(
    () => Promise.all([api.family(country, "housing-cost-share"), api.family(country, "housing-overburden")]),
    [country],
  );
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const [share, overburden] = loaded.value;
  const group = (v: SeriesView) => capitalise(byId.get(v.indicator)?.group ?? v.indicator);
  /** Members in ramp steps spread over the ramp, the total as a dashed line in ink. */
  const linesOf = (views: SeriesView[], total: string, tones: string[]) => {
    const members = views.filter((v) => v.indicator !== total);
    const t = views.find((v) => v.indicator === total);
    return [
      ...members.map((v, i) => toLine(v, group(v), tones[i])),
      ...(t ? [toLine(t, group(t), undefined, "trend")] : []),
    ];
  };
  const end = Math.max(...years(share[0]));
  return (
    <>
      <ChartPanel
        title="Housing costs as a share of income"
        intro="Rent or mortgage interest, heating, water and other housing costs, after housing allowances, as a share of disposable household income."
        views={share}
        lines={linesOf(share, "housing-cost-share", ["--seq-2", "--seq-5"])}
        decimals={1}
      >
        <p class="figures-head">In {end}</p>
        <dl class="figures">
          {share.map((v) => (
            <Figure key={v.indicator} label={group(v)}>
              {formatNumber(valueIn(v, end) ?? 0, 1)}%
            </Figure>
          ))}
        </dl>
      </ChartPanel>
      <ChartPanel
        title="Overburdened by housing costs, by income"
        intro="Share of people in each fifth of the income distribution whose household spends more than 40% of its disposable income on housing."
        views={overburden}
        lines={linesOf(overburden, "housing-cost-overburden", ["--seq-1", "--seq-2", "--seq-3", "--seq-4", "--seq-5"])}
        decimals={1}
      />
    </>
  );
}

export function LivingStandards({
  data,
  indicators,
  params,
}: {
  data: CountryOverview;
  indicators: Indicator[];
  params: URLSearchParams;
}) {
  const country = data.country.code;
  const asked = Number(params.get("since"));
  const base = bases.includes(asked) ? asked : 2005;
  const byId = new Map(indicators.map((i) => [i.id, i]));
  return (
    <>
      <header class="page-head">
        <h1>Living standards</h1>
        <p class="lede">
          What work pays against what living costs, how incomes moved at the bottom, the middle and the top, the floor
          the welfare state guarantees, and what housing takes.
        </p>
      </header>
      <div class="controls">
        <label>
          Compare with
          <select
            value={base}
            onChange={(e) => setParams([country, "living"], { since: (e.target as HTMLSelectElement).value })}
          >
            {bases.map((b) => (
              <option key={b} value={b}>
                {b}
              </option>
            ))}
          </select>
        </label>
      </div>
      <PayAndPrices country={country} base={base} />
      <Distribution
        country={country}
        family="income-distribution"
        title="Incomes from the bottom to the top"
        intro="Disposable income per adult equivalent, after taxes and benefits, in today's prices. Each line is the income below which a share of the population lives: a tenth below the 10th percentile, half below the median. The 95th and 99th percentiles are in the figures and the table."
        charted={["income-p10", "income-p25", "median-income", "income-p75", "income-p90"]}
        byId={byId}
        base={base}
      />
      <Distribution
        country={country}
        family="earnings-distribution"
        title="Earnings from the bottom to the top"
        intro="Gross monthly earnings of full-time employees in today's prices, from the Structure of Earnings Survey every four years."
        charted={["earnings-p10", "earnings-p50", "earnings-p90"]}
        byId={byId}
        base={base}
      />
      <GuaranteedMinimum country={country} />
      <Housing country={country} byId={byId} />
    </>
  );
}
