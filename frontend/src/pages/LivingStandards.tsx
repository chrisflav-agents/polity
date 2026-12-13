import type { ComponentChildren } from "preact";
import { api } from "../api/client";
import type { CountryOverview, Indicator, SeriesView } from "../api/client";
import { Delta } from "../components/Delta";
import { capitalise, ChartPanel, euros, Figure, Loading, toLine, valueIn, years } from "../components/Panels";
import { formatNumber } from "../lib/format";
import { setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

/** The years pay, prices and incomes can be compared with. */
const bases = [2000, 2005, 2010, 2015, 2020];

function PayAndPrices({ country, base }: { country: string; base: number }) {
  const pay = { id: "net-earnings", name: "Take-home pay", color: "--cat-1" };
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
          Take-home pay of a single worker on the average wage, against the prices of what it buys, with {base} = 100.
          Where pay rises faster than a price, the same work buys more.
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
              What a year's take-home pay bought in {end}, compared with {base}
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
        Change after inflation, {start} to {end}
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
        title="The minimum the state guarantees"
        intro={
          <>
            What the state guarantees an adult without work, per month in today's prices. The basic benefit should pay
            for food, clothes, household electricity, transport, communication and a little social life; the job centre
            pays rent and heating on top, at what they cost, where it thinks them reasonable. The OECD assumes a typical
            housing cost. The benefit was called Sozialhilfe until 2004, Arbeitslosengeld II from 2005 and Bürgergeld
            from 2023.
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
          <Figure label="With housing, as a share of the threshold">
            {share(valueIn(single, end), valueIn(threshold, end))}
          </Figure>
          <Figure label={`Couple with two children, ${familyEnd}`}>
            {euros(valueIn(family, familyEnd))} against {euros(valueIn(familyThreshold, familyEnd))} (
            {share(valueIn(family, familyEnd), valueIn(familyThreshold, familyEnd))})
          </Figure>
        </dl>
      </ChartPanel>
      <ChartPanel
        title="The minimum against the median"
        intro="The minimum income of a single adult without work, housing included, as a share of the median household income after tax and benefits."
        views={[adequacy]}
        lines={[toLine(adequacy, "Share of the median")]}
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
        intro="Rent or mortgage interest, heating, water and other housing costs, less housing benefit, as a share of household income after tax and benefits."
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
        title="Who spends over 40% of income on housing"
        intro="Share of people in each fifth of incomes, from the poorest to the richest, whose household spends more than 40% of its income after tax and benefits on housing."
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
          What work pays against what living costs; how incomes changed at the bottom, the middle and the top; the
          minimum the state guarantees; and what housing costs.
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
        title="Incomes, bottom to top"
        intro="Income after tax and benefits, adjusted for household size, in today's prices. Each line marks an income that a given share of people fall below: a tenth below the 10th percentile, half below the median, the middle value. The figures and the table also show the 95th and 99th percentiles."
        charted={["income-p10", "income-p25", "median-income", "income-p75", "income-p90"]}
        byId={byId}
        base={base}
      />
      <Distribution
        country={country}
        family="earnings-distribution"
        title="Earnings, bottom to top"
        intro="Monthly pay before tax of full-time employees, in today's prices, from the Structure of Earnings Survey, held every four years."
        charted={["earnings-p10", "earnings-p50", "earnings-p90"]}
        byId={byId}
        base={base}
      />
      <GuaranteedMinimum country={country} />
      <Housing country={country} byId={byId} />
    </>
  );
}
