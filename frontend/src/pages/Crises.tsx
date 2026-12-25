import { useState } from "preact/hooks";
import { api } from "../api/client";
import type { CountryOverview, CrisisDecade, CrisisOverview, Indicator } from "../api/client";
import { CrisisTimeline } from "../components/CrisisTimeline";
import { DataTable } from "../components/DataTable";
import { DecadeBars, decadeLabel } from "../components/DecadeBars";
import type { Span } from "../components/LineChart";
import { ChartPanel, Figure, Loading, since, toLine } from "../components/Panels";
import { crisisDomains, formatNumber } from "../lib/format";
import { href } from "../lib/router";
import { useAsync } from "../lib/useAsync";

const cats = ["--cat-1", "--cat-2", "--cat-3", "--cat-4"];

/** The years a decade counts. */
const yearsOf = (d: CrisisDecade) => d.throughYear - d.decade + 1;

/** Series as published, charted with the economic crises shaded behind them. */
function SeriesPanel({
  country,
  title,
  intro,
  series,
  decimals,
  from,
  spans,
}: {
  country: string;
  title: string;
  intro: string;
  series: { id: string; name: string }[];
  decimals: number;
  from: number;
  spans: Span[];
}) {
  const loaded = useAsync(() => Promise.all(series.map((s) => api.series(country, s.id).catch(() => null))), [country]);
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const present = series.flatMap((s, i) => {
    const v = loaded.value[i];
    return v ? [{ s, v, color: series.length > 1 ? cats[i] : undefined }] : [];
  });
  if (present.length === 0) return null;
  return (
    <ChartPanel
      title={title}
      intro={intro}
      views={present.map((p) => p.v)}
      lines={present.map((p) => since(toLine(p.v, p.s.name, p.color), from))}
      decimals={decimals}
      spans={spans}
    />
  );
}

function DecadeTable({ decades }: { decades: CrisisDecade[] }) {
  return (
    <DataTable
      caption="Crises by the decade they began in"
      columns={[
        "Decade",
        ...crisisDomains.map((c) => c.name),
        "All",
        "Per year",
        "Years in crisis",
        "Most domains at once",
      ]}
      rows={decades.map((d) => [
        decadeLabel(d),
        ...crisisDomains.map((c) => d.counts.find((x) => x.domain === c.domain)?.count ?? 0),
        d.total,
        formatNumber(d.total / yearsOf(d), 2),
        `${d.yearsInCrisis} of ${yearsOf(d)}`,
        d.mostConcurrent,
      ])}
      decimals={0}
    />
  );
}

function Findings({ data }: { data: CrisisOverview }) {
  const ds = data.decades.filter((d) => d.incomplete.length === 0);
  if (ds.length === 0) return null;
  const rate = (d: CrisisDecade) => d.total / yearsOf(d);
  const most = ds.reduce((a, b) => (rate(b) > rate(a) ? b : a));
  const fewest = ds.reduce((a, b) => (rate(b) < rate(a) ? b : a));
  const overlap = ds.reduce((a, b) => (b.mostConcurrent > a.mostConcurrent ? b : a));
  const mean = ds.reduce((a, d) => a + d.total, 0) / ds.reduce((a, d) => a + yearsOf(d), 0);
  return (
    <dl class="figures">
      <Figure label="Crises a year, all decades fully counted">{formatNumber(mean, 2)}</Figure>
      <Figure label={`Most a year: ${decadeLabel(most)}`}>{formatNumber(rate(most), 2)}</Figure>
      <Figure label={`Fewest a year: ${decadeLabel(fewest)}`}>{formatNumber(rate(fewest), 2)}</Figure>
      <Figure label={`Most domains at once: ${decadeLabel(overlap)}`}>{overlap.mostConcurrent}</Figure>
    </dl>
  );
}

export function Crises({ data }: { data: CountryOverview; indicators: Indicator[] }) {
  const country = data.country.code;
  const loaded = useAsync(() => api.crises(country), [country]);
  const [showTable, setShowTable] = useState(false);
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const c = loaded.value;
  const from = c.years[0]?.year ?? 1950;
  const economic: Span[] = c.episodes
    .filter((e) => e.domain === "economy")
    .map((e) => ({ id: e.id, title: e.title, from: e.firstYear, to: e.lastYear + 1 }));
  return (
    <>
      <header class="page-head">
        <h1>Crises since {from}</h1>
        <p class="lede">
          Whether a generation lives through more crises than another depends on what counts as one. Here every domain
          has a rule with a threshold and a source, and an event counts only if it meets its rule. Economic crises are
          not chosen at all but found in the series of output and prices.
        </p>
      </header>

      <section class="panel">
        <h2>How often crises came</h2>
        <p class="intro">
          Crises by the decade they began in. A decade not yet over counts fewer years: compare crises a year. Hover
          over a bar for its domains.
        </p>
        <Findings data={c} />
        <ul class="legend" aria-label="Legend">
          {crisisDomains.map((d) => (
            <li key={d.domain}>
              <i class="swatch swatch-block" style={{ borderTopColor: `var(${d.color})` }} /> {d.name}
            </li>
          ))}
        </ul>
        <DecadeBars decades={c.decades} />
        {c.economyFrom !== null && c.economyFrom > from && (
          <p class="source">
            * Economic crises are counted from {c.economyFrom}, the first year with both series; the decades before
            undercount them.
          </p>
        )}
        <button class="link-button" onClick={() => setShowTable(!showTable)} aria-expanded={showTable}>
          {showTable ? "Hide the numbers" : "Show the numbers"}
        </button>
        {showTable && <DecadeTable decades={c.decades} />}
      </section>

      <section class="panel">
        <h2>When they came and how they overlapped</h2>
        <p class="intro">
          Every crisis over the years it lasted, and below how many domains were in crisis in each year. A bar leads to
          the event and the series around it.
        </p>
        <CrisisTimeline episodes={c.episodes} years={c.years} country={country} from={from} to={c.throughYear} />
      </section>

      <h2 class="section-head">Around the crises</h2>
      <p class="intro">The economic crises are shaded in every chart.</p>
      <SeriesPanel
        country={country}
        title="Output and prices"
        intro="The two series economic crises are found in: a year in which real GDP fell or prices rose by 5% or more is a crisis. Before 1960 (growth: 1961) from the long series of Destatis for West Germany."
        series={[
          { id: "gdp-growth", name: "GDP growth" },
          { id: "inflation", name: "Inflation" },
        ]}
        decimals={1}
        from={from}
        spans={economic}
      />
      <SeriesPanel
        country={country}
        title="Unemployment"
        intro="Registered unemployment (Bundesagentur für Arbeit) and the unemployment of 15- to 24-year-olds in the labour force survey (OECD), both for West Germany until 1990."
        series={[
          { id: "unemployment-rate-long", name: "Registered unemployment" },
          { id: "youth-unemployment-long", name: "Youth unemployment (15–24)" },
        ]}
        decimals={1}
        from={from}
        spans={economic}
      />
      <SeriesPanel
        country={country}
        title="Military expenditure"
        intro="What the state spent on its armed forces as a share of GDP: high in the Cold War, low after it, rising again since 2022."
        series={[{ id: "military-expenditure", name: "Military expenditure" }]}
        decimals={1}
        from={from}
        spans={economic}
      />
      <SeriesPanel
        country={country}
        title="How the young see the future"
        intro="The share of young people who see the future of society with confidence, in the waves of the Shell youth study: 15- to 24-year-olds in West Germany until 2010, and 12- to 25-year-olds in all of Germany since 2006. The two series ask different groups and are not one line."
        series={[
          { id: "youth-confidence", name: "15–24, West" },
          { id: "youth-confidence-12-25", name: "12–25, Germany" },
        ]}
        decimals={0}
        from={from}
        spans={economic}
      />
      <SeriesPanel
        country={country}
        title="Suicides among the young"
        intro="Suicides of people aged 15 to 24 per 100,000 of that age (WHO), West Germany until 1990: a hard measure of distress, unlike diagnoses, which depend on how often people seek help."
        series={[{ id: "youth-suicide-rate", name: "Suicide rate, 15–24" }]}
        decimals={1}
        from={from}
        spans={economic}
      />

      <h2 class="section-head">What counts as a crisis</h2>
      <ol class="criteria">
        {c.criteria.map((k) => {
          const d = crisisDomains.find((x) => x.domain === k.domain)!;
          const eps = c.episodes.filter((e) => e.domain === k.domain);
          return (
            <li key={k.domain} class="panel">
              <h3>
                <i class="swatch swatch-block" style={{ borderTopColor: `var(${d.color})` }} />
                {k.name}
              </h3>
              <p>{k.rule}</p>
              <p class="muted">Not counted: {k.excludes}</p>
              <p class="source">
                Source:{" "}
                {k.sources.map((s, i) => (
                  <span key={s.url}>
                    {i > 0 && "; "}
                    <a href={s.url}>{s.label}</a>
                  </span>
                ))}
                .
              </p>
              <p class="meta">
                {eps.length} counted:{" "}
                {eps.map((e, i) => (
                  <span key={e.id}>
                    {i > 0 && ", "}
                    {e.events[0] ? <a href={href([country, "reforms", e.events[0]])}>{e.title}</a> : e.title} (
                    {e.firstYear}
                    {e.lastYear > e.firstYear ? `–${e.lastYear}` : ""})
                  </span>
                ))}
                .
              </p>
            </li>
          );
        })}
      </ol>
      <p class="source">
        The rules count events, not how threatening they felt or how present they were in the news. Crises are counted
        in the decade they began in.
      </p>
    </>
  );
}
