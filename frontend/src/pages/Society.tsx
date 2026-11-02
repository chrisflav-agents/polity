import { api } from "../api/client";
import type { CountryOverview, Indicator, SeriesView } from "../api/client";
import { ChartPanel, Figure, Loading, since, toLine, valueIn, years } from "../components/Panels";
import { formatNumber } from "../lib/format";
import { useAsync } from "../lib/useAsync";
import { Tile } from "./Overview";

interface Charted {
  id: string;
  name: string;
  color?: string;
}

const cats = ["--cat-1", "--cat-2", "--cat-3", "--cat-4"];

/** Fetch series as published and chart them, optionally from a year on. */
function SeriesPanel({
  country,
  title,
  intro,
  series,
  decimals,
  from,
  figures,
}: {
  country: string;
  title: string;
  intro: string;
  series: Charted[];
  decimals: number;
  from?: number;
  figures?: (views: SeriesView[]) => preact.ComponentChildren;
}) {
  const loaded = useAsync(() => Promise.all(series.map((s) => api.series(country, s.id))), [country]);
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const views = loaded.value;
  const lines = series.map((s, i) => {
    const l = toLine(views[i], s.name, s.color ?? (series.length > 1 ? cats[i] : undefined));
    return from ? since(l, from) : l;
  });
  return (
    <ChartPanel title={title} intro={intro} views={views} lines={lines} decimals={decimals}>
      {figures?.(views)}
    </ChartPanel>
  );
}

/** The latest value of each series, with its period. */
function Latest({
  views,
  names,
  decimals,
  suffix = "",
}: {
  views: SeriesView[];
  names: string[];
  decimals: number;
  suffix?: string;
}) {
  return (
    <dl class="figures">
      {views.map((v, i) => {
        const last = v.observations[v.observations.length - 1];
        return (
          <Figure key={v.indicator} label={`${names[i]}, ${last?.period ?? ""}`}>
            {last ? `${formatNumber(last.value, decimals)}${suffix}` : "–"}
          </Figure>
        );
      })}
    </dl>
  );
}

const partyColors: Record<string, string> = {
  "poll-cdu-csu": "--party-union",
  "poll-afd": "--party-afd",
  "poll-spd": "--party-spd",
  "poll-greens": "--party-greens",
  "poll-left": "--party-left",
  "poll-bsw": "--party-bsw",
  "poll-fdp": "--party-fdp",
  "poll-others": "--party-others",
};

function Polls({ country, byId }: { country: string; byId: Map<string, Indicator> }) {
  const loaded = useAsync(() => api.family(country, "polls-bundestag"), [country]);
  if (loaded.state !== "ready") return <Loading {...loaded} />;
  const views = loaded.value;
  const name = (v: SeriesView) => {
    const g = byId.get(v.indicator)?.group ?? v.indicator;
    return g === "others" ? "Others" : g;
  };
  const lines = views.map((v) => toLine(v, name(v), partyColors[v.indicator]));
  const last = views[0]?.observations[views[0].observations.length - 1]?.period ?? "";
  const ranked = [...views].sort(
    (a, b) =>
      (b.observations.find((o) => o.period === last)?.value ?? 0) -
      (a.observations.find((o) => o.period === last)?.value ?? 0),
  );
  return (
    <ChartPanel
      title="Polls for the Bundestag"
      intro="Each party's share in the published polls on the next Bundestag election, as the mean of all polls of a month. Polls measure intentions at the time, not results; institutes differ in method, and the mean of a month evens out what one institute adds."
      views={views}
      lines={lines}
      decimals={1}
      directLabels
    >
      <p class="figures-head">Mean of the polls in {last}</p>
      <dl class="figures">
        {ranked.map((v) => {
          const o = v.observations.find((x) => x.period === last);
          return (
            <Figure key={v.indicator} label={name(v)}>
              {o ? `${formatNumber(o.value, 1)}%` : "–"}
            </Figure>
          );
        })}
      </dl>
    </ChartPanel>
  );
}

function Tiles({ data, indicators, ids }: { data: CountryOverview; indicators: Indicator[]; ids: string[] }) {
  const byId = new Map(data.series.map((s) => [s.indicator, s]));
  return (
    <div class="tiles tiles-compact">
      {ids.map((id) => {
        const i = indicators.find((x) => x.id === id);
        const s = byId.get(id);
        return i && s ? <Tile key={id} indicator={i} series={s} country={data.country.code} /> : null;
      })}
    </div>
  );
}

const sections = [
  { id: "business", title: "Business" },
  { id: "education", title: "Education" },
  { id: "democracy", title: "Democracy and the press" },
  { id: "polls", title: "Voting intention" },
  { id: "crime", title: "Crime" },
];

export function Society({ data, indicators }: { data: CountryOverview; indicators: Indicator[] }) {
  const country = data.country.code;
  const byId = new Map(indicators.map((i) => [i.id, i]));
  const head = (id: string) => {
    const s = sections.find((x) => x.id === id)!;
    return (
      <h2 class="section-head" id={s.id}>
        {s.title}
      </h2>
    );
  };
  return (
    <>
      <header class="page-head">
        <h1>State and society</h1>
        <p class="lede">
          How businesses start and last, how firms and households judge the economy, what schools achieve, how free the
          country's democracy and press are, how people intend to vote, and what crime the police record.
        </p>
        <ul class="contents" aria-label="Sections">
          {sections.map((s) => (
            <li key={s.id}>
              <a
                href={`#/${country}/society`}
                onClick={(e) => {
                  e.preventDefault();
                  document.getElementById(s.id)?.scrollIntoView();
                }}
              >
                {s.title}
              </a>
            </li>
          ))}
        </ul>
      </header>

      {head("business")}
      <SeriesPanel
        country={country}
        title="New enterprises and how long they last"
        intro="Enterprises started each year as a share of all active ones, and the share of those started three and five years earlier that are still active. Eurostat changed its German source in 2021."
        series={[
          { id: "business-birth-rate", name: "Birth rate" },
          { id: "business-survival-3y", name: "Still active after three years" },
          { id: "business-survival-5y", name: "Still active after five years" },
        ]}
        decimals={1}
        figures={(views) => (
          <Latest
            views={views}
            names={["Birth rate", "After three years", "After five years"]}
            decimals={1}
            suffix="%"
          />
        )}
      />
      <Tiles data={data} indicators={indicators} ids={["business-births", "economic-sentiment"]} />
      <SeriesPanel
        country={country}
        title="How firms and households judge the economy"
        intro="Balances of positive over negative answers in the European Commission's monthly surveys, seasonally adjusted: above zero, more expect improvement than decline. In Germany the business surveys are carried out by the ifo Institute."
        series={[
          { id: "industry-confidence", name: "Industry" },
          { id: "services-confidence", name: "Services" },
          { id: "consumer-confidence", name: "Consumers" },
        ]}
        decimals={1}
        from={2005}
        figures={(views) => <Latest views={views} names={["Industry", "Services", "Consumers"]} decimals={1} />}
      />

      {head("education")}
      <SeriesPanel
        country={country}
        title="What 15-year-olds can do: PISA"
        intro="Mean scores of 15-year-olds in the OECD's PISA tests, every three years. Around 20 points is roughly what a school year adds."
        series={[
          { id: "pisa-maths", name: "Mathematics" },
          { id: "pisa-reading", name: "Reading" },
          { id: "pisa-science", name: "Science" },
        ]}
        decimals={0}
        figures={(views) => <Latest views={views} names={["Mathematics", "Reading", "Science"]} decimals={0} />}
      />
      <SeriesPanel
        country={country}
        title="Who falls behind"
        intro="Share of 15-year-olds below the baseline level in PISA: they cannot use what they learnt in simple everyday situations."
        series={[
          { id: "pisa-low-maths", name: "Mathematics" },
          { id: "pisa-low-reading", name: "Reading" },
          { id: "pisa-low-science", name: "Science" },
        ]}
        decimals={1}
        figures={(views) => (
          <Latest views={views} names={["Mathematics", "Reading", "Science"]} decimals={1} suffix="%" />
        )}
      />
      <Tiles data={data} indicators={indicators} ids={["early-leavers", "neet-rate", "tertiary-attainment"]} />

      {head("democracy")}
      <SeriesPanel
        country={country}
        title="Democracy"
        intro="V-Dem's indices from 0 to 1, from the assessments of country experts: electoral democracy is free and fair elections with free association and expression; liberal democracy adds civil liberties, the rule of law and checks on the executive. Before 1990, the Federal Republic."
        series={[
          { id: "electoral-democracy", name: "Electoral democracy" },
          { id: "liberal-democracy", name: "Liberal democracy" },
        ]}
        decimals={2}
        from={1900}
      />
      <SeriesPanel
        country={country}
        title="Press freedom and the safety of journalists"
        intro="Reporters Without Borders' score from 0 to 100, higher is freer, and its indicator for the safety of journalists: attacks, threats, arrests and the protection the state gives. Comparable from 2022, when the method changed."
        series={[
          { id: "press-freedom", name: "Press freedom" },
          { id: "journalist-safety", name: "Safety of journalists" },
        ]}
        decimals={1}
        figures={(views) => <Latest views={views} names={["Press freedom", "Safety of journalists"]} decimals={1} />}
      />
      <Tiles data={data} indicators={indicators} ids={["corruption-perceptions", "voter-turnout"]} />

      {head("polls")}
      <Polls country={country} byId={byId} />

      {head("crime")}
      <SeriesPanel
        country={country}
        title="Homicide"
        intro="Victims of intentional homicide per 100,000 people, from the UN Office on Drugs and Crime: the most comparable measure of violent crime, because nearly every killing is recorded."
        series={[{ id: "homicide-rate", name: "Homicide rate" }]}
        decimals={2}
        figures={(views) => {
          const v = views[0];
          const ys = years(v);
          const first = ys[0];
          const last = ys[ys.length - 1];
          return (
            <dl class="figures">
              <Figure label={String(first)}>{formatNumber(valueIn(v, first) ?? 0, 2)}</Figure>
              <Figure label={String(last)}>{formatNumber(valueIn(v, last) ?? 0, 2)}</Figure>
            </dl>
          );
        }}
      />
      <p class="intro">
        Offences recorded by the police per 100,000 inhabitants. Recorded crime depends on what people report and how
        the police count it, not only on what happens: a campaign or a new law can raise it without more crime.
      </p>
      <Tiles
        data={data}
        indicators={indicators}
        ids={[
          "recorded-assault",
          "recorded-sexual-violence",
          "recorded-robbery",
          "recorded-burglary",
          "recorded-theft",
          "recorded-fraud",
          "recorded-cybercrime",
        ]}
      />
    </>
  );
}
