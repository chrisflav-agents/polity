import { useState } from "preact/hooks";
import { api } from "../api/client";
import type { CountryOverview, CountryPensions, Dated, Financing, PensionComparison, ReturnView } from "../api/client";
import { BarChart } from "../components/BarChart";
import type { Bar } from "../components/BarChart";
import { LineChart } from "../components/LineChart";
import { capitalise, Figure, Loading } from "../components/Panels";
import { ScatterChart } from "../components/ScatterChart";
import { formatNumber } from "../lib/format";
import { useAsync } from "../lib/useAsync";

const fmt = (v: number | null | undefined, decimals = 1) => (v == null ? "–" : formatNumber(v, decimals));

const incomeSources = [
  { name: "Public transfers", color: "--cat-1" },
  { name: "Occupational pensions", color: "--cat-2" },
  { name: "Capital", color: "--cat-3" },
  { name: "Work", color: "--cat-4" },
];

const financingNames: Record<Financing, string> = {
  payAsYouGo: "pay-as-you-go",
  funded: "funded",
  reserveFund: "public reserve fund",
};

// Blue is kept for the country the page is read for.
const financingColor: Record<Financing, string> = {
  payAsYouGo: "--cat-2",
  funded: "--cat-3",
  reserveFund: "--cat-4",
};

/** The country's rank on a figure among those that have it, 1 being the lowest. */
function rank(rows: CountryPensions[], code: string, f: (r: CountryPensions) => number | null): string {
  const values = rows.map(f).filter((v): v is number => v != null);
  const own = f(rows.find((r) => r.country === code) ?? rows[0]);
  if (own == null) return "";
  return `${values.filter((v) => v < own).length + 1} of ${values.length}`;
}

function returnBar(r: ReturnView, focus: string): Bar {
  const e = r.entry;
  return {
    id: e.id,
    label: `${e.scheme}, ${e.country}`,
    segments: [{ value: e.value, color: e.country === focus ? undefined : financingColor[e.financing] }],
    emphasis: e.country === focus,
    note: `${formatNumber(e.value, 1)}% → ${formatNumber(r.contributionRate, 0)}% of wage`,
    detail: [
      `${formatNumber(e.value, 2)}% a year above inflation, ${e.period} (${financingNames[e.financing]})`,
      `A ${formatNumber(r.contributionRate, 1)}% contribution pays the model pension`,
      `${formatNumber(r.pensionPerUnit, 2)} of pension per unit contributed`,
      ...(e.note ? [e.note] : []),
      e.source.label,
    ],
  };
}

interface CostOutcomeProps {
  title: string;
  /** How the income is summed up: `average` or `median`. */
  what: string;
  rows: CountryPensions[];
  focus: string;
  focusName: string;
  cost: (r: CountryPensions) => number | null | undefined;
  outcome: (r: CountryPensions) => Dated | null | undefined;
  frontier: string[];
  xReference: number | null | undefined;
  yReference: number | null | undefined;
  yUnit: string;
}

/** Cost per old person against one measure of their income, with the frontier. */
function CostOutcome({
  title,
  what,
  rows,
  focus,
  focusName,
  cost,
  outcome,
  frontier,
  xReference,
  yReference,
  yUnit,
}: CostOutcomeProps) {
  const own = rows.find((r) => r.country === focus);
  const ownCost = own ? cost(own) : null;
  const ownIncome = own ? outcome(own)?.value : undefined;
  // The cheapest country on the frontier where the old do at least as well as in the focus country.
  const benchmark =
    ownCost != null && ownIncome != null && !frontier.includes(focus)
      ? frontier
          .map((c) => rows.find((r) => r.country === c))
          .find((r) => r != null && (outcome(r)?.value ?? -Infinity) >= ownIncome)
      : undefined;
  const benchmarkCost = benchmark ? cost(benchmark) : null;
  const points = rows
    .filter((r) => cost(r) != null && outcome(r) != null)
    .map((r) => ({
      id: r.country,
      label: r.country,
      name: r.name,
      x: cost(r)!,
      y: outcome(r)!.value,
      emphasis: r.country === focus,
      detail: [
        `Income 66+: ${fmt(outcome(r)!.value)}% of the ${what} (${outcome(r)!.year})`,
        `Public spending ${fmt(r.publicSpending?.value)}% of GDP (${r.publicSpending?.year ?? "–"}), ` +
          `GDP ${fmt(r.gdpToGni, 2)} × GNI, ${fmt(r.dependency, 0)} people 65+ per 100 aged 15–64`,
        `Poverty 66+ ${fmt(r.poverty?.value)}%, pension assets ${fmt(r.assets?.value, 0)}% of GDP`,
      ],
    }));
  return (
    <>
      <h3>{title}</h3>
      <p class="intro">
        {ownCost != null && ownIncome != null && (
          <>
            The {what} income of the old in {focusName} is {fmt(ownIncome)}% of the {what} of all ages.
          </>
        )}
        {ownCost != null && frontier.includes(focus) && <> {focusName} is on the frontier.</>}
        {benchmark && benchmarkCost != null && ownCost != null && ownIncome != null && (
          <>
            {" "}
            In {benchmark.name} it is {fmt(outcome(benchmark)!.value)}%, for a cost of {fmt(benchmarkCost)}% instead of{" "}
            {fmt(ownCost)}%.
          </>
        )}
      </p>
      <ScatterChart
        points={points}
        xUnit="spending per person 65+, % of GNI per person 15–64"
        yUnit={yUnit}
        decimals={1}
        xReference={xReference}
        yReference={yReference}
        frontier={frontier}
        label={`Pension spending per old person against the ${what} income of the old, by country`}
      />
    </>
  );
}

function Body({ p, focusName }: { p: PensionComparison; focusName: string }) {
  const [total, setTotal] = useState(false);
  const rows = p.countries;
  const own = rows.find((r) => r.country === p.country);
  const m = p.medians;
  const lc = p.lifeCycle;
  const cost = (r: CountryPensions) => (total ? r.totalCost : r.publicCost);
  const ownReturn = own?.wageBillReturn ? p.returns.find((r) => r.entry.id === own.wageBillReturn!.id) : undefined;
  const cpp = p.returns.find((r) => r.entry.id === "ca-cpp");
  const accounts = p.accounts[p.accounts.length - 1];
  const sourceOf = (id: string) => p.sources.find((s) => s.indicator === id)?.provenance;
  const spendingSource = sourceOf("public-pension-spending");
  // Several indicators come from one dataset: cite each dataset once.
  const datasets = p.sources.filter(
    (s, i) => p.sources.findIndex((t) => t.provenance.dataset === s.provenance.dataset) === i,
  );

  const sourcesBars: Bar[] = rows
    .filter((r) => r.incomeSources[0] != null)
    .sort((a, b) => (b.incomeSources[0] ?? 0) - (a.incomeSources[0] ?? 0))
    .map((r) => {
      const sum = r.incomeSources.reduce<number>((s, v) => s + (v ?? 0), 0) || 100;
      return {
        id: r.country,
        label: r.name,
        emphasis: r.country === p.country,
        segments: r.incomeSources.map((v, i) => ({ value: ((v ?? 0) / sum) * 100, color: incomeSources[i].color })),
        note: `${fmt(r.incomeSources[0], 0)}% public`,
        detail: r.incomeSources.map((v, i) => `${incomeSources[i].name}: ${fmt(v)}%`),
      };
    });

  const assetBars: Bar[] = rows
    .filter((r) => r.assets != null)
    .sort((a, b) => b.assets!.value - a.assets!.value)
    .map((r) => ({
      id: r.country,
      label: r.name,
      emphasis: r.country === p.country,
      segments: [{ value: r.assets!.value }],
      note: `${fmt(r.assets!.value, 0)}%`,
      detail: [`${fmt(r.assets!.value, 1)}% of GDP in ${r.assets!.year}`],
    }));

  const curated = p.returns.filter((r) => !r.entry.id.endsWith("-wage-bill"));
  const returnBars = [...curated, ...(ownReturn ? [ownReturn] : [])]
    .sort((a, b) => a.entry.value - b.entry.value)
    .map((r) => returnBar(r, p.country));
  const wageBillBars = p.returns
    .filter((r) => r.entry.id.endsWith("-wage-bill"))
    .sort((a, b) => b.entry.value - a.entry.value)
    .map((r) => ({
      ...returnBar(r, p.country),
      label: rows.find((c) => c.country === r.entry.country)?.name ?? r.entry.country,
    }));

  const taxBars: Bar[] = [...p.taxFinancing]
    .sort((a, b) => b.share - a.share)
    .map((t) => ({
      id: `${t.country}-${t.scheme}`,
      label: `${rows.find((r) => r.country === t.country)?.name ?? t.country}: ${t.scheme}`,
      emphasis: t.country === p.country,
      segments: [{ value: t.share }],
      note: `${formatNumber(t.share, 1)}%`,
      detail: [`${t.year}`, t.note, t.source.label],
    }));

  const curve = {
    id: "curve",
    name: "Contribution rate needed",
    kind: "data" as const,
    points: p.curve.map((c) => ({
      t: c.realReturn,
      v: c.contributionRate,
      period: `${formatNumber(c.realReturn, 1)}%`,
    })),
  };

  return (
    <>
      <header class="page-head">
        <h1>Pensions across countries</h1>
        {own?.publicCost != null && m.publicCost != null ? (
          <p class="lede">
            For each person of 65 and over, the state in {focusName} spends {fmt(own.publicCost, 0)}% of the national
            income of a person of working age, against a median of {fmt(m.publicCost, 0)}% in the {rows.length}{" "}
            countries compared.
            {own.totalCost != null && m.totalCost != null && (
              <>
                {" "}
                Counting private pensions too, it is {fmt(own.totalCost, 0)}% against {fmt(m.totalCost, 0)}%.
              </>
            )}{" "}
            Dividing by the number of old people removes demography; dividing by national income removes income and
            price levels.
          </p>
        ) : (
          <p class="lede">The OECD publishes no pension spending for {focusName}.</p>
        )}
      </header>

      {own && (
        <dl class="figures">
          <Figure label={`Public cost per person 65+, ${own.publicSpending?.year ?? ""}`}>
            {fmt(own.publicCost)}% <span class="muted">median {fmt(m.publicCost)}%</span>
          </Figure>
          <Figure label={`Income of people 66+, ${own.relativeIncome?.year ?? ""}`}>
            {fmt(own.relativeIncome?.value)}% <span class="muted">median {fmt(m.relativeIncome)}%</span>
          </Figure>
          <Figure label={`Pension assets, ${own.assets?.year ?? ""}`}>
            {fmt(own.assets?.value, 0)}% of GDP <span class="muted">median {fmt(m.assets, 0)}%</span>
          </Figure>
          <Figure label="Mandatory contributions, 2024">
            {fmt(own.contribution?.effective)}% <span class="muted">median {fmt(m.contribution)}%</span>
          </Figure>
          {accounts && (
            <Figure label={`State funds in the statutory scheme, ${accounts.accounts.year}`}>
              {fmt(accounts.stateShare)}% <span class="muted">of its spending</span>
            </Figure>
          )}
        </dl>
      )}

      <section class="panel">
        <h2>Cost and outcome</h2>
        <p class="intro">
          Left: the pension system costs less for each old person, measured against the national income of the
          working-age population. Up: the old live better relative to everyone else. The dashed lines are the medians.
          The solid line is the frontier: the countries no other country beats on both, so that along it more income for
          the old costs more. The average income of the old is pulled up by the richest among them; the median shows
          where the middle stands.
          {own?.publicCost != null && (
            <>
              {" "}
              {focusName} ranks {rank(rows, p.country, cost)} on cost, lowest first.
            </>
          )}
        </p>
        <div class="segmented" role="radiogroup" aria-label="Cost counted">
          <button role="radio" aria-checked={!total} onClick={() => setTotal(false)}>
            Public spending
          </button>
          <button role="radio" aria-checked={total} onClick={() => setTotal(true)}>
            Public and private
          </button>
        </div>
        <CostOutcome
          title="Average income"
          what="average"
          rows={rows}
          focus={p.country}
          focusName={focusName}
          cost={cost}
          outcome={(r) => r.relativeIncome}
          frontier={total ? p.totalFrontier : p.publicFrontier}
          xReference={total ? m.totalCost : m.publicCost}
          yReference={m.relativeIncome}
          yUnit="average income of people 66+, % of the average of all ages"
        />
        <CostOutcome
          title="Median income"
          what="median"
          rows={rows}
          focus={p.country}
          focusName={focusName}
          cost={cost}
          outcome={(r) => r.medianIncome}
          frontier={total ? p.totalMedianFrontier : p.publicMedianFrontier}
          xReference={total ? m.totalCost : m.publicCost}
          yReference={m.medianIncome}
          yUnit="median income of people over 65, % of the median of all ages"
        />
        {spendingSource && (
          <p class="source">
            Source: {spendingSource.provider}, <a href={spendingSource.url}>{spendingSource.label}</a>; World Bank,
            old-age dependency ratio. Private benefits from the OECD's social expenditure database, where published.
            Median incomes from the OECD's income distribution database.
          </p>
        )}
      </section>

      <section class="panel">
        <h2>Where the income of the old comes from</h2>
        <p class="intro">
          Where occupational pensions and capital pay a large part of old-age income, the state pays less for the same
          standard of living: part of every pension is the return on savings.
        </p>
        <ul class="legend" aria-label="Legend">
          {incomeSources.map((s) => (
            <li key={s.name}>
              <i class="swatch swatch-block" style={{ background: `var(${s.color})` }} /> {s.name}
            </li>
          ))}
        </ul>
        <BarChart
          bars={sourcesBars}
          unit="% of gross income of people 66+"
          decimals={0}
          max={100}
          label="Sources of the income of people aged 66 and over, by country"
        />
      </section>

      <section class="panel">
        <h2>Pension savings</h2>
        <p class="intro">Assets earmarked for retirement: pension funds, insurance contracts, book reserves.</p>
        <BarChart
          bars={assetBars}
          unit="% of GDP"
          decimals={0}
          reference={m.assets}
          label="Pension assets as a share of GDP, by country"
        />
      </section>

      <section class="panel">
        <h2>What a contribution earns</h2>
        <p class="intro">
          A pay-as-you-go scheme earns what the wage bill grows; a funded one what the capital market pays. Over a
          working life of {lc.workingYears} years and a retirement of {lc.retiredYears}, with real wages growing{" "}
          {fmt(lc.wageGrowth)}% a year, a pension of {fmt(lc.replacement, 0)}% of the final wage needs this share of
          every wage.
          {ownReturn && cpp && (
            <>
              {" "}
              At the real growth of {focusName}'s wage bill, {fmt(ownReturn.entry.value)}% a year in{" "}
              {ownReturn.entry.period}, that is {fmt(ownReturn.contributionRate, 0)}%; at the return of Canada's pension
              fund, {fmt(cpp.contributionRate, 0)}%.
            </>
          )}
        </p>
        <LineChart
          lines={[curve]}
          decimals={1}
          unit="contribution, % of wage"
          height={280}
          xDomain={[0, 6]}
          label="Contribution rate needed for the model pension, by real annual return"
        />
        <p class="source">Horizontal axis: real return per year, in percent.</p>
        <h3>Realised real returns</h3>
        <ul class="legend" aria-label="Legend">
          {(Object.keys(financingNames) as Financing[]).map((f) => (
            <li key={f}>
              <i class="swatch swatch-block" style={{ background: `var(${financingColor[f]})` }} />{" "}
              {capitalise(financingNames[f])}
            </li>
          ))}
          <li>
            <i class="swatch swatch-block" style={{ background: "var(--series)" }} /> {focusName}
          </li>
        </ul>
        <BarChart
          bars={returnBars}
          unit="% a year above inflation"
          decimals={1}
          label="Real returns of pension schemes"
        />
        <p class="source">
          Funded schemes and reserve funds: OECD, Pension Markets in Focus 2025, and the funds' reports; past returns
          carry market risk. Pay-as-you-go: real growth of the compensation of employees (Eurostat), deflated by
          consumer prices.
        </p>
        {wageBillBars.length > 0 && (
          <>
            <h3>The return of pay-as-you-go, country by country</h3>
            <BarChart
              bars={wageBillBars}
              unit="real growth of the wage bill, % a year"
              decimals={1}
              reference={m.wageBillReturn}
              label="Real growth of the wage bill over twenty years, by country"
            />
          </>
        )}
      </section>

      <section class="panel">
        <h2>Paid from taxes</h2>
        <p class="intro">
          The share of a public scheme's spending that general taxes pay. The schemes differ in what they cover, which
          the notes say.
        </p>
        <BarChart
          bars={taxBars}
          unit="% paid from general taxes"
          decimals={1}
          label="Tax-financed share of public pension schemes"
        />
        {p.accounts.length > 0 && (
          <div class="table-wrap">
            <table>
              <caption>Statutory pension scheme of {focusName}, billions</caption>
              <thead>
                <tr>
                  <th scope="col">Year</th>
                  <th scope="col" class="num">
                    Contributions
                  </th>
                  <th scope="col" class="num">
                    State funds
                  </th>
                  <th scope="col" class="num">
                    Spending
                  </th>
                  <th scope="col" class="num">
                    State share
                  </th>
                  <th scope="col">Source</th>
                </tr>
              </thead>
              <tbody>
                {p.accounts.map((a) => (
                  <tr key={a.accounts.year}>
                    <td>{a.accounts.year}</td>
                    <td class="num">{fmt(a.accounts.contributions)}</td>
                    <td class="num">{fmt(a.accounts.stateFunds)}</td>
                    <td class="num">{fmt(a.accounts.expenditure)}</td>
                    <td class="num">{fmt(a.stateShare)}%</td>
                    <td>
                      <a href={a.accounts.source.url}>{a.accounts.source.label}</a>
                    </td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        )}
      </section>

      <section class="panel">
        <h2>All countries</h2>
        <div class="table-wrap">
          <table class="pensions">
            <thead>
              <tr>
                <th scope="col">Country</th>
                <th scope="col" class="num">
                  Public cost per person 65+
                </th>
                <th scope="col" class="num">
                  With private
                </th>
                <th scope="col" class="num">
                  Income 66+
                </th>
                <th scope="col" class="num">
                  Poverty 66+
                </th>
                <th scope="col" class="num">
                  Replacement, mandatory
                </th>
                <th scope="col" class="num">
                  With voluntary
                </th>
                <th scope="col" class="num">
                  Contribution
                </th>
                <th scope="col" class="num">
                  Assets, % GDP
                </th>
                <th scope="col" class="num">
                  Wage-bill return
                </th>
                <th scope="col" class="num">
                  Public cost per point of income
                </th>
              </tr>
            </thead>
            <tbody>
              {[...rows]
                .sort((a, b) => (a.publicCost ?? Infinity) - (b.publicCost ?? Infinity))
                .map((r) => (
                  <tr key={r.country} class={r.country === p.country ? "focus" : undefined}>
                    <th scope="row">{r.name}</th>
                    <td class="num">{fmt(r.publicCost)}</td>
                    <td class="num">{fmt(r.totalCost)}</td>
                    <td class="num">{fmt(r.relativeIncome?.value)}</td>
                    <td class="num">{fmt(r.poverty?.value)}</td>
                    <td class="num">{fmt(r.replacement)}</td>
                    <td class="num">{fmt(r.replacementVoluntary)}</td>
                    <td class="num">{fmt(r.contribution?.effective)}</td>
                    <td class="num">{fmt(r.assets?.value, 0)}</td>
                    <td class="num">{fmt(r.wageBillReturn?.value)}</td>
                    <td class="num">{fmt(r.costPerIncomePoint)}</td>
                  </tr>
                ))}
              <tr class="median">
                <th scope="row">Median</th>
                <td class="num">{fmt(m.publicCost)}</td>
                <td class="num">{fmt(m.totalCost)}</td>
                <td class="num">{fmt(m.relativeIncome)}</td>
                <td class="num">{fmt(m.poverty)}</td>
                <td class="num">{fmt(m.replacement)}</td>
                <td class="num">–</td>
                <td class="num">{fmt(m.contribution)}</td>
                <td class="num">{fmt(m.assets, 0)}</td>
                <td class="num">{fmt(m.wageBillReturn)}</td>
                <td class="num">{fmt(m.costPerIncomePoint)}</td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="method">
          <h3>How the figures are made</h3>
          <ul>
            <li>
              Public cost per person 65+ is public pension spending in % of gross national income divided by the people
              of 65 and over per person of 15–64, in the same year. It is the spending on each old person in % of the
              national income of each person of working age.
            </li>
            <li>
              The OECD gives spending in % of GDP; it is turned into % of GNI with the World Bank's GDP and GNI of the
              same year, in the national currency. GNI leaves out income that leaves the country: the profits of
              foreign-owned firms, which make Ireland's GDP 40% larger than its GNI, and the wages of commuters from
              abroad, which do the same for Luxembourg. Measured against GDP, both would look cheaper than they are.
            </li>
            <li>
              The income of the old is equivalised disposable income: after taxes and transfers, per person, a
              household's income divided by the square root of its size. The average is the OECD's (Pensions at a
              Glance, people of 66 and over); the median is from its income distribution database (people over 65), the
              median of the old over the median of all ages in the same year.
            </li>
            <li>
              Public cost per point of income divides that by the income of people 66+ relative to everyone's: what the
              state spends for a given standard of living in old age.
            </li>
            <li>
              The working life is a model, not a forecast. The return of pay-as-you-go is that of the past twenty years;
              it shrinks as the workforce shrinks. Funded returns carry market risk, and moving from one system to the
              other makes one generation pay twice: for its parents' pensions and for its own.
            </li>
            <li>
              Pension per unit contributed adds up real amounts without discounting, which flatters high returns; the
              contribution rate is the fairer comparison.
            </li>
          </ul>
          <p class="source">
            Sources:{" "}
            {datasets.map((s, i) => (
              <span key={s.indicator}>
                {i > 0 && "; "}
                {s.provenance.provider}, <a href={s.provenance.url}>{s.provenance.label || s.provenance.dataset}</a>
              </span>
            ))}
            ; contribution rates from OECD, Pensions at a Glance 2025, Table 8.1.
          </p>
        </div>
      </section>
    </>
  );
}

export function Pensions({ data }: { data: CountryOverview }) {
  const p = useAsync(() => api.pensions(data.country.code), [data.country.code]);
  if (p.state !== "ready") return <Loading {...p} />;
  return <Body p={p.value} focusName={data.country.name} />;
}
