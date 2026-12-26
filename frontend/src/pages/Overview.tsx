import type { CountryOverview, Family, Indicator, Series } from "../api/client";
import { Delta } from "../components/Delta";
import { ReformRail } from "../components/ReformRail";
import { Sparkline } from "../components/Sparkline";
import {
  annual,
  categoryNames,
  categoryOrder,
  formatNumber,
  midpoint,
  pointsUnit,
  relativeChange,
  changeDecimals,
} from "../lib/format";
import { href } from "../lib/router";
import { Untranslated } from "../components/Untranslated";
import { getLocale, isFallback, messages, sourceLocale } from "../i18n";

/** How far back a tile compares. */
const SPAN = 10;

export function Tile({ indicator, series, country }: { indicator: Indicator; series: Series; country: string }) {
  const obs = series.observations;
  const last = obs[obs.length - 1];
  const years = annual(obs);
  const end = years[years.length - 1];
  const start = years.find((y) => y.year === end.year - SPAN);
  let change: number | null = null;
  if (start && end) {
    change = relativeChange(indicator)
      ? start.value !== 0
        ? (end.value / start.value - 1) * 100
        : null
      : end.value - start.value;
  }
  return (
    <a class="tile" href={href(["data", country, indicator.id])}>
      <span class="tile-name" lang={isFallback(indicator) ? sourceLocale : undefined}>
        {indicator.name}
        {isFallback(indicator) && <Untranslated />}
      </span>
      <span class="tile-value">
        {formatNumber(last.value, indicator.decimals)}{" "}
        <span class="tile-unit" lang={isFallback(indicator) ? sourceLocale : undefined}>
          {indicator.unit}
        </span>
      </span>
      <span class="tile-period">{last.period}</span>
      <Sparkline values={obs.map((o) => ({ t: midpoint(o.period), v: o.value }))} />
      <span class="tile-change">
        {change !== null && start ? (
          <>
            <Delta
              change={change}
              decimals={relativeChange(indicator) ? 1 : changeDecimals(indicator)}
              suffix={relativeChange(indicator) ? "%" : pointsUnit(indicator)}
              polarity={indicator.polarity}
            />{" "}
            {messages().overview.since(start.year)}
          </>
        ) : (
          <span class="muted">
            {obs[0].period}–{last.period}
          </span>
        )}
      </span>
    </a>
  );
}

export function Overview({
  data,
  indicators,
  families,
}: {
  data: CountryOverview;
  indicators: Indicator[];
  families: Family[];
}) {
  const country = data.country.code;
  const byId = new Map(data.series.map((s) => [s.indicator, s]));
  // Of a family, only the member that stands for it gets a tile.
  const headlines = new Set(families.map((f) => f.headline));
  const shown = indicators.filter((i) => !i.family || headlines.has(i.id));
  const thisYear = new Date().getFullYear();
  return (
    <>
      <header class="page-head">
        <h1>
          {data.country.name} {/* In German, Germany's name is its native name: it is not written twice. */}
          {(getLocale() === sourceLocale || data.country.nativeName !== data.country.name) && (
            <span class="native">{data.country.nativeName}</span>
          )}
        </h1>
        <p class="lede">{messages().overview.lede(data.series.length, data.reforms.length)}</p>
      </header>
      <ReformRail reforms={data.reforms} from={1960} to={thisYear + 1} />
      {categoryOrder.map((cat) => {
        const inCat = shown.filter((i) => i.category === cat && byId.has(i.id));
        if (!inCat.length) return null;
        return (
          <section key={cat} class="category">
            <h2>{categoryNames[cat]}</h2>
            <div class="tiles">
              {inCat.map((i) => (
                <Tile key={i.id} indicator={i} series={byId.get(i.id)!} country={country} />
              ))}
            </div>
          </section>
        );
      })}
    </>
  );
}
