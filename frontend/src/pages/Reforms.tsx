import type { CountryOverview, Indicator } from "../api/client";
import { ReformRail } from "../components/ReformRail";
import { categoryNames, formatDate } from "../lib/format";
import { href } from "../lib/router";

const kindNames = { law: "Law", policy: "Policy", event: "Event" } as const;

export function Reforms({ data, indicators }: { data: CountryOverview; indicators: Indicator[] }) {
  const country = data.country.code;
  const names = new Map(indicators.map((i) => [i.id, i.name]));
  const thisYear = new Date().getFullYear();
  return (
    <>
      <header class="page-head">
        <h1>Reforms and events</h1>
        <p class="lede">
          The measures and events that most changed the series, in the order they took effect. Each one is compared with
          the trend of the indicators it was meant to move.
        </p>
      </header>
      <ReformRail reforms={data.reforms} country={country} from={1985} to={thisYear + 1} />
      <ol class="reform-list">
        {data.reforms.map((r) => (
          <li key={r.id}>
            <time dateTime={r.date}>{formatDate(r.date)}</time>
            <div>
              <h2>
                <a href={href([country, "reforms", r.id])}>{r.title}</a>
              </h2>
              <p class="native">{r.nativeTitle}</p>
              <p>{r.summary}</p>
              <p class="meta">
                {kindNames[r.kind]}, {categoryNames[r.category].toLowerCase()}. Looks at{" "}
                {r.indicators
                  .map((i) => names.get(i) ?? i)
                  .join(", ")
                  .toLowerCase()}
                .
              </p>
            </div>
          </li>
        ))}
      </ol>
    </>
  );
}
