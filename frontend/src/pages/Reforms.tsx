import type { CountryOverview, Indicator } from "../api/client";
import { ReformRail } from "../components/ReformRail";
import { categoryNames, formatDate, statusNames, underWay, upcoming } from "../lib/format";
import type { Reform } from "../api/client";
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
          The laws, policies and events that most changed the series, in the order they took effect. Each is set against
          the trend of the indicators it was meant to move.
        </p>
      </header>
      <ReformRail reforms={data.reforms} country={country} from={1985} to={thisYear + 2} />
      <h2 class="list-head">Under way and to come</h2>
      <p class="intro">
        What these are expected to do is on record, and their trends are fixed before the data can show any effect.
      </p>
      <List reforms={data.reforms.filter(underWay)} country={country} names={names} />
      <h2 class="list-head">Earlier</h2>
      <List reforms={data.reforms.filter((r) => !underWay(r))} country={country} names={names} />
    </>
  );
}

function List({ reforms, country, names }: { reforms: Reform[]; country: string; names: Map<string, string> }) {
  return (
    <ol class="reform-list">
      {reforms.map((r) => (
        <li key={r.id}>
          <time dateTime={r.date}>{formatDate(r.date)}</time>
          <div>
            <h2>
              <a href={href([country, "reforms", r.id])}>{r.title}</a>
            </h2>
            <p class="native">{r.nativeTitle}</p>
            {upcoming(r) && <p class="status-line">{statusNames[r.status]}</p>}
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
  );
}
