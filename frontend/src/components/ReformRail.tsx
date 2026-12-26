import type { Reform } from "../api/client";
import { fractionalYear, upcoming } from "../lib/format";
import { href } from "../lib/router";
import { linear } from "../lib/scale";
import { messages } from "../i18n";

/**
 * Every catalogued reform on one time line: the context every series is read against.
 * Laws and policies sit above the line, events below.
 */
export function ReformRail({
  reforms,
  from,
  to,
  current,
}: {
  reforms: Reform[];
  from: number;
  to: number;
  current?: string;
}) {
  const x = linear(from, to, 0, 100);
  const words = messages().rail;
  const decades: number[] = [];
  for (let d = Math.ceil(from / 10) * 10; d <= to; d += 10) decades.push(d);
  return (
    <nav class="rail" aria-label={words.label}>
      <div class="rail-track">
        {decades.map((d) => (
          <span key={d} class="rail-decade" style={{ left: `${x(d)}%` }}>
            {d}
          </span>
        ))}
        {reforms.map((r) => {
          const t = fractionalYear(r.date);
          if (t < from || t > to) return null;
          return (
            <a
              key={r.id}
              href={href(["analyses", `reform-${r.id}`])}
              class={`rail-tick rail-${r.kind === "event" ? "event" : "policy"}${upcoming(r) ? " rail-upcoming" : ""}${r.id === current ? " rail-current" : ""}`}
              style={{ left: `${x(t)}%` }}
              title={`${r.title} (${r.date.slice(0, 4)}${upcoming(r) ? words.toCome : ""})`}
            >
              <span class="sr-only">
                {r.title}, {r.date.slice(0, 4)}
              </span>
            </a>
          );
        })}
      </div>
      <p class="rail-legend">
        <span class="rail-key rail-key-policy" /> {words.policies} <span class="rail-key rail-key-event" />{" "}
        {words.events} <span class="rail-key rail-key-upcoming" /> {words.upcoming}
      </p>
    </nav>
  );
}
