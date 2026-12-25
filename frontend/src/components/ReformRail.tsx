import type { Reform } from "../api/client";
import { fractionalYear, upcoming } from "../lib/format";
import { href } from "../lib/router";
import { linear } from "../lib/scale";

/**
 * Every catalogued reform on one time line: the context every series is read against.
 * Laws and policies sit above the line, events below.
 */
export function ReformRail({
  reforms,
  country,
  from,
  to,
  current,
}: {
  reforms: Reform[];
  country: string;
  from: number;
  to: number;
  current?: string;
}) {
  const x = linear(from, to, 0, 100);
  const decades: number[] = [];
  for (let d = Math.ceil(from / 10) * 10; d <= to; d += 10) decades.push(d);
  return (
    <nav class="rail" aria-label="Reforms and events by date">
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
              href={href([country, "reforms", r.id])}
              class={`rail-tick rail-${r.kind === "event" ? "event" : "policy"}${upcoming(r) ? " rail-upcoming" : ""}${r.id === current ? " rail-current" : ""}`}
              style={{ left: `${x(t)}%` }}
              title={`${r.title} (${r.date.slice(0, 4)}${upcoming(r) ? ", to come" : ""})`}
            >
              <span class="sr-only">
                {r.title}, {r.date.slice(0, 4)}
              </span>
            </a>
          );
        })}
      </div>
      <p class="rail-legend">
        <span class="rail-key rail-key-policy" /> laws and policies <span class="rail-key rail-key-event" /> events{" "}
        <span class="rail-key rail-key-upcoming" /> to come
      </p>
    </nav>
  );
}
