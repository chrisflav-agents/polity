import { useState } from "preact/hooks";
import type { CrisisEpisode, CrisisYear } from "../api/client";
import { crisisDomains } from "../lib/format";
import { href } from "../lib/router";
import { linear } from "../lib/scale";
import { useWidth } from "./LineChart";

const margin = { top: 8, right: 12, bottom: 30, left: 150 };
const rowH = 26;
const barH = 14;
const concurrentH = 48;

/**
 * Every crisis as a bar over the years it lasted, one row per domain, and below them how many
 * domains were in crisis in each year.
 */
export function CrisisTimeline({
  episodes,
  years,
  country,
  from,
  to,
}: {
  episodes: CrisisEpisode[];
  years: CrisisYear[];
  country: string;
  from: number;
  to: number;
}) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<CrisisEpisode | null>(null);
  const [hoverYear, setHoverYear] = useState<CrisisYear | null>(null);
  const innerW = width - margin.left - margin.right;
  const x = linear(from, to + 1, margin.left, margin.left + innerW);
  const rowsH = crisisDomains.length * rowH;
  const base = margin.top + rowsH + 12 + concurrentH;
  const height = base + margin.bottom;
  const most = Math.max(1, ...years.map((y) => y.domains.length));
  const yc = linear(0, most, base, base - concurrentH);
  const decades: number[] = [];
  for (let d = Math.ceil(from / 10) * 10; d <= to; d += 10) decades.push(d);
  const row = (domain: string) => crisisDomains.findIndex((c) => c.domain === domain);
  const tip = hover ?? null;
  const tipX = tip ? x((tip.firstYear + tip.lastYear + 1) / 2) : hoverYear ? x(hoverYear.year + 0.5) : 0;
  const flip = tipX > width * 0.6;
  return (
    <div class="chart" ref={ref}>
      <svg width={width} height={height} role="img" aria-label="Crises by domain and year">
        {decades.map((d) => (
          <g key={d}>
            <line class="grid" x1={x(d)} x2={x(d)} y1={margin.top} y2={base} />
            <text class="tick" x={x(d)} y={base + 18} text-anchor="middle">
              {d}
            </text>
          </g>
        ))}
        {crisisDomains.map((c, i) => (
          <text
            key={c.domain}
            class="row-label"
            x={margin.left - 10}
            y={margin.top + i * rowH + rowH / 2}
            text-anchor="end"
            dominant-baseline="middle"
          >
            {c.name}
          </text>
        ))}
        {episodes.map((e) => {
          const i = row(e.domain);
          const color = crisisDomains[i]?.color ?? "--series";
          const x0 = x(e.firstYear);
          const w = Math.max(4, x(e.lastYear + 1) - x0 - 2);
          const y0 = margin.top + i * rowH + (rowH - barH) / 2;
          const target = e.events[0];
          const bar = (
            <rect
              class={`episode${hover && hover.id !== e.id ? " dimmed" : ""}`}
              x={x0 + 1}
              y={y0}
              width={w}
              height={barH}
              rx={3}
              style={{ fill: `var(${color})` }}
              onPointerEnter={() => setHover(e)}
              onPointerLeave={() => setHover(null)}
              onFocus={() => setHover(e)}
              onBlur={() => setHover(null)}
              tabIndex={target ? undefined : 0}
              aria-label={`${e.title}, ${e.firstYear}${e.lastYear > e.firstYear ? `–${e.lastYear}` : ""}`}
            />
          );
          return target ? (
            <a key={e.id} href={href([country, "reforms", target])}>
              {bar}
            </a>
          ) : (
            <g key={e.id}>{bar}</g>
          );
        })}
        <text
          class="row-label"
          x={margin.left - 10}
          y={base - concurrentH / 2}
          text-anchor="end"
          dominant-baseline="middle"
        >
          Domains at once
        </text>
        {years.map((y) =>
          y.domains.length > 0 ? (
            <rect
              key={y.year}
              class="concurrent"
              x={x(y.year) + 1}
              y={yc(y.domains.length)}
              width={Math.max(1, x(y.year + 1) - x(y.year) - 2)}
              height={base - yc(y.domains.length)}
            />
          ) : null,
        )}
        <line class="axis" x1={margin.left} x2={margin.left + innerW} y1={base} y2={base} />
        {years.map((y) => (
          <rect
            key={`hit-${y.year}`}
            class="hit"
            x={x(y.year)}
            y={base - concurrentH}
            width={x(y.year + 1) - x(y.year)}
            height={concurrentH}
            onPointerEnter={() => setHoverYear(y)}
            onPointerLeave={() => setHoverYear(null)}
          />
        ))}
      </svg>
      {(tip || hoverYear) && (
        <div
          class="tooltip"
          style={{
            left: `${tipX + (flip ? -10 : 10)}px`,
            top: tip ? `${margin.top + row(tip.domain) * rowH + rowH}px` : `${base - concurrentH}px`,
            transform: flip ? "translateX(-100%)" : "none",
          }}
        >
          {tip ? (
            <>
              <strong>{tip.title}</strong>
              <span>
                {tip.firstYear}
                {tip.lastYear > tip.firstYear ? `–${tip.lastYear}` : ""}
                {tip.ongoing ? ", not over" : ""}
              </span>
              <span class="muted tooltip-wrap">{tip.basis}</span>
            </>
          ) : hoverYear ? (
            <>
              <strong>
                {hoverYear.year}: {hoverYear.domains.length} {hoverYear.domains.length === 1 ? "domain" : "domains"}
              </strong>
              {hoverYear.domains.map((d) => {
                const c = crisisDomains[row(d)];
                return (
                  <span key={d} class="tooltip-row">
                    <i class="swatch swatch-block" style={{ borderTopColor: `var(${c.color})` }} />
                    {c.name}
                  </span>
                );
              })}
            </>
          ) : null}
        </div>
      )}
    </div>
  );
}
