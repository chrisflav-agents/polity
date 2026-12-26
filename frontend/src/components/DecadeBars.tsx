import { useState } from "preact/hooks";
import type { CrisisDecade } from "../api/client";
import { crisisDomains } from "../lib/format";
import { linear, niceTicks } from "../lib/scale";
import { useWidth } from "./LineChart";

const margin = { top: 24, right: 12, bottom: 44, left: 36 };

/** The years of a decade that are counted. */
export function decadeYears(d: CrisisDecade): number {
  return d.throughYear - d.fromYear + 1;
}

/** The label of a decade, with its years if not all of them are counted. */
export function decadeLabel(d: CrisisDecade): string {
  return decadeYears(d) < 10 ? `${d.fromYear}–${String(d.throughYear).slice(2)}` : `${d.decade}s`;
}

/** A path for a bar segment, its top corners rounded if it ends the bar. */
function segment(x: number, y: number, w: number, h: number, round: boolean): string {
  const r = round ? Math.min(4, h, w / 2) : 0;
  return `M${x},${y + h}V${y + r}Q${x},${y} ${x + r},${y}H${x + w - r}Q${x + w},${y} ${x + w},${y + r}V${y + h}Z`;
}

/** Crises that began in each decade, stacked by domain. */
export function DecadeBars({ decades, height = 300 }: { decades: CrisisDecade[]; height?: number }) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<number | null>(null);
  const max = Math.max(1, ...decades.map((d) => d.total));
  const ticks = niceTicks(0, max, 4).filter((t) => Number.isInteger(t));
  const top = Math.max(max, ticks[ticks.length - 1] ?? max);
  const innerW = width - margin.left - margin.right;
  const innerH = height - margin.top - margin.bottom;
  const y = linear(0, top, margin.top + innerH, margin.top);
  const slot = innerW / Math.max(1, decades.length);
  const barW = Math.min(56, slot * 0.6);
  const cx = (i: number) => margin.left + slot * (i + 0.5);
  const h = hover !== null ? decades[hover] : null;
  return (
    <div class="chart" ref={ref}>
      <svg width={width} height={height} role="img" aria-label="Crises by the decade they began in, by domain">
        {ticks.map((t) => (
          <g key={t}>
            <line class="grid" x1={margin.left} x2={margin.left + innerW} y1={y(t)} y2={y(t)} />
            <text class="tick" x={margin.left - 8} y={y(t)} text-anchor="end" dominant-baseline="middle">
              {t}
            </text>
          </g>
        ))}
        <text class="unit" x={margin.left} y={12}>
          crises begun
        </text>
        {decades.map((d, i) => {
          const shown = crisisDomains
            .map((c) => ({ ...c, n: d.counts.find((x) => x.domain === c.domain)?.count ?? 0 }))
            .filter((c) => c.n > 0);
          let base = 0;
          return (
            <g key={d.decade} class={hover !== null && hover !== i ? "dimmed" : undefined}>
              {shown.map((c, k) => {
                const y0 = y(base);
                base += c.n;
                const y1 = y(base);
                return (
                  <path
                    key={c.domain}
                    class="bar-segment"
                    style={{ fill: `var(${c.color})` }}
                    d={segment(cx(i) - barW / 2, y1, barW, y0 - y1, k === shown.length - 1)}
                  />
                );
              })}
              <text class="bar-total" x={cx(i)} y={y(d.total) - 6} text-anchor="middle">
                {d.total}
              </text>
              <text class="tick" x={cx(i)} y={margin.top + innerH + 18} text-anchor="middle">
                {decadeLabel(d)}
              </text>
              {decadeYears(d) < 10 && (
                <text class="tick" x={cx(i)} y={margin.top + innerH + 34} text-anchor="middle">
                  {decadeYears(d)} yrs
                </text>
              )}
              <rect
                class="hit"
                x={cx(i) - slot / 2}
                y={margin.top}
                width={slot}
                height={innerH}
                tabIndex={0}
                aria-label={`${decadeLabel(d)}: ${d.total} crises in ${decadeYears(d)} years`}
                onPointerEnter={() => setHover(i)}
                onPointerLeave={() => setHover(null)}
                onFocus={() => setHover(i)}
                onBlur={() => setHover(null)}
              />
            </g>
          );
        })}
        <line
          class="axis"
          x1={margin.left}
          x2={margin.left + innerW}
          y1={margin.top + innerH}
          y2={margin.top + innerH}
        />
      </svg>
      {h && hover !== null && (
        <div
          class="tooltip"
          style={{
            left: `${cx(hover) + (cx(hover) > width * 0.6 ? -barW / 2 - 10 : barW / 2 + 10)}px`,
            top: `${margin.top}px`,
            transform: cx(hover) > width * 0.6 ? "translateX(-100%)" : "none",
          }}
        >
          <strong>
            {decadeLabel(h)}: {h.total} crises in {decadeYears(h)} years
          </strong>
          {crisisDomains.map((c) => {
            const n = h.counts.find((x) => x.domain === c.domain)?.count ?? 0;
            return n > 0 ? (
              <span key={c.domain} class="tooltip-row">
                <i class="swatch swatch-block" style={{ borderTopColor: `var(${c.color})` }} />
                {c.name}
                <b>{n}</b>
              </span>
            ) : null;
          })}
          <span class="muted">
            {(h.total / decadeYears(h)).toFixed(2)} a year; {h.distinct} counted once per event
          </span>
          <span class="muted">
            {h.yearsInCrisis} of {decadeYears(h)} years in crisis, up to {h.mostConcurrent} domains at once
          </span>
          {h.incomplete.length > 0 && (
            <span class="muted">Counted from {h.fromYear}, the first year with data in every domain</span>
          )}
        </div>
      )}
    </div>
  );
}
