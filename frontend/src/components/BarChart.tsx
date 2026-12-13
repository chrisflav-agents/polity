import { useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks, tickDecimals } from "../lib/scale";
import { useWidth } from "./LineChart";

export interface Segment {
  value: number;
  /** A colour token (`--cat-2`); the series colour or, for rows not emphasised, the marker grey. */
  color?: string;
}

export interface Bar {
  id: string;
  label: string;
  /** One segment for a plain bar, several stacked from the left. */
  segments: Segment[];
  /** Text after the bar; the total by default. */
  note?: string;
  emphasis?: boolean;
  /** Lines of the tooltip. */
  detail?: string[];
}

interface Props {
  bars: Bar[];
  unit: string;
  decimals: number;
  /** The end of the scale, if not the longest bar (100 for shares that add up). */
  max?: number;
  /** A reference value drawn as a dashed line, such as the median. */
  reference?: number | null;
  /** A short description for screen readers. */
  label: string;
}

const rowHeight = 22;

/** Horizontal bars, one row per item, labelled at the left and valued at the right. */
export function BarChart({ bars, unit, decimals, max, reference, label }: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<Bar | null>(null);
  if (bars.length === 0) return <p class="empty">No data.</p>;

  const narrow = width < 560;
  const longest = Math.max(...bars.map((b) => b.label.length));
  const margin = {
    top: 8,
    right: narrow ? 56 : 150,
    bottom: 28,
    left: Math.min(narrow ? 130 : 260, 12 + longest * 6.6),
  };
  const totals = bars.map((b) => b.segments.reduce((s, x) => s + x.value, 0));
  const [, end] = niceDomain(0, max ?? Math.max(...totals, reference ?? 0), 5);
  const innerW = width - margin.left - margin.right;
  const height = margin.top + margin.bottom + bars.length * rowHeight;
  const x = linear(0, end, margin.left, margin.left + innerW);
  const ticks = niceTicks(0, end, Math.max(2, Math.floor(innerW / 80)));
  const fill = (b: Bar, s: Segment) => (s.color ? `var(${s.color})` : b.emphasis ? "var(--series)" : "var(--marker)");
  const hoverIndex = hover ? bars.indexOf(hover) : -1;

  return (
    <div class="chart bars" ref={ref}>
      <svg width={width} height={height} role="img" aria-label={label}>
        {ticks.map((v) => (
          <g key={v}>
            <line class="grid" x1={x(v)} x2={x(v)} y1={margin.top} y2={height - margin.bottom} />
            <text class="tick" x={x(v)} y={height - margin.bottom + 16} text-anchor="middle">
              {formatNumber(v, tickDecimals(ticks))}
            </text>
          </g>
        ))}
        <text class="unit" x={margin.left + innerW} y={height - 2} text-anchor="end">
          {unit}
        </text>
        {reference != null && (
          <line class="reference" x1={x(reference)} x2={x(reference)} y1={margin.top} y2={height - margin.bottom} />
        )}
        {bars.map((b, i) => {
          const top = margin.top + i * rowHeight;
          let acc = 0;
          return (
            <g
              key={b.id}
              class={b.emphasis ? "bar-emphasis" : undefined}
              onPointerEnter={() => setHover(b)}
              onPointerLeave={() => setHover(null)}
            >
              <rect class="hit" x={0} y={top} width={width} height={rowHeight} />
              <text
                class="bar-label"
                x={margin.left - 8}
                y={top + rowHeight / 2}
                text-anchor="end"
                dominant-baseline="middle"
              >
                {b.label}
              </text>
              {b.segments.map((s, k) => {
                const from = acc;
                acc += Math.max(0, s.value);
                return (
                  <rect
                    key={k}
                    x={x(from)}
                    y={top + 4}
                    width={Math.max(s.value > 0 ? 1 : 0, x(acc) - x(from))}
                    height={rowHeight - 8}
                    style={{ fill: fill(b, s) }}
                  />
                );
              })}
              <text class="bar-note" x={x(acc) + 6} y={top + rowHeight / 2} dominant-baseline="middle">
                {b.note ?? formatNumber(totals[i], decimals)}
              </text>
            </g>
          );
        })}
      </svg>
      {hover && hover.detail && (
        <div
          class="tooltip"
          style={{ left: `${margin.left + 12}px`, top: `${margin.top + (hoverIndex + 1) * rowHeight}px` }}
        >
          <strong>{hover.label}</strong>
          {hover.detail.map((d) => (
            <span key={d} class="muted">
              {d}
            </span>
          ))}
        </div>
      )}
    </div>
  );
}
