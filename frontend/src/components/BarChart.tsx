import { useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks, tickDecimals } from "../lib/scale";
import { rem, textWidth, wrapText } from "../lib/text";
import { useWidth } from "./LineChart";
import { messages } from "../i18n";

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
/** The height of one line of a label above its bar, and of the unit below the axis. */
const lineHeight = 15;
const unitPx = 12;

/** Horizontal bars, one row per item, labelled at the left and valued at the right. */
export function BarChart({ bars, unit, decimals, max, reference, label }: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<Bar | null>(null);
  if (bars.length === 0) return <p class="empty">{messages().charts.noData}</p>;

  const totals = bars.map((b) => b.segments.reduce((s, x) => s + x.value, 0));
  const notes = bars.map((b, i) => b.note ?? formatNumber(totals[i], decimals));
  // Labels are measured bold: emphasised rows are.
  const labelPx = rem(0.78);
  const longest = Math.max(...bars.map((b) => textWidth(b.label, labelPx, 700)));
  // Labels too long for a column at the left go on lines of their own above each bar.
  const stacked = longest + 12 > width * 0.4;
  const labelLines = bars.map((b) => (stacked ? wrapText(b.label, width - 8, labelPx, 700) : [b.label]));
  const rowHeights = labelLines.map((l) => (stacked ? l.length * lineHeight + rowHeight : rowHeight));
  const tops = rowHeights.map((_, i) => rowHeights.slice(0, i).reduce((s, h) => s + h, 0));
  const unitLines = wrapText(unit, width - 8, unitPx);
  // A bar below zero runs left from it, with its note at its left end.
  const negative = totals.map((t) => t < 0);
  const noteWidth = (i: number) => textWidth(notes[i], labelPx, 700) + 12;
  const leftNotes = Math.max(0, ...notes.map((_, i) => (negative[i] ? noteWidth(i) : 0)));
  const margin = {
    top: 8,
    right: Math.max(0, ...notes.map((_, i) => (negative[i] ? 0 : noteWidth(i)))) + 4,
    bottom: 28 + unitLines.length * lineHeight,
    left: (stacked ? 4 : longest + 12) + leftNotes,
  };
  const [start, end] = niceDomain(Math.min(0, ...totals), max ?? Math.max(0, ...totals, reference ?? 0), 5);
  const innerW = width - margin.left - margin.right;
  const height = margin.top + margin.bottom + rowHeights.reduce((s, h) => s + h, 0);
  const x = linear(start, end, margin.left, margin.left + innerW);
  const ticks = niceTicks(start, end, Math.max(2, Math.floor(innerW / 80)));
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
        <text class="unit" text-anchor="end">
          {unitLines.map((l, k) => (
            <tspan key={k} x={width - 4} y={height - margin.bottom + 28 + (k + 1) * lineHeight - 4}>
              {l}
            </tspan>
          ))}
        </text>
        {reference != null && (
          <line class="reference" x1={x(reference)} x2={x(reference)} y1={margin.top} y2={height - margin.bottom} />
        )}
        {bars.map((b, i) => {
          const top = margin.top + tops[i];
          // The bar's band: the lower part of a stacked row, the whole of a plain one.
          const band = top + rowHeights[i] - rowHeight;
          let acc = 0;
          return (
            <g
              key={b.id}
              class={b.emphasis ? "bar-emphasis" : undefined}
              onPointerEnter={() => setHover(b)}
              onPointerLeave={() => setHover(null)}
            >
              <rect class="hit" x={0} y={top} width={width} height={rowHeights[i]} />
              <text class="bar-label" text-anchor={stacked ? "start" : "end"} dominant-baseline="middle">
                {labelLines[i].map((l, k) => (
                  <tspan
                    key={k}
                    x={stacked ? margin.left : margin.left - leftNotes - 8}
                    y={stacked ? top + 9 + k * lineHeight : top + rowHeight / 2}
                  >
                    {l}
                  </tspan>
                ))}
              </text>
              {negative[i] && (
                <rect
                  x={x(totals[i])}
                  y={band + 4}
                  width={x(0) - x(totals[i])}
                  height={rowHeight - 8}
                  style={{ fill: fill(b, b.segments[0]) }}
                />
              )}
              {b.segments.map((s, k) => {
                const from = acc;
                acc += Math.max(0, s.value);
                if (negative[i]) return null;
                return (
                  <rect
                    key={k}
                    x={x(from)}
                    y={band + 4}
                    width={Math.max(s.value > 0 ? 1 : 0, x(acc) - x(from))}
                    height={rowHeight - 8}
                    style={{ fill: fill(b, s) }}
                  />
                );
              })}
              <text
                class="bar-note"
                x={negative[i] ? x(totals[i]) - 6 : x(acc) + 6}
                y={band + rowHeight / 2}
                text-anchor={negative[i] ? "end" : "start"}
                dominant-baseline="middle"
              >
                {notes[i]}
              </text>
            </g>
          );
        })}
      </svg>
      {hover && hover.detail && (
        <div
          class="tooltip"
          style={{ left: `${margin.left + 12}px`, top: `${margin.top + tops[hoverIndex] + rowHeights[hoverIndex]}px` }}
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
