import { useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks, tickDecimals } from "../lib/scale";
import { useWidth } from "./LineChart";

export interface ScatterPoint {
  id: string;
  /** A short label drawn beside the dot (`DE`). */
  label: string;
  /** The name shown in the tooltip. */
  name: string;
  x: number;
  y: number;
  /** The point the view is about: drawn in the series colour and labelled in ink. */
  emphasis?: boolean;
  /** Further lines of the tooltip. */
  detail?: string[];
}

interface Props {
  points: ScatterPoint[];
  xUnit: string;
  yUnit: string;
  decimals: number;
  /** Reference values drawn as dashed lines, such as the medians. */
  xReference?: number | null;
  yReference?: number | null;
  height?: number;
  /** A short description for screen readers. */
  label: string;
}

const margin = { top: 30, right: 24, bottom: 44, left: 56 };

/** Countries as dots on two measures, with a label beside each. */
export function ScatterChart({ points, xUnit, yUnit, decimals, xReference, yReference, height = 380, label }: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<ScatterPoint | null>(null);
  if (points.length === 0) return <p class="empty">No country has both figures.</p>;

  const xs = points.map((p) => p.x);
  const ys = points.map((p) => p.y);
  const [x0, x1] = niceDomain(Math.min(0, ...xs), Math.max(...xs), 6);
  const [y0, y1] = niceDomain(Math.min(...ys), Math.max(...ys), 5);
  const innerW = width - margin.left - margin.right;
  const innerH = height - margin.top - margin.bottom;
  const x = linear(x0, x1, margin.left, margin.left + innerW);
  const y = linear(y0, y1, margin.top + innerH, margin.top);
  const xTicks = niceTicks(x0, x1, Math.max(3, Math.floor(innerW / 80)));
  const yTicks = niceTicks(y0, y1, 5);
  // The emphasised point is drawn last, on top of the others.
  const ordered = [...points].sort((a, b) => Number(!!a.emphasis) - Number(!!b.emphasis));
  const flip = hover ? x(hover.x) > width * 0.6 : false;

  return (
    <div class="chart" ref={ref}>
      <svg width={width} height={height} role="img" aria-label={label}>
        {yTicks.map((v) => (
          <g key={`y${v}`}>
            <line class="grid" x1={margin.left} x2={margin.left + innerW} y1={y(v)} y2={y(v)} />
            <text class="tick" x={margin.left - 8} y={y(v)} text-anchor="end" dominant-baseline="middle">
              {formatNumber(v, tickDecimals(yTicks))}
            </text>
          </g>
        ))}
        <line
          class="axis"
          x1={margin.left}
          x2={margin.left + innerW}
          y1={margin.top + innerH}
          y2={margin.top + innerH}
        />
        {xTicks.map((v) => (
          <text key={`x${v}`} class="tick" x={x(v)} y={margin.top + innerH + 18} text-anchor="middle">
            {formatNumber(v, tickDecimals(xTicks))}
          </text>
        ))}
        <text class="unit" x={margin.left} y={14}>
          {yUnit}
        </text>
        <text class="unit" x={margin.left + innerW} y={height - 6} text-anchor="end">
          {xUnit}
        </text>
        {xReference != null && (
          <line class="reference" x1={x(xReference)} x2={x(xReference)} y1={margin.top} y2={margin.top + innerH} />
        )}
        {yReference != null && (
          <line class="reference" x1={margin.left} x2={margin.left + innerW} y1={y(yReference)} y2={y(yReference)} />
        )}
        {ordered.map((p) => (
          <g
            key={p.id}
            class={`dot${p.emphasis ? " dot-emphasis" : ""}`}
            transform={`translate(${x(p.x).toFixed(1)},${y(p.y).toFixed(1)})`}
            onPointerEnter={() => setHover(p)}
            onPointerLeave={() => setHover(null)}
          >
            <circle r={p.emphasis ? 6 : 4.5} />
            <text x={8} y={4}>
              {p.label}
            </text>
          </g>
        ))}
      </svg>
      {hover && (
        <div
          class="tooltip"
          style={{
            left: `${x(hover.x) + (flip ? -12 : 12)}px`,
            top: `${y(hover.y)}px`,
            transform: flip ? "translateX(-100%)" : "none",
          }}
        >
          <strong>{hover.name}</strong>
          <span>
            {formatNumber(hover.x, decimals)} · {formatNumber(hover.y, decimals)}
          </span>
          {hover.detail?.map((d) => (
            <span key={d} class="muted">
              {d}
            </span>
          ))}
        </div>
      )}
    </div>
  );
}
