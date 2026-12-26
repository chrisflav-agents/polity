import { useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks, tickDecimals } from "../lib/scale";
import { wrapText } from "../lib/text";
import { useWidth } from "./LineChart";
import { messages } from "../i18n";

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
  /**
   * The ids of the points no other point beats on both measures, ordered by x. Drawn as a step
   * line: at each x, the best y reached at that x or less.
   */
  frontier?: string[];
  /** A fitted curve drawn through the points, such as a regression line. */
  fit?: { x: number; y: number }[];
  height?: number;
  /** A short description for screen readers. */
  label: string;
}

const base = { top: 30, right: 24, bottom: 44, left: 56 };
/** The size of the unit captions, and the height of each of their lines. */
const unitPx = 12;
const lineHeight = 15;

/** Countries as dots on two measures, with a label beside each. */
export function ScatterChart({
  points,
  xUnit,
  yUnit,
  decimals,
  xReference,
  yReference,
  frontier = [],
  fit = [],
  height = 380,
  label,
}: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<ScatterPoint | null>(null);
  if (points.length === 0) return <p class="empty">{messages().charts.noCountry}</p>;

  // Captions too long for the chart are broken into lines; the margins make room for them.
  const yLines = wrapText(yUnit, width - base.left - 4, unitPx);
  const xLines = wrapText(xUnit, width - 8, unitPx);
  const margin = {
    ...base,
    top: base.top + (yLines.length - 1) * lineHeight,
    bottom: base.bottom + (xLines.length - 1) * lineHeight,
  };
  height += (yLines.length - 1 + xLines.length - 1) * lineHeight;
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
  const onFrontier = new Set(frontier);
  const steps = frontier.flatMap((id) => points.filter((p) => p.id === id));
  const last = steps[steps.length - 1];
  const stepPath =
    steps.length === 0
      ? ""
      : steps.map((p, i) => (i === 0 ? `M${x(p.x)},${y(p.y)}` : `H${x(p.x)}V${y(p.y)}`)).join("") +
        `H${margin.left + innerW}`;
  // The label sits above the run past the last point, or, where that is short, above the last step.
  const right = margin.left + innerW;
  const before = steps[steps.length - 2];
  const labelAt = !last
    ? null
    : !before || right - x(last.x) > 80
      ? { x: (x(last.x) + right) / 2, y: y(last.y) - 6 }
      : { x: (x(before.x) + x(last.x)) / 2, y: y(before.y) - 6 };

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
        <text class="unit">
          {yLines.map((l, k) => (
            <tspan key={k} x={margin.left} y={14 + k * lineHeight}>
              {l}
            </tspan>
          ))}
        </text>
        <text class="unit" text-anchor="end">
          {xLines.map((l, k) => (
            <tspan key={k} x={width - 4} y={height - 6 - (xLines.length - 1 - k) * lineHeight}>
              {l}
            </tspan>
          ))}
        </text>
        {xReference != null && (
          <line class="reference" x1={x(xReference)} x2={x(xReference)} y1={margin.top} y2={margin.top + innerH} />
        )}
        {yReference != null && (
          <line class="reference" x1={margin.left} x2={margin.left + innerW} y1={y(yReference)} y2={y(yReference)} />
        )}
        {fit.length > 1 && (
          <path
            class="fit"
            d={fit.map((p, i) => `${i === 0 ? "M" : "L"}${x(p.x).toFixed(1)},${y(p.y).toFixed(1)}`).join("")}
          />
        )}
        {stepPath && (
          <>
            <path class="frontier" d={stepPath} />
            {labelAt && (
              <text class="frontier-label" x={labelAt.x} y={labelAt.y} text-anchor="middle">
                {messages().charts.frontier}
              </text>
            )}
          </>
        )}
        {ordered.map((p) => (
          <g
            key={p.id}
            class={`dot${onFrontier.has(p.id) ? " dot-frontier" : ""}${p.emphasis ? " dot-emphasis" : ""}`}
            transform={`translate(${x(p.x).toFixed(1)},${y(p.y).toFixed(1)})`}
            onPointerEnter={() => setHover(p)}
            onPointerLeave={() => setHover(null)}
          >
            <circle r={p.emphasis ? 6 : 4.5} />
            {/* The frontier leaves its points to the right: their labels sit above left, clear of it. */}
            {onFrontier.has(p.id) ? (
              <text x={-6} y={-8} text-anchor="end">
                {p.label}
              </text>
            ) : (
              <text x={8} y={4}>
                {p.label}
              </text>
            )}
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
