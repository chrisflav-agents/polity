import { useEffect, useMemo, useRef, useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks } from "../lib/scale";
import { textWidth } from "../lib/text";
import { messages } from "../i18n";

export interface Point {
  /** Position in fractional years. */
  t: number;
  v: number;
  /** The period as published (`2015`, `2015-S1`). */
  period: string;
}

export interface Line {
  id: string;
  name: string;
  points: Point[];
  /** `data` is drawn in the series colour, `trend` as a dashed line in secondary ink. */
  kind: "data" | "trend";
  /** A colour token (`--cat-2`) for a data line among several; the series colour otherwise. */
  color?: string;
  /** The times of the points the line starts again at, after missing observations. */
  breaks?: number[];
}

/** The stroke of a line, for its marks and its swatches. */
export function lineColor(l: Pick<Line, "kind" | "color">): string {
  return l.color ? `var(${l.color})` : l.kind === "trend" ? "var(--trend)" : "var(--series)";
}

/** Place labels at `y`, moved apart so that none is closer than `gap` to the next. */
function spread(ys: number[], gap: number): number[] {
  const order = ys.map((y, i) => [y, i]).sort((a, b) => a[0] - b[0]);
  const out = [...ys];
  let last = -Infinity;
  for (const [y, i] of order) {
    out[i] = Math.max(y, last + gap);
    last = out[i];
  }
  return out;
}

export interface Band {
  name: string;
  points: { t: number; lo: number; hi: number }[];
}

export interface Marker {
  id: string;
  t: number;
  title: string;
  href: string;
  /** The marker the view is about: drawn in ink and labelled. */
  emphasis?: boolean;
}

/** A stretch of time shaded behind the lines: a crisis. */
export interface Span {
  id: string;
  title: string;
  /** Start and end in fractional years. */
  from: number;
  to: number;
}

interface Props {
  lines: Line[];
  band?: Band;
  spans?: Span[];
  markers?: Marker[];
  decimals: number;
  unit: string;
  height?: number;
  /** A short description for screen readers. */
  label: string;
  xDomain?: [number, number];
  /** Label each line at its end: on by default for two to five lines. */
  directLabels?: boolean;
}

const margin = { top: 30, right: 20, bottom: 30, left: 60 };

export function useWidth<T extends HTMLElement>(): [preact.RefObject<T | null>, number] {
  const ref = useRef<T>(null);
  const [width, setWidth] = useState(640);
  const observed = useRef<{ el: T; ro: ResizeObserver } | null>(null);
  // The element can appear after the first render, once data has come: watch whichever is current.
  useEffect(() => {
    const el = ref.current;
    if (observed.current?.el === el) return;
    observed.current?.ro.disconnect();
    observed.current = null;
    if (!el) return;
    const fit = (w: number) => setWidth(Math.max(280, Math.floor(w)));
    // Read the width at once, so the first drawing fits; the observer follows later changes.
    fit(el.getBoundingClientRect().width);
    const ro = new ResizeObserver(([e]) => fit(e.contentRect.width));
    ro.observe(el);
    observed.current = { el, ro };
  });
  useEffect(() => () => observed.current?.ro.disconnect(), []);
  return [ref, width];
}

/** An SVG path through the points; it moves without drawing to a point whose index is in `breaks`. */
function pathOf(points: { x: number; y: number }[], breaks: Set<number> = new Set()): string {
  return points.map((p, i) => `${i === 0 || breaks.has(i) ? "M" : "L"}${p.x.toFixed(1)},${p.y.toFixed(1)}`).join("");
}

/** The indices of a line's points that start a new segment. */
function breakIndices(l: Line): Set<number> {
  const ts = l.breaks ?? [];
  return new Set(l.points.flatMap((p, i) => (ts.some((t) => Math.abs(t - p.t) < 1e-6) ? [i] : [])));
}

export function LineChart({
  lines,
  band,
  spans = [],
  markers = [],
  decimals,
  unit,
  height = 320,
  label,
  xDomain,
  directLabels = lines.length > 1 && lines.length <= 5,
}: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hoverT, setHoverT] = useState<number | null>(null);
  const [hoverMarker, setHoverMarker] = useState<Marker | null>(null);

  const all = lines.flatMap((l) => l.points);
  const ts = all.map((p) => p.t);
  const [t0, t1] = xDomain ?? [Math.floor(Math.min(...ts)), Math.ceil(Math.max(...ts))];
  // A band from few observations can be far wider than the data: it is drawn cut off at half
  // the data's span beyond them, so that the lines stay readable.
  const lineMin = Math.min(...all.map((p) => p.v));
  const lineMax = Math.max(...all.map((p) => p.v));
  const slack = (lineMax - lineMin || Math.abs(lineMax) * 0.1 || 1) * 0.5;
  const cut = (v: number) => Math.min(lineMax + slack, Math.max(lineMin - slack, v));
  const bandShown = band && { ...band, points: band.points.map((p) => ({ ...p, lo: cut(p.lo), hi: cut(p.hi) })) };
  const values = [...all.map((p) => p.v), ...(bandShown?.points.flatMap((p) => [p.lo, p.hi]) ?? [])];
  const [v0, v1] = niceDomain(Math.min(...values), Math.max(...values), 5);
  const innerW = width - margin.left - margin.right;
  const innerH = height - margin.top - margin.bottom;
  const x = linear(t0, t1, margin.left, margin.left + innerW);
  const y = linear(v0, v1, margin.top + innerH, margin.top);
  const yTicks = niceTicks(v0, v1, 5);
  const xTicks = niceTicks(t0, t1, Math.max(2, Math.floor(innerW / 90))).filter((t) => Number.isInteger(t));
  const visibleMarkers = markers.filter((m) => m.t >= t0 && m.t <= t1);

  // Hover snaps to the periods of the first data line.
  const anchor = lines.find((l) => l.kind === "data") ?? lines[0];
  const anchorTs = useMemo(() => anchor?.points.map((p) => p.t) ?? [], [anchor]);
  const nearest = (t: number) =>
    anchorTs.reduce((best, c) => (Math.abs(c - t) < Math.abs(best - t) ? c : best), anchorTs[0]);

  const onMove = (e: PointerEvent) => {
    const rect = (e.currentTarget as SVGRectElement).getBoundingClientRect();
    const px = e.clientX - rect.left + margin.left;
    const t = t0 + ((px - margin.left) / innerW) * (t1 - t0);
    setHoverT(anchorTs.length ? nearest(t) : null);
  };

  if (all.length === 0) return <p class="empty">{messages().charts.noDataYears}</p>;

  const at = (l: Line, t: number) => l.points.find((p) => Math.abs(p.t - t) < 1e-6);
  const bandAt = (t: number) => band?.points.find((p) => Math.abs(p.t - t) < 1e-6);
  const hoverPeriod = hoverT !== null ? anchor?.points.find((p) => p.t === hoverT)?.period : undefined;
  const tooltipLeft = hoverT !== null ? x(hoverT) : 0;
  const flip = tooltipLeft > width * 0.6;

  return (
    <div class="chart" ref={ref}>
      <svg width={width} height={height} role="img" aria-label={label}>
        {yTicks.map((v) => (
          <g key={v}>
            <line class="grid" x1={margin.left} x2={margin.left + innerW} y1={y(v)} y2={y(v)} />
            <text class="tick" x={margin.left - 8} y={y(v)} text-anchor="end" dominant-baseline="middle">
              {formatNumber(v, Math.max(0, Math.min(decimals, 2)))}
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
        {xTicks.map((t) => (
          <text key={t} class="tick" x={x(t)} y={margin.top + innerH + 18} text-anchor="middle">
            {t}
          </text>
        ))}
        <text class="unit" x={margin.left} y={14}>
          {unit}
        </text>

        {spans
          .filter((s) => s.to > t0 && s.from < t1)
          .map((s) => (
            <rect
              key={s.id}
              class="span"
              x={x(Math.max(s.from, t0))}
              y={margin.top}
              width={x(Math.min(s.to, t1)) - x(Math.max(s.from, t0))}
              height={innerH}
            >
              <title>{s.title}</title>
            </rect>
          ))}

        {bandShown && bandShown.points.length > 1 && (
          <path
            class="band"
            d={
              pathOf(bandShown.points.map((p) => ({ x: x(p.t), y: y(p.hi) }))) +
              pathOf([...bandShown.points].reverse().map((p) => ({ x: x(p.t), y: y(p.lo) }))).replace(/^M/, "L") +
              "Z"
            }
          />
        )}

        {visibleMarkers.map((m) => (
          <g key={m.id} class={`marker${m.emphasis ? " marker-emphasis" : ""}`}>
            <line x1={x(m.t)} x2={x(m.t)} y1={margin.top - 6} y2={margin.top + innerH} />
            <circle cx={x(m.t)} cy={margin.top - 6} r={m.emphasis ? 5 : 4} />
            {m.emphasis && (
              // Right of the marker; moved left as far as it must to fit, but not over the axis.
              <text
                x={Math.max(margin.left, Math.min(x(m.t) + 9, width - textWidth(m.title, 12, 600)))}
                y={margin.top - 2}
              >
                {m.title}
              </text>
            )}
          </g>
        ))}

        {lines.map((l) => (
          <path
            key={l.id}
            class={l.kind === "data" ? "line" : "trend"}
            style={l.color ? { stroke: lineColor(l) } : undefined}
            d={pathOf(
              l.points.map((p) => ({ x: x(p.t), y: y(p.v) })),
              breakIndices(l),
            )}
          />
        ))}

        {lines.flatMap((l) => {
          // A point alone between two gaps has no segment to draw: it is drawn as a dot.
          const starts = breakIndices(l);
          const n = l.points.length;
          return l.points.flatMap((p, i) =>
            starts.size > 0 && (i === 0 || starts.has(i)) && (i === n - 1 || starts.has(i + 1))
              ? [
                  <circle
                    key={`${l.id}-${p.t}`}
                    class="lone"
                    style={{ fill: lineColor(l) }}
                    cx={x(p.t)}
                    cy={y(p.v)}
                    r={2.5}
                  />,
                ]
              : [],
          );
        })}

        {directLabels &&
          (() => {
            const ends = lines.map((l) => l.points[l.points.length - 1]);
            const ys = spread(
              ends.map((p) => (p ? y(p.v) - 8 : 0)),
              13,
            );
            return lines.map((l, i) =>
              ends[i] ? (
                <text
                  key={l.id}
                  class="direct-label"
                  x={Math.min(x(ends[i].t) + 6, width - 4)}
                  y={ys[i]}
                  text-anchor="end"
                >
                  {l.name}
                </text>
              ) : null,
            );
          })()}

        {hoverT !== null && (
          <g class="crosshair">
            <line x1={x(hoverT)} x2={x(hoverT)} y1={margin.top} y2={margin.top + innerH} />
            {lines.map((l) => {
              const p = at(l, hoverT);
              return p ? (
                <circle key={l.id} class={l.kind} style={{ fill: lineColor(l) }} cx={x(p.t)} cy={y(p.v)} r={4.5} />
              ) : null;
            })}
          </g>
        )}

        <rect
          class="hit"
          x={margin.left}
          y={margin.top}
          width={innerW}
          height={innerH}
          onPointerMove={onMove}
          onPointerLeave={() => setHoverT(null)}
        />

        {visibleMarkers.map((m) => (
          <a key={m.id} href={m.href} aria-label={m.title}>
            <rect
              class="marker-hit"
              x={x(m.t) - 8}
              y={margin.top - 16}
              width={16}
              height={20}
              onPointerEnter={() => setHoverMarker(m)}
              onPointerLeave={() => setHoverMarker(null)}
              onFocus={() => setHoverMarker(m)}
              onBlur={() => setHoverMarker(null)}
            />
          </a>
        ))}
      </svg>

      {hoverMarker && (
        <div class="tooltip" style={{ left: `${x(hoverMarker.t)}px`, top: "0px", transform: "translate(-50%, -100%)" }}>
          <strong>{hoverMarker.title}</strong>
          <span class="muted">{messages().charts.openReform}</span>
        </div>
      )}

      {hoverT !== null && !hoverMarker && hoverPeriod && (
        <div
          class="tooltip"
          style={{
            left: `${tooltipLeft + (flip ? -12 : 12)}px`,
            top: `${margin.top}px`,
            transform: flip ? "translateX(-100%)" : "none",
          }}
        >
          <strong>{hoverPeriod}</strong>
          {lines.map((l) => {
            const p = at(l, hoverT);
            return p ? (
              <span key={l.id} class="tooltip-row">
                <i class={`swatch swatch-${l.kind}`} style={{ borderTopColor: lineColor(l) }} />
                {l.name}
                <b>{formatNumber(p.v, decimals)}</b>
              </span>
            ) : null;
          })}
          {(() => {
            const b = bandAt(hoverT);
            return b ? (
              <span class="tooltip-row">
                <i class="swatch swatch-band" />
                {band!.name}
                <b>
                  {formatNumber(b.lo, decimals)} – {formatNumber(b.hi, decimals)}
                </b>
              </span>
            ) : null;
          })()}
        </div>
      )}
    </div>
  );
}
