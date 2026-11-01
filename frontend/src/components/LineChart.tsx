import { useEffect, useMemo, useRef, useState } from "preact/hooks";
import { formatNumber } from "../lib/format";
import { linear, niceDomain, niceTicks } from "../lib/scale";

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

interface Props {
  lines: Line[];
  band?: Band;
  markers?: Marker[];
  decimals: number;
  unit: string;
  height?: number;
  /** A short description for screen readers. */
  label: string;
  xDomain?: [number, number];
}

const margin = { top: 30, right: 20, bottom: 30, left: 60 };

function useWidth<T extends HTMLElement>(): [preact.RefObject<T | null>, number] {
  const ref = useRef<T>(null);
  const [width, setWidth] = useState(640);
  useEffect(() => {
    if (!ref.current) return;
    const ro = new ResizeObserver(([e]) => setWidth(Math.max(280, Math.floor(e.contentRect.width))));
    ro.observe(ref.current);
    return () => ro.disconnect();
  }, []);
  return [ref, width];
}

function pathOf(points: { x: number; y: number }[]): string {
  return points.map((p, i) => `${i === 0 ? "M" : "L"}${p.x.toFixed(1)},${p.y.toFixed(1)}`).join("");
}

export function LineChart({ lines, band, markers = [], decimals, unit, height = 320, label, xDomain }: Props) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hoverT, setHoverT] = useState<number | null>(null);
  const [hoverMarker, setHoverMarker] = useState<Marker | null>(null);

  const all = lines.flatMap((l) => l.points);
  const ts = all.map((p) => p.t);
  const [t0, t1] = xDomain ?? [Math.floor(Math.min(...ts)), Math.ceil(Math.max(...ts))];
  const values = [...all.map((p) => p.v), ...(band?.points.flatMap((p) => [p.lo, p.hi]) ?? [])];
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

  if (all.length === 0) return <p class="empty">No observations in this range.</p>;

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

        {band && band.points.length > 1 && (
          <path
            class="band"
            d={
              pathOf(band.points.map((p) => ({ x: x(p.t), y: y(p.hi) }))) +
              pathOf([...band.points].reverse().map((p) => ({ x: x(p.t), y: y(p.lo) }))).replace(/^M/, "L") +
              "Z"
            }
          />
        )}

        {visibleMarkers.map((m) => (
          <g key={m.id} class={`marker${m.emphasis ? " marker-emphasis" : ""}`}>
            <line x1={x(m.t)} x2={x(m.t)} y1={margin.top - 6} y2={margin.top + innerH} />
            <circle cx={x(m.t)} cy={margin.top - 6} r={m.emphasis ? 5 : 4} />
            {m.emphasis && (
              <text
                x={x(m.t) + (x(m.t) > width * 0.7 ? -9 : 9)}
                y={margin.top - 2}
                text-anchor={x(m.t) > width * 0.7 ? "end" : "start"}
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
            d={pathOf(l.points.map((p) => ({ x: x(p.t), y: y(p.v) })))}
          />
        ))}

        {lines.length > 1 &&
          lines.map((l) => {
            const last = l.points[l.points.length - 1];
            if (!last) return null;
            return (
              <text
                key={l.id}
                class="direct-label"
                x={Math.min(x(last.t) + 6, width - 4)}
                y={y(last.v) - 8}
                text-anchor="end"
              >
                {l.name}
              </text>
            );
          })}

        {hoverT !== null && (
          <g class="crosshair">
            <line x1={x(hoverT)} x2={x(hoverT)} y1={margin.top} y2={margin.top + innerH} />
            {lines.map((l) => {
              const p = at(l, hoverT);
              return p ? <circle key={l.id} class={l.kind} cx={x(p.t)} cy={y(p.v)} r={4.5} /> : null;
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
          <span class="muted">Open the reform</span>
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
                <i class={`swatch swatch-${l.kind}`} />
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
