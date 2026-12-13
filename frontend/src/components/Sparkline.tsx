import { linear } from "../lib/scale";

/** A single series without axes, for a tile: the shape of the history, not its values. */
export function Sparkline({
  values,
  width = 220,
  height = 44,
}: {
  values: { t: number; v: number }[];
  width?: number;
  height?: number;
}) {
  // Nothing to draw, but the tile keeps its shape; the width follows the tile like the line's.
  if (values.length < 2) return <svg class="sparkline" width="100%" height={height} aria-hidden="true" />;
  const ts = values.map((p) => p.t);
  const vs = values.map((p) => p.v);
  const x = linear(Math.min(...ts), Math.max(...ts), 2, width - 6);
  const y = linear(Math.min(...vs), Math.max(...vs), height - 4, 4);
  const d = values.map((p, i) => `${i ? "L" : "M"}${x(p.t).toFixed(1)},${y(p.v).toFixed(1)}`).join("");
  const last = values[values.length - 1];
  return (
    <svg
      class="sparkline"
      width="100%"
      height={height}
      viewBox={`0 0 ${width} ${height}`}
      preserveAspectRatio="none"
      aria-hidden="true"
    >
      <path d={d} vector-effect="non-scaling-stroke" />
      <circle cx={x(last.t)} cy={y(last.v)} r={3} />
    </svg>
  );
}
