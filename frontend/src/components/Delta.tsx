import { formatSigned, verdict } from "../lib/format";
import type { Polarity } from "../api/client";

/** A change with its direction and whether it is an improvement: arrow, sign and words, never colour alone. */
export function Delta({
  change,
  decimals,
  suffix,
  polarity,
}: {
  change: number;
  decimals: number;
  suffix: string;
  polarity: Polarity;
}) {
  const v = verdict(polarity, change);
  const arrow = change > 0 ? "▲" : change < 0 ? "▼" : "■";
  const words = v === "better" ? "improvement" : v === "worse" ? "deterioration" : "";
  return (
    <span class={`delta delta-${v}`} title={words || undefined}>
      <span aria-hidden="true">{arrow}</span> {formatSigned(change, decimals, suffix)}
      {words && <span class="sr-only"> ({words})</span>}
    </span>
  );
}
