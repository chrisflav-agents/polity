import { formatNumber } from "../lib/format";

/** The numbers behind a chart. */
export function DataTable({
  columns,
  rows,
  decimals,
  caption,
}: {
  columns: string[];
  rows: (string | number | null)[][];
  decimals: number;
  caption: string;
}) {
  return (
    <div class="table-wrap">
      <table>
        <caption class="sr-only">{caption}</caption>
        <thead>
          <tr>
            {columns.map((c) => (
              <th key={c} scope="col">
                {c}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map((r, i) => (
            <tr key={i}>
              {r.map((c, j) => (
                <td key={j} class={typeof c === "number" ? "num" : undefined}>
                  {c === null ? "–" : typeof c === "number" ? formatNumber(c, decimals) : c}
                </td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}
