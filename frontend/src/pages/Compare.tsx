import { api } from "../api/client";
import type { CountryOverview, Indicator } from "../api/client";
import { Delta } from "../components/Delta";
import { categoryNames, categoryOrder, formatNumber, pointsUnit, relativeChange, changeDecimals } from "../lib/format";
import { href, setParams } from "../lib/router";
import { useAsync } from "../lib/useAsync";

export function Compare({
  data,
  indicators,
  params,
}: {
  data: CountryOverview;
  indicators: Indicator[];
  params: URLSearchParams;
}) {
  const country = data.country.code;
  const thisYear = new Date().getFullYear();
  const from = Number(params.get("from")) || 1995;
  const to = Number(params.get("to")) || thisYear - 2;
  const rows = useAsync(() => api.compare(country, from, to), [country, from, to]);
  const years: number[] = [];
  for (let y = thisYear; y >= 1960; y--) years.push(y);
  const byId = new Map(indicators.map((i) => [i.id, i]));
  const set = (p: { from?: number; to?: number }) => setParams([country, "compare"], { from, to, ...p });

  return (
    <>
      <header class="page-head">
        <h1>Then and now</h1>
        <p class="lede">
          Every indicator in two years, side by side. Where a year has no figure, the table uses the nearest year within
          two and shows which. Amounts in euros also appear after inflation.
        </p>
      </header>
      <div class="controls">
        <label>
          From
          <select value={from} onChange={(e) => set({ from: Number((e.target as HTMLSelectElement).value) })}>
            {years.map((y) => (
              <option key={y} value={y}>
                {y}
              </option>
            ))}
          </select>
        </label>
        <label>
          To
          <select value={to} onChange={(e) => set({ to: Number((e.target as HTMLSelectElement).value) })}>
            {years.map((y) => (
              <option key={y} value={y}>
                {y}
              </option>
            ))}
          </select>
        </label>
      </div>
      {rows.state === "loading" && <p class="status">Comparing…</p>}
      {rows.state === "error" && <p class="status status-error">{rows.message}</p>}
      {rows.state === "ready" && (
        <div class="table-wrap">
          <table class="compare">
            <thead>
              <tr>
                <th scope="col">Indicator</th>
                <th scope="col" class="num">
                  {from}
                </th>
                <th scope="col" class="num">
                  {to}
                </th>
                <th scope="col" class="num">
                  Change
                </th>
                <th scope="col" class="num">
                  After inflation
                </th>
              </tr>
            </thead>
            {categoryOrder.map((cat) => {
              const inCat = rows.value.filter((r) => byId.get(r.indicator)?.category === cat);
              if (!inCat.length) return null;
              return (
                <tbody key={cat}>
                  <tr class="group">
                    <th colSpan={5} scope="colgroup">
                      {categoryNames[cat]}
                    </th>
                  </tr>
                  {inCat.map((r) => {
                    const i = byId.get(r.indicator)!;
                    const rel = relativeChange(i);
                    const change = rel ? r.pctChange : r.change;
                    const cell = (v: number | null, y: number | null, asked: number) =>
                      v === null ? (
                        <span class="muted">no data</span>
                      ) : (
                        <>
                          {formatNumber(v, i.decimals)}
                          {y !== null && y !== asked && <span class="muted"> ({y})</span>}
                        </>
                      );
                    return (
                      <tr key={r.indicator}>
                        <th scope="row">
                          <a href={href([country, "explore", i.id])}>{i.name}</a>
                          <span class="unit-note">{i.unit}</span>
                        </th>
                        <td class="num">{cell(r.fromValue, r.fromYear, from)}</td>
                        <td class="num">{cell(r.toValue, r.toYear, to)}</td>
                        <td class="num">
                          {change !== null ? (
                            <Delta
                              change={change}
                              decimals={rel ? 1 : changeDecimals(i)}
                              suffix={rel ? "%" : pointsUnit(i)}
                              polarity={i.polarity}
                            />
                          ) : (
                            "–"
                          )}
                        </td>
                        <td class="num">
                          {r.realPctChange !== null ? (
                            <Delta change={r.realPctChange} decimals={1} suffix="%" polarity={i.polarity} />
                          ) : (
                            ""
                          )}
                        </td>
                      </tr>
                    );
                  })}
                </tbody>
              );
            })}
          </table>
        </div>
      )}
    </>
  );
}
