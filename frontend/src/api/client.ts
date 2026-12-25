import type {
  CatalogResponse,
  ModelPage,
  Page,
  Summary,
  CountryOverview,
  CrisisOverview,
  Evaluation,
  PensionComparison,
  ReformDetail,
  SeriesView,
  TrendModel,
  YearComparison,
} from "./types.gen";

export * from "./types.gen";

/** An answer of the API other than 200, with the API's own message. */
export class ApiFailure extends Error {
  constructor(
    readonly status: number,
    message: string,
  ) {
    super(message);
  }
}

async function get<T>(path: string, params: Record<string, string | number | undefined> = {}): Promise<T> {
  const query = new URLSearchParams();
  for (const [k, v] of Object.entries(params)) if (v !== undefined && v !== "") query.set(k, String(v));
  const qs = query.toString();
  const res = await fetch(`/api/v1/${path}${qs ? `?${qs}` : ""}`);
  const body = await res.json().catch(() => ({ error: `The server answered ${res.status} without JSON.` }));
  if (!res.ok) throw new ApiFailure(res.status, body.error ?? `The server answered ${res.status}.`);
  return body as T;
}

const enc = encodeURIComponent;

export const api = {
  catalog: () => get<CatalogResponse>("catalog"),
  country: (c: string) => get<CountryOverview>(`countries/${enc(c)}`),
  series: (c: string, indicator: string, transform?: string) =>
    get<SeriesView>(`countries/${enc(c)}/series/${enc(indicator)}`, { transform }),
  family: (c: string, family: string, transform?: string) =>
    get<SeriesView[]>(`countries/${enc(c)}/families/${enc(family)}`, { transform }),
  compare: (c: string, from: number, to: number) => get<YearComparison[]>(`countries/${enc(c)}/compare`, { from, to }),
  pensions: (c: string) => get<PensionComparison>(`countries/${enc(c)}/pensions`),
  crises: (c: string) => get<CrisisOverview>(`countries/${enc(c)}/crises`),
  reform: (c: string, id: string, window?: number, model?: TrendModel) =>
    get<ReformDetail>(`countries/${enc(c)}/reforms/${enc(id)}`, { window, model }),
  evaluation: (c: string, id: string, indicator: string, window?: number, transform?: string, model?: TrendModel) =>
    get<Evaluation>(`countries/${enc(c)}/reforms/${enc(id)}/evaluation`, { indicator, window, transform, model }),
};

/** A file of the static site, written by `polity build-site` below `public/site`. */
async function file<T>(path: string): Promise<T> {
  const res = await fetch(`${import.meta.env.BASE_URL}site/${path}`);
  if (!res.ok) throw new ApiFailure(res.status, `No ${path} on the site (${res.status}).`);
  return (await res.json()) as T;
}

/** The file name of a view of a series, as `Polity.Site.viewFile` writes it. */
export function viewFile(transform: string): string {
  return transform === "" ? "published" : transform.replaceAll(":", "-").replaceAll(",", "+");
}

export const site = {
  analyses: () => file<Summary[]>("analyses.json"),
  analysis: (slug: string) => file<Page>(`analyses/${enc(slug)}.json`),
  models: () => file<ModelPage[]>("models.json"),
  catalog: () => file<CatalogResponse>("catalog.json"),
  country: (c: string) => file<CountryOverview>(`countries/${enc(c)}.json`),
  series: (c: string, indicator: string, transform = "") =>
    file<SeriesView>(`series/${enc(c)}/${enc(indicator)}/${viewFile(transform)}.json`),
};
