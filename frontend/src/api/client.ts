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

import { getLocale, messages, sourceLocale, type Locale } from "../i18n";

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
  if (!res.ok) throw new ApiFailure(res.status, messages().app.missing(path, res.status));
  // A development server answers a missing file with its index page: that is no file either.
  const body = await res.json().catch(() => undefined);
  if (body === undefined) throw new ApiFailure(404, messages().app.missing(path, null));
  return body as T;
}

/** The file name of a view of a series, as `Polity.Site.viewFile` writes it. */
export function viewFile(transform: string): string {
  return transform === "" ? "published" : transform.replaceAll(":", "-").replaceAll(",", "+");
}

/** The directory of a language's own files: none for English, `de/` for German. */
function dir(locale: Locale): string {
  return locale === sourceLocale ? "" : `${locale}/`;
}

/** A page in a language, and whether it is the English instead because it is not translated. */
export interface Localised<T> {
  value: T;
  fallback: boolean;
}

/**
 * The files of the site. Lists, models and the catalog exist in every language (an entry not yet
 * translated carries `fallback: true`); an analysis exists in a language only once it is
 * translated, and is read in English otherwise. Countries and series are the same in every
 * language.
 */
export const site = {
  analyses: (locale: Locale = getLocale()) => file<Summary[]>(`${dir(locale)}analyses.json`),
  analysis: async (slug: string, locale: Locale = getLocale()): Promise<Localised<Page>> => {
    const path = `analyses/${enc(slug)}.json`;
    if (locale === sourceLocale) return { value: await file<Page>(path), fallback: false };
    try {
      return { value: await file<Page>(`${dir(locale)}${path}`), fallback: false };
    } catch (e) {
      if (!(e instanceof ApiFailure && e.status === 404)) throw e;
      return { value: await file<Page>(path), fallback: true };
    }
  },
  models: (locale: Locale = getLocale()) => file<ModelPage[]>(`${dir(locale)}models.json`),
  catalog: (locale: Locale = getLocale()) => file<CatalogResponse>(`${dir(locale)}catalog.json`),
  country: (c: string) => file<CountryOverview>(`countries/${enc(c)}.json`),
  series: (c: string, indicator: string, transform = "") =>
    file<SeriesView>(`series/${enc(c)}/${enc(indicator)}/${viewFile(transform)}.json`),
};
