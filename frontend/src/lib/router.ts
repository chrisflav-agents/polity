import { useEffect, useState } from "preact/hooks";
import { getLocale, isLocale, preferredLocale, setLocale, storeLocale, type Locale } from "../i18n";

/**
 * The current hash route: its language, path segments and query parameters. The language is the
 * first segment of the address (`#/de/analyses/pensions`); `segments` are the ones after it.
 */
export interface Route {
  locale: Locale;
  segments: string[];
  params: URLSearchParams;
}

/**
 * Read the address. One without a language (`#/analyses/pensions`, as links from before there
 * were languages) gets the stored or the browser's language; `rewrite` is then the address that
 * carries it. The site is shown in the route's language: the language is set here, before the
 * page renders, so that its first render is already in it.
 */
export function parse(): Route & { rewrite?: string } {
  const raw = window.location.hash.replace(/^#\/?/, "");
  const [path, query = ""] = raw.split("?");
  const all = path.split("/").filter(Boolean).map(decodeURIComponent);
  const params = new URLSearchParams(query);
  let locale: Locale;
  let segments: string[];
  let rewrite: string | undefined;
  if (isLocale(all[0])) {
    locale = all[0];
    segments = all.slice(1);
  } else {
    locale = preferredLocale();
    segments = all;
    rewrite = hrefIn(locale, segments, Object.fromEntries(params));
  }
  setLocale(locale);
  return { locale, segments, params, rewrite };
}

/**
 * The current route, following the address. An address without a language is rewritten to carry
 * it, after the render and without a new history entry.
 */
export function useRoute(): Route {
  const [route, setRoute] = useState(parse);
  useEffect(() => {
    if (route.rewrite !== undefined) history.replaceState(null, "", route.rewrite);
  }, [route]);
  useEffect(() => {
    const on = () => setRoute(parse());
    window.addEventListener("hashchange", on);
    return () => window.removeEventListener("hashchange", on);
  }, []);
  return route;
}

/** The address of a route in a language. */
export function hrefIn(
  locale: Locale,
  segments: string[],
  params: Record<string, string | number | undefined> = {},
): string {
  const q = new URLSearchParams();
  for (const [k, v] of Object.entries(params)) if (v !== undefined && v !== "") q.set(k, String(v));
  const qs = q.toString();
  return `#/${[locale, ...segments].map(encodeURIComponent).join("/")}${qs ? `?${qs}` : ""}`;
}

/** The address of a route in the current language. */
export function href(segments: string[], params: Record<string, string | number | undefined> = {}): string {
  return hrefIn(getLocale(), segments, params);
}

/** Replace the query of the current route without adding a history entry. */
export function setParams(segments: string[], params: Record<string, string | number | undefined>): void {
  history.replaceState(null, "", href(segments, params));
  window.dispatchEvent(new HashChangeEvent("hashchange"));
}

/** Switch the language: kept for the next visit, and the same route shown in it. */
export function chooseLocale(locale: Locale, route: Pick<Route, "segments" | "params">): void {
  storeLocale(locale);
  history.pushState(null, "", hrefIn(locale, route.segments, Object.fromEntries(route.params)));
  window.dispatchEvent(new HashChangeEvent("hashchange"));
}
