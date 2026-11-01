import { useEffect, useState } from "preact/hooks";

/** The current hash route: path segments and query parameters. */
export interface Route {
  segments: string[];
  params: URLSearchParams;
}

function parse(): Route {
  const raw = window.location.hash.replace(/^#\/?/, "");
  const [path, query = ""] = raw.split("?");
  return { segments: path.split("/").filter(Boolean).map(decodeURIComponent), params: new URLSearchParams(query) };
}

export function useRoute(): Route {
  const [route, setRoute] = useState(parse);
  useEffect(() => {
    const on = () => setRoute(parse());
    window.addEventListener("hashchange", on);
    return () => window.removeEventListener("hashchange", on);
  }, []);
  return route;
}

export function href(segments: string[], params: Record<string, string | number | undefined> = {}): string {
  const q = new URLSearchParams();
  for (const [k, v] of Object.entries(params)) if (v !== undefined && v !== "") q.set(k, String(v));
  const qs = q.toString();
  return `#/${segments.map(encodeURIComponent).join("/")}${qs ? `?${qs}` : ""}`;
}

/** Replace the query of the current route without adding a history entry. */
export function setParams(segments: string[], params: Record<string, string | number | undefined>): void {
  history.replaceState(null, "", href(segments, params));
  window.dispatchEvent(new HashChangeEvent("hashchange"));
}
