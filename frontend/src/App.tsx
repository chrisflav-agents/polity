import { site } from "./api/client";
import { Loading } from "./components/Panels";
import { locales, messages } from "./i18n";
import { rich } from "./i18n/rich";
import { AnalysisIndex, AnalysisPage } from "./pages/Analysis";
import { Explorer } from "./pages/Explorer";
import { Overview } from "./pages/Overview";
import { ModelIndex, ModelView } from "./pages/Models";
import { chooseLocale, href, hrefIn, useRoute, type Route } from "./lib/router";
import { useAsync } from "./lib/useAsync";

const DEFAULT_COUNTRY = "DE";

/** The data browser: every stored series of a country. */
function Data({ code, indicatorId, params }: { code: string; indicatorId?: string; params: URLSearchParams }) {
  const catalog = useAsync(() => site.catalog(), []);
  const data = useAsync(() => site.country(code), [code]);
  if (catalog.state !== "ready")
    return <Loading state={catalog.state} message={catalog.state === "error" ? catalog.message : ""} />;
  if (data.state !== "ready")
    return <Loading state={data.state} message={data.state === "error" ? data.message : ""} />;
  // The country's file is the same in every language; the catalog has its name in the current one.
  const named = catalog.value.countries.find((c) => c.code === data.value.country.code);
  const value = named ? { ...data.value, country: { ...data.value.country, name: named.name } } : data.value;
  return (
    <>
      <label class="country">
        <span class="control-label">{messages().app.country}</span>
        <select
          value={code}
          onChange={(e) =>
            (window.location.hash = href(["data", (e.target as HTMLSelectElement).value, indicatorId ?? ""]))
          }
        >
          {catalog.value.countries.map((c) => (
            <option key={c.code} value={c.code}>
              {c.name}
            </option>
          ))}
        </select>
      </label>
      {indicatorId ? (
        <Explorer data={value} indicators={catalog.value.indicators} indicatorId={indicatorId} params={params} />
      ) : (
        <Overview data={value} indicators={catalog.value.indicators} families={catalog.value.families} />
      )}
    </>
  );
}

/** The languages, each a link to the current route in it. */
function LocaleSwitch({ route }: { route: Route }) {
  return (
    <nav class="locale-switch" aria-label={messages().app.language}>
      {locales.map((l) => (
        <a
          key={l.code}
          lang={l.code}
          hreflang={l.code}
          href={hrefIn(l.code, route.segments, Object.fromEntries(route.params))}
          aria-current={l.code === route.locale ? "true" : undefined}
          onClick={(e) => {
            e.preventDefault();
            chooseLocale(l.code, route);
          }}
        >
          {l.name}
        </a>
      ))}
    </nav>
  );
}

export function App() {
  const route = useRoute();
  const [section = "", arg, arg2] = route.segments;
  const t = messages(route.locale).app;

  const nav = [
    { section: "", label: t.nav.analyses },
    { section: "data", label: t.nav.data },
    { section: "models", label: t.nav.models },
  ];
  const current = section === "analyses" ? "" : section;

  const body =
    section === "analyses" && arg ? (
      <AnalysisPage slug={arg} at={route.params.get("at") ?? undefined} />
    ) : section === "models" && arg ? (
      <ModelView id={arg} />
    ) : section === "models" ? (
      <ModelIndex />
    ) : section === "data" ? (
      <Data code={arg ?? DEFAULT_COUNTRY} indicatorId={arg2} params={route.params} />
    ) : (
      <AnalysisIndex />
    );

  return (
    <>
      <a
        class="skip"
        href="#main"
        onClick={(e) => {
          // The hash holds the route: move the focus without changing it.
          e.preventDefault();
          document.getElementById("main")?.focus();
        }}
      >
        {t.skip}
      </a>
      <header class="masthead">
        <a class="brand" href={href([])}>
          Polity
        </a>
        <nav aria-label={t.sections}>
          {nav.map((n) => (
            <a
              key={n.section}
              href={href(n.section ? [n.section] : [])}
              aria-current={current === n.section ? "page" : undefined}
            >
              {n.label}
            </a>
          ))}
        </nav>
        <LocaleSwitch route={route} />
      </header>
      {/* Keyed on the language: a change renders every page afresh and reads its files again. */}
      <main id="main" tabIndex={-1} key={route.locale}>
        {body}
      </main>
      <footer class="colophon">
        {rich(t.footer, { fetch: <code>lake exe polity fetch</code>, build: <code>lake exe polity build-site</code> })}
      </footer>
    </>
  );
}
