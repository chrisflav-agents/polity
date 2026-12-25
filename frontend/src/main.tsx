import "@fontsource/atkinson-hyperlegible-next/400.css";
import "@fontsource/atkinson-hyperlegible-next/600.css";
import "@fontsource/atkinson-hyperlegible-next/700.css";
import "./styles.css";
import { render } from "preact";
import { site } from "./api/client";
import { Loading } from "./components/Panels";
import { AnalysisIndex, AnalysisPage } from "./pages/Analysis";
import { Explorer } from "./pages/Explorer";
import { Overview } from "./pages/Overview";
import { ModelIndex, ModelView } from "./pages/Models";
import { href, useRoute } from "./lib/router";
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
  return (
    <>
      <label class="country">
        <span class="control-label">Country</span>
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
        <Explorer data={data.value} indicators={catalog.value.indicators} indicatorId={indicatorId} params={params} />
      ) : (
        <Overview data={data.value} indicators={catalog.value.indicators} families={catalog.value.families} />
      )}
    </>
  );
}

function App() {
  const route = useRoute();
  const [section = "", arg, arg2] = route.segments;

  const nav = [
    { section: "", label: "Analyses" },
    { section: "data", label: "Data" },
    { section: "models", label: "Models" },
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
      <a class="skip" href="#main">
        Skip to content
      </a>
      <header class="masthead">
        <a class="brand" href={href([])}>
          Polity
        </a>
        <nav aria-label="Sections">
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
      </header>
      <main id="main">{body}</main>
      <footer class="colophon">
        Data from the World Bank, Eurostat, the OECD, Our World in Data, Reporters Without Borders, DAWUM and the
        Federal Statistical Office, refreshed with <code>lake exe polity fetch</code> and published with{" "}
        <code>lake exe polity build-site</code>.
      </footer>
    </>
  );
}

render(<App />, document.getElementById("app")!);
