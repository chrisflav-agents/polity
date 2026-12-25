import "@fontsource/atkinson-hyperlegible-next/400.css";
import "@fontsource/atkinson-hyperlegible-next/600.css";
import "@fontsource/atkinson-hyperlegible-next/700.css";
import "./styles.css";
import { render } from "preact";
import { api } from "./api/client";
import { Compare } from "./pages/Compare";
import { Crises } from "./pages/Crises";
import { Explorer } from "./pages/Explorer";
import { LivingStandards } from "./pages/LivingStandards";
import { Overview } from "./pages/Overview";
import { Pensions } from "./pages/Pensions";
import { ReformPage } from "./pages/ReformPage";
import { Reforms } from "./pages/Reforms";
import { Society } from "./pages/Society";
import { href, useRoute } from "./lib/router";
import { useAsync } from "./lib/useAsync";

const DEFAULT_COUNTRY = "DE";

function App() {
  const route = useRoute();
  const [code = DEFAULT_COUNTRY, page = "", arg] = route.segments;
  const catalog = useAsync(() => api.catalog(), []);
  const data = useAsync(() => api.country(code), [code]);

  const nav = [
    { page: "", label: "Overview" },
    { page: "explore", label: "Explore" },
    { page: "living", label: "Living standards" },
    { page: "society", label: "State and society" },
    { page: "pensions", label: "Pensions" },
    { page: "reforms", label: "Reforms" },
    { page: "compare", label: "Then and now" },
    { page: "crises", label: "Crises" },
  ];

  let body;
  if (catalog.state === "error" || data.state === "error") {
    const message = catalog.state === "error" ? catalog.message : data.state === "error" ? data.message : "";
    body = (
      <p class="status status-error">
        {message} Is the server running? Start it with <code>lake exe polity serve</code>.
      </p>
    );
  } else if (catalog.state === "loading" || data.state === "loading") {
    body = <p class="status">Loading…</p>;
  } else {
    const d = data.value;
    const indicators = catalog.value.indicators;
    body =
      page === "explore" ? (
        <Explorer
          data={d}
          indicators={indicators}
          indicatorId={arg ?? "consumption-per-capita"}
          params={route.params}
        />
      ) : page === "living" ? (
        <LivingStandards data={d} indicators={indicators} params={route.params} />
      ) : page === "society" ? (
        <Society data={d} indicators={indicators} />
      ) : page === "reforms" && arg ? (
        <ReformPage data={d} indicators={indicators} reformId={arg} params={route.params} />
      ) : page === "reforms" ? (
        <Reforms data={d} indicators={indicators} />
      ) : page === "pensions" ? (
        <Pensions data={d} />
      ) : page === "crises" ? (
        <Crises data={d} indicators={indicators} />
      ) : page === "compare" ? (
        <Compare data={d} indicators={indicators} params={route.params} />
      ) : (
        <Overview data={d} indicators={indicators} families={catalog.value.families} />
      );
  }

  return (
    <>
      <a class="skip" href="#main">
        Skip to content
      </a>
      <header class="masthead">
        <a class="brand" href={href([code])}>
          Polity
        </a>
        <nav aria-label="Sections">
          {nav.map((n) => (
            <a
              key={n.page}
              href={href(n.page ? [code, n.page] : [code])}
              aria-current={page === n.page ? "page" : undefined}
            >
              {n.label}
            </a>
          ))}
        </nav>
        {catalog.state === "ready" && (
          <label class="country">
            <span class="sr-only">Country</span>
            <select
              value={code}
              onChange={(e) => (window.location.hash = href([(e.target as HTMLSelectElement).value, page]))}
            >
              {catalog.value.countries.map((c) => (
                <option key={c.code} value={c.code}>
                  {c.name}
                </option>
              ))}
            </select>
          </label>
        )}
      </header>
      <main id="main">{body}</main>
      <footer class="colophon">
        Data from the World Bank, Eurostat, the OECD, Our World in Data, Reporters Without Borders and DAWUM, refreshed
        with <code>lake exe polity fetch</code>. Changes around a reform show what happened, not what caused it.
      </footer>
    </>
  );
}

render(<App />, document.getElementById("app")!);
