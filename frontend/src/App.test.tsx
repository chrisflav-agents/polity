// @vitest-environment happy-dom
import { render } from "preact";
import { act } from "preact/test-utils";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { App } from "./App";
import type { DocNode, Page, Summary, Trace } from "./api/client";
import { setLocale, STORAGE_KEY } from "./i18n";

const node = (kind: string, extra: Partial<DocNode> = {}): DocNode =>
  ({ kind, text: "", url: "", ref: "", start: 0, children: [], ...extra }) as DocNode;

const trace = (steps: Trace["steps"]): Trace => ({
  sources: [],
  series: [],
  steps,
  models: [],
  references: [],
  notes: [],
  fallback: null,
});

const summary: Summary = {
  slug: "demo",
  title: "A demonstration",
  date: "2026-12-26",
  summary: "What it asks.",
  tags: [],
  buildsOn: [],
  usedBy: [],
  figures: 0,
  fallback: null,
};

/** An English page with one number in its text, computed in two steps. */
const page: Page = {
  ...summary,
  listed: true,
  content: [node("para", { children: [node("text", { text: "The share is " }), node("value", { ref: "share" })] })],
  sections: [],
  figures: [],
  values: [
    {
      name: "share",
      source: "Polity/Analyses/Demo.lean:1",
      quantity: { value: 1234.5, decimals: 1, unit: "%", text: "" },
      trace: trace([
        { description: "Read the series", formula: null, model: null, fallback: null },
        { description: "Divide by the total", formula: null, model: null, fallback: true },
      ]),
    },
  ],
  series: [],
  source: "Polity/Analyses/Demo.lean:1",
};

/** The site's files, by path below `site/`; anything else is a 404. */
let files: Record<string, unknown> = {};
const requested: string[] = [];

beforeEach(() => {
  files = {
    "analyses.json": [summary],
    "de/analyses.json": [{ ...summary, fallback: true }],
    "analyses/demo.json": page,
    "models.json": [],
    "de/models.json": [],
  };
  requested.length = 0;
  vi.stubGlobal(
    "fetch",
    vi.fn(async (url: string) => {
      const path = String(url).replace(/^.*\/site\//, "");
      requested.push(path);
      return path in files
        ? new Response(JSON.stringify(files[path]), { status: 200 })
        : new Response("not found", { status: 404 });
    }),
  );
  localStorage.clear();
});

afterEach(() => {
  vi.unstubAllGlobals();
  setLocale("en");
});

function browser(...languages: string[]) {
  Object.defineProperty(navigator, "languages", { value: languages, configurable: true });
  Object.defineProperty(navigator, "language", { value: languages[0], configurable: true });
}

async function settle() {
  for (let i = 0; i < 5; i++) await act(async () => await new Promise((r) => setTimeout(r, 10)));
}

async function show(hash: string): Promise<HTMLElement> {
  history.replaceState(null, "", hash || window.location.pathname);
  const root = document.createElement("div");
  document.body.appendChild(root);
  render(<App />, root);
  await settle();
  return root;
}

function close(root: HTMLElement) {
  render(null, root);
  root.remove();
}

const navLabels = (root: HTMLElement) =>
  [...root.querySelectorAll("nav[aria-label] a:not([hreflang])")].map((a) => a.textContent);

describe("the language", () => {
  it("defaults to the browser's, and the address is given the language", async () => {
    browser("de-AT", "en");
    const root = await show("");
    expect(window.location.hash).toBe("#/de");
    expect(document.documentElement.lang).toBe("de");
    expect(navLabels(root)).toEqual(["Analysen", "Daten", "Modelle"]);
    expect(requested).toContain("de/analyses.json");
    close(root);
  });

  it("is English for a browser in a language the site does not have", async () => {
    browser("fr-FR");
    const root = await show("");
    expect(window.location.hash).toBe("#/en");
    expect(document.documentElement.lang).toBe("en");
    expect(navLabels(root)).toEqual(["Analyses", "Data", "Models"]);
    close(root);
  });

  it("follows the stored choice before the browser, and the address before both", async () => {
    browser("de-DE");
    localStorage.setItem(STORAGE_KEY, "en");
    let root = await show("#/models");
    expect(window.location.hash).toBe("#/en/models");
    close(root);
    root = await show("#/de/models");
    expect(window.location.hash).toBe("#/de/models");
    expect(document.documentElement.lang).toBe("de");
    expect(root.querySelector("h1")?.textContent).toBe("Modelle");
    close(root);
  });

  it("keeps the route and the query of an old address without a language", async () => {
    browser("de-DE");
    const root = await show("#/analyses/demo?at=part");
    expect(window.location.hash).toBe("#/de/analyses/demo?at=part");
    close(root);
  });

  it("is switched in the header: stored, in the address, in <html lang> and in the words", async () => {
    browser("en-GB");
    const root = await show("#/en/models");
    expect(navLabels(root)).toEqual(["Analyses", "Data", "Models"]);
    const de = root.querySelector<HTMLAnchorElement>('a[hreflang="de"]')!;
    expect(de.textContent).toBe("Deutsch");
    expect(de.getAttribute("href")).toBe("#/de/models");
    await act(() => de.click());
    await settle();
    expect(window.location.hash).toBe("#/de/models");
    expect(localStorage.getItem(STORAGE_KEY)).toBe("de");
    expect(document.documentElement.lang).toBe("de");
    expect(navLabels(root)).toEqual(["Analysen", "Daten", "Modelle"]);
    expect(root.querySelector("h1")?.textContent).toBe("Modelle");
    expect(requested).toContain("de/models.json");
    // Links within the site keep the language.
    expect(root.querySelector<HTMLAnchorElement>("a.brand")!.getAttribute("href")).toBe("#/de");
    expect(root.querySelector('a[hreflang="de"]')!.getAttribute("aria-current")).toBe("true");
    close(root);
  });
});

describe("a page not yet translated", () => {
  it("is shown in English with a banner, and a step not translated is marked", async () => {
    const root = await show("#/de/analyses/demo");
    expect(requested).toContain("de/analyses/demo.json");
    expect(requested).toContain("analyses/demo.json");
    const article = root.querySelector("article")!;
    expect(article.getAttribute("lang")).toBe("en");
    expect(root.textContent).toContain("Diese Analyse ist noch nicht ins Deutsche übersetzt");
    expect(root.querySelector("h1")?.textContent).toBe("A demonstration");
    // The interface around it is German; the number is formatted the German way.
    expect(root.querySelector(".crumb")?.textContent).toBe("Analysen");
    const value = root.querySelector<HTMLButtonElement>("button.value")!;
    expect(value.textContent).toBe("1.234,5 %");
    await act(() => value.click());
    const steps = [...root.querySelectorAll(".value-panel .steps li")];
    expect(steps).toHaveLength(2);
    expect(steps[0].querySelector(".untranslated")).toBeNull();
    const mark = steps[1].querySelector(".untranslated")!;
    expect(mark.getAttribute("title")).toBe("noch nicht übersetzt");
    expect(steps[1].querySelector('[lang="en"]')?.textContent).toBe("Divide by the total");
    close(root);
  });

  it("is marked in the list of analyses", async () => {
    const root = await show("#/de");
    const item = root.querySelector(".analysis-list li")!;
    expect(item.getAttribute("lang")).toBe("en");
    expect(item.querySelector(".untranslated")?.textContent).toContain("EN");
    expect(root.querySelector("h1")?.textContent).toBe("Analysen");
    close(root);
  });

  it("in English has no banner and no marks", async () => {
    const root = await show("#/en/analyses/demo");
    expect(requested).not.toContain("de/analyses/demo.json");
    expect(root.querySelector("article")!.hasAttribute("lang")).toBe(false);
    expect(root.textContent).not.toContain("übersetzt");
    expect(root.querySelector<HTMLButtonElement>("button.value")!.textContent).toBe("1,234.5%");
    close(root);
  });

  it("is read in its language where it is translated", async () => {
    files["de/analyses/demo.json"] = { ...page, title: "Eine Vorführung" };
    const root = await show("#/de/analyses/demo");
    expect(root.querySelector("h1")?.textContent).toBe("Eine Vorführung");
    expect(root.querySelector("article")!.hasAttribute("lang")).toBe(false);
    expect(root.textContent).not.toContain("noch nicht ins Deutsche");
    close(root);
  });
});
