// @vitest-environment happy-dom
import { render } from "preact";
import { act } from "preact/test-utils";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { App } from "../App";
import type { Page } from "../api/client";
import { setLocale } from "../i18n";
import { formatQuantity } from "../lib/format";

/**
 * The German pension calculator page against the English one, as `polity build-site` writes them
 * to `public/site` (CI builds the site before the frontend's tests): the same figures and numbers,
 * and the German page shows each number in German.
 */

// The files the page reads, as `polity build-site` wrote them; none if the site is not built.
const files: Record<string, unknown> = Object.fromEntries(
  Object.entries(
    import.meta.glob(
      [
        "../../public/site/analyses.json",
        "../../public/site/models.json",
        "../../public/site/analyses/pension-calculator.json",
        "../../public/site/de/analyses.json",
        "../../public/site/de/models.json",
        "../../public/site/de/analyses/pension-calculator.json",
      ],
      { eager: true, import: "default" },
    ),
  ).map(([path, json]) => [path.replace("../../public/site/", ""), json]),
);
const read = (path: string): unknown => files[path];
const built = "de/analyses/pension-calculator.json" in files;

/** The JSON of a value with its texts left out: what must be the same in every language. */
function numbers(x: unknown): unknown {
  if (typeof x === "string") return "";
  if (Array.isArray(x)) return x.map(numbers);
  if (x && typeof x === "object") return Object.fromEntries(Object.entries(x).map(([k, v]) => [k, numbers(v)]));
  return x;
}

beforeEach(() => {
  vi.stubGlobal(
    "fetch",
    vi.fn(async (url: string) => {
      const path = String(url).replace(/^.*\/site\//, "");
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

async function show(hash: string): Promise<HTMLElement> {
  history.replaceState(null, "", hash);
  const root = document.createElement("div");
  document.body.appendChild(root);
  render(<App />, root);
  for (let i = 0; i < 10; i++) await act(async () => await new Promise((r) => setTimeout(r, 20)));
  return root;
}

const shownValues = (root: HTMLElement) => [...root.querySelectorAll("button.value")].map((b) => b.textContent);

describe.runIf(built)("the German pension calculator page", () => {
  const en = read("analyses/pension-calculator.json") as Page;
  const de = read("de/analyses/pension-calculator.json") as Page;

  it("has the English page's figures and numbers", () => {
    expect(de.slug).toBe(en.slug);
    expect(de.title).not.toBe(en.title);
    expect(de.values.map((v) => v.name).sort()).toEqual(en.values.map((v) => v.name).sort());
    for (const v of en.values) {
      const w = de.values.find((x) => x.name === v.name)!;
      expect(numbers(w.quantity), v.name).toEqual(numbers(v.quantity));
    }
    expect(de.figures.map((f) => f.name).sort()).toEqual(en.figures.map((f) => f.name).sort());
    for (const f of en.figures) {
      const g = de.figures.find((x) => x.name === f.name)!;
      expect(numbers(g.figure), f.name).toEqual(numbers(f.figure));
    }
  });

  it("shows every number of the English page, written in German", async () => {
    const enRoot = await show("#/en/analyses/pension-calculator");
    const enShown = shownValues(enRoot);
    render(null, enRoot);
    enRoot.remove();
    const deRoot = await show("#/de/analyses/pension-calculator");
    const deShown = shownValues(deRoot);
    expect(deRoot.querySelector("article")?.getAttribute("lang")).not.toBe("en");
    render(null, deRoot);
    deRoot.remove();
    expect(deShown.length).toBe(enShown.length);
    expect(deShown.length).toBeGreaterThan(100);
    // Each number in the German text is the English page's number in German form.
    for (const v of de.values) {
      if (v.quantity.text) continue;
      const q = en.values.find((x) => x.name === v.name)!.quantity;
      expect(deShown, v.name).toContain(formatQuantity(q.value, q.decimals, v.quantity.unit, "de"));
      expect(enShown, v.name).toContain(formatQuantity(q.value, q.decimals, q.unit, "en"));
    }
  });
});
