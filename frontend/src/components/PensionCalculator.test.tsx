// @vitest-environment happy-dom
import { render } from "preact";
import { act } from "preact/test-utils";
import { afterEach, describe, expect, it } from "vitest";
import { Calculator, PensionCalculator, wordsIn, type SchemeModule } from "./PensionCalculator";
import * as grv from "../models/pension.gen";
import { defaultInputs, scheme } from "../models/pension.gen";
import * as baev from "../models/baev.gen";
import { formatNumber } from "../lib/format";
import { setLocale } from "../i18n";

/** Let the generated model load and the calculator render. */
async function settle() {
  for (let i = 0; i < 5; i++) await act(async () => await new Promise((r) => setTimeout(r, 20)));
}

describe("the pension calculator", () => {
  it("shows the generated model's results and follows its inputs", async () => {
    const root = document.createElement("div");
    document.body.appendChild(root);
    render(<PensionCalculator scheme="grv" />, root);
    await settle();
    const text = () => root.textContent ?? "";
    expect(text()).toContain(`${formatNumber(scheme.grossMonthly(defaultInputs), 0)} €`);
    expect(text()).toContain(`${formatNumber(scheme.netMonthly(defaultInputs), 0)} €`);
    // The note that this is no advice, inside the calculator.
    expect(text()).toContain("not advice for a person");
    expect(text()).toContain("Renteninformation or Rentenauskunft of the Deutsche Rentenversicherung");
    // The start-age slider announces the age, and its description is visible and linked.
    const slider = root.querySelector<HTMLInputElement>("#calc-startAge")!;
    expect(slider.getAttribute("aria-valuetext")).toBe("67 years");
    const desc = root.querySelector(`#${slider.getAttribute("aria-describedby")}`);
    expect(desc?.textContent).toContain("From 63, the earliest legal age");
    expect(text()).not.toContain("Upper bound");
    // Start at 70 instead: the result follows, and the returns are marked as upper bounds.
    await act(() => {
      slider.value = "840";
      slider.dispatchEvent(new Event("input", { bubbles: true }));
    });
    await settle();
    expect(text()).toContain("Starting at 70 years");
    expect(slider.getAttribute("aria-valuetext")).toBe("70 years");
    expect(text()).toContain("Upper bound");
    expect(text()).toContain(`${formatNumber(scheme.grossMonthly({ ...defaultInputs, startAge: 840 }), 0)} €`);
    // The steps of the computation, with their formulas.
    const how = [...root.querySelectorAll("button")].find((b) => b.textContent === "How this is computed")!;
    await act(() => how.click());
    expect(text()).toContain("Rentenzugangsfaktor");
    expect(text()).toContain("ep * zf * value");
    render(null, root);
  });

  it("chooses the scheme and shows both side by side", async () => {
    const root = document.createElement("div");
    document.body.appendChild(root);
    render(<PensionCalculator scheme="grv" schemes={["grv", "baev"]} />, root);
    await settle();
    const text = () => root.textContent ?? "";
    const radios = [...root.querySelectorAll<HTMLInputElement>('input[type="radio"]')];
    expect(radios.map((r) => r.value)).toEqual(["grv", "baev", "grv+baev"]);
    // The statutory pension alone: no input of the Versorgungsanstalt.
    expect(root.querySelector("#calc-pointGrowth")).toBeNull();
    expect(root.querySelector("#calc-creditedYears")).not.toBeNull();
    // The Versorgungsanstalt alone: its own inputs, not those of the statutory pension only.
    await act(() => radios[1].click());
    await settle();
    expect(root.querySelector("#calc-pointGrowth")).not.toBeNull();
    expect(root.querySelector("#calc-creditedYears")).toBeNull();
    const inp = { ...baev.defaultInputs };
    expect(text()).toContain(`${formatNumber(baev.scheme.grossMonthly(inp), 0)} €`);
    expect(text()).toContain("The Punktwert after 2026 is an assumption");
    // Both: a column each, with the shared inputs set once.
    await act(() => radios[2].click());
    await settle();
    const heads = [...root.querySelectorAll(".calc-compare thead th")].map((t) => t.textContent);
    expect(heads).toContain("Statutory pension (GRV)");
    expect(heads).toContain("Versorgungsanstalt BW");
    expect(root.querySelectorAll("#calc-earnings").length).toBe(1);
    // The earnings reach the Höchstabgabe of the Versorgungsanstalt, and the note says the schemes
    // are not a choice.
    expect(root.querySelector<HTMLInputElement>("#calc-earnings")!.max).toBe("5.5");
    expect(text()).toContain("A doctor usually cannot choose between these schemes");
    // A start at 62 is allowed in the Versorgungsanstalt, not in the statutory pension.
    const slider = root.querySelector<HTMLInputElement>("#calc-startAge")!;
    expect(slider.min).toBe("744");
    await act(() => {
      slider.value = "744";
      slider.dispatchEvent(new Event("input", { bubbles: true }));
    });
    await settle();
    expect(text()).toContain("Statutory pension (GRV): The pension cannot start at 62 years");
    expect(text()).toContain("years counted for the waiting period");
    expect(text()).toContain(`${formatNumber(baev.scheme.grossMonthly({ ...inp, startAge: 744 }), 0)} €`);
    // Back to the statutory pension alone: earnings above its range are brought back into it.
    const earnings = root.querySelector<HTMLInputElement>("#calc-earnings")!;
    await act(() => {
      earnings.value = "4";
      earnings.dispatchEvent(new Event("input", { bubbles: true }));
    });
    await settle();
    await act(() => radios[0].click());
    await settle();
    expect(root.querySelector<HTMLInputElement>("#calc-earnings")!.value).toBe("2.5");
    expect(text()).not.toContain("A doctor usually cannot choose");
    render(null, root);
  });

  it("says when there is no calculator for a scheme", async () => {
    const root = document.createElement("div");
    render(<PensionCalculator scheme="none" />, root);
    await settle();
    expect(root.textContent).toContain("No calculator for the scheme none.");
  });
});

describe("the pension calculator in German", () => {
  afterEach(() => setLocale("en"));
  const nbsp = "\u00a0";

  it("shows its own words and numbers in German", async () => {
    setLocale("de");
    const root = document.createElement("div");
    document.body.appendChild(root);
    render(<PensionCalculator scheme="grv" />, root);
    await settle();
    const text = () => root.textContent ?? "";
    const legends = [...root.querySelectorAll("legend")].map((l) => l.textContent);
    expect(legends).toContain("Erwerbsleben");
    expect(legends).toContain("Krankenversicherung und Steuer");
    expect(text()).toContain("Bruttorente im Monat");
    expect(text()).toContain("Rendite der Beiträge, real, pro Jahr");
    expect(text()).toContain("keine Beratung im Einzelfall");
    expect(text()).toContain("Rentenbeginn mit 67 Jahren");
    // German numbers: points between thousands, a comma before decimals.
    const gross = scheme.grossMonthly(defaultInputs);
    expect(text()).toContain(`${formatNumber(gross, 0, "de")}${nbsp}€`);
    expect(formatNumber(gross, 0, "de")).toMatch(/^\d{1,3}(\.\d{3})*$/);
    const slider = root.querySelector<HTMLInputElement>("#calc-startAge")!;
    expect(slider.getAttribute("aria-valuetext")).toBe("67 Jahre");
    await act(() => {
      slider.value = "763";
      slider.dispatchEvent(new Event("input", { bubbles: true }));
    });
    await settle();
    expect(slider.getAttribute("aria-valuetext")).toBe("63 Jahre und 7 Monate");
    expect(text()).toContain("Rentenbeginn mit 63 Jahren und 7 Monaten");
    // A year is not a quantity: no point between its thousands.
    const born = root.querySelector<HTMLInputElement>("#calc-birthYear")!;
    expect(born.getAttribute("aria-valuetext")).toBe(String(defaultInputs.birthYear));
    expect(root.querySelector('label[for="calc-birthYear"]')!.textContent).toContain(
      `Geburtsjahr: ${defaultInputs.birthYear}`,
    );
    const how = [...root.querySelectorAll("button")].find((b) => b.textContent === "Wie das berechnet wird")!;
    await act(() => how.click());
    expect(text()).toContain("Rechtsgrundlagen und Tabellen");
    expect(text()).toContain("Jahr des Rechtsstands und der Preise: 2026");
    expect(text()).not.toMatch(/Geburtsjahr[^:]*: \d\.\d{3}/);
    render(null, root);
  });

  it("shows the model's German words, and the English marked where there are none", async () => {
    setLocale("de");
    // The statutory pension with German words for every input but the year of birth.
    const m = {
      ...grv,
      inputInfo: grv.inputInfo.map((i) =>
        i.name === "birthYear"
          ? { ...i, i18n: {} }
          : {
              ...i,
              i18n: {
                de: {
                  label: `DE ${i.label}`,
                  description: i.description && `DE ${i.description}`,
                  unit: i.unit,
                  options: i.options.map((o) => `DE ${o.label}`),
                },
              },
            },
      ),
      scheme: {
        ...grv.scheme,
        i18n: {
          de: { name: "Gesetzliche Rentenversicherung", shortName: "GRV", startRule: "Regel.", comparisonNote: "" },
        },
      },
    } as unknown as SchemeModule;
    const root = document.createElement("div");
    document.body.appendChild(root);
    render(<Calculator modules={[m]} />, root);
    await settle();
    const fieldOf = (id: string) => root.querySelector(`#${id}`)!.closest(".calc-field")!;
    // Translated: German, no mark.
    const earnings = fieldOf("calc-earnings");
    expect(earnings.textContent).toContain("DE Earnings");
    expect(earnings.querySelector(".untranslated")).toBeNull();
    const insurance = root.querySelector<HTMLSelectElement>("#calc-insurance")!;
    expect([...insurance.options].map((o) => o.textContent)).toContain("DE Private");
    // Not translated: the English, in English, with the mark.
    const birth = fieldOf("calc-birthYear");
    expect(birth.querySelector('[lang="en"]')?.textContent).toBe("Year of birth");
    expect(birth.querySelector(".untranslated")?.getAttribute("title")).toBe("noch nicht übersetzt");
    render(null, root);
  });

  it("picks the words of a language, falling back to the English", () => {
    const en = { label: "Year of birth", description: "", options: ["Yes", "No"] };
    expect(wordsIn(en, { de: { label: "Geburtsjahr", description: "", options: ["Ja", "Nein"] } }, "de")).toEqual({
      label: "Geburtsjahr",
      description: "",
      options: ["Ja", "Nein"],
      fallback: false,
    });
    expect(wordsIn(en, {}, "de")).toEqual({ ...en, fallback: true });
    expect(wordsIn(en, undefined, "de").fallback).toBe(true);
    // A list of the wrong length is no translation of it.
    expect(wordsIn(en, { de: { label: "Geburtsjahr", options: ["Ja"] } }, "de")).toEqual({
      label: "Geburtsjahr",
      description: "",
      options: ["Yes", "No"],
      fallback: true,
    });
    expect(wordsIn(en, {}, "en")).toEqual({ ...en, fallback: false });
  });
});
