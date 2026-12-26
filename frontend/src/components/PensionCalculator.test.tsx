// @vitest-environment happy-dom
import { render } from "preact";
import { act } from "preact/test-utils";
import { describe, expect, it } from "vitest";
import { PensionCalculator } from "./PensionCalculator";
import { defaultInputs, scheme } from "../models/pension.gen";
import * as baev from "../models/baev.gen";
import { formatNumber } from "../lib/format";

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
