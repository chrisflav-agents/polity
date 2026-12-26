import { describe, expect, it } from "vitest";
import grvGolden from "./pension.golden.json";
import baevGolden from "./baev.golden.json";
import * as grv from "./pension.gen";
import * as baev from "./baev.gen";

/**
 * The generated TypeScript of each scheme must give the numbers the Lean evaluator gives: the
 * golden cases are written by `lake exe polity gen-ts` from Lean. Both compute in IEEE doubles with
 * the same operations; only `Math.pow` may differ from Lean's `pow` in the last place, so the
 * results are compared to a relative tolerance of 1e-9.
 */
interface Golden {
  scheme: string;
  cases: { name: string; inputs: object; results: Record<string, number | boolean | null> }[];
}

interface Module {
  defaultInputs: object;
  stepInfo: readonly { fn: string; name: string }[];
  scheme: object;
}

const schemes: [Golden, Module][] = [
  [grvGolden as Golden, grv as unknown as Module],
  [baevGolden as Golden, baev as unknown as Module],
];

function close(got: number | boolean, want: number | boolean | null): boolean {
  if (typeof want === "boolean" || typeof got === "boolean") return got === want;
  if (want === null) return Number.isNaN(got);
  return Math.abs(got - want) <= 1e-9 * Math.max(1, Math.abs(want));
}

type Trace = { fn: string; name: string; value: number }[];
type Role = (inp: object, trace?: Trace) => number | boolean;

for (const [golden, m] of schemes) {
  const roles = m.scheme as Record<string, Role>;
  describe(`the generated model of ${golden.scheme}`, () => {
    it("is the scheme of its golden file", () => {
      expect((m.scheme as { id: string }).id).toBe(golden.scheme);
    });
    for (const c of golden.cases) {
      it(`gives Lean's results: ${c.name}`, () => {
        const inp = { ...m.defaultInputs, ...c.inputs };
        for (const [role, want] of Object.entries(c.results)) {
          const got = roles[role](inp);
          expect(close(got, want), `${role}: ${got} vs ${want}`).toBe(true);
        }
      });
    }

    it("allows a start at the earliest age it names, and not a month before", () => {
      for (const c of golden.cases) {
        const inp = { ...m.defaultInputs, ...c.inputs };
        const first = roles.earliestStart(inp) as number;
        expect(roles.startAllowed({ ...inp, startAge: first }), c.name).toBe(true);
        expect(roles.startAllowed({ ...inp, startAge: first - 1 }), c.name).toBe(false);
      }
    });

    it("records only steps it declares", () => {
      const trace: Trace = [];
      roles.returnFullNet(m.defaultInputs, trace);
      expect(trace.length).toBeGreaterThan(0);
      for (const s of trace) expect(m.stepInfo.some((d) => d.fn === s.fn && d.name === s.name)).toBe(true);
    });
  });
}
