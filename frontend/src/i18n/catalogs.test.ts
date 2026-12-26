import { describe, expect, it } from "vitest";
import { catalogs, locales } from ".";

/** Every path of a catalog with the kind of its value: `app.nav.data string`. */
function paths(o: object, prefix = ""): string[] {
  return Object.entries(o).flatMap(([k, v]) =>
    typeof v === "object" && v !== null ? paths(v, `${prefix}${k}.`) : [`${prefix}${k} ${typeof v}`],
  );
}

describe("the message catalogs", () => {
  const english = paths(catalogs.en).sort();

  it("have a catalog for every language", () => {
    expect(Object.keys(catalogs).sort()).toEqual(locales.map((l) => l.code).sort());
  });

  for (const { code } of locales)
    it(`${code} has every message of the English, of the same kind, and no other`, () => {
      expect(paths(catalogs[code]).sort()).toEqual(english);
    });

  for (const { code } of locales)
    it(`${code} has no empty message`, () => {
      const empty = paths(catalogs[code]).filter((p) => {
        const value = p
          .split(" ")[0]
          .split(".")
          .reduce<unknown>((o, k) => (o as Record<string, unknown>)[k], catalogs[code]);
        return value === "";
      });
      expect(empty).toEqual([]);
    });
});
