import { afterEach, describe, expect, it } from "vitest";
import { setLocale } from "../i18n";
import { categoryNames, crisisDomains, formatDate, formatNumber, formatQuantity, formatSigned } from "./format";

const nbsp = " ";

describe("formatting in English", () => {
  it("stays as the site always wrote it", () => {
    expect(formatNumber(1234.5, 1, "en")).toBe("1,234.5");
    expect(formatNumber(-1234.5, 1, "en")).toBe("-1,234.5");
    expect(formatNumber(2345678, 0, "en")).toBe("2.3m");
    expect(formatQuantity(12.34, 1, "%", "en")).toBe("12.3%");
    expect(formatQuantity(4.5, 1, " points", "en")).toBe("4.5 points");
    expect(formatSigned(1.23, 1, "%", "en")).toBe("+1.2%");
    expect(formatSigned(-0.44, 1, " pp", "en")).toBe("−0.4 pp");
    expect(formatSigned(-0.04, 1, "", "en")).toBe("±0.0");
    expect(formatDate("2026-12-26", "en")).toBe("26 December 2026");
  });
});

describe("formatting in German", () => {
  it("groups with points, decimals with a comma", () => {
    expect(formatNumber(1234.5, 1, "de")).toBe("1.234,5");
    expect(formatNumber(-1234.5, 1, "de")).toBe("-1.234,5");
    expect(formatNumber(0.5, 2, "de")).toBe("0,50");
    expect(formatNumber(2345678, 0, "de")).toBe(`2,3${nbsp}Mio.`);
  });

  it("puts a space before %", () => {
    expect(formatQuantity(12.34, 1, "%", "de")).toBe(`12,3${nbsp}%`);
    expect(formatQuantity(12.34, 1, "% of GDP", "de")).toBe(`12,3${nbsp}% of GDP`);
    expect(formatQuantity(4.5, 1, " Punkte", "de")).toBe("4,5 Punkte");
    expect(formatSigned(1.23, 1, "%", "de")).toBe(`+1,2${nbsp}%`);
    expect(formatSigned(-1234.5, 1, `${nbsp}Pp.`, "de")).toBe(`−1.234,5${nbsp}Pp.`);
  });

  it("writes dates as German does", () => {
    expect(formatDate("2026-12-26", "de")).toBe("26. Dezember 2026");
    expect(formatDate("2005-03-01", "de")).toBe("1. März 2005");
  });
});

describe("the current language", () => {
  afterEach(() => setLocale("en"));

  it("is the default of every formatter and of the names", () => {
    expect(formatNumber(1234.5, 1)).toBe("1,234.5");
    expect(categoryNames.labour).toBe("Work");
    expect(crisisDomains[0].name).toBe("War and military threat");
    setLocale("de");
    expect(formatNumber(1234.5, 1)).toBe("1.234,5");
    expect(formatQuantity(12.34, 1, "%")).toBe(`12,3${nbsp}%`);
    expect(formatDate("2026-12-26")).toBe("26. Dezember 2026");
    expect(categoryNames.labour).toBe("Arbeit");
    expect(crisisDomains[0].name).toBe("Krieg und militärische Bedrohung");
  });
});
