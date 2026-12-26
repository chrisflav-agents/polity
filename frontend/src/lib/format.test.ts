import { afterEach, describe, expect, it } from "vitest";
import { setLocale } from "../i18n";
import {
  categoryNames,
  crisisDomains,
  formatDate,
  formatNumber,
  formatQuantity,
  formatSigned,
  formatYear,
  isYear,
} from "./format";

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

describe("years", () => {
  it("are written without a thousands separator in every language", () => {
    expect(formatYear(1964, "de")).toBe("1964");
    expect(formatYear(2026, "en")).toBe("2026");
    expect(formatNumber(1964, 0, "de")).toBe("1.964");
  });

  it("are told apart from quantities by their name or their value", () => {
    expect(isYear("birthYear", "", 1964)).toBe(true);
    expect(isYear("spouseBirthYear", "", 1940)).toBe(true);
    expect(isYear("holdLineEnd", "", 2031)).toBe(true);
    expect(isYear("oldLawBirth", "", 1962)).toBe(true);
    expect(isYear("earnings", " €", 2026)).toBe(false);
    expect(isYear("widowAge", " years", 47)).toBe(false);
    expect(isYear("survivorAllowance", "", 26.4)).toBe(false);
    expect(isYear("workAllowance", " €", 1230)).toBe(false);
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
