/**
 * The languages of the site. A further language is one more entry here and one more catalog
 * (`src/i18n/<code>.ts`, registered in `src/i18n/index.ts`).
 */
export const locales = [
  { code: "en", name: "English", intl: "en-GB", spaceBeforePercent: false },
  { code: "de", name: "Deutsch", intl: "de-DE", spaceBeforePercent: true },
] as const;

export type Locale = (typeof locales)[number]["code"];

/** The language everything is first written in, and the one shown where a text has no translation. */
export const sourceLocale: Locale = "en";

export function isLocale(s: string | undefined | null): s is Locale {
  return locales.some((l) => l.code === s);
}

/** Whether the language writes a space between a number and `%`: `12,3 %` in German. */
export function spaceBeforePercent(l: Locale): boolean {
  return locales.find((x) => x.code === l)!.spaceBeforePercent;
}

/** The tag `Intl` formats numbers and dates of the language with: `en-GB` keeps the site's English style. */
export function intlTag(l: Locale): string {
  return locales.find((x) => x.code === l)!.intl;
}
