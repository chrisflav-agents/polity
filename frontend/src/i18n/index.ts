import { useEffect, useState } from "preact/hooks";
import { de } from "./de";
import { en, type Messages } from "./en";
import { isLocale, locales, sourceLocale, type Locale } from "./locales";

export { locales, isLocale, intlTag, sourceLocale, spaceBeforePercent, type Locale } from "./locales";
export type { Messages } from "./en";

/** The message catalogs by language: every one has the shape of the English. */
export const catalogs: Record<Locale, Messages> = { en, de };

/** Where the language chosen in the switch is kept. */
export const STORAGE_KEY = "polity.locale";

let current: Locale = sourceLocale;
const listeners = new Set<(l: Locale) => void>();

/** The language the site is shown in. The router sets it from the address. */
export function getLocale(): Locale {
  return current;
}

/** Show the site in a language: `<html lang>` follows, and every `useLocale` re-renders. */
export function setLocale(l: Locale): void {
  if (typeof document !== "undefined") document.documentElement.lang = l;
  if (l === current) return;
  current = l;
  for (const f of listeners) f(l);
}

/** The messages of a language, by default the current one. */
export function messages(l: Locale = current): Messages {
  return catalogs[l];
}

/** The current language, re-rendering the component when it changes. */
export function useLocale(): Locale {
  const [l, setL] = useState(current);
  useEffect(() => {
    listeners.add(setL);
    setL(current);
    return () => void listeners.delete(setL);
  }, []);
  return l;
}

/** The language chosen in the switch before, if any. */
export function storedLocale(): Locale | undefined {
  try {
    const s = localStorage.getItem(STORAGE_KEY);
    return isLocale(s) ? s : undefined;
  } catch {
    return undefined;
  }
}

export function storeLocale(l: Locale): void {
  try {
    localStorage.setItem(STORAGE_KEY, l);
  } catch {
    // Storage can be off; the choice then holds for the address only.
  }
}

/** The first of the browser's languages the site has (`de-AT` is German), else English. */
export function browserLocale(): Locale {
  const langs = typeof navigator === "undefined" ? [] : [...(navigator.languages ?? []), navigator.language];
  for (const tag of langs) {
    const primary = tag?.toLowerCase().split("-")[0];
    const l = locales.find((x) => x.code === primary);
    if (l) return l.code;
  }
  return sourceLocale;
}

/** The language for an address without one: the stored choice, else the browser's. */
export function preferredLocale(): Locale {
  return storedLocale() ?? browserLocale();
}

/** Whether an entry of the data says its text is the English, not yet translated. */
export function isFallback(x: unknown): boolean {
  return (x as { fallback?: boolean | null } | null | undefined)?.fallback === true;
}
