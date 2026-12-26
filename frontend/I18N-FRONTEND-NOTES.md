## The frontend

### Languages and addresses

`src/i18n/locales.ts` lists the languages (`en`, `de`) with their native names, the `Intl` tag
their numbers and dates are formatted with (`en-GB`, `de-DE`) and whether they put a space before
`%`. The language is the first segment of every address: `#/de/analyses/pensions`,
`#/en/data/DE/unemployment-rate`. `src/lib/router.ts` strips it (`Route.locale`, `Route.segments`),
and `href()` puts the current one in front of every link, so links within the site keep the
language. An address without a language (old links such as `#/analyses/pensions`) is shown in the
language chosen before (`localStorage["polity.locale"]`), else the browser's (`navigator.languages`:
the first the site has; English otherwise), and rewritten with `history.replaceState` to carry it.
The address wins over the stored choice, the stored choice over the browser.

The switch in the header (`LocaleSwitch` in `src/App.tsx`) stores the choice and moves to the same
route in the other language. `<html lang>` follows the language; `<main>` is keyed on it, so a
change renders every page afresh and reads its files again.

### Words of the interface

Every word of the interface is in a message catalog: `src/i18n/en.ts` and `src/i18n/de.ts`. The
English catalog defines the shape (`Messages`); the German is typed by it, so a missing or extra
key, or a function where the English has a string, is a TypeScript error, and
`src/i18n/catalogs.test.ts` checks the same at run time for every language.

To add a string:

1. Add it to `en.ts` under the part of the interface it belongs to: a string, or a function for a
   message with numbers or names in it (`figures: (n: number) => ...`), so that each language can
   inflect (`1 Abbildung`, `2 Abbildungen`).
2. Add the translation at the same place in `de.ts` (and every other catalog).
3. Use it in the component: `messages().analysis.contents`. For markup inside a message, write
   `{name}` in the text and fill it with `rich(text, { name: <a …>…</a> })` (`src/i18n/rich.tsx`),
   so that a translation can put the link where its language wants it.

Components read the language with `getLocale()` and the words with `messages()`; both are
module-level, which suffices because the whole page re-renders on a change (`useLocale()` is there
for a component that must follow the language on its own).

Numbers and dates go through `src/lib/format.ts`: `formatNumber`, `formatQuantity` (number and
unit, `12.3%` but `12,3 %`), `formatSigned`, `formatDate`. Each takes the language, by default the
current one; nothing formats with `toFixed` or `toLocaleString` for display.

### Words of the data

Lists, models and the catalog are read from `site/<code>/` for a language other than English;
an analysis from `site/<code>/analyses/<slug>.json`, and from the English file where that is
missing (404), which `site.analysis` reports as a fallback. Countries and series are shared: the
country's name comes from the language's catalog, and the unit of a view of a series is put
together from the catalog's unit (`viewUnit` in `src/pages/Explorer.tsx`).

English shown in another language is marked: a page as a whole with a banner
(`UntranslatedBanner`) and `lang="en"` on the article; an entry with `fallback: true` (a summary,
a model, an indicator, a step, a series, a trace) with the badge `Untranslated` (`EN`, with "noch
nicht übersetzt" as its tooltip) and `lang="en"` on its text. The pension calculator reads the
words of its generated modules with `wordsIn(english, entry.i18n)`, which marks the same way an
entry with no translation.

### Adding a language

1. Add an entry to `locales` in `src/i18n/locales.ts` (code, native name, `Intl` tag, space before
   `%`).
2. Copy `src/i18n/en.ts` to `src/i18n/<code>.ts`, type it `Messages` and translate it; register it
   in `catalogs` in `src/i18n/index.ts`. `tsc` and the catalog test show what is missing.
3. Check the grammar hooks that take more than a number: `calc.age` (with its `dative` form),
   the plurals in the functions, and `Panels.euros` and the calculator's units, which put the unit
   after a non-breaking space outside English.
4. The site build then has to write `site/<code>/`.
