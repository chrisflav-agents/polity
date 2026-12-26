import { getLocale, messages } from "../i18n";

/**
 * The mark of a text shown in English because it is not yet translated: a small `EN`, with what
 * it means as its tooltip and for screen readers. The element holding the English text carries
 * `lang="en"`; the mark is in the language of the interface.
 */
export function Untranslated({ partly = false }: { partly?: boolean }) {
  const t = messages().fallback;
  const what = partly ? t.partly : t.badgeTitle;
  return (
    <span class="untranslated" title={what} lang={getLocale()}>
      <span aria-hidden="true">{t.badge}</span>
      <span class="sr-only">({what})</span>
    </span>
  );
}

/** The banner of a page shown in English because it is not yet translated. */
export function UntranslatedBanner({ text }: { text: string }) {
  return (
    <p class="untranslated-banner" role="note" lang={getLocale()}>
      {text}
    </p>
  );
}
