import { site } from "../api/client";
import { Loading } from "../components/Panels";
import { Untranslated, UntranslatedBanner } from "../components/Untranslated";
import { getLocale, isFallback, messages, sourceLocale } from "../i18n";
import { rich } from "../i18n/rich";
import { sourceUrl } from "../lib/config";
import { href } from "../lib/router";
import { useAsync } from "../lib/useAsync";

export function ModelIndex() {
  const models = useAsync(() => site.models(), []);
  const t = messages().models;
  if (models.state !== "ready")
    return <Loading state={models.state} message={models.state === "error" ? models.message : ""} />;
  return (
    <>
      <header class="page-head">
        <h1>{t.title}</h1>
        <p class="lede">{t.lede}</p>
      </header>
      <ul class="analysis-list">
        {models.value.map(({ model, usedBy }) => (
          <li key={model.id} lang={isFallback(model) ? sourceLocale : undefined}>
            <h2>
              <a href={href(["models", model.id])}>{model.name}</a>
              {isFallback(model) && <Untranslated />}
            </h2>
            <p>{model.summary}</p>
            <p class="muted" lang={getLocale()}>
              {t.usedInCount(usedBy.length)}
            </p>
          </li>
        ))}
      </ul>
    </>
  );
}

export function ModelView({ id }: { id: string }) {
  const models = useAsync(() => site.models(), []);
  const list = useAsync(() => site.analyses(), []);
  const t = messages().models;
  const locale = getLocale();
  if (models.state !== "ready")
    return <Loading state={models.state} message={models.state === "error" ? models.message : ""} />;
  const entry = models.value.find((m) => m.model.id === id);
  if (!entry) return <p class="status status-error">{t.none(id)}</p>;
  const { model: m, usedBy } = entry;
  const title = (s: string) => (list.state === "ready" ? list.value.find((a) => a.slug === s)?.title : undefined) ?? s;
  const fallback = isFallback(m);
  return (
    <article class="analysis" lang={fallback ? sourceLocale : undefined}>
      <header class="page-head">
        <p class="crumb" lang={locale}>
          <a href={href(["models"])}>{t.crumb}</a>
        </p>
        {fallback && <UntranslatedBanner text={messages().fallback.model} />}
        <h1>{m.name}</h1>
        <p class="lede">{m.summary}</p>
      </header>
      {m.description.map((d, i) => (
        <p key={i}>{d}</p>
      ))}
      {m.formulas.length > 0 && (
        <>
          <h2 lang={locale}>{t.formulas}</h2>
          <ul class="formulas">
            {m.formulas.map((f, i) => (
              <li key={i}>
                <code class="formula">{f}</code>
              </li>
            ))}
          </ul>
        </>
      )}
      {m.parameters.length > 0 && (
        <>
          <h2 lang={locale}>{t.parameters}</h2>
          <dl class="figures">
            {m.parameters.map(([k, v]) => (
              <div key={k}>
                <dt>{k}</dt>
                <dd>{v}</dd>
              </div>
            ))}
          </dl>
        </>
      )}
      {m.assumptions.length > 0 && (
        <>
          <h2 lang={locale}>{t.assumptions}</h2>
          <ul>
            {m.assumptions.map((a, i) => (
              <li key={i}>{a}</li>
            ))}
          </ul>
        </>
      )}
      {m.references.length > 0 && (
        <>
          <h2 lang={locale}>{t.references}</h2>
          <ul>
            {m.references.map((r, i) => (
              <li key={i}>{r}</li>
            ))}
          </ul>
        </>
      )}
      <footer class="method" lang={locale}>
        <p>
          {rich(t.implemented, {
            decl: <code>{m.implementation}</code>,
            file: <a href={sourceUrl(m.source)}>{m.source}</a>,
          })}
        </p>
        {usedBy.length > 0 && (
          <p>
            {rich(t.usedIn, {
              list: usedBy.map((s, i) => (
                <span key={s}>
                  {i > 0 && ", "}
                  <a href={href(["analyses", s])}>{title(s)}</a>
                </span>
              )),
            })}
          </p>
        )}
      </footer>
    </article>
  );
}
