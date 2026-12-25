import { site } from "../api/client";
import { Loading } from "../components/Panels";
import { sourceUrl } from "../lib/config";
import { href } from "../lib/router";
import { useAsync } from "../lib/useAsync";

export function ModelIndex() {
  const models = useAsync(() => site.models(), []);
  if (models.state !== "ready")
    return <Loading state={models.state} message={models.state === "error" ? models.message : ""} />;
  return (
    <>
      <header class="page-head">
        <h1>Models</h1>
        <p class="lede">
          The methods the analyses use to turn data into figures, each with its formulas, what it assumes and its code.
        </p>
      </header>
      <ul class="analysis-list">
        {models.value.map(({ model, usedBy }) => (
          <li key={model.id}>
            <h2>
              <a href={href(["models", model.id])}>{model.name}</a>
            </h2>
            <p>{model.summary}</p>
            <p class="muted">
              Used in {usedBy.length} {usedBy.length === 1 ? "analysis" : "analyses"}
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
  if (models.state !== "ready")
    return <Loading state={models.state} message={models.state === "error" ? models.message : ""} />;
  const entry = models.value.find((m) => m.model.id === id);
  if (!entry) return <p class="status status-error">There is no model {id}.</p>;
  const { model: m, usedBy } = entry;
  const title = (s: string) => (list.state === "ready" ? list.value.find((a) => a.slug === s)?.title : undefined) ?? s;
  return (
    <article class="analysis">
      <header class="page-head">
        <p class="crumb">
          <a href={href(["models"])}>Models</a>
        </p>
        <h1>{m.name}</h1>
        <p class="lede">{m.summary}</p>
      </header>
      {m.description.map((d, i) => (
        <p key={i}>{d}</p>
      ))}
      {m.formulas.length > 0 && (
        <>
          <h2>Formulas</h2>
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
          <h2>Parameters</h2>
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
          <h2>Assumptions</h2>
          <ul>
            {m.assumptions.map((a, i) => (
              <li key={i}>{a}</li>
            ))}
          </ul>
        </>
      )}
      {m.references.length > 0 && (
        <>
          <h2>References</h2>
          <ul>
            {m.references.map((r, i) => (
              <li key={i}>{r}</li>
            ))}
          </ul>
        </>
      )}
      <footer class="method">
        <p>
          Implemented by <code>{m.implementation}</code> in <a href={sourceUrl(m.source)}>{m.source}</a>.
        </p>
        {usedBy.length > 0 && (
          <p>
            Used in{" "}
            {usedBy.map((s, i) => (
              <span key={s}>
                {i > 0 && ", "}
                <a href={href(["analyses", s])}>{title(s)}</a>
              </span>
            ))}
            .
          </p>
        )}
      </footer>
    </article>
  );
}
