import type { ComponentChildren } from "preact";
import { useEffect, useState } from "preact/hooks";
import { site, type DocNode, type Model, type Page, type Section, type Summary, type ValueEntry } from "../api/client";
import { FigureView } from "../components/FigureView";
import { Inspector, Method, Sources } from "../components/Inspector";
import { Loading } from "../components/Panels";
import { sourceUrl } from "../lib/config";
import { Untranslated, UntranslatedBanner } from "../components/Untranslated";
import { getLocale, isFallback, messages, sourceLocale } from "../i18n";
import { rich } from "../i18n/rich";
import { formatDate, formatQuantity } from "../lib/format";
import { href } from "../lib/router";
import { useAsync } from "../lib/useAsync";

export function quantityText(v: ValueEntry): string {
  if (v.quantity.text) return v.quantity.text;
  return formatQuantity(v.quantity.value, v.quantity.decimals, v.quantity.unit);
}

interface Ctx {
  page: Page;
  models: Model[];
  titles: Summary[];
  openValue: (name: string) => void;
}

function inlines(nodes: DocNode[], ctx: Ctx): ComponentChildren {
  return nodes.map((n, i) => <Inline key={i} node={n} ctx={ctx} />);
}

function Inline({ node, ctx }: { node: DocNode; ctx: Ctx }) {
  const kids = inlines(node.children, ctx);
  switch (node.kind) {
    case "text":
      return <>{node.text}</>;
    case "emph":
      return <em>{kids}</em>;
    case "bold":
      return <strong>{kids}</strong>;
    case "code":
      return <code>{node.text}</code>;
    case "math":
    case "displayMath":
      return <code class="math">{node.text}</code>;
    case "link":
      return <a href={node.url}>{kids}</a>;
    case "footnote":
      return <sup class="footnote">{kids}</sup>;
    case "image":
      return <img src={node.url} alt={node.text} />;
    case "value": {
      const v = ctx.page.values.find((v) => v.name === node.ref);
      return v ? (
        <button class="value" onClick={() => ctx.openValue(v.name)} title={messages().analysis.valueTitle}>
          {quantityText(v)}
        </button>
      ) : (
        <>–</>
      );
    }
    case "analysisLink":
      return <a href={href(["analyses", node.ref])}>{kids}</a>;
    case "modelLink":
      return <a href={href(["models", node.ref])}>{kids}</a>;
    case "seriesLink":
      return <a href={href(["data", ...node.ref.split("/")])}>{kids}</a>;
    default:
      return <>{kids}</>;
  }
}

function blocks(nodes: DocNode[], ctx: Ctx): ComponentChildren {
  return nodes.map((n, i) => <Block key={i} node={n} ctx={ctx} />);
}

function Block({ node, ctx }: { node: DocNode; ctx: Ctx }) {
  switch (node.kind) {
    case "para":
      return <p>{inlines(node.children, ctx)}</p>;
    case "codeBlock":
      return (
        <pre>
          <code>{node.text}</code>
        </pre>
      );
    case "ul":
      return <ul>{blocks(node.children, ctx)}</ul>;
    case "ol":
      return <ol start={node.start}>{blocks(node.children, ctx)}</ol>;
    case "item":
      return <li>{blocks(node.children, ctx)}</li>;
    case "dl":
      return <dl>{blocks(node.children, ctx)}</dl>;
    case "term":
      return <dt>{inlines(node.children, ctx)}</dt>;
    case "definition":
      return <dd>{blocks(node.children, ctx)}</dd>;
    case "blockquote":
      return <blockquote>{blocks(node.children, ctx)}</blockquote>;
    case "figure": {
      const f = ctx.page.figures.find((f) => f.name === node.ref);
      if (!f) return null;
      const id = f.name.split(".").pop();
      return (
        <figure class="panel analysis-figure" id={id}>
          <h3>
            {f.figure.title}
            {isFallback(f.trace) && <Untranslated partly />}
          </h3>
          <FigureView figure={f.figure} />
          <figcaption>{blocks(node.children, ctx)}</figcaption>
          <Inspector
            name={f.name}
            figure={f.figure}
            trace={f.trace}
            source={f.source}
            series={ctx.page.series}
            models={ctx.models}
          />
        </figure>
      );
    }
    case "group":
      return <>{blocks(node.children, ctx)}</>;
    default:
      return <>{inlines(node.children, ctx)}</>;
  }
}

function SectionView({ section, ctx, depth }: { section: Section; ctx: Ctx; depth: number }) {
  const H = depth === 0 ? "h2" : "h3";
  return (
    <section id={section.anchor}>
      <H>
        <a class="anchor" href={`#${section.anchor}`} onClick={(e) => scrollTo(e, section.anchor)}>
          {section.title}
        </a>
      </H>
      {blocks(section.content, ctx)}
      {section.sections.map((s) => (
        <SectionView key={s.anchor} section={s} ctx={ctx} depth={depth + 1} />
      ))}
    </section>
  );
}

/** Scroll to an anchor without changing the hash, which holds the route. */
function scrollTo(e: Event, id: string) {
  e.preventDefault();
  document.getElementById(id)?.scrollIntoView({ behavior: "smooth" });
}

function ValuePanel({ v, ctx, close }: { v: ValueEntry; ctx: Ctx; close: () => void }) {
  const t = messages().analysis;
  return (
    <aside class="value-panel" aria-label={t.valuePanel} lang={getLocale()}>
      <div class="value-panel-head">
        <strong>{quantityText(v)}</strong>
        {isFallback(v.trace) && <Untranslated partly />}
        <button class="link-button" onClick={close}>
          {t.close}
        </button>
      </div>
      <h4>{t.howComputed}</h4>
      <Method trace={v.trace} models={ctx.models} source={v.source} />
      <h4>{t.sources}</h4>
      <Sources trace={v.trace} series={ctx.page.series} />
    </aside>
  );
}

export function AnalysisPage({ slug, at }: { slug: string; at?: string }) {
  const page = useAsync(() => site.analysis(slug), [slug]);
  const t = messages().analysis;
  const locale = getLocale();
  const models = useAsync(() => site.models(), []);
  const list = useAsync(() => site.analyses(), []);
  const [open, setOpen] = useState<string | null>(null);
  // `?at=` names a section or figure to open the page at: the hash holds the route, not anchors.
  useEffect(() => {
    if (page.state === "ready" && at) document.getElementById(at)?.scrollIntoView();
  }, [page.state, at]);
  if (page.state !== "ready")
    return <Loading state={page.state} message={page.state === "error" ? page.message : ""} />;
  const { value: p, fallback } = page.value;
  const ctx: Ctx = {
    page: p,
    models: models.state === "ready" ? models.value.map((m) => m.model) : [],
    titles: list.state === "ready" ? list.value : [],
    openValue: setOpen,
  };
  const title = (s: string) => ctx.titles.find((t) => t.slug === s)?.title ?? s;
  const tabs = messages().inspector.tabs;
  const used = [...new Set(p.figures.flatMap((f) => f.trace.models).concat(p.values.flatMap((v) => v.trace.models)))];
  const openEntry = open ? p.values.find((v) => v.name === open) : undefined;
  const links = (slugs: string[]) =>
    slugs.map((s, i) => (
      <span key={s}>
        {i > 0 && ", "}
        <a href={href(["analyses", s])}>{title(s)}</a>
      </span>
    ));
  return (
    <article class="analysis" lang={fallback ? sourceLocale : undefined}>
      <header class="page-head">
        <p class="crumb" lang={locale}>
          <a href={href([])}>{t.crumb}</a>
        </p>
        {fallback && <UntranslatedBanner text={messages().fallback.analysis} />}
        <h1>{p.title}</h1>
        <p class="muted">
          {p.date && <span lang={locale}>{formatDate(p.date)}</span>}
          {p.tags.length > 0 && <> · {p.tags.join(", ")}</>}
        </p>
        {p.buildsOn.length > 0 && (
          <p class="muted" lang={locale}>
            {rich(t.buildsOn, { list: links(p.buildsOn) })}
          </p>
        )}
      </header>
      {p.sections.length > 1 && (
        <nav class="contents" aria-label={t.contents}>
          <ol>
            {p.sections.map((s) => (
              <li key={s.anchor}>
                <a href={`#${s.anchor}`} onClick={(e) => scrollTo(e, s.anchor)}>
                  {s.title}
                </a>
              </li>
            ))}
          </ol>
        </nav>
      )}
      <div class="analysis-lede">{blocks(p.content, ctx)}</div>
      {p.sections.map((s) => (
        <SectionView key={s.anchor} section={s} ctx={ctx} depth={0} />
      ))}
      <footer class="method" lang={locale}>
        <h3>{t.about}</h3>
        <p>
          {rich(t.aboutText, {
            data: <em>{tabs.data}</em>,
            sources: <em>{tabs.sources}</em>,
            method: <em>{tabs.method}</em>,
            rubric: <a href={sourceUrl("REFEREEING.md")}>{t.rubric}</a>,
          })}
        </p>
        {used.length > 0 && (
          <p>
            {rich(t.modelsUsed, {
              list: used.map((m, i) => (
                <span key={m}>
                  {i > 0 && ", "}
                  <a href={href(["models", m])}>{ctx.models.find((x) => x.id === m)?.name ?? m}</a>
                </span>
              )),
            })}
          </p>
        )}
        {p.usedBy.length > 0 && <p>{rich(t.usedBy, { list: links(p.usedBy) })}</p>}
        <p class="source">
          {rich(t.writtenIn(p.series.length), {
            file: <a href={sourceUrl(p.source)}>{p.source.split(":")[0]}</a>,
          })}
        </p>
      </footer>
      {openEntry && <ValuePanel v={openEntry} ctx={ctx} close={() => setOpen(null)} />}
    </article>
  );
}

export function AnalysisIndex() {
  const list = useAsync(() => site.analyses(), []);
  const t = messages().analysis;
  if (list.state !== "ready")
    return <Loading state={list.state} message={list.state === "error" ? list.message : ""} />;
  return (
    <>
      <header class="page-head">
        <h1>{t.indexTitle}</h1>
        <p class="lede">{t.indexLede}</p>
      </header>
      <ul class="analysis-list">
        {list.value.map((a) => (
          <li key={a.slug} lang={isFallback(a) ? sourceLocale : undefined}>
            <h2>
              <a href={href(["analyses", a.slug])}>{a.title}</a>
              {isFallback(a) && <Untranslated />}
            </h2>
            <p>{a.summary}</p>
            <p class="muted">
              <span lang={getLocale()}>
                {a.date && formatDate(a.date)} · {t.figures(a.figures)}
              </span>
              {a.tags.length > 0 && <> · {a.tags.join(", ")}</>}
            </p>
          </li>
        ))}
      </ul>
    </>
  );
}
