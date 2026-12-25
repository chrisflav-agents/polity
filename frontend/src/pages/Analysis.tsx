import type { ComponentChildren } from "preact";
import { useEffect, useState } from "preact/hooks";
import { site, type DocNode, type Model, type Page, type Section, type Summary, type ValueEntry } from "../api/client";
import { FigureView } from "../components/FigureView";
import { Inspector, Method, Sources } from "../components/Inspector";
import { Loading } from "../components/Panels";
import { sourceUrl } from "../lib/config";
import { formatDate, formatNumber } from "../lib/format";
import { href } from "../lib/router";
import { useAsync } from "../lib/useAsync";

export function quantityText(v: ValueEntry): string {
  if (v.quantity.text) return v.quantity.text;
  return `${formatNumber(v.quantity.value, v.quantity.decimals)}${v.quantity.unit}`;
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
        <button class="value" onClick={() => ctx.openValue(v.name)} title="How this number is computed">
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
          <h3>{f.figure.title}</h3>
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
  return (
    <aside class="value-panel" aria-label="How the number is computed">
      <div class="value-panel-head">
        <strong>{quantityText(v)}</strong>
        <button class="link-button" onClick={close}>
          Close
        </button>
      </div>
      <h4>How it is computed</h4>
      <Method trace={v.trace} models={ctx.models} source={v.source} />
      <h4>Sources</h4>
      <Sources trace={v.trace} series={ctx.page.series} />
    </aside>
  );
}

export function AnalysisPage({ slug, at }: { slug: string; at?: string }) {
  const page = useAsync(() => site.analysis(slug), [slug]);
  const models = useAsync(() => site.models(), []);
  const list = useAsync(() => site.analyses(), []);
  const [open, setOpen] = useState<string | null>(null);
  // `?at=` names a section or figure to open the page at: the hash holds the route, not anchors.
  useEffect(() => {
    if (page.state === "ready" && at) document.getElementById(at)?.scrollIntoView();
  }, [page.state, at]);
  if (page.state !== "ready")
    return <Loading state={page.state} message={page.state === "error" ? page.message : ""} />;
  const p = page.value;
  const ctx: Ctx = {
    page: p,
    models: models.state === "ready" ? models.value.map((m) => m.model) : [],
    titles: list.state === "ready" ? list.value : [],
    openValue: setOpen,
  };
  const title = (s: string) => ctx.titles.find((t) => t.slug === s)?.title ?? s;
  const used = [...new Set(p.figures.flatMap((f) => f.trace.models).concat(p.values.flatMap((v) => v.trace.models)))];
  const openEntry = open ? p.values.find((v) => v.name === open) : undefined;
  return (
    <article class="analysis">
      <header class="page-head">
        <p class="crumb">
          <a href={href([])}>Analyses</a>
        </p>
        <h1>{p.title}</h1>
        <p class="muted">
          {p.date && formatDate(p.date)}
          {p.tags.length > 0 && <> · {p.tags.join(", ")}</>}
        </p>
        {p.buildsOn.length > 0 && (
          <p class="muted">
            Builds on{" "}
            {p.buildsOn.map((s, i) => (
              <span key={s}>
                {i > 0 && ", "}
                <a href={href(["analyses", s])}>{title(s)}</a>
              </span>
            ))}
            .
          </p>
        )}
      </header>
      {p.sections.length > 1 && (
        <nav class="contents" aria-label="Contents">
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
      <footer class="method">
        <h3>About this analysis</h3>
        <p>
          Every figure and every number in the text is computed by the Lean code of the analysis from the stored data.
          Under each figure, <em>Data</em> gives its exact numbers, <em>Sources</em> the series it read and{" "}
          <em>Method</em> each step from the data to the figure. Click a number in the text to see how it was computed.
          New analyses, and substantial changes to them, are refereed by someone other than the author against{" "}
          <a href={sourceUrl("REFEREEING.md")}>a rubric</a>.
        </p>
        {used.length > 0 && (
          <p>
            Models used:{" "}
            {used.map((m, i) => (
              <span key={m}>
                {i > 0 && ", "}
                <a href={href(["models", m])}>{ctx.models.find((x) => x.id === m)?.name ?? m}</a>
              </span>
            ))}
            .
          </p>
        )}
        {p.usedBy.length > 0 && (
          <p>
            Built on by{" "}
            {p.usedBy.map((s, i) => (
              <span key={s}>
                {i > 0 && ", "}
                <a href={href(["analyses", s])}>{title(s)}</a>
              </span>
            ))}
            .
          </p>
        )}
        <p class="source">
          Written in <a href={sourceUrl(p.source)}>{p.source.split(":")[0]}</a>, from {p.series.length} series.
        </p>
      </footer>
      {openEntry && <ValuePanel v={openEntry} ctx={ctx} close={() => setOpen(null)} />}
    </article>
  );
}

export function AnalysisIndex() {
  const list = useAsync(() => site.analyses(), []);
  if (list.state !== "ready")
    return <Loading state={list.state} message={list.state === "error" ? list.message : ""} />;
  return (
    <>
      <header class="page-head">
        <h1>Analyses</h1>
        <p class="lede">
          Questions about the state, the economy and society, answered from public data. Every chart can be taken apart:
          its numbers, the series they come from and the code that computed them.
        </p>
      </header>
      <ul class="analysis-list">
        {list.value.map((a) => (
          <li key={a.slug}>
            <h2>
              <a href={href(["analyses", a.slug])}>{a.title}</a>
            </h2>
            <p>{a.summary}</p>
            <p class="muted">
              {a.date && formatDate(a.date)} · {a.figures} figures
              {a.tags.length > 0 && <> · {a.tags.join(", ")}</>}
            </p>
          </li>
        ))}
      </ul>
    </>
  );
}
