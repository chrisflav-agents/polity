import type { ComponentChildren } from "preact";
import { Fragment } from "preact";

/**
 * A message with markup: `{name}` in the text is replaced by the element given for it, so that a
 * translation can put the link or the emphasis where its language wants it.
 * `rich("Written in {file}.", { file: <a …/> })`.
 */
export function rich(template: string, parts: Record<string, ComponentChildren>): ComponentChildren {
  const out: ComponentChildren[] = [];
  const re = /\{(\w+)\}/g;
  let last = 0;
  let m: RegExpExecArray | null;
  while ((m = re.exec(template))) {
    if (m.index > last) out.push(template.slice(last, m.index));
    out.push(m[1] in parts ? <Fragment key={out.length}>{parts[m[1]]}</Fragment> : m[0]);
    last = m.index + m[0].length;
  }
  if (last < template.length) out.push(template.slice(last));
  return out;
}
