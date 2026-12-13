let canvas: HTMLCanvasElement | null = null;

/** The pixels of a size in rem, at the page's root font size. */
export function rem(size: number): number {
  return size * (parseFloat(getComputedStyle(document.documentElement).fontSize) || 16);
}

/** The width of `text` in pixels, in the page's font at `px` pixels and `weight`. */
export function textWidth(text: string, px: number, weight = 400): number {
  canvas ??= document.createElement("canvas");
  const ctx = canvas.getContext("2d");
  if (!ctx) return text.length * px * 0.6;
  ctx.font = `${weight} ${px}px ${getComputedStyle(document.body).fontFamily}`;
  return Math.ceil(ctx.measureText(text).width) + 2;
}

/** `text` broken into lines no wider than `max` pixels, between words; a word longer stands alone. */
export function wrapText(text: string, max: number, px: number, weight = 400): string[] {
  const lines: string[] = [];
  let line = "";
  for (const word of text.split(" ")) {
    const next = line ? `${line} ${word}` : word;
    if (line && textWidth(next, px, weight) > max) {
      lines.push(line);
      line = word;
    } else line = next;
  }
  if (line) lines.push(line);
  return lines;
}
