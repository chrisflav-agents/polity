/** Where the code of the site is published: figures, numbers and models link to their source. */
export const repository = "https://github.com/chrisflav/polity";

/** The address of a file and line (`Polity/Models/Pensions.lean:42`) in the repository. */
export function sourceUrl(source: string): string {
  const [file, line] = source.split(":");
  return `${repository}/blob/master/${file}${line ? `#L${line}` : ""}`;
}
