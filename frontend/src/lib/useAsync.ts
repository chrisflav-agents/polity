import { useEffect, useState } from "preact/hooks";

export type Async<T> = { state: "loading" } | { state: "error"; message: string } | { state: "ready"; value: T };

/** Run `load` whenever `deps` change; stale answers are dropped. */
export function useAsync<T>(load: () => Promise<T>, deps: unknown[]): Async<T> {
  const [result, setResult] = useState<Async<T>>({ state: "loading" });
  useEffect(() => {
    let current = true;
    setResult({ state: "loading" });
    load().then(
      (value) => current && setResult({ state: "ready", value }),
      (e: unknown) => current && setResult({ state: "error", message: e instanceof Error ? e.message : String(e) }),
    );
    return () => {
      current = false;
    };
  }, deps);
  return result;
}
