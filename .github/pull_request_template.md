## What and why

<!-- What the change does, and why. For an analysis: the question it answers and the main finding. -->

## Analysis checklist

<!-- For a new analysis, or a substantial change to one (new section, figure, source, model or
conclusion). Delete this section for other changes. Such PRs get a referee report before merging:
see REFEREEING.md. -->

- [ ] The question is stated at the start and answered at the end.
- [ ] New series are registered in `Polity/Data/Catalog/Indicators.lean` (definition, unit,
      source) and committed under `data/`; numbers from reports are cited with `Calc.cite`.
- [ ] Every number in the text and in captions is a `{value}` computed via `Calc`, including
      ranks and "most / only / all" statements.
- [ ] Cross-country money is in PPS (or another stated price level); money over time in real prices.
- [ ] Countries or years missing from a figure are named in its caption or a `Calc.note`.
- [ ] Models are in `Polity/Models` with their assumptions, and linked from the text.
- [ ] New or changed models have tests in `Tests.lean`.
- [ ] A closing section says what the analysis shows and what it does not.
- [ ] `lake build polity tests`, `./.lake/build/bin/tests` and `polity build-site` pass locally.

Referee: <!-- left for the referee; not the author. Brief: docs/referee-brief.md -->
