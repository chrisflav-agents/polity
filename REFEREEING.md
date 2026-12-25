# Refereeing analyses

Every analysis polity publishes is refereed before it is merged. This file is the process, the
rubric the referee applies, and a checklist for quick use. The brief to hand to a referee, human
or agent, is [`docs/referee-brief.md`](docs/referee-brief.md).

The rubric is written for someone who reads only the repository and the pull request. It should
take about an hour for a new analysis, less for a revision.

## Process

1. **What is refereed.** Every new analysis (a new module under `Polity/Analyses/`), and every
   substantial change to an existing one: a new section or figure, a new data source or model, a
   changed conclusion, or a change to a model or series that moves numbers quoted in the text.
   Typo fixes, refactors that leave the output unchanged, and data refreshes that do not change
   what the text says do not need a report.
2. **Who referees.** Not the author. Usually an AI agent given the PR number and the
   [brief](docs/referee-brief.md); sometimes the owner. An agent that wrote the analysis does not
   referee it, not even in a fresh session.
3. **The report** is posted as one comment on the pull request, in the [format](#report-format)
   below: a score per criterion with concrete findings, an overall verdict and the required
   changes.
4. **What blocks a merge.** A verdict of *major revision* or *reject*, which follows from any
   **major** in a core criterion (marked ★ below: 1–5, 7 and 9), and red CI. A *major* in a
   non-core criterion (6 Figures, 8 Clarity) is a required change but may be fixed together with
   the minor ones. The owner can override a verdict, and says so in the PR.
5. **The author answers** each required change in the PR, by a commit or a reason it should not
   be made, and asks for a re-review.
6. **A re-review** reads only the changes since the last report (`git diff <reviewed-sha>..HEAD`)
   and the earlier findings: it says for each finding whether it is resolved, and scores again only
   the criteria the changes touch. New findings are allowed only for what the changes introduced,
   or for something the first report missed that is *major*. It is posted as a new comment, in
   the same format, headed *Re-review of <sha>*.

### Scores

Per criterion:

* **pass** — nothing to change.
* **minor** — changes a careful reader would want, none of which changes what the analysis
  claims. They should be made, but the analysis would not mislead without them.
* **major** — a reader would be misled or could not check the result: a wrong or untraceable
  number, a claim the figures do not support, a source misread, a comparison of unlike things.
* **n/a** — the criterion does not apply (say why in one line, e.g. "no model of its own").

### Verdict

* **accept** — all pass, or minors so small the author can fix them without another review.
* **minor revision** — minors to fix; no re-review needed if the author fixes them as listed.
* **major revision** — at least one major in a core criterion; re-review required.
* **reject** — the question cannot be answered from the data used, or the central claim is wrong.
  Say what would make a new attempt viable.

### Report format

```markdown
## Referee report: <analysis title> (<PR #>, at <commit sha>)

**Verdict:** accept | minor revision | major revision | reject

| # | Criterion | Score |
|---|-----------|-------|
| 1 | Question and scope ★ | pass / minor / major / n/a |
| 2 | Data and sources ★ | … |
| 3 | Method and models ★ | … |
| 4 | Numbers ★ | … |
| 5 | Claims and conclusions ★ | … |
| 6 | Figures | … |
| 7 | Balance and neutrality ★ | … |
| 8 | Clarity | … |
| 9 | Reproducibility, tests and limitations ★ | … |

### Findings

#### 1. Question and scope — <score>
- [major|minor] `Polity/Analyses/X.lean:123`, figure `costMortality`: what is wrong, why it
  matters, what would fix it.

… one subsection per criterion; "No findings." where there are none …

### Spot checks
| Number (text or figure) | Where | Value on the site | Recomputed from | Recomputed | OK |
|---|---|---|---|---|---|

### Required changes
1. … (every major, then every minor the author must fix; each refers to a finding above)

### Suggestions
- … (optional, not required for merging)
```

Findings point at a file and line, a figure or `{value}` by its Lean name, or a sentence quoted
from the text. "Could be clearer" is not a finding; "the first paragraph of *Hospitals* says
'more than any other country', but the figure `beds` shows a country higher" is.

## Rubric

Each criterion lists the questions to answer. A *no* to a question in **bold** is usually a major;
other *no*s are usually minors. Use judgement: the score reflects how much the reader would be
misled, not how many questions fail.

### 1. Question and scope ★

- **Is the question stated in the first paragraph or two, in words a reader can repeat?**
- **Is it answered: does the closing section say what the figures show about that question?**
- Is the scope stated: which countries, which years, which population, and why these? Are
  countries left out by a rule (data coverage, catalog) rather than by choice, and is the rule said?
- Does every section serve the question? A section that answers a different question belongs in
  another analysis or should say how it relates.
- Do `summary`, `tags` and `buildsOn` in the `%%%` metadata match what the analysis does?

### 2. Data and sources ★

- **Is every series read through `Calc` (so it appears under *Sources* with its provenance), and
  every number taken from a report or table cited with `Calc.cite`?** No numbers typed into the
  code or text from memory.
- **New indicators are registered in `Polity/Data/Catalog/Indicators.lean` with a `description`
  that states the definition and unit, and their series are committed under `data/series/`. Files
  under `data/sources/` name publisher, table and URL; check that the URL leads to that table.**
- **Definitions: does each indicator measure what the text says it measures?** (Treatable vs
  preventable mortality; gross vs net; mean vs median; per person vs per household vs per
  full-time employee; nominal vs real.)
- **Comparability across countries: are the series defined the same way in every country shown,
  and where the provider warns that they are not (as Eurostat does for long-term care), does the
  text say so where the number is used?**
- **Money across countries is in PPS or another stated price level; money over time is in real
  terms (`real-prices`) unless nominal is the point, and the base year is stated.**
- Vintage: is the retrieval date in the series files recent, and is the latest year shown? When
  countries' latest years differ, does the figure or a `Calc.note` say so?
- Coverage gaps: are countries or years missing from a series named (in a caption or
  `Calc.note`), and could their absence change a median, a rank or a "most of all"?
- Breaks in series (methodology changes, survey waves, reunification, currency changes): flagged?
- Units: is the unit of every quoted number and axis right (per 100,000 vs per 1,000; % vs
  percentage points)?

### 3. Method and models ★

- **Is the method appropriate to the question?** A cross-country scatter can show association,
  not the effect of a policy; a before/after around a reform cannot separate the reform from the
  business cycle.
- **Is every non-trivial method a `Model` in `Polity/Models` with its `assumptions` listed, and
  linked from the text with `{model "id"}[…]`?** Are the assumptions ones a reader should accept
  here?
- **Correlation vs causation: where the text says or implies that X causes Y, is there a reason
  beyond co-movement? Are the obvious confounders (income, age structure, prices, lifestyle,
  measurement differences) named?**
- Alternative explanations: is at least the most plausible one discussed?
- Sensitivity: would the main result survive a reasonable alternative choice — another year,
  another measure (PPS vs wages vs share of GDP), mean vs median, leaving out an outlier or the
  focus country? If the analysis shows one (as *Health* does with the wage lens), good; if not,
  is the choice argued?
- Statistics: with n countries, is a fit reported with its n, R² and uncertainty (p-value or
  band), and not over-read? Is a log or other transform said?
- Are thresholds and selections made by a rule in code (as `highPerformers`), not by hand?
- Scenarios and parameters (simulations such as *AI and the labour market*): are the parameters
  sourced or marked as assumed, and are results across plausible ranges shown, not only one run?

### 4. Numbers ★

- **Is every number in the prose a `{value name}[]`, i.e. a `Calc Quantity`?** Look for digits,
  and for number words ("half", "twice", "four countries"), in the text and in captions.
- **Are statements of rank or extremes computed, or checked by a computed value?** ("only
  Switzerland spent more", "more than any other country", "all four countries", "least in
  Germany".) Such statements silently go wrong when the data are refreshed. Typed in, they are at
  least a minor; wrong on the current data, a major.
- **Spot-check at least 5 numbers** (8 for a new analysis with more than 15 quoted values):
  include the headline number, one from each main section, and at least one derived number (a
  gap, share, median or rank). For each, recompute it from `data/series/<CC>/<id>.json` or the
  cited table, independently of the Lean code (by hand or a short script), and compare with the
  site build (`analyses/<slug>.json`, key `values`). Record them in the spot-check table. A
  mismatch beyond rounding is a major.
- Does each number's trace (its `Calc.step`s) describe what was actually done, with a formula
  where there is one?
- Rounding: no more digits than the data support (no "17.43%" for a survey share); the same
  rounding for the same kind of number; percentages vs percentage points kept apart.
- Does the text agree with itself (a number quoted twice, a total and its parts)?

### 5. Claims and conclusions ★

- **Is every claim in the text supported by a figure or number in the analysis, or cited?**
  List the claims of the closing section and check each.
- **No overreach: does the conclusion stay within what the comparison can show?** Policy
  recommendations require evidence about the policy, not only about outcomes.
- Are uncertain claims hedged in proportion ("goes with", "points to", "may"), and firm claims
  firm only where the evidence is?
- Is counter-evidence acknowledged: countries that do not fit, years where the pattern breaks,
  other measures that disagree?
- Do captions describe the figure, without claims the figure does not show?

### 6. Figures

- Does each figure answer a question the text asks, and is it referred to in the text?
- **Axes: honest ranges (bars start at zero; a truncated line axis is visible as such), units in
  `xUnit`/`yUnit`, no dual axes that suggest a relation.**
- Labels: is the focus country emphasised and every country identifiable (name in the detail)?
- **Missing countries: is a country left out of a figure for want of data said in the caption or
  a note, not silently dropped?**
- Is a reference (median, mean, line) explained in the caption?
- Are years shown when points are from different years?
- Look at the figures on the built site (`polity build-site`, then the frontend), not only the
  code.

### 7. Balance and neutrality ★

- **Is the framing free of partisan language and loaded words?** ("burden", "generous",
  "handouts", "greedy", "failed" without a measure.)
- **Are normative statements (what should be done, what is fair) marked as such and kept apart
  from what the data show?**
- Are the countries and measures compared chosen by a rule, not to make a point? Would the
  conclusion look different with an equally reasonable choice?
- Are trade-offs shown on both sides (as *Health* shows access and out-of-pocket costs beside
  spending)?
- Does the text describe positions on a policy fairly if it mentions them?

### 8. Clarity

- Can a reader without economics follow it? Is every technical term (PPS, treatable mortality,
  replacement rate, percentile) explained at first use, in a sentence?
- Is the structure: question, evidence section by section, then what it shows and does not?
- Plain sentences, active voice, no jargon where a word will do; numbers in sentences, not lists
  of numbers.
- Length: does every paragraph earn its place? A section that repeats the figure in words can go.
- Do the section titles say what the section finds or asks?

### 9. Reproducibility, tests and limitations ★

- **CI is green on the PR's head commit (build, tests, site, frontend).**
- **Does a new or changed model have tests in `Tests.lean` with known answers (exact cases,
  published numbers, edge cases such as missing data)?** A model ported from elsewhere is tested
  against the original's outputs.
- **Is there a closing section on what the analysis shows and what it does not (as *Health*'s
  "What this shows, and what it does not"), and is it honest: does it name the main threats to
  the conclusion, from criteria 2 and 3, rather than minor ones?**
- Does `polity build-site` produce the analysis without errors, and do its links
  (`{analysis}`, `{model}`, `{series}`) resolve?
- Are fetched series committed with the code that reads them, so the PR builds from the repo
  alone?

## Checklist

For a quick pass, or to see what a full report must cover. ★ = core: a *no* here is usually a major.

- [ ] ★ The question is stated at the start and answered at the end.
- [ ] Scope (countries, years, population) stated; exclusions follow a rule.
- [ ] ★ Every series read via `Calc`; every outside number cited; new indicators registered with
      definition and unit; data committed.
- [ ] ★ Indicators measure what the text says; comparable across countries; caveats stated where used.
- [ ] ★ Money in PPS / real prices with base year; units right.
- [ ] Missing countries, differing years and series breaks are noted.
- [ ] ★ Method fits the question; models in `Polity/Models` with assumptions, linked from the text.
- [ ] ★ No causal claim from correlation alone; main confounders and one alternative explanation named.
- [ ] Main result checked against one reasonable alternative choice.
- [ ] ★ Every number in text and captions is a `{value}`; ranks and "most/only/all" are computed.
- [ ] ★ At least 5 numbers spot-checked against the raw data (8 for a large new analysis).
- [ ] Sensible rounding; % vs percentage points.
- [ ] ★ Every claim backed by a figure, number or citation; no overreach; counter-evidence shown.
- [ ] Figures: honest axes, units, labels, missing countries said.
- [ ] ★ No partisan framing; normative statements marked.
- [ ] Readable by a non-economist; terms explained; no padding.
- [ ] ★ CI green; models tested; limitations section present and honest.
