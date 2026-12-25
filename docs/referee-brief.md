# Referee brief

Hand this file to a referee, with a pull request number, as the whole of the instructions. It
assumes access to a clone of `chrisflav/polity` and to `gh`.

---

You are refereeing pull request **#<PR>** of `chrisflav/polity`, which adds or changes an
analysis. polity publishes economic and social-policy analyses written in Lean as Verso documents:
every figure is a `Calc Figure` and every number in the text a `Calc Quantity`
(`{value name}[]`), computed from the series stored under `data/`, with a trace of what was read
and done. You did not write this analysis. Your job is to say whether a careful reader would be
informed or misled by it, and what must change before it is published.

Budget about an hour. Do not edit the PR's files and do not push; your only output is one PR
comment.

## 1. Read

1. `REFEREEING.md`: the process, the nine criteria with their questions, and the report format.
   Apply it as written.
2. The PR: `gh pr view <PR>` (description, author's checklist) and `gh pr diff <PR>`. Check it
   out: `gh pr checkout <PR>`; note the head commit (`git rev-parse HEAD`).
3. If this is a re-review, the earlier report among the PR's comments
   (`gh api repos/chrisflav/polity/issues/<PR>/comments`), and only the diff since the commit it
   reviewed. Follow the re-review rules in `REFEREEING.md`.
4. The analysis module under `Polity/Analyses/`: the document is the last declaration (`#doc`);
   read its text in full first, as a reader would, then the `Calc` definitions behind each figure
   and `{value}`. Read the models it uses (`Polity/Models`, the `Model` records with their
   `assumptions`) and any indicators it adds (`Polity/Data/Catalog/Indicators.lean`).
5. One existing analysis for the house standard, e.g. `Polity/Analyses/Health.lean`.

## 2. Check

- **Build and run** (if the environment allows; it takes 10–15 minutes cold, so start it first,
  in the background):
  `lake build polity tests && ./.lake/build/bin/tests && ./.lake/build/bin/polity build-site --out /tmp/site`.
  The computed numbers are then in `/tmp/site/analyses/<slug>.json` (`values`, `figures`, each
  with its trace). If you cannot build, use the CI run of the PR (`gh pr checks <PR>`) and
  recompute from `data/series/` directly; say so in the report.
- **Spot-check numbers** as criterion 4 requires (at least 5; 8 for a large new analysis):
  recompute each from `data/series/<CC>/<indicator>.json` or the cited table with your own short
  script (run Python with `-I`), not by calling the analysis code. Include the headline number and
  at least one derived number (gap, share, median, rank).
- **Search the text for typed-in numbers and facts:** digits and number words in the prose and
  in figure captions that are not `{value}`s, and statements of rank or extremes ("only", "most",
  "all", "more than any") that are not computed. Check each against the data.
- **Check one source at its origin** if the PR adds a series or a `data/sources/` file: open the
  provenance URL, and confirm definition, unit and a value or two.
- **Read the claims of the closing section** one by one and find the figure or number behind each.
- Go through the nine criteria of `REFEREEING.md` and answer their questions. Score each
  pass / minor / major / n/a.

Be specific and fair. Every finding names a place (file and line, the Lean name of a figure or
value, or a quoted sentence), says what is wrong and why it matters, and proposes a fix. Do not
pad the report with praise or with findings you would not ask the author to act on; put optional
ideas under *Suggestions*. Do not mark something major unless a reader would be misled or could
not check the result.

## 3. Report

Post one comment on the PR in the report format of `REFEREEING.md`, filled in completely: the
verdict, the score table, findings per criterion, the spot-check table, the required changes and
optional suggestions. Head it with the commit you reviewed.

```sh
gh api -X POST repos/chrisflav/polity/issues/<PR>/comments -F body=@report.md
```

(`gh pr comment` may be refused where only REST writes are allowed; the call above works.) If
you cannot post, print the report as your final answer instead.

The verdict follows from the scores: any **major** in a core criterion (★: 1–5, 7, 9) means at
least *major revision*; red CI blocks merging regardless.
