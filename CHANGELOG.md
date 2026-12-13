# Changelog

This tool is updated over time as the survey grows and we learn more from the
data. All notable changes are listed here, newest first.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/) and
versions follow [Semantic Versioning](https://semver.org/). While the version
is 0.x, a new minor version (0.2, 0.3, ...) may change the file format; such
changes are marked **Breaking** below.

Live app: https://last-week-in-denmark.github.io/denmark-permit-shiny-utility/

## [Unreleased]

Nothing yet.

## [0.2.0] - 2026-12-13

### Changed
- **Breaking: two separate date columns.** `answer_timestamp` is replaced by
  - `responder_answer_date`: when the person filled in the survey (for
    example the Google Forms timestamp). For people still waiting, the
    waiting time is counted up to this date, the last day we know they had no
    decision.
  - `authority_answer_date`: when the decision from the Danish authorities
    arrived. Required for yes/no answers, blank while waiting.

  Files with the old "Answer Timestamp" column still load: it is read as
  `responder_answer_date`. A decision-date column must be added.
- Waiting time now runs from `date_applied` (start) to `authority_answer_date`
  (decision) or, for people still waiting, to `responder_answer_date`. Before,
  ongoing waits were counted up to today, which assumed nobody got an answer
  after filling in the survey. The "Count ongoing waits up to" setting is
  removed.
- Labels say that status and ongoing waits are measured at the survey answer.
- New look matching [lwid.dk](https://lwid.dk): brand red and teal, Inter,
  Merriweather and Roboto Condensed (fonts are served by the shared showcase
  site), lwid.dk-style section labels and brand colours in the charts.
- Clearer Turkish translations, and the waiting-time unit switch has its own
  labels so numbers read "6,7 ay" instead of "6,7 ay olarak al.".

### Added
- **Waiting time by application period** (Trends tab): people who applied at
  different times may have met a busier or quieter queue, so each quarter,
  half year or year is estimated separately (median, share decided within 6
  and 12 months, longest follow-up).
- Views that pool all application dates are marked **naive**, with an
  explanation.
- After uploading a file, a summary points to the **Data & issues** tab: a
  red, sticky message when rows were left out because of errors, a yellow one
  for warnings, a short green confirmation otherwise. The tab shows a count.
- New checks: missing survey date while waiting, decision date missing for
  yes/no, survey or decision date before the application date, decision date
  after the survey date, decision date given while still waiting.
- Link to the newsletter article (in Turkish) that explains the survey.
- Version number and a link to this changelog in the About tab.

### Fixed
- Spreadsheet dates read as numbers (e.g. `45717.0`) and sub-type codes read
  as `9.0` are now understood; Excel date cells are read as dates.
- Removed the Decision filter: filtering on the outcome left out either the
  people still waiting or those with a decision, which made the waiting-time
  estimates meaningless.

## [0.1.0] - 2026-12-12

First public version.

### Added
- Shiny app to upload survey answers (CSV or Excel) and see waiting times for
  Danish permanent residence, in English, Danish and Turkish.
- Schema with the permit sub-types of Statistics Denmark table
  [VAN66P](https://www.statbank.dk/VAN66P); headers and values are recognised
  in all three languages, with flexible date formats.
- Waiting-time estimates that include people still waiting (Kaplan-Meier),
  overview figures, trends, a breakdown by sub-type and a validation report.
- Manual record entry, downloadable template, data and summary as CSV, and
  synthetic demo data.
- Runs entirely in the browser (Shinylive on GitHub Pages): uploaded data is
  never sent to a server.
- Listed in the [LWID tools showcase](https://last-week-in-denmark.github.io/)
  with the shared navigation bar.

### Fixed
- Downloads did not work in the browser version.

[Unreleased]: https://github.com/Last-Week-in-Denmark/denmark-permit-shiny-utility/compare/v0.2.0...HEAD
[0.2.0]: https://github.com/Last-Week-in-Denmark/denmark-permit-shiny-utility/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/Last-Week-in-Denmark/denmark-permit-shiny-utility/releases/tag/v0.1.0
