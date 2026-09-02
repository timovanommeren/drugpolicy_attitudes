# Drug-policy attitudes — survey pilots

Instrument development for a Dutch survey on attitudes towards drug policy
(Utrecht University). The repository holds the Qualtrics survey definition, the
analysis code, and two modular R Markdown reports — one per pilot.

The question these pilots are answering is **how the instrument behaves**, not
what the Netherlands thinks about drugs: whether the items scale, where the
answer distributions are degenerate, how long the survey takes, and which
questions can be dropped before the main study.

## The two pilots

| | sample | analysed | report |
|:--|:--|--:|:--|
| **pilot 1** | convenience | 121 | `pilot_descriptive_plots.Rmd` |
| **pilot 2** | Prolific | 114 | `pilot2_descriptive_plots.Rmd` |

The instrument changed between them — the belief items were regrouped into four
matrix blocks, an emotion option was dropped, two topics were added, and an
education question appeared — so each pilot has its own data layer. Everything
downstream is shared: both reports knit the same files from `sections/`, against
whichever dataset is in scope.

Each report is a single self-contained HTML file with four tabs:

- **Descriptive report** — every item, with charts that split by demographic
  group at the click of a button
- **Involvement × bimodality** — the involvement–polarisation analysis
- **Analyses** — correlations, PCA, item/sub-scale analysis, trend tests, network
- **Appendix** (pilot 1) / **Invultijd** (pilot 2) — substance and emotion
  groupings, respectively completion-time analysis

## Layout

```
R/                  computation: builds data structures, returns objects
  pilot_data.R        pilot 1: Qualtrics export -> `pilot`
  pilot2_data.R       pilot 2: same contract, different instrument
  qualtrics_qsf.R     answer labels read from the .qsf survey definition
  *.R                 one file per analysis (time, trends, factors, ...)
sections/           presentation: one .Rmd per report section, shared by both
tests/              testthat; `Rscript tests/run_tests.R`
*.Rmd               the two parent reports that knit the sections
descriptives_browser.js   draws the interactive charts client-side
```

The dividing line is deliberate: a chunk that ends in `ggplot()` or `kable()`
belongs in `sections/`, a chunk that builds a data structure belongs in `R/`.
The full set of conventions — ten of them, with the reasoning — is in
[`.claude/skills/pilot-report/SKILL.md`](.claude/skills/pilot-report/SKILL.md).

## Running it

Knit either parent `.Rmd` from RStudio, or:

```r
rmarkdown::render("pilot2_descriptive_plots.Rmd")
```

The data layer rebuilds `pilot` and writes `Data/pilot2_analysis.{rds,csv}` on
the way. Expensive fits (bootstraps, network stability) are cached to `.rds`
keyed on the data, so a re-knit does not repeat them.

Tests:

```
Rscript tests/run_tests.R      # 228 tests
```

They assert against known answers and partition identities rather than against
whatever the current export happens to contain, so they stay meaningful as
responses keep arriving.

## The data is not in this repository

The raw Qualtrics exports live in `Data/pilot_convience/` and
`Data/pilot_prolific/` locally, and are **deliberately git-ignored**: they carry
IP addresses, geolocation and Prolific IDs. The derived analysis datasets are
ignored too — they are rebuilt from the exports on every run.

To reproduce, drop the exports into those folders and point `PILOT2_EXPORT` in
`R/pilot2_data.R` at the file you want. The data layers strip every participant
identifier before anything reaches `pilot`.

## Submodules

```
git clone --recurse-submodules <url>
```

- `remode` — mode detection (van der Maas et al.)
- `involvement_polarization` — the involvement–polarisation analyses this
  instrument builds on
