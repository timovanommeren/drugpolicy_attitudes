# Drug-policy attitudes — survey pilots

Instrument development for a Dutch survey on attitudes towards drug policy
(Utrecht University). The repository holds the Qualtrics survey definition, the
analysis code, and three modular R Markdown reports — one per pilot, and one
over both pooled.

The question these pilots are answering is **how the instrument behaves**, not
what the Netherlands thinks about drugs: whether the items scale, where the
answer distributions are degenerate, how long the survey takes, and which
questions can be dropped before the main study.

## The pilots

| | sample | analysed | report |
|:--|:--|--:|:--|
| **pilot 1** | convenience | 121 | `pilot_descriptive_plots.Rmd` |
| **pilot 2** | Prolific | 120 | `pilot2_descriptive_plots.Rmd` |
| **pooled** | both | 241 | `pilots_descriptive_plots.Rmd` |

The instrument changed between the pilots — the belief items were regrouped into
four matrix blocks, an emotion option was dropped, two topics were added, and an
education question appeared — so each has its own data layer. Everything
downstream is shared: all three reports knit the same files from `sections/`,
against whichever dataset is in scope.

Each report is a single self-contained HTML file with four tabs:

- **Descriptive report** — every item, with charts that split by demographic
  group at the click of a button
- **Involvement × bimodality** — the involvement–polarisation analysis
- **Analyses** — correlations, PCA, item/sub-scale analysis, trend tests,
  regressions, network
- **Appendix** (pilot 1) / **Invultijd** — substance and emotion groupings,
  respectively completion-time analysis

## Pooling the two pilots

No respondent answered both questionnaires, so over the union of the two item
sets there is **not one complete case**: a pilot-1-only item and a pilot-2-only
item have zero overlapping observations, and their correlation is undefined
rather than small. Twelve of the 23 attitude items survived into pilot 2,
reworded to B1 Dutch; the crosswalk that records which is in `R/codebook.R`, and
it is the one table here that is not derived.

`R/joined_data.R` therefore exports two column sets. `pilot` is everything
either wave asked; `ANALYSIS_COLUMNS` is the 78 columns both asked. Which one an
analysis uses was decided one at a time:

| | uses |
|:--|:--|
| descriptives, correlations, involvement | **everything** — each is computed per item, and an undefined cell is drawn as such |
| PCA, factor structure, item analysis, regressions | the shared columns — `psych::principal()` refuses a correlation matrix containing `NA` |

## Layout

```
R/                  computation: builds data structures, returns objects
  pilot_data.R        pilot 1: Qualtrics export -> `pilot`
  pilot2_data.R       pilot 2: same contract, different instrument
  joined_data.R       both pooled: same contract again
  codebook.R          the item crosswalk and the codebook built from it
  export_datasets.R   the shareable datasets + codebook.xlsx
  qualtrics_qsf.R     answer labels read from the .qsf survey definition
  *.R                 one file per analysis (time, trends, factors, ...)
sections/           presentation: one .Rmd per report section, shared by all
tests/              testthat; `Rscript tests/run_tests.R`
*.Rmd               the three parent reports that knit the sections
descriptives_browser.js   draws the interactive charts client-side
```

The dividing line is deliberate: a chunk that ends in `ggplot()` or `kable()`
belongs in `sections/`, a chunk that builds a data structure belongs in `R/`.
The full set of conventions — ten of them, with the reasoning — is in
[`.claude/skills/pilot-report/SKILL.md`](.claude/skills/pilot-report/SKILL.md).

## Running it

Knit any parent `.Rmd` from RStudio, or:

```r
rmarkdown::render("pilots_descriptive_plots.Rmd")
```

The data layer rebuilds `pilot` and writes `Data/pilots_analysis.{rds,csv}` on
the way. Expensive fits (bootstraps, network stability) are cached to `.rds`
keyed on the data, so a re-knit does not repeat them.

The three datasets and their codebook, for sharing:

```
Rscript R/export_datasets.R    # -> Data/export/
```

Tests:

```
Rscript tests/run_tests.R      # 878 tests
```

They assert against known answers and partition identities rather than against
whatever the current export happens to contain, so they stay meaningful as
responses keep arriving.

## The data is not in this repository

**`Data/` is git-ignored as a whole.** It holds the raw Qualtrics exports (IP
addresses, geolocation, Prolific IDs), Prolific's demographic download, the
derived analysis datasets, and the respondent-level bundles written for a
supervisor. Ignoring it file by file kept losing races with new file names in a
public repository, so the directory is ignored outright.

To reproduce, drop the exports into `Data/pilot_convience/` and
`Data/pilot_prolific/`, and point `PILOT2_EXPORT` in `R/pilot2_data.R` at the
file you want. The data layers strip every participant identifier before
anything reaches `pilot`.

Respondents can be excluded by Prolific ID, listed one per line in
`Data/excluded_prolific_ids.txt` — also outside version control, since the ID
identifies a participant. An ID matching no response stops the build, because a
typo otherwise excludes nobody and looks exactly like a working exclusion.

## Submodules

```
git clone --recurse-submodules <url>
```

- `remode` — mode detection (van der Maas et al.)
- `involvement_polarization` — the involvement–polarisation analyses this
  instrument builds on
