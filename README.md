# Drug-policy attitudes — survey pilots

Instrument development for a Dutch survey on attitudes towards drug policy
(Utrecht University). The repository holds the Qualtrics survey definition, the
analysis code, and four modular R Markdown reports — one per pilot, one over
both pooled, and one comparing the instrument against the LISS panel.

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
| **LISS** | probability panel | 5 616 | `liss_report.Rmd` |

The instrument changed between the pilots — the belief items were regrouped into
four matrix blocks, an emotion option was dropped, two topics were added, and an
education question appeared — so each has its own data layer. Everything
downstream is shared: the three pilot reports knit the same files from
`sections/`, against whichever dataset is in scope.

Each is a single self-contained HTML file. The three pilot reports carry four
tabs:

- **Descriptive report** — every item, with charts that split by demographic
  group at the click of a button
- **Involvement × bimodality** — the involvement–polarisation analysis
- **Analyses** — correlations, PCA, trend tests, regressions, network
- **Appendix** (pilot 1) / **Invultijd** — substance and emotion groupings,
  respectively completion-time analysis

The LISS report carries six, listed in §*Benchmarking against LISS* below.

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

## Benchmarking against LISS

`liss_report.Rmd` sets the instrument beside the **LISS panel**, a Dutch
probability panel. It uses four waves — `ap08a` (Alcohol en Drugs, 2008, the
only LISS study with a full drug-policy block), `gd12a` (stigma, 2012), and the
Health and Politics core modules from 2025/26 — plus the background variables
for each fieldwork month, which join every respondent.

Two things come out of it. The **crosswalk** in `liss_crosswalk.csv` says which
of our items LISS already asks: 5 near-verbatim, 17 same-construct, 14 loosely
related, 49 with no counterpart at all. It maps **construct to construct**, not
item to item — our alcohol slider covers in one number what LISS spends eight
items on, so the LISS side of a comparison is the mean of its counterparts and
the report prints that composite's α beside it.

And because `gd12a` repeats seven `ap08a` items verbatim four years later,
**1 693 panel members answered the same drug-policy questions twice** — the only
retest data in this project, and the only place any of these items gets a
reliability figure. Of the three whose response scale survived into 2012, one
moved by more than a trivial amount.

Like `ITEM_CROSSWALK`, the two tables in `liss_crosswalk.csv` and
`liss_repeats.csv` are judgements rather than derivations, so they are versioned
and tested rather than computed.

Its six tabs run in the order they support each other: **Dekking** (what
exists) → **Descriptives** (what LISS says) → **Vergelijking** (does our
instrument agree) → **Stabiliteit** (does any of it hold over time) →
**Betrokkenheid** (the involvement × bimodality browser, as in the pilot
reports) → **Analyses** (what structure is in there).

**The LISS microdata is not in this repository and cannot be.** It is licensed,
this repository is public, and the files live in `secondary_data/LISS/` beside
the repository rather than inside it. The codebooks are freely downloadable; the
data needs a LISS Data Archive login.

## Layout

```
R/                  computation: builds data structures, returns objects
  pilot_data.R        pilot 1: Qualtrics export -> `pilot`
  pilot2_data.R       pilot 2: same contract, different instrument
  joined_data.R       both pooled: same contract again
  codebook.R          the item crosswalk and the codebook built from it
  export_datasets.R   the shareable datasets + codebook.xlsx
  itempool_export.R   every per-item result, written onto the item pool
  qualtrics_qsf.R     answer labels read from the .qsf survey definition
  liss_crosswalk.R    our items <-> LISS items, and the coverage tables
  liss_data.R         the four LISS waves; a parallel layer, not a fourth pilot
  liss_stability.R    the 2008 -> 2012 retest, and what 2008 still predicts
  liss_comparison.R   our pilots against the panel
  liss_analyses.R     the pilot analyses, re-run on LISS
  liss_involvement_browser.R  the involvement x bimodality cube, for LISS
  liss_plots.R        every figure in the LISS report
  *.R                 one file per analysis (time, trends, factors, ...)
sections/           presentation: one .Rmd per report section, shared by all
tests/              testthat; `Rscript tests/run_tests.R`
*.Rmd               the four parent reports that knit the sections
liss_crosswalk.csv  the hand-made item mapping, beside item_metadata.csv
descriptives_browser.js   draws the interactive charts client-side
involvement_browser.js    draws the involvement x bimodality browser; inlined
                          by sections/involvement.Rmd and its LISS twin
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

Every per-item result written back onto the item pool as a colour-coded
workbook — one dataset at a time, defaulting to the first pilot:

```
Rscript R/itempool_export.R    # -> drugsbeleid_itempool_results.xlsx
```

The LISS coverage tables and the two figures the grant proposal wants, as
standalone SVG — a Word document cannot pull a figure out of a knitted report:

```
Rscript R/liss_coverage_export.R   # -> Data/export/liss_coverage.xlsx, figures/
```

Tests:

```
Rscript tests/run_tests.R      # 1181 tests
```

The LISS tests skip themselves when `secondary_data/LISS/` is absent, so the
suite passes on a checkout that has only the code.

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
