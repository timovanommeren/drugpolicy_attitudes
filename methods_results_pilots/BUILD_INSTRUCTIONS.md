# Build instructions — pilot report

Build the seven-document pilot report for the drug-policy attitude survey.

## What you are given

Everything you need is in this folder, `methods_results_pilots/`.

| Input | What it is | How to treat it |
|---|---|---|
| `01_data_and_items/` … `07_item_screening/` | A working prototype of every figure and table, one folder per section, each with the R script that produced it, plus `R/` and `data/` | The reference implementation. Every number and every design decision in it is settled. Port it; do not redesign it. |
| The specification (HTML artifact) | Per section: model definition, assumptions, displays of the assumptions, results, appendix. Names and describes every figure and table in peer-reviewable terms. | The contract. Figure captions and numbering come from here. |
| This file | How to turn the first into the report | — |

**`../data_analysis_both_pilots.Rmd` is the model for how the report is written.** This report
is that document, expanded: the same questions, the same voice, seven files instead of one. Read
it before writing a line, and see "House style" below.

Other repository context to read first: `.claude/skills/pilot-report/SKILL.md` (eleven rules
that always apply, one of which this build overrides — see below), and `R/pilot_data.R` and
`R/pilot2_data.R` (the data layer).

## What to build

Seven sibling R Markdown documents.

| Document | Question it answers |
|---|---|
| `sections/01_data_and_items.Rmd` | Who answered, and what did they answer? |
| `sections/02_linear_variance.Rmd` | How much variance in each slider do the item blocks explain? |
| `sections/03_quantile_coverage.Rmd` | Where on the slider do they explain it? |
| `sections/04_rank_agreement.Rmd` | Do items order respondents the way the slider does? |
| `sections/05_fitted_reach.Rmd` | How wide an interval of the slider do the fitted values occupy? |
| `sections/06_scale_structure.Rmd` | Does each block behave as one scale? |
| `sections/07_item_screening.Rmd` | Which items carry no evidence of belonging in the survey? |

Each has five subsections in this order: **model definition, assumptions, displays of the
assumptions, results, appendix**. The appendix sits at the foot of its own document as an
ordinary subsection — not as a child file, which is how
`../data_analysis_both_pilots.Rmd` currently does it. Each document knits standalone and as a
child of a master.

### Each document is self-contained

**All of a section's R code lives in that section's `.Rmd`** — the model fits, the statistics,
the data frames, the `ggplot()` and `kable()` calls. A reader opens one file and sees the whole
analysis of one question, in order, without following a reference into a module.

This is a deliberate departure from rule 1 of `.claude/skills/pilot-report/SKILL.md`, which
puts computation in `R/` and presentation in `.Rmd`. That rule is right for the shared analysis
code the repository already has; it is not right for this report, where the point is that each
document can be read end to end. **Do not "fix" the structure back.**

The repository's `R/` gets only what more than one document needs and what the data layer does
not already provide. (`methods_results_pilots/R/00_common.R` is the prototype's version of the
same file; it is the starting point, not the destination.)

| Goes in the repository's `R/` | Why |
|---|---|
| `ascii()`, `wrap()`, `labeller()`, `cap()`, `png_wrap()` | Text and figure-output helpers used by all seven |
| `identified()` | The quantile-identification rule; sections 03 and 07 must apply the same one |
| `rq_summary()` | The nid → iid → none fallback for quantile standard errors; sections 03 and 07 |
| `ps_delong()` | The probability of superiority with its DeLong standard error; section 04 uses it directly and it is what section 07's faster rank-sum form is checked against |
| `model_units()`, `unit_formula()`, `UNIT_LEVELS`, `UNIT_COLOURS` | How a block is fitted, including the behaviour split; sections 02, 03, 05, 06, 07 |

Everything else `methods_results_pilots/R/00_common.R` carries is already in the data layer
(`SUBSTANCE_COLUMNS`, `POLICY_COLUMNS`, `BLOCK_NAMES`, the grouping factors on `pilot`) — use
those rather than redefining them, or the two copies will drift.

`methods_results_pilots/R/00_common.R` implements this as `model_units(s, b)`, which returns one entry
per model to fit — two for the behaviour block, one for every other — each carrying its label,
its items, its model frame and whether the pilot dummy belongs in it, with `unit_formula(u)`
building the formula. Sections 02, 03, 05 and 07 loop over it. Carry the same structure into
the repository rather than special-casing the behaviour block at each call site.

Consequences to preserve:

- **Figure 2.1 and figure 5.1** show `behaviour (pilot 1)` and `behaviour (pilot 2)` as
  separate rows. `UNIT_LEVELS` and `UNIT_COLOURS` in the common file give the ordering and the
  shared colour.
- **Table 2.1 and table 3.1** carry an `n` column, because the behaviour rows are fitted on
  about 120 respondents and the rest on about 240.
- **Figure 3.2** selects two items per model, so the behaviour block contributes two per pilot.
- **Section 06** analyses the behaviour block within pilot throughout — `block_matrix(b)` in
  that script.
- **Section 07** takes the behaviour items' `max |t|`, `max |beta(tau)| std` and
  `max 90% range of b x` from the within-pilot models, and permutes within pilot, because the
  permutation happens inside each model frame.
- **Section 03** builds no behaviour composite: a composite needs items both pilots asked, and
  there are none. Say so rather than leaving it unexplained.
- **Section 04** is unaffected. The probability of superiority is computed item by item against
  the slider and never uses a block model; an item only one pilot asked is already computed on
  that pilot's respondents.

## Working rules

`.claude/skills/pilot-report/SKILL.md` governs, with one stated exception: **rule 1 does not
apply to this report** — each section keeps its own code, as set out above. Three of its other
rules bear directly on this job:

- **Rule 3 — reuse before defining.** The shared file is small by design. Before adding
  anything to it, check the data layer; a constant defined twice drifts from its original.
- **Rule 7 — cache anything slow, keyed to the data.** Section 07 draws 400 permutations and
  takes about two minutes; section 03 refits quantile regressions across nine sliders. Both get
  a cache following `remode_stability_cache.rds`. A knit must never redraw a permutation.
- **Rule 10 — numbers are computed live.** The specification quotes figures (adjusted R² of
  −0.06 for painkillers, 83 of 171 identified quantile-slider pairs, 13 of 66 items inside both
  bands). In the report every one of these is inline R, never typed in.

Cross-validation in section 02 is leave-one-out, computed from the deleted residuals
`e_i / (1 - h_i)`, which for a linear model is exact and costs nothing. Do not reintroduce
k-fold resampling for it.

Four further requirements for this build:

1. **Ask.** Whenever something is unclear, whenever a design decision has to be made, whenever
   the prototype and the specification disagree, or whenever the literature is silent — stop and
   ask. Do not pick silently and note it afterwards.
2. **Write it as a methods paper.** The register is *Psychological Methods*: define the
   estimator, state what it assumes, say how to read the display. No interpretation, no
   conclusions, no layman's paraphrase. Cite where a choice rests on published work — the
   specification names the sources for every method used and rule 11 requires it. Timo writes
   the interpretation himself.
3. **Clean, succinct R.** Base R first (rule 4). Consult `.claude/skills/` — `base-r` for
   idioms, `anthropic-skills:r-style-guide` for naming and layout, `dataviz` for charts,
   `anthropic-skills:tdd-workflow` and `testing-r-packages` for tests. `SKILLS.md` in the
   pilot-report skill folder routes these.
4. **Test and double-check.** Tests first (rule 8), `Rscript tests/run_tests.R`. Then knit every
   document and read the output: check that no item wording is truncated, that no caption runs
   off its device, that every figure referenced in the text exists, and that the numbers in the
   prose match the numbers in the figures.

## House style

`../data_analysis_both_pilots.Rmd` already establishes the style. Follow it rather than
inventing one. What to carry over:

**The YAML.** `html_document` with `theme: flatly`, `toc: true`, `toc_float: true`,
`toc_depth: 2`, `df_print: kable`, `code_folding: hide`, and the date as
`` `r format(Sys.Date(), '%d %B %Y')` ``. Seven documents, so seven headers; keep them
identical apart from the title.

**Model definitions are written in LaTeX, not prose.** Every `### Model definition` in that file
states the estimator as display maths with declared notation — for example

```
$$
\hat y_{is} = \hat\beta_0 + \hat\gamma D_i + \sum_{j \in B_{cb}} \hat\beta_j \tilde x_{ij}
$$
```

with $D_i$ named in the sentence that follows. Do the same for every model in the
specification: the least-squares block model, the quantile objective and its check function,
the probability of superiority and its DeLong variance, the corrected item-rest correlation,
and the permutation z. The specification gives these in words; convert them.

**Citations inline, references at the foot.** The existing file writes "(Hanley & McNeil, 1982)"
and "the quantile analogue of $R^2$ of Koenker and Machado (1999)", and closes with a
`### References` section in APA. Each of the seven documents gets its own `### References`
listing only what that document cites. The specification names the source behind every method.

**Prose explains, it does not conclude** (rule 5). Definitions, how a variable was derived, who
is excluded, what a method tests, how to read an axis, and the caveats that bound
interpretation. Not what the numbers mean.

**Foldable tables use the helpers already in that file**, not a new mechanism:

```r
details("<b>Table 2.1</b> (every coefficient, ordered by |t|)",
        function() show_table(coefficients_beliefs))
```

`details()` and `show_table()` are defined near the top of `data_analysis_both_pilots.Rmd`;
move them into the shared `R/` file so all seven documents can use them.

**Chunks are named for what they produce** (`explained-variance`, `fig8-reach`,
`item-selection`) and figure chunks carry explicit `fig.height` and `fig.width`. The prototype
scripts print the size each figure was saved at; carry those through.

**Typography.** Prose uses proper en-dashes and mathematical characters (0–100, $\tau$); figure
text stays ASCII, because the rendering font has no diacritics. The two conventions differ on
purpose.

**Figures are referred to by number in the prose**, as "figure 2c" and "figures 4 to 8" are
now. Under the new numbering that is "figure 3.2" and "figures 4.1 to 4.4", and a
cross-document reference names the document: "section 06, figure 6.2".

## Porting the prototypes

The prototype folder is already shaped like the target: one script per section plus a small
shared file. The port is mostly a change of container, not of structure.

Work section by section. For each:

1. Read `<section>/<section>.R` in this folder and the matching part of the specification.
2. Write `sections/<section>.Rmd` with the five subsections. The prototype script's code becomes
   the chunks, in the same order, split where the prose needs to come between them; the
   prototype's banner comments become either chunk comments or prose, whichever fits.
3. Keep the section's own constants at the top of its first chunk — the identification
   threshold, the number of permutations, the seed, which sliders a figure draws — so that each
   is one visible line in the file that governs it.
4. Reproduce the prototype's output and diff it against the PNG beside its script. It
   should match apart from styling.

Figure and table numbers, file names and captions come from the specification. Captions in the
prototypes are already written to standard — port the wording, do not rewrite it.

### Inventory

| Section | Figures | Tables | Notes |
|---|---|---|---|
| 01 | 1.1 item responses, 1.2 slider by group | 1.1 item moments, 1.2 asked-groups, 1.3 sample (appendix) | 1.1 is tall; the involvement sliders are drawn at two-point resolution with no rule between segments |
| 02 | 2.1 R² in and out of sample, 2.2 observed vs fitted, 2.3 own-use linearity | 2.1 all OLS coefficients, ordered by \|t\| | 2.1 is foldable per block in the knitted HTML |
| 03 | 3.1 identification map, 3.2 quantile process, 3.3 composite process, 3.4 sum vs first PC | 3.1 all quantile coefficients ordered by \|t\|, 3.2 τ-constancy | 3.2's item selection is computed, not hand-picked — see below |
| 04 | 4.1 PS forest, 4.2 PS by cut, 4.3 best cut, 4.4 number of cuts | 4.1 ties, 4.2 full PS table | Plus the interactive cut explorer, from `fig_ps.json` |
| 05 | 5.1 reach by block, 5.2 scale-location, 5.3 bounded models | 5.1 clamped RSS | 5.1 is the central display of the section |
| 06 | 6.1 item-rest, 6.2 parallel analysis, 6.3 loadings | 6.1 candidate composites, 6.2 pairwise structure | |
| 07 | 7.1 triage plane, 7.2 six statistics, 7.3 nulls | 7.1 evidence table, 7.2 levels diagnostic (appendix) | Plus the interactive figure 7.1, from `fig_a.json` and `bands.json` |

### Scope: where a prototype draws less than the report must

A prototype draws a subset when a full version would be unreadable at prototype size. Some of
those subsets are shortcuts to be undone; others are presentation choices the report keeps.
Both are marked in the scripts, so the authoritative list is
`grep -rn "PROTOTYPE SCOPE" methods_results_pilots/` — the table below should agree with it, and if it
does not, the comment in the script wins.

**Extend to the full set.** These are prototype shortcuts with no reason behind them.

| Display | Prototype draws | Report draws |
|---|---|---|
| Figure 1.2, slider by respondent group | 4 of 9 sliders (`SHOW_SUBS`) | All nine. The caption already says so; the figure grows taller. |
| Figure 4.2, probability of superiority by cut | 3 of 9 sliders (`PS2_SUBS`) | All nine — a 5 × 9 panel grid. Widen the device; do not drop sliders. |

**Keep the subset, and say in the caption that it is a choice.** These are stated restrictions,
each with the rest carried in that section's appendix.

| Display | Shows | Why, and what the appendix carries |
|---|---|---|
| Figure 3.2, quantile process | 3 of 9 sliders (`SHOWN`), 2 items per model | Already 36 panels. Note that the item selection in table 3.2 is computed over the same three sliders, so the two are consistent by construction — extend both together or neither. Appendix: the remaining six sliders. |
| Figure 4.1, probability-of-superiority forest | 1 of 54 cut-by-slider combinations (`FOREST_SUB`, `FOREST_CUT`) | The worked example that defines the statistic. The cut explorer covers every combination interactively and figure 4.3 summarises the maximum over all of them. Appendix: the other eight sliders at this cut. |
| Figure 5.3, bounded-outcome models | 1 of 5 blocks (`BLOCK`) | The question is whether respecting the 0–100 bound changes the fitted values, which is a property of the outcome and the fit rather than of the block; beliefs explains the most variance. Appendix: the same comparison for the other four blocks. |

Everything not in these two tables already runs over all nine sliders and all 66 items in the
prototype: figures 1.1, 2.1, 2.2, 2.3, 3.1, 3.3, 3.4, 4.3, 4.4, 5.1, 5.2, 6.1, 6.2, 6.3, 7.1,
7.2, 7.3 and every table.

### The two interactive displays

Figure 7.1 and the cut explorer are plain inline SVG plus about forty lines of vanilla
JavaScript each, reading the JSON the section scripts write. Port them into the knitted HTML of
sections 07 and 04. No library, no dependency. They do not survive a PDF render; HTML output is
all that is required.

## Things that must not drift

These are settled and are easy to break in a port.

- **Item wording is wrapped, never truncated**, in every figure, table and tooltip. Use
  `strwrap()`. An ellipsis anywhere is a bug.
- **Figure captions are re-wrapped to the width of the device** before saving (`cap()` /
  `png_wrap()` in the prototype common file). A caption that runs off the right edge is a bug.
- **Figure text is ASCII.** The rendering font carries no Dutch diacritics and no typographic
  punctuation; `ascii()` transliterates. Greek letters are spelled out (`tau`, `beta`, `rho`).
- **The quantile statistic in section 07 is computed over identified quantiles only**, in the
  observed data and in every permutation alike.
- **Section 07 uses two permutation schemes**, and they are not interchangeable. The four
  slider statistics are calibrated by permuting the *slider* (B = 200; one draw yields a value
  for all 66 items, so each item gets its own null). The two item-item statistics are invariant
  to that permutation and are calibrated by permuting the *item* within the respondents who
  were asked it (B = 200). Bands are the central 95% of the permuted maxima.
- **The rank statistic is `max |probability of superiority − 0.5|`**, in [0, 0.5]. Never report
  Somers' *D* under a name containing the word "probability"; it is twice this quantity on
  [−1, 1] and reporting it that way is what once produced a negative probability.
- **Figure 3.2 draws points only at identified quantiles**, joined by straight segments, with a
  dashed tail to a cross at the least-squares coefficient where the identified quantiles stop
  short of τ = 0.1 or τ = 0.9. The cross is not an estimate and the caption says so.
- **Figure 3.2's items are selected by computation**: `anova.rq(..., joint = FALSE)` gives a
  per-coefficient Wald test of β_j(τ_lo) = β_j(τ_hi) at the lowest and highest *identified*
  quantile of that slider; the two items per block with the largest statistic are drawn, and
  table 3.2 records the statistic for every item so the selection is auditable.
- **Figure 5.3's densities use a Gaussian kernel reflected at 0 and 100.** An unbounded kernel
  on a fitted value of 2 puts visible mass at −3 and makes the censored-normal model — which is
  confined to the scale by construction — appear not to be.
- **Axes are not cut at the bounds** in figures 2.2, 5.1 and 5.2. Fitted values outside
  0–100 must stay visible.
- **Correlation matrices are pairwise-complete and their negative eigenvalues are floored**
  before any decomposition, because items asked in only one pilot share no respondent with
  items asked only in the other. Report the smallest eigenvalue before the repair and the
  number of disjoint pairs.
- **Coefficient tables are ordered by |t| descending** within block and slider (and τ), and are
  foldable in the knitted HTML.
- **Figure 7.1 encodes colour = block and shape = the statistic that carries the item**, with
  six black shapes in its legend. **Figure 7.2 uses colour only**, on its own palette (rocket
  against figure 7.1's mako), so a colour in one can never be read as a category of the other.
- **The behaviour block is fitted within pilot** wherever a block model is fitted — see the
  section above. Figures 2.1 and 5.1 show it as two rows.
- **`beliefs_soci_4_scored` is no longer highlighted** in figure 7.1. It is known to correlate
  with nothing and served as a benchmark while the method was being built; the method now
  stands on its own.

## What to assert in the tests

Against known answers and partition identities, not implementation (rule 8). Because each
section's code lives in its own `.Rmd`, the test suite reaches the shared file rather than the
sections; that is the second reason to keep the statistical kernels there and the plotting in
the documents.

- `ps_delong()` returns `wilcox.test()`'s *U* divided by n₁n₀, on data with ties and without,
  and `PS` becomes `1 − PS` when the groups are exchanged.
- The DeLong variance reproduces a published worked example.
- Section 07's rank-sum form of the probability of superiority agrees with `ps_delong()`'s
  point estimate to machine precision on the real data.
- `identified()` flags a constructed vector whose quantile falls inside a known point mass and
  does not flag one whose quantile falls on a continuous stretch.
- On data generated with no item-slider relation, the permutation z of every statistic has mean
  ≈ 0 and sd ≈ 1.
- Composites are standardised, and a unit-weighted mean of items that are all identical
  reproduces the item.
- `wrap()` never shortens its input: the wrapped string with newlines removed equals the
  original.
- Every block model frame has the number of respondents the asked-group table predicts, and
  `model_units()` returns two entries for the behaviour block and one for every other, with the
  pilot dummy present in the second case and absent in the first.

## Definition of done

- Seven documents, each knitting standalone and as a child, with the five subsections and the
  appendix at the foot.
- Every figure and table in the inventory produced, numbered and captioned as the specification
  names them.
- `Rscript tests/run_tests.R` passes.
- No truncated wording, no clipped caption, no non-ASCII glyph in any figure.
- `grep -rn "PROTOTYPE SCOPE"` over the report's own code returns nothing: every prototype
  shortcut has been extended, and every restriction that remains is a stated choice whose
  caption says so.
- Every number in the prose computed inline.
- The two interactive displays working in the knitted HTML.
