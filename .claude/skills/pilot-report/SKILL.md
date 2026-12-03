---
name: pilot-report
description: Conventions for the drugs-attitude survey project - how R code, R Markdown sections, prose and tests are written here. Use whenever editing any .R or .Rmd file in this repository, adding an analysis, or writing report text.
---

# Working in this repository

A Qualtrics survey pilot: R analysis scripts plus a modular R Markdown report.
Not a package. Eleven rules; the reasoning behind each is in the file it governs.

1. **Computation in `R/`, presentation in `.Rmd`.** A chunk that ends in
   `ggplot()` or `kable()` belongs in a section; a chunk that builds a data
   structure belongs in `R/`.

2. **Every analysis file runs standalone and sources cleanly.** Use the guard
   `RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))`,
   and `if (!exists("pilot")) pilot <- readRDS(...)` for inputs. Sourcing
   defines; running computes.

3. **Reuse before defining.** Check `R/` and the data layer first -
   `SUBSTANCE_COLUMNS`, `POLICY_COLUMNS`, `BLOCK_NAMES`, the grouping factors on
   `pilot`. A duplicate constant drifts from its original.

4. **Prefer base R.** A new function needs a second caller to justify itself.
   `aggregate`, `tapply`, `ave`, `split`, `aov(..., split=)` before anything
   hand-rolled; `stat_summary`/`geom_smooth` before a precomputed data frame.

5. **Prose explains, it does not conclude.** Definitions, how a variable was
   derived, who is excluded, what a method tests, how to read an axis, and
   caveats that bound interpretation. Not what the numbers mean.

6. **Banner comments carry the reasoning.** They are the most valuable thing in
   the repo. Trim code, keep the `# ----` blocks explaining why.

7. **Anything slow gets a cache keyed to the data**, following
   `remode_stability_cache.rds`. A knit must never re-run a bootstrap.

8. **Tests first**, against known answers and partition identities rather than
   implementation. `Rscript tests/run_tests.R`.

9. **Namespace packages that mask** - `psych::`, `qgraph::`, `mgm::` - never
   `library()` them. The report attaches `psych` late and deliberately.

10. **Numbers are computed live in the document**, never pasted in. The pilot
    `n` changes; prose that quotes a p-value goes stale silently.

11. **Follow the literature as much as possible.** Every methodological choice
    - estimator, tuning, simulation design, performance metric, figure - rests
    on published work: mathematical results, simulation studies, tutorials and
    reporting standards. Not on what looks good on these data (that is
    overfitting to get a nice result), and not on a construction of our own
    when the literature already has a route. Before proposing a method, read
    what is in `../literature/theoretical literature/theoretical framework/`
    and search further where it falls short; name the source a choice rests on,
    in the plan and in the code comment. Where the literature is silent or
    disagrees, say so and ask before deviating. When an earlier decision turns
    out to deviate from the literature, prefer reverting it over patching
    around it.

For method-specific guidance, see `SKILLS.md` in this folder.
