# Skill routing

Load one of these only when its trigger fires. `SKILL.md` holds the rules that
always apply; everything here is on demand.

## Writing R

| Need | Load |
|---|---|
| naming, spacing, function design | `anthropic-skills:r-style-guide` |
| base R idioms - apply family, subsetting, `lm`/`aov`, base graphics, I/O | `base-r` |
| dplyr / tidyr / purrr / stringr patterns | `anthropic-skills:tidyverse-patterns` |
| profiling before optimising, `bench::mark`, parallel trade-offs | `anthropic-skills:r-performance` |
| S3/S4/S7 classes | `anthropic-skills:r-oop` |
| tidy evaluation, `{{ }}`, dynamic dots | `anthropic-skills:rlang-patterns` |

## Testing

| Need | Load |
|---|---|
| test-first workflow, what to assert | `anthropic-skills:tdd-workflow` |
| testthat 3 mechanics - fixtures, snapshots, `withr`, mocking | `testing-r-packages` |

Both are written for packages. This repo is not one: there is no `DESCRIPTION`,
so `devtools::test()` and `covr` do not apply. `tests/run_tests.R` sources the
`R/` files and calls `testthat::test_dir()`.

## Reviewing and shipping

| Need | Load |
|---|---|
| review the current diff for bugs and cleanups | `/code-review` |
| apply quality-only fixes | `/simplify` |

## Statistics and output

| Need | Load |
|---|---|
| Bayesian models with brms | `anthropic-skills:r-bayes` |
| charts - colour, form, accessibility | `dataviz` |
| Word / Excel / PDF deliverables | `anthropic-skills:docx` / `xlsx` / `pdf` |

---

## Installed from awesome-rstats-skills

<https://github.com/christopherkenny/awesome-rstats-skills>

- **`base-r`** - <https://github.com/iremaydas/base-r-skill>. Self-contained
  base R reference. Supports rule 4.
- **`testing-r-packages`** - <https://github.com/posit-dev/skills>, MIT,
  by Garrick Aden-Buie. testthat 3 mechanics.

Already present via the `anthropic-skills` plugin, so not fetched again:
ab604's `claude-code-r-skills` set (`r-style-guide`, `r-performance`,
`tidyverse-patterns`, `tdd-workflow`, `r-oop`, `r-bayes`, `rlang-patterns`,
`r-package-development`).

### Considered and not installed

- **`review-r`** - its `SKILL.md` only dispatches to an `r-reviewer` agent and
  reads `.claude/rules/r-code-conventions.md`, neither of which exists outside
  its own repo. `/code-review` covers the same ground and works here.
- **`r-analyst`** - a phased causal-inference workflow (DiD, IV, RD, matching,
  panel FE) that spawns a sub-agent per phase. Its `phases/` files are
  fetchable, so it can be installed in full on request, but its methods do not
  match a descriptive psychometric pilot. Its transferable ideas - design
  before estimation, robustness required, seeds and saved intermediates - are
  already rules 7, 8 and 10.
- **`cran-submit`, `cran-extrachecks`, `r-package-development`** - this is not
  a package.
- **`ds-assistant`** - Shiny and Quarto; the report is R Markdown.
- **`event-studies`** - difference-in-differences; wrong methods.
- **`tidy-r-skill`** - duplicates the installed `tidyverse-patterns`.
- **`targets-r-skill`** - worth revisiting. The `R/` modules plus cache files
  here are a hand-rolled version of what `targets` does properly. Adopting it
  is a separate decision, not a side effect of installing a skill.
