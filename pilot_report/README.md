# Pilot report

The methods-and-results report of the two pilots, written for publication with
a paper in *Psychological Methods*. Everything belonging to it lives in this
folder; it shares no code with the other reports in the repository.

    pilot_report.Rmd        master: knits the seven documents as children
    sections/01_…07_….Rmd   the seven documents, each also knits standalone
    R/pilot_report.R        the helpers more than one document needs
    tests/                  tests of those helpers
    cache/                  slow fits, keyed to the data (git-ignored)
    figures/                every figure as a PNG under its report name (git-ignored)

The only inputs from outside this folder are the cleaned export
`Data/export/pilots_joined.csv` and its codebook, `item_metadata.csv`, and, for
the exclusion counts of section 01, the raw exports and the data layers
`R/pilot_data.R` and `R/pilot2_data.R`.

## Running

    Rscript -e "rmarkdown::render('pilot_report/pilot_report.Rmd')"
    Rscript -e "rmarkdown::render('pilot_report/sections/03_quantile_coverage.Rmd')"
    Rscript pilot_report/tests/run_tests.R

The first knit fits and caches the slow parts: about 20 minutes for section 03
(the group-penalised quantile regressions) and 3.5 minutes for section 07 (the
permutations). With the caches in place the master knits in about 5 minutes.
The build specification is in `methods_results_pilots/BUILD_INSTRUCTIONS.md`.
