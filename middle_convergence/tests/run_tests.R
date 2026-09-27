# Test runner for the convergence-to-the-middle analysis. Kept apart from the
# other reports' tests, like the analysis itself.
#
#   Rscript middle_convergence/tests/run_tests.R

library(testthat)
library(here)

source(here("middle_convergence", "R", "middle_convergence.R"))
test_dir(here("middle_convergence", "tests", "testthat"), stop_on_failure = TRUE)
