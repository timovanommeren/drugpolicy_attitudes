# Test runner for the theory-driven slider models. Kept apart from the other
# reports' tests, because this report shares no code with them.
#
#   Rscript theory_models/tests/run_tests.R

library(testthat)
library(here)

source(here("theory_models", "R", "theory_models.R"))
test_dir(here("theory_models", "tests", "testthat"), stop_on_failure = TRUE)
