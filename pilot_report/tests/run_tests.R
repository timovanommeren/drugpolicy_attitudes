# Test runner for the pilot report. Kept apart from the repository's own
# tests/run_tests.R, because this report shares no code with the other reports.
#
#   Rscript pilot_report/tests/run_tests.R

library(testthat)
library(here)

source(here("pilot_report", "R", "pilot_report.R"))
test_dir(here("pilot_report", "tests", "testthat"), stop_on_failure = TRUE)
