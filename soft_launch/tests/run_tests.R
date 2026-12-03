# Test runner for the soft-launch reports. Kept apart from the other reports'
# runners, because this folder shares no code with them.
#
#   Rscript soft_launch/tests/run_tests.R

library(testthat)
library(here)

source(here("soft_launch", "R", "soft_launch_data.R"))
test_dir(here("soft_launch", "tests", "testthat"), stop_on_failure = TRUE)
