# Test runner.
#
# This repository is a set of analysis scripts, not an R package, so there is
# no DESCRIPTION and devtools::test() does not apply. The sources are loaded by
# hand and testthat is pointed at the test directory.
#
#   Rscript tests/run_tests.R

library(testthat)
library(here)

# Both data layers build an object called `pilot` and skip the build if one is
# already in scope, so they cannot be loaded side by side. The second pilot is
# built FIRST, its objects are snapshotted into `pilot2`, and the global
# environment is cleared before the first pilot is built there as usual.
#
# The snapshot cannot be avoided by sourcing into an environment of its own:
# each data layer calls source() on the shared R/ files, and source() evaluates
# in the GLOBAL environment regardless of where its caller lives. The v2
# overrides of EMOTION_TOPICS and friends would then be invisible to the very
# functions meant to read them.
# local() so the snapshot itself is not sitting in the environment being wiped.
pilot2 <- local({
  source(here("R", "pilot2_data.R"))
  snap <- mget(ls(envir = globalenv()), envir = globalenv())
  rm(list = ls(envir = globalenv()), envir = globalenv())
  list2env(snap, parent = globalenv())
})

# The data layer sources the shared R/ files itself and builds `pilot`.
source(here("R", "pilot_data.R"))
source(here("R", "trend_analysis.R"))

# PCA.R and network_analysis.R only DEFINE when sourced: their RUN_STANDALONE
# guard is FALSE here, because sys.nframe() is not 0 inside source().
source(here("PCA.R"))
source(here("R", "time_analysis.R"))
# Same guard: sourcing this one only defines. Its functions take the columns and
# the answer scales as arguments, so test-linear_models.R can hand them pilot
# 2's - which is the only pilot the section it feeds is built for.
source(here("R", "linear_models.R"))
# The crosswalk and the joined dataset. Only definitions - the export script is
# what actually builds and writes the files.
source(here("R", "codebook.R"))
# The LISS crosswalk. Definitions only; it reads its two CSVs on demand and
# never touches the LISS microdata, which lives outside the repository and which
# the tests skip over when it is absent.
source(here("R", "liss_crosswalk.R"))

# The .qsf readers. Pilot 2's data layer sources them, but the snapshot above
# only captures the OBJECTS - the functions in it still close over the global
# environment, which is wiped and rebuilt as pilot 1's. Sourcing them here is
# what lets a test call qsf_scale() on the survey definition directly. None of
# these names exist in pilot 1's layer, so nothing is masked.
source(here("R", "qualtrics_qsf.R"))

test_dir(here("tests", "testthat"), stop_on_failure = TRUE)
