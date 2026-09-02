# Tests for substance_ladder_group() in R/descriptives_interactive.R
#
# The split is a set of substantive definitions, so what is asserted here is
# that the code says what the definitions say: each rung means "has ever used
# this kind of substance", and a respondent lands on the highest rung they
# reach. Whether the groups fit the data well is a question for the appendix
# section, not for a test.
#
# `pilot2` is the second pilot's environment built by tests/run_tests.R.

raw_codes <- function(values_clean)
  vapply(SUBSTANCE_COLUMNS, function(column)
    suppressWarnings(as.numeric(values_clean[[column]])),
    numeric(nrow(values_clean)))

ever_used <- function(code, substances)
  apply(code[, substances, drop = FALSE] >= 2, 1, any)

test_that("the substance sets are disjoint and cannabis stands alone", {
  expect_length(intersect(LEGAL_SUBSTANCES, HARD_SUBSTANCES), 0L)
  expect_false("cannabis" %in% c(LEGAL_SUBSTANCES, HARD_SUBSTANCES))
  expect_false("pijnstillers" %in% c(LEGAL_SUBSTANCES, HARD_SUBSTANCES))
  expect_true(all(c(LEGAL_SUBSTANCES, HARD_SUBSTANCES) %in% names(SUBSTANCE_COLUMNS)))
  expect_length(SUBSTANCE_LADDER_LABELS, 4L)
})

test_that("each rung is 'has ever used', past use included", {
  code  <- raw_codes(pilot2$values_clean)
  group <- substance_ladder_group(pilot2$values_clean)

  hard     <- ever_used(code, HARD_SUBSTANCES)
  cannabis <- ever_used(code, "cannabis")
  legal    <- ever_used(code, LEGAL_SUBSTANCES)

  expect_equal(group[!is.na(hard) & hard], rep(4L, sum(hard, na.rm = TRUE)))
  expect_true(all(group[!is.na(cannabis) & cannabis] >= 3L, na.rm = TRUE))
  expect_true(all(group[!is.na(legal) & legal] >= 2L, na.rm = TRUE))
})

test_that("a respondent lands on the HIGHEST rung they reach", {
  # someone who has used cannabis and a hard drug is `overig illegaal`, not
  # `cannabis`; someone who drinks and has used cannabis is `cannabis`
  code  <- raw_codes(pilot2$values_clean)
  group <- substance_ladder_group(pilot2$values_clean)
  both  <- ever_used(code, "cannabis") & ever_used(code, HARD_SUBSTANCES)
  expect_equal(group[!is.na(both) & both], rep(4L, sum(both, na.rm = TRUE)))

  drink_and_cannabis <- ever_used(code, LEGAL_SUBSTANCES) &
    ever_used(code, "cannabis") & !ever_used(code, HARD_SUBSTANCES)
  expect_equal(group[!is.na(drink_and_cannabis) & drink_and_cannabis],
               rep(3L, sum(drink_and_cannabis, na.rm = TRUE)))
})

test_that("'nooit' means nothing at all, on any of the eight substances", {
  code  <- raw_codes(pilot2$values_clean)
  group <- substance_ladder_group(pilot2$values_clean)
  none  <- group == 1L & !is.na(group)
  expect_true(all(code[none, c(LEGAL_SUBSTANCES, "cannabis", HARD_SUBSTANCES)] == 1,
                  na.rm = TRUE))
})

test_that("painkillers cannot move anybody between rungs", {
  altered <- pilot2$values_clean
  altered[[SUBSTANCE_COLUMNS[["pijnstillers"]]]] <- "4"
  expect_equal(substance_ladder_group(altered),
               substance_ladder_group(pilot2$values_clean))
})

test_that("frequency cannot move anybody between rungs", {
  # the whole point of this split: it asks WHICH substances, not how often.
  # Turning every "wel eens" into "vaak" must change nothing.
  altered <- pilot2$values_clean
  for (column in SUBSTANCE_COLUMNS)
    altered[[column]][altered[[column]] == "3"] <- "4"
  expect_equal(substance_ladder_group(altered),
               substance_ladder_group(pilot2$values_clean))
})

test_that("the split reaches the dataset with the documented cells", {
  counts <- table(pilot2$pilot$substance_ladder)
  expect_named(counts, SUBSTANCE_LADDER_LABELS)
  expect_equal(sum(counts) + sum(is.na(pilot2$pilot$substance_ladder)),
               nrow(pilot2$pilot))
  # `nooit` is genuinely rare - lifelong abstainers in a sample of this size -
  # so only the three usable rungs are held to a size
  expect_gte(min(counts[-1]), 20L)
})

test_that("the rungs are ordered by involvement, not by name", {
  expect_equal(levels(pilot2$pilot$substance_ladder), SUBSTANCE_LADDER_LABELS)
  expect_equal(as.integer(pilot2$pilot$substance_ladder),
               substance_ladder_group(pilot2$values_clean))
})
