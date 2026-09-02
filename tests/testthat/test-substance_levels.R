# Tests for substance_gebruik() and the two groupings that read its levels,
# in R/descriptives_interactive.R
#
# There was no test here when the use levels merged "nooit" with "niet in het
# laatste jaar", which is why the merge could only be found by reading the
# cleaned data. What is asserted is the mapping itself, option by option, and
# that each grouping still puts a hand-built respondent where its own
# definition says - in particular the one who used cannabis but NOT in the last
# year, who is the case every threshold in this file turns on.

# One row per respondent, every substance "nooit" unless named. Codes are the
# survey's own: 1 nooit, 2 niet in het laatste jaar, 3 wel eens, 4 vaak.
make_values <- function(...) {
  rows <- list(...)
  out <- as.data.frame(
    matrix("1", nrow = length(rows), ncol = length(SUBSTANCE_COLUMNS)),
    stringsAsFactors = FALSE)
  names(out) <- unname(SUBSTANCE_COLUMNS)
  for (i in seq_along(rows))
    for (substance in names(rows[[i]]))
      out[i, SUBSTANCE_COLUMNS[[substance]]] <- as.character(rows[[i]][[substance]])
  out
}

cases <- make_values(
  NULL,                    # 1 nothing at all
  c(alcohol      = 4),     # 2 drinks often, nothing else
  c(alcohol      = 3),     # 3 drinks now and then
  c(cannabis     = 2),     # 4 used cannabis, but not in the last year
  c(cannabis     = 3),     # 5 uses cannabis now and then
  c(cannabis     = 4),     # 6 uses cannabis often
  c(pijnstillers = 4)      # 7 heavy painkillers only - in neither substance set
)

test_that("each answer option gets its own use level", {
  one <- make_values(c(alcohol = 1, nicotine = 2, cannabis = 3, cocaine = 4))
  levels_of <- substance_gebruik(one)[1, ]
  expect_equal(unname(levels_of[c("alcohol", "nicotine", "cannabis", "cocaine")]),
               c(0L, 1L, 2L, 3L))

  # never and not-in-the-last-year are DIFFERENT levels. This is the assertion
  # the previous encoding would have failed: it mapped both to 0.
  expect_false(levels_of[["alcohol"]] == levels_of[["nicotine"]])

  # the named constants are the levels, in order
  expect_equal(c(USE_NEVER, USE_PAST, USE_SOME, USE_OFTEN), 0:3)
})

test_that("the use level is the answer code re-based to zero", {
  raw <- vapply(SUBSTANCE_COLUMNS, function(column) as.integer(cases[[column]]),
                integer(nrow(cases)))
  expect_equal(substance_gebruik(cases), raw - 1L)
})

test_that("a blank answer stays missing rather than becoming a level", {
  blank <- make_values(c(alcohol = 4))
  blank[[SUBSTANCE_COLUMNS[["alcohol"]]]] <- NA_character_
  expect_true(is.na(substance_gebruik(blank)[1, "alcohol"]))
})

test_that("middelengebruik puts each respondent where its definition says", {
  # Group 1 covers everyone with no illicit use IN THE LAST YEAR, so past
  # cannabis (respondent 4) belongs there and not with the current users. That
  # is the one assignment that silently changes if a threshold is read against
  # the wrong level.
  expect_equal(substance_use_group(cases), c(1L, 2L, 1L, 1L, 3L, 4L, 1L))
})

test_that("gebruiksgeschiedenis separates never from no-longer", {
  expect_equal(substance_history_group(cases), c(1L, 1L, 1L, 2L, 3L, 4L, 1L))

  # respondents 1 and 4 are together under middelengebruik and apart here:
  # that difference is the whole reason the second grouping exists
  expect_equal(substance_use_group(cases)[c(1, 4)], c(1L, 1L))
  expect_equal(substance_history_group(cases)[c(1, 4)], c(1L, 2L))
})

test_that("painkillers move nobody in any grouping", {
  expect_equal(substance_use_group(cases)[7], 1L)
  expect_equal(substance_history_group(cases)[7], 1L)
  expect_equal(substance_ladder_group(cases)[7], 1L)
})

test_that("the ladder reads 'ever used' as any level above nooit", {
  # past use still counts as having used it: respondent 4 is on the cannabis
  # rung even though the use was not recent
  expect_equal(substance_ladder_group(cases), c(1L, 2L, 2L, 3L, 3L, 3L, 1L))
})

test_that("`pilot` carries one set of substance columns, not two", {
  # The raw gebruik_ooit_<n> items used to sit beside the derived levels,
  # carrying the same information under a second name. Only the levels remain,
  # in both pilots, and every value on them is one of the four levels.
  for (dataset in list(pilot, pilot2$pilot)) {
    expect_false(any(grepl("^gebruik_ooit_", names(dataset))))
    expect_true(all(paste0("gebruik_", names(SUBSTANCE_COLUMNS)) %in% names(dataset)))
    values <- unique(stats::na.omit(as.vector(as.matrix(
      dataset[paste0("gebruik_", names(SUBSTANCE_COLUMNS))]))))
    expect_true(all(values %in% USE_NEVER:USE_OFTEN))
  }
})

test_that("the charts' answer scale is keyed to the levels it labels", {
  # A scale still keyed 1-4 would match none of the 0-3 values, and every bar
  # would silently fall into the "overgeslagen" bin.
  for (scale in list(substance_scale, pilot2$substance_scale)) {
    expect_equal(scale$code, as.character(USE_NEVER:USE_OFTEN))
    expect_equal(nrow(scale), 4L)
  }
})
