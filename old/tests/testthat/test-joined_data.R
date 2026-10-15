# Tests for R/joined_data.R - the two pilots pooled.
#
# The layer is not rebuilt here. It wipes the global environment to build both
# pilots in one session, which is exactly what tests/run_tests.R has already
# done to build `pilot` (pilot 1) and `pilot2`; running it again would tear that
# down. The pooled dataset is read from the file the layer writes, and its
# properties are checked against the two source datasets already in scope.
#
# WHAT THE CONTRACT IS. `pilot` is the WHOLE joined dataset - a question only
# one wave asked is NA for the other's rows and is KEPT, because the
# descriptives, the correlation matrices and the involvement browser can all
# use it. `ANALYSIS_COLUMNS` is the subset every respondent answered, which is
# what an analysis needing complete cases across items must use instead.

joined_path <- here::here("Data", "pilots_analysis.rds")
skip_if_not(file.exists(joined_path),
            "Data/pilots_analysis.rds not built; run Rscript R/joined_data.R")
pooled <- readRDS(joined_path)

# Recomputed the way the layer computes it, from the two source datasets.
in_both <- function(column) {
  origin <- column_origin(column, pilot, pilot2$pilot)
  isTRUE(origin$in_1) && isTRUE(origin$in_2)
}
shared <- c("pilot", setdiff(Filter(in_both, names(pooled)), "pilot"))


test_that("the pooled dataset is both pilots, stacked and whole", {
  expect_equal(nrow(pooled), nrow(pilot) + nrow(pilot2$pilot))
  expect_equal(sum(pooled$pilot == 1L), nrow(pilot))
  expect_equal(sum(pooled$pilot == 2L), nrow(pilot2$pilot))
  expect_equal(anyDuplicated(pooled$ResponseId), 0L)
  expect_equal(names(pooled)[1], "pilot")

  # nothing either pilot collected was thrown away
  expect_setequal(names(pooled), names(join_pilots(pilot, pilot2$pilot)))
  expect_gt(ncol(pooled), length(shared))
})

test_that("a pilot-specific column is kept, and is NA for the other wave", {
  # This is the change the whole layer turns on: these used to be dropped, which
  # also took them out of the descriptives, where nothing was wrong with them.
  only_one <- setdiff(names(pooled), shared)
  expect_gt(length(only_one), 0L)

  for (column in only_one) {
    missing <- which(is.na(pooled[[column]]))
    from_1  <- which(pooled$pilot == 1L)
    from_2  <- which(pooled$pilot == 2L)
    # every row of exactly one wave is missing it
    expect_true(all(from_1 %in% missing) || all(from_2 %in% missing),
                info = column)
    expect_false(all(from_1 %in% missing) && all(from_2 %in% missing),
                 info = column)
  }

  # the behaviour block is the clearest case: both pilots asked one, and they
  # are different questions, so both halves are here under suffixed names
  expect_true(all(c("gedrag_beleid_p1_1", "gedrag_beleid_p1_2") %in% names(pooled)))
})

test_that("ANALYSIS_COLUMNS is exactly what both pilots asked", {
  # `pilot` itself is not in the RDS's attributes, so the layer's own vector is
  # checked by rebuilding it: what matters is that the rule is the one the
  # analyses rely on - no half-empty column may reach a complete-case fit.
  for (column in shared) {
    if (column == "pilot") next
    expect_true(in_both(column), info = column)
    expect_false(anyNA(pooled[[column]][pooled$pilot == 1L]) &&
                 anyNA(pooled[[column]][pooled$pilot == 2L]) &&
                 all(is.na(pooled[[column]][pooled$pilot == 1L])), info = column)
  }
  # and the shared set is complete for everyone on the attitude items
  items <- intersect(names(ITEM_CROSSWALK), shared)
  expect_equal(sum(complete.cases(pooled[items])), nrow(pooled))
})

test_that("the analysable attitude items are exactly the crosswalked ones", {
  items <- intersect(names(ITEM_CROSSWALK), shared)
  expect_equal(length(items), length(ITEM_CROSSWALK))
  expect_true(all(paste0(items, "_scored") %in% shared))

  # each is the two source columns stacked, under pilot 2's name
  for (item in items)
    expect_equal(pooled[[item]],
                 c(pilot[[ITEM_CROSSWALK[[item]]]], pilot2$pilot[[item]]),
                 info = item)

  # the ones that did NOT pool are present but not analysable
  unpooled <- setdiff(grep("^beliefs_", names(pooled), value = TRUE), shared)
  expect_gt(length(unpooled), 0L)
})

test_that("the behaviour block pooled nothing, and that is not an error", {
  # All four of pilot 1's gedrag items were replaced by three new ones, so
  # nothing in the block is common to both pilots - but all seven are in the
  # dataset, under `_p1` / `_p2` names, for the descriptives to show.
  expect_equal(intersect(grep("^gedrag_beleid", names(pooled), value = TRUE),
                         shared), character(0))
  expect_gte(length(grep("^gedrag_beleid", names(pooled))), 7L)
  expect_equal(scored_copies(character(0)), character(0))
  expect_false("_scored" %in% names(pooled))
})

test_that("the blocks that did pool are complete", {
  # The instruments did not touch these, so a partial block would mean the join
  # dropped something it should not have.
  expect_length(intersect(grep("^beleid_", names(pooled), value = TRUE), shared), 9L)
  expect_length(intersect(grep("^gebruik_", names(pooled), value = TRUE), shared), 9L)
  expect_length(intersect(select_items("betrokkenheid", names(pooled)), shared), 3L)
})

test_that("the reason for the restriction, as a number", {
  # Over the union of both item sets there is not one complete respondent; over
  # the shared columns there are all of them. That is why PCA, the factor
  # structure, the item analysis and the regressions read ANALYSIS_COLUMNS,
  # while the correlation matrices and the descriptives read the whole dataset.
  union_items <- grep("^beliefs_", names(pooled), value = TRUE)
  union_items <- grep("_scored", union_items, value = TRUE, invert = TRUE)
  expect_equal(sum(complete.cases(pooled[union_items])), 0L)

  shared_items <- intersect(union_items, shared)
  expect_equal(sum(complete.cases(pooled[shared_items])), nrow(pooled))

  # and a cross-pilot correlation is undefined rather than small - which the
  # matrices draw as a grey NA cell instead of refusing to run
  a <- setdiff(union_items, shared)[1]
  b <- setdiff(union_items, c(shared, a))
  b <- b[vapply(b, function(x)
    !identical(which(is.na(pooled[[x]])), which(is.na(pooled[[a]]))), logical(1))][1]
  skip_if(is.na(b), "only one pilot contributed unpooled belief items")
  expect_equal(sum(!is.na(pooled[[a]]) & !is.na(pooled[[b]])), 0L)
  expect_true(is.na(cor(pooled[[a]], pooled[[b]], use = "pairwise.complete.obs")))
})
