# Tests for PCA.R
#
# The per-block PCA is now called from two places - the standalone script and
# the report's Analyses tab - so what is tested here is the shared analysis:
# that a block's columns exist, that the retention rule behaves, and that the
# solution returned is internally consistent. The loadings themselves are not
# pinned to fixed values: they are an estimate, and pinning them would turn
# every legitimate change in the data into a test failure.

pilot <- readRDS(here::here("Data", "pilot_analysis.rds"))


# -----------------------------------------------------------------------------
# The blocks
# -----------------------------------------------------------------------------

test_that("every block names columns that exist in pilot", {
  expect_true(all(unlist(BLOCKS) %in% names(pilot)))
})

test_that("the blocks match the correlation screen's blocks in name and order", {
  # The two figures are meant to be read side by side, so they must agree on
  # what a block is. Their COLUMNS differ deliberately (the PCA uses the
  # reverse-scored items, so a loading's sign means something), but the labels
  # and their order must not drift apart.
  expect_equal(names(BLOCKS), BLOCK_NAMES)
})

test_that("the belief and behaviour blocks use the reverse-scored items", {
  # Without this the first component would split on how an item happened to be
  # worded rather than on what respondents think.
  expect_true(all(grepl("_scored$", BLOCKS[["Beliefs"]])))
  expect_true(all(grepl("_scored$", BLOCKS[["Behaviour"]])))
})


# -----------------------------------------------------------------------------
# pca_block()
# -----------------------------------------------------------------------------

test_that("a block returns one loading column per retained component", {
  set.seed(2026)
  result <- pca_block(BLOCKS[["Beliefs"]], "Beliefs", pilot)

  expect_equal(ncol(result$loadings), result$retention$Retained)
  expect_equal(nrow(result$loadings), length(BLOCKS[["Beliefs"]]))
})

test_that("loadings are correlations, so they lie within [-1, 1]", {
  set.seed(2026)
  result <- pca_block(BLOCKS[["Policy preference"]], "Policy preference", pilot)

  expect_true(all(abs(result$loadings) <= 1))
})

test_that("a block under MIN_ITEMS_PCA gets one component and no rotation", {
  set.seed(2026)
  # Involvement is 3 items, below the 5-item floor
  result <- pca_block(BLOCKS[["Involvement"]], "Involvement", pilot)

  expect_true(result$thin)
  expect_equal(result$retention$Retained, 1)
  expect_equal(result$rotation, "none")
  # parallel analysis is not asked the question at all for a thin block
  expect_equal(result$retention$Parallel, "-")
})

test_that("the retention row is internally consistent", {
  set.seed(2026)
  result <- pca_block(BLOCKS[["Beliefs"]], "Beliefs", pilot)
  row <- result$retention

  expect_equal(row$Items, length(BLOCKS[["Beliefs"]]))
  expect_equal(row$`n/item`, round(row$n / row$Items, 1))
  expect_gte(row$Retained, 1)
  expect_lt(row$Retained, row$Items)     # never more components than items - 1
  expect_lte(row$n, nrow(pilot))
})

test_that("every item is assigned to a component or explicitly to none", {
  set.seed(2026)
  result <- pca_block(BLOCKS[["Beliefs"]], "Beliefs", pilot)

  expect_equal(nrow(result$table), length(BLOCKS[["Beliefs"]]))
  expect_true(all(result$table$primary %in%
                    c("-", paste0("C", seq_len(result$retention$Retained)))))
  # an item counts as a member only if its primary loading clears LOAD_MIN
  assigned <- result$table$primary != "-"
  expect_true(all(result$table$prim_load[assigned] >= LOAD_MIN))
  expect_true(all(result$table$prim_load[!assigned] < LOAD_MIN))
})

test_that("both figures come back as ggplot objects", {
  set.seed(2026)
  result <- pca_block(BLOCKS[["Behaviour"]], "Behaviour", pilot)

  expect_s3_class(result$scree, "ggplot")
  expect_s3_class(result$loadings_plot, "ggplot")
})


# -----------------------------------------------------------------------------
# The Spearman-via-ranks equivalence
# -----------------------------------------------------------------------------

test_that("ranking first gives parallel analysis the Spearman matrix", {
  # psych::fa.parallel() needs raw data and has no method = "spearman".
  # Spearman IS Pearson on the ranks, so the block ranks its data rather than
  # silently switching the retention decision to Pearson. PCA.R asserted this
  # at runtime; it belongs in a test.
  x <- as.matrix(pilot[BLOCKS[["Beliefs"]]])
  x <- x[complete.cases(x), , drop = FALSE]
  ranked <- apply(x, 2, rank, na.last = "keep")

  expect_equal(cor(ranked), cor(x, method = "spearman"))
})

test_that("rank() keeps missing values missing", {
  # rank()'s default would hand a "Geen mening" cell a real rank, which would
  # quietly become data.
  expect_true(is.na(rank(c(3, NA, 1), na.last = "keep")[2]))
})
