# Tests for the emotion item block and phi_max(), in R/emotion_appendix.R
#
# These back the emotion matrix in sections/correlations.Rmd. The block is
# assembled from EMOTION_TOPICS and EMOTION_TYPES rather than by matching column
# names, so it has to be correct for BOTH instruments: pilot 1 asks 5 topics x 4
# emotions, pilot 2 asks 6 x 3. The global `pilot` is the first; `pilot2` is the
# environment tests/run_tests.R builds the second into.

test_that("the block is every topic x emotion binary, and nothing else", {
  cols <- emotion_item_columns()

  expect_equal(length(cols), length(EMOTION_TOPICS) * length(EMOTION_TYPES))
  expect_setequal(cols, as.vector(outer(EMOTION_TOPICS, EMOTION_TYPES,
                                        paste, sep = "_")))
  expect_equal(anyDuplicated(cols), 0L)
  expect_true(all(cols %in% names(pilot)))

  # "geen van deze" is 1 exactly when its topic's other boxes are 0, so its
  # correlations with them are arithmetic. It is an answer option, not an item.
  expect_false(any(grepl(EMOTION_NONE, cols)))
  expect_true(all(paste0(EMOTION_TOPICS, "_", EMOTION_NONE) %in% names(pilot)))
})

test_that("the block is ordered topic-major", {
  # Adjacency is what the matrix is read by: the three (or four) emotions of one
  # topic must sit next to each other for the topic separators to mean anything.
  cols <- emotion_item_columns()
  first_of_topic <- match(EMOTION_TOPICS,
                          sub(paste0("_(", paste(EMOTION_TYPES, collapse = "|"),
                                     ")$"), "", cols))
  expect_equal(first_of_topic,
               seq(1, length(cols), by = length(EMOTION_TYPES)))
})

test_that("every item in the block is a 0/1 column", {
  values <- unlist(pilot[emotion_item_columns()])
  expect_true(all(values %in% c(0L, 1L, NA)))
  # and it is not constant - a constant item gives an undefined correlation
  expect_true(all(vapply(pilot[emotion_item_columns()],
                         function(x) length(unique(x[!is.na(x)])) == 2L,
                         logical(1))))
})

test_that("every item gets its own readable label", {
  # The regression guard for what made this block need special handling: the
  # binaries are derived columns, `wording` is keyed by the export columns, and
  # a plain wording[cols] lookup returns NA for all of them.
  expect_true(all(is.na(wording[emotion_item_columns()])))

  labels <- emotion_item_labels(emotion_cols, wording)
  expect_length(labels, length(emotion_item_columns()))
  expect_false(anyNA(labels))
  expect_equal(anyDuplicated(labels), 0L)
  expect_true(all(nzchar(labels)))

  # the emotion half is the readable form, not the column suffix
  expect_true(any(grepl("bang / bezorgd", labels, fixed = TRUE)))
  expect_false(any(grepl("bang_bezorgd", labels, fixed = TRUE)))
})

test_that("the second pilot's block follows its own instrument", {
  # Six topics and three emotions there against five and four here - the whole
  # reason the block is built from the constants rather than hard-coded.
  cols2 <- pilot2$emotion_item_columns(pilot2$EMOTION_TOPICS,
                                       pilot2$EMOTION_TYPES)
  expect_equal(length(cols2),
               length(pilot2$EMOTION_TOPICS) * length(pilot2$EMOTION_TYPES))
  expect_true(all(cols2 %in% names(pilot2$pilot)))
  expect_false(identical(length(cols2), length(emotion_item_columns())))
})

test_that("phi_max is the largest correlation two binary items could have", {
  # Equal base rates: the two can agree perfectly, so the bound is 1.
  expect_equal(phi_max(0.3, 0.3), 1)
  expect_equal(phi_max(0.5, 0.5), 1)

  # A worked case: p = .04, q = .46  ->  sqrt(.04 * .54 / (.46 * .96))
  expect_equal(phi_max(0.04, 0.46), sqrt((0.04 * 0.54) / (0.46 * 0.96)))
  # symmetric in its arguments, and tighter the further apart the rates are
  expect_equal(phi_max(0.04, 0.46), phi_max(0.46, 0.04))
  expect_lt(phi_max(0.1, 0.5), phi_max(0.3, 0.5))
})

test_that("phi_max bounds the observed phi for every pair in the block", {
  # The property the whole threshold argument rests on: if this fails, the note
  # printed with the matrix is telling the reader something untrue.
  items <- as.matrix(pilot[emotion_item_columns()])
  observed <- cor(items, use = "pairwise.complete.obs")
  ceiling  <- outer(colMeans(items, na.rm = TRUE),
                    colMeans(items, na.rm = TRUE), phi_max)

  pairs <- upper.tri(observed)
  expect_true(all(abs(observed[pairs]) <= ceiling[pairs] + 1e-8))

  # on 0/1 columns Spearman and Pearson are the same number, which is what lets
  # the matrix share the section's `method`
  expect_equal(observed,
               cor(items, use = "pairwise.complete.obs", method = "spearman"))
})
