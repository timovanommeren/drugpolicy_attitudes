# Tests for R/trend_analysis.R
#
# These test the STATISTICS, not the implementation: every expectation is
# either a known answer computed by hand, or an identity that any correct
# partition of the between-groups sum of squares must satisfy. They are written
# to survive a rewrite of how the sums of squares are obtained.


# -----------------------------------------------------------------------------
# trend_test(): linear component
# -----------------------------------------------------------------------------

test_that("a perfectly straight trend leaves nothing for the deviation term", {
  # Four levels, means exactly 10, 20, 30, 40 - a line with no bend at all.
  g <- rep(1:4, each = 5)
  y <- rep(c(10, 20, 30, 40), each = 5) + rep(c(-2, -1, 0, 1, 2), times = 4)

  result <- trend_test(y, g)

  expect_equal(result$F_dev, 0)
  expect_equal(result$lin_share, 1)
  expect_equal(result$slope, 10)
  expect_lt(result$p_lin, 0.001)
})

test_that("a symmetric V has no linear component at all", {
  # Means 30, 10, 10, 30: perfectly symmetric, so the best-fitting straight
  # line is flat and every bit of the between-groups SS is deviation.
  g <- rep(1:4, each = 5)
  y <- rep(c(30, 10, 10, 30), each = 5) + rep(c(-2, -1, 0, 1, 2), times = 4)

  result <- trend_test(y, g)

  expect_equal(result$F_lin, 0)
  expect_equal(result$lin_share, 0)
  expect_equal(result$slope, 0)
  expect_lt(result$p_dev, 0.001)
})

test_that("linear and deviation sum to the omnibus between-groups effect", {
  set.seed(2026)
  g <- rep(1:4, each = 12)
  y <- g * 3 + (g == 3) * 8 + rnorm(48, sd = 4)   # a trend with a real bump

  result <- trend_test(y, g)
  omnibus <- anova(lm(y ~ factor(g)))

  # eta squared is the between-groups SS over the total, whatever route was
  # taken to it
  expect_equal(result$eta2,
               omnibus[1, "Sum Sq"] / sum(omnibus[, "Sum Sq"]))
  # and the linear part is a share of that, so it lies in [0, 1]
  expect_gte(result$lin_share, 0)
  expect_lte(result$lin_share, 1)
})

test_that("F values match an orthogonal-polynomial aov fitted independently", {
  set.seed(7)
  g <- rep(1:4, each = 15)
  y <- g * 2.5 + rnorm(60, sd = 5)

  result <- trend_test(y, g)

  # The textbook route: an ordered factor makes R use contr.poly, so the first
  # component IS the linear trend and the remaining two are the deviation.
  reference <- summary(
    aov(y ~ ordered(g)),
    split = list(`ordered(g)` = list(linear = 1, deviation = 2:3))
  )[[1]]

  expect_equal(result$F_lin,
               unname(reference["  ordered(g): linear", "F value"]))
  expect_equal(result$F_dev,
               unname(reference["  ordered(g): deviation", "F value"]))
  expect_equal(result$p_lin,
               unname(reference["  ordered(g): linear", "Pr(>F)"]))
})

test_that("the slope is the regression coefficient on the level index", {
  set.seed(11)
  g <- rep(1:4, each = 10)
  y <- 5 + 7 * g + rnorm(40, sd = 2)

  expect_equal(trend_test(y, g)$slope,
               unname(coef(lm(y ~ g))[2]))
})


# -----------------------------------------------------------------------------
# trend_test(): edge cases
# -----------------------------------------------------------------------------

test_that("missing values are dropped pairwise and counted", {
  g <- c(rep(1:4, each = 5), 1, 2)
  # within-cell spread on purpose: a fixture with zero residual variance makes
  # aov warn that the F test on a perfect fit is unreliable
  y <- c(rep(c(10, 20, 30, 40), each = 5) + rep(c(-2, -1, 0, 1, 2), 4), NA, NA)

  expect_equal(trend_test(y, g)$n, 20)
})

test_that("a single-respondent cell does not error", {
  g <- c(rep(1:3, each = 6), 4)
  y <- c(rnorm(18), 50)

  expect_no_error(trend_test(y, g))
  expect_equal(trend_test(y, g)$k, 4)
})

test_that("input with no usable rows returns a row rather than erroring", {
  result <- trend_test(rep(NA_real_, 10), rep(1:2, 5))

  expect_equal(nrow(result), 1)
  expect_true(is.na(result$F_lin))
})

test_that("a two-level predictor has no deviation term to test", {
  g <- rep(1:2, each = 10)
  y <- rep(c(10, 20), each = 10) + rnorm(20)

  result <- trend_test(y, g)

  expect_equal(result$k, 2)
  expect_true(is.na(result$F_dev))
  expect_true(is.na(result$p_dev))
})


# -----------------------------------------------------------------------------
# trend_contrasts(): the ever / frequency / curvature split
# -----------------------------------------------------------------------------

test_that("the three contrasts are mutually orthogonal", {
  # This is what makes the three sums of squares a partition rather than three
  # overlapping claims about the same variance.
  products <- c(
    sum(TREND_CONTRASTS[, "ever"]      * TREND_CONTRASTS[, "lin_users"]),
    sum(TREND_CONTRASTS[, "ever"]      * TREND_CONTRASTS[, "curv"]),
    sum(TREND_CONTRASTS[, "lin_users"] * TREND_CONTRASTS[, "curv"])
  )

  expect_equal(products, c(0, 0, 0))
  # each contrast must also sum to zero, or it is not a contrast
  expect_equal(unname(colSums(TREND_CONTRASTS)), c(0, 0, 0))
})

test_that("a pure ever/never step loads entirely on the ever contrast", {
  # Level 1 sits apart; levels 2, 3, 4 are identical to one another.
  g <- rep(1:4, each = 8)
  y <- rep(c(10, 40, 40, 40), each = 8) + rep(c(-1, 0, 1, 0, -1, 0, 1, 0), 4)

  result <- trend_contrasts(y, g)

  expect_lt(result$p_ever, 0.001)
  expect_equal(result$F_users, 0)
  expect_equal(result$F_curv, 0)
})

test_that("a gradient among users loads on the frequency contrast, not ever", {
  # Level 1 sits on the mean of the user levels, which rise 20, 30, 40.
  g <- rep(1:4, each = 8)
  y <- rep(c(30, 20, 30, 40), each = 8) + rep(c(-1, 0, 1, 0, -1, 0, 1, 0), 4)

  result <- trend_contrasts(y, g)

  expect_equal(result$F_ever, 0)
  expect_lt(result$p_users, 0.001)
})

test_that("the three contrast SS add up to the between-groups SS", {
  set.seed(99)
  g <- rep(1:4, each = 14)
  y <- c(rnorm(14, 20), rnorm(14, 35), rnorm(14, 33), rnorm(14, 45))

  # F = MS_contrast / MS_within, and each contrast has 1 df, so the three F
  # values times the within-groups MS must recover the between-groups SS.
  result  <- trend_contrasts(y, g)
  omnibus <- anova(lm(y ~ factor(g)))
  ms_within <- omnibus[2, "Mean Sq"]

  expect_equal(
    (result$F_ever + result$F_users + result$F_curv) * ms_within,
    omnibus[1, "Sum Sq"]
  )
})

test_that("fewer than four populated levels returns an NA row", {
  # Heroine's case in the pilot: nobody at the top level.
  g <- rep(1:3, each = 10)
  y <- rnorm(30)

  result <- trend_contrasts(y, g, label = "heroine")

  expect_equal(nrow(result), 1)
  expect_equal(result$label, "heroine")
  expect_equal(result$k, 3)
  expect_true(is.na(result$F_ever))
})

test_that("the label is carried through to the result", {
  g <- rep(1:4, each = 6)
  y <- rnorm(24)

  expect_equal(trend_contrasts(y, g, label = "cannabis")$label, "cannabis")
})


# -----------------------------------------------------------------------------
# Both functions, on the real pilot data
# -----------------------------------------------------------------------------

test_that("both functions agree with a hand-fitted aov on the pilot", {
  skip_if_not(file.exists(test_path("..", "..", "Data", "pilot_analysis.rds")),
              "pilot_analysis.rds not built")
  pilot <- readRDS(test_path("..", "..", "Data", "pilot_analysis.rds"))

  y <- pilot$beleid_cannabis
  # the use level, which is what `pilot` carries: the raw gebruik_ooit_* items
  # are no longer duplicated onto it
  g <- pilot$gebruik_cannabis
  keep <- !is.na(y) & !is.na(g)

  reference <- summary(
    aov(y[keep] ~ ordered(g[keep])),
    split = list(`ordered(g[keep])` = list(linear = 1, deviation = 2:3))
  )[[1]]

  result <- trend_test(y, g)

  expect_equal(result$F_lin,
               unname(reference["  ordered(g[keep]): linear", "F value"]))
  expect_equal(result$F_dev,
               unname(reference["  ordered(g[keep]): deviation", "F value"]))
  expect_equal(result$n, sum(keep))
})
