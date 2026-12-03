# The statistical kernels the seven documents of the pilot report share
# (pilot_report/R/pilot_report.R). Tested against known answers and identities,
# not against their implementation. The documents' own code is checked by knitting them.

report <- pilot_report_data()

# ---- The probability of superiority -----------------------------------------
test_that("ps_delong() is Mann-Whitney U over n1 n0, with and without ties", {
  set.seed(1)
  for (x in list(rnorm(80), sample(1:4, 80, replace = TRUE))) {
    pos <- rep(c(TRUE, FALSE), c(35, 45))
    u <- suppressWarnings(wilcox.test(x[pos], x[!pos], exact = FALSE))$statistic
    expect_equal(ps_delong(x, pos)[["ps"]], unname(u) / (35 * 45))
  }
})

test_that("exchanging the groups turns PS into 1 - PS with the same SE", {
  x <- c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4, 6, 2, 6, 4)
  pos <- rep(c(TRUE, FALSE), 12)
  a <- ps_delong(x, pos); b <- ps_delong(x, !pos)
  expect_equal(b[["ps"]], 1 - a[["ps"]])
  expect_equal(b[["se"]], a[["se"]])
})

test_that("the DeLong variance reproduces the Hanley and McNeil (1982) example", {
  # Table 1 of Hanley and McNeil (1982): five-point ratings of 58 normal and 51
  # abnormal CT images. The published area is 0.893; the DeLong standard error
  # of these data is 0.0307 (DeLong et al. 1988; the value pROC's "delong"
  # method returns).
  x <- c(rep(1:5, c(33, 6, 6, 11, 2)), rep(1:5, c(3, 2, 2, 11, 33)))
  pos <- rep(c(FALSE, TRUE), c(58, 51))
  e <- ps_delong(x, pos)
  expect_equal(round(e[["ps"]], 3), 0.893)
  expect_equal(round(e[["se"]], 4), 0.0307)
  skip_if_not_installed("pROC")
  r <- pROC::roc(pos, x, direction = "<", quiet = TRUE)
  expect_equal(e[["se"]], sqrt(pROC::var(r, method = "delong")))
})

test_that("a cut with too few respondents on one side is not estimated", {
  expect_true(is.na(ps_delong(1:30, rep(c(TRUE, FALSE), c(9, 21)))[["ps"]]))
  expect_true(is.na(ps_ranksum(1:30, rep(c(TRUE, FALSE), c(9, 21)))))
})

test_that("the rank-sum form agrees with ps_delong() on the real data", {
  y <- report$pilot[[POLICY[["cannabis"]]]]
  for (j in report$ITEMS) for (c0 in CUTS) {
    x <- report$pilot[[j]]
    expect_equal(ps_ranksum(x, y > c0), ps_delong(x, y > c0)[["ps"]],
                 tolerance = 1e-12)
  }
})

# ---- Identification ---------------------------------------------------------
test_that("identified() rejects a quantile inside a point mass only", {
  # 40% of the answers at exactly 50, the rest spread without ties.
  y <- c(rep(50, 40), seq(0.5, 29.5, length.out = 30), seq(70.5, 99.5, length.out = 30))
  expect_false(0.5 %in% identified(y, 0.5))
  expect_true(0.1 %in% identified(y, 0.1))
  expect_true(0.9 %in% identified(y, 0.9))
})

test_that("the identification threshold is a strict share", {
  y <- c(rep(0, 5), 1:95)             # exactly 5% at 0, where the 3% quantile falls
  expect_length(identified(y, 0.03, cut = 0.05), 0)
  expect_length(identified(y, 0.03, cut = 0.051), 1)
})

# ---- Calibration ------------------------------------------------------------
test_that("with no item-slider relation the permutation z is standard", {
  set.seed(7)
  n <- 150; items <- 300; B <- 200
  x <- matrix(sample(1:7, n * items, replace = TRUE), n)
  y <- runif(n, 0, 100)
  stat <- function(yy) apply(x, 2, function(v) abs(ps_ranksum(v, yy > 50) - 0.5))
  draws <- replicate(B, stat(sample(y)))
  z <- perm_z(stat(y), draws)$z
  expect_lt(abs(mean(z)), 0.15)
  expect_lt(abs(sd(z) - 1), 0.15)
})

test_that("the permuted draws are standardised by their own moments", {
  d <- perm_z(c(1, 2), rbind(1:10, seq(2, 20, 2)))$null_z
  expect_equal(unname(rowMeans(d)), c(0, 0))
  expect_equal(unname(apply(d, 1, sd)), c(1, 1))
})

# ---- Composites -------------------------------------------------------------
test_that("composites are standardised", {
  set.seed(3)
  m <- matrix(rnorm(400), 100)
  cs <- composite_scores(m)
  expect_equal(mean(cs$sum), 0); expect_equal(sd(cs$sum), 1)
  expect_equal(mean(cs$pc1), 0); expect_equal(sd(cs$pc1), 1)
})

test_that("the unit-weighted mean of identical items reproduces the item", {
  x <- c(2, 5, 3, 7, 1, 4, 6, 6)
  cs <- composite_scores(cbind(x, x, x))
  expect_equal(cs$sum, as.numeric(scale(x)))
  expect_equal(cs$pc1, as.numeric(scale(x)))
})

# ---- Text -------------------------------------------------------------------
test_that("wrap() never shortens its input", {
  for (s in c(report$WORDING, paste(rep("woord", 60), collapse = " ")))
    expect_identical(gsub("\n", " ", wrap(s, 20)), s)
})

test_that("figure text is ASCII", {
  expect_true(all(!grepl("[^ -~]", report$ITEM_WORDING)))
  expect_identical(ascii("Heroïne – ‘café’"), "Heroine - 'cafe'")
})

test_that("a caption is wrapped to the width it is given, without losing words", {
  txt <- paste(rep("a caption word", 40), collapse = " ")
  out <- cap(txt, 50)
  expect_true(all(nchar(strsplit(out, "\n")[[1]]) <= 50))
  expect_identical(gsub("\n", " ", out), txt)
})

# ---- The block models -------------------------------------------------------
test_that("model_units() splits the behaviour block and nothing else", {
  for (b in BLOCK_LEVELS) {
    u <- model_units("mdma", b, report)
    if (b == "behaviour") {
      expect_length(u, 2)
      expect_false(any(vapply(u, `[[`, logical(1), "dummy")))
      expect_false(any(vapply(u, function(v) "pilot2" %in% all.vars(unit_formula(v)),
                              logical(1))))
    } else {
      expect_length(u, 1)
      expect_true(u[[1]]$dummy)
      expect_true("pilot2" %in% all.vars(unit_formula(u[[1]])))
    }
  }
})

test_that("each model frame holds the respondents its asked-group predicts", {
  # The respondents of the pilots the model covers, less those who left the
  # slider or an item THEIR pilot asked unanswered. A not-asked cell is never a
  # reason to drop a respondent.
  p <- report$pilot
  for (s in names(SUBSTANCES)) for (b in BLOCK_LEVELS) for (u in model_units(s, b, report)) {
    rows <- if (u$dummy) rep(TRUE, nrow(p)) else p$pilot == as.integer(gsub("\\D", "", u$label))
    skipped <- is.na(p[[POLICY[[s]]]])
    for (j in u$items)
      skipped <- skipped | (is.na(p[[j]]) & p$pilot %in% which(tapply(!is.na(p[[j]]), p$pilot, any)))
    expect_equal(nrow(u$frame), sum(rows & !skipped))
  }
})

test_that("an item both pilots asked is never filled in", {
  both <- names(report$ASKED)[report$ASKED == "both pilots"]
  expect_identical(report$filled[both], report$pilot[both])
})

test_that("the behaviour items of a pilot are exactly the ones it asked", {
  u <- model_units("alcohol", "behaviour", report)
  expect_setequal(c(u[[1]]$items, u[[2]]$items), report$BLOCKS$behaviour)
  expect_true(all(report$ASKED[u[[1]]$items] == "pilot 1 only"))
  expect_true(all(report$ASKED[u[[2]]$items] == "pilot 2 only"))
})

test_that("the blocks partition the 66 items", {
  expect_length(report$ITEMS, 66)
  expect_false(anyDuplicated(report$ITEMS) > 0)
  expect_setequal(unlist(report$BLOCKS[ITEM_BLOCKS]), report$BLOCKS[["all together"]])
})
