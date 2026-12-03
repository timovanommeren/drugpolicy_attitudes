# Tests of theory_models/R/theory_models.R, against simulated data with a known
# answer and against the codebook.

simulate <- function(n = 200, seed = 1) {
  set.seed(seed)
  X <- matrix(rnorm(n * 6), n, 6, dimnames = list(NULL, paste0("x", 1:6)))
  list(X = X, sign = setNames(rep(1, 6), colnames(X)))
}

test_that("fit_ols reproduces lm", {
  s <- simulate()
  y <- s$X[, 1] + rnorm(nrow(s$X))
  f <- fit_ols(y, cbind(`(Intercept)` = 1, s$X[, 1:3]))
  ref <- summary(lm(y ~ s$X[, 1:3]))$coefficients
  expect_equal(unname(f$beta), unname(ref[, 1]))
  expect_equal(unname(f$t), unname(ref[, 3]))
  expect_equal(f$df, nrow(s$X) - 4)
})

test_that("fit_ols returns NULL for a rank-deficient design", {
  s <- simulate()
  X <- cbind(`(Intercept)` = 1, s$X[, 1:2], dup = s$X[, 1])
  expect_null(fit_ols(rnorm(nrow(X)), X))
})

# Not every path: when a noise item enters first by chance, the true predictor
# moves it by more than tau, and the coin flip of the conflict rule drops the
# true predictor half of those times.
test_that("a true predictor of the expected sign is selected in nearly every path", {
  s <- simulate()
  y <- 0.5 * s$X[, "x1"] + rnorm(nrow(s$X))
  st <- select_stable(y, s$X, s$sign, R = 100, seed = 1, bootstrap = TRUE)
  expect_gte(st$freq[["x1"]], 0.9)
  expect_true(all(st$freq[-1] < 0.5))
})

test_that("a predictor with the wrong sign is never selected", {
  s <- simulate()
  y <- -0.8 * s$X[, "x1"] + rnorm(nrow(s$X))
  st <- select_stable(y, s$X, s$sign, R = 100, seed = 1, bootstrap = TRUE)
  expect_equal(st$freq[["x1"]], 0)
})

test_that("of two near-collinear true predictors only one is kept, each sometimes", {
  s <- simulate()
  X <- s$X
  X[, "x2"] <- 0.95 * X[, "x1"] + sqrt(1 - 0.95^2) * X[, "x2"]
  y <- 0.4 * X[, "x1"] + 0.4 * X[, "x2"] + rnorm(nrow(X))
  st <- select_stable(y, X, s$sign, R = 100, seed = 1, bootstrap = TRUE)
  both <- vapply(st$paths, function(p) all(c("x1", "x2") %in% p$set), logical(1))
  expect_false(any(both))
  expect_gt(st$freq[["x1"]], 0)
  expect_gt(st$freq[["x2"]], 0)
})

test_that("the same seed gives the same result, and every path converges", {
  s <- simulate()
  y <- 0.3 * s$X[, "x1"] + 0.3 * s$X[, "x2"] + rnorm(nrow(s$X))
  a <- select_stable(y, s$X, s$sign, R = 50, seed = 7, bootstrap = TRUE)
  b <- select_stable(y, s$X, s$sign, R = 50, seed = 7, bootstrap = TRUE)
  expect_identical(a, b)
  expect_true(all(a$converged))
})

test_that("every final set passes the rule on the rows it was selected on", {
  s <- simulate()
  y <- 0.3 * s$X[, "x1"] + 0.2 * s$X[, "x3"] - 0.3 * s$X[, "x4"] + rnorm(nrow(s$X))
  Z <- cbind(pilot2 = rep(0:1, length.out = nrow(s$X)))
  for (r in 1:30) {
    set.seed(r)
    p <- select_path(y, s$X, s$sign, Z)
    f <- fit_ols(y, cbind(`(Intercept)` = 1, Z, s$X[, p$set, drop = FALSE]))
    expect_true(all(s$sign[p$set] * f$t[p$set] > qt(0.95, f$df)))
  }
})

test_that("best_model prefers the true set to a subset and to a superset", {
  s <- simulate()
  y <- 0.4 * s$X[, "x1"] + 0.4 * s$X[, "x2"] + rnorm(nrow(s$X))
  sets <- c("x1", "x1 + x2", "x1 + x2", "x1 + x2 + x3", "")
  b <- best_model(sets, y, s$X)
  expect_equal(b$set[1], "x1 + x2")
  expect_equal(b$share[1], 0.4)
  expect_equal(b$k[1], 2)
})

test_that("best_model's BIC differs from BIC(lm) by the same constant for every set", {
  s <- simulate()
  y <- 0.4 * s$X[, "x1"] + rnorm(nrow(s$X))
  Z <- cbind(pilot2 = rep(0:1, length.out = nrow(s$X)))
  sets <- c("", "x1", "x1 + x3", "x2 + x4 + x5")
  b <- best_model(sets, y, s$X, Z)
  ref <- vapply(b$set, function(k) {
    items <- if (k == "") character(0) else strsplit(k, " + ", fixed = TRUE)[[1]]
    BIC(lm(y ~ ., data.frame(y = y, Z, s$X[, items, drop = FALSE])))
  }, numeric(1))
  expect_equal(unname(diff(ref - b$bic)), rep(0, 3), tolerance = 1e-8)
})

test_that("the candidates follow the codebook and reach only their own sliders", {
  csv <- here("Data", "export", "pilots_joined.csv")
  skip_if_not(file.exists(csv))
  cand <- theory_data(csv, here("Data", "export", "codebook.xlsx"))$candidates

  # Every Pro/Anti item enters as its scored copy, which points to liberalisation.
  signed <- cand[cand$block %in% c("beliefs", "behaviour"), ]
  expect_equal(length(unique(signed$item)), 28)
  expect_true(all(grepl("_scored$", signed$item)))
  expect_true(all(signed$sign == 1))
  expect_true(all(table(signed$item) == 9))

  own <- cand[cand$block == "own use", ]
  expect_equal(nrow(own), 9)
  expect_equal(own$item[own$slider == "nicotine"], "gebruik_nicotine_dichotomized")
  expect_true(all(own$item[own$slider != "nicotine"] == paste0("gebruik_", own$slider[own$slider != "nicotine"])))

  emo <- cand[cand$block == "emotions", ]
  expect_false(any(grepl("hoop|geen_van_deze|emo_beleid", emo$item)))
  expect_setequal(emo$slider[emo$item == "emo_hard_boos"],
                  c("psychedelica", "mdma", "cocaine", "speed", "heroine"))
  expect_equal(emo$slider[emo$item == "emo_tab_blij"], "nicotine")
  expect_equal(unique(emo$sign[emo$item == "emo_wod_boos"]), 1)
  expect_equal(unique(emo$sign[emo$item == "emo_leg_boos"]), -1)
  expect_equal(length(emo$slider[emo$item == "emo_leg_blij"]), 9)
  expect_false(any(emo$slider == "pijnstillers" & grepl("^emo_(alc|tab|soft|hard)_", emo$item)))
})
