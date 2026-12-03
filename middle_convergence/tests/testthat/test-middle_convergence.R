# Tests of middle_convergence/R/middle_convergence.R, against simulated data
# with a known answer. None of them reads the survey data.

test_that("the distance to the middle is 0 at the middle and 50 at both ends", {
  expect_equal(mid_distance(c(0, 50, 100)), c(50, 0, 50))
  expect_equal(mid_distance(c(25, 75)), c(25, 25))
})

test_that("the band distance is 0 everywhere inside the band", {
  inside <- seq(MID - BAND, MID + BAND, length.out = 11)
  expect_equal(mid_distance(inside, band = BAND), rep(0, 11))
  expect_equal(mid_distance(c(0, 100), band = BAND), rep(50 - BAND, 2))
})

test_that("the two-line model recovers +1 and -1 from an inverted V peaking at 50", {
  set.seed(1)
  x <- runif(400, 0, 100)
  y <- 50 - abs(x - 50) + rnorm(400, sd = 2)
  b <- coef(lm(y ~ hinge(x)))
  expect_equal(unname(b[2:3]), c(1, -1), tolerance = 0.05)
})

test_that("the stacked model gives each drug the slopes of its own regression", {
  set.seed(2)
  n <- 150
  d <- data.frame(id = 1:n, y = rnorm(n), a = runif(n, 0, 100), b = runif(n, 0, 100))
  long <- rbind(data.frame(id = d$id, y = d$y, drug = "a", policy = d$a),
                data.frame(id = d$id, y = d$y, drug = "b", policy = d$b))
  st <- p1_stacked(long, y = "y")
  own <- coef(lm(y ~ hinge(a), d))[2:3]
  expect_equal(unname(st$per_drug$estimate[st$per_drug$drug == "a"]), unname(own))
  # the joint slopes are the plain average of the per-drug ones
  avg <- tapply(st$per_drug$estimate, st$per_drug$side, mean)
  expect_equal(st$joint$estimate, as.vector(avg[st$joint$side]))
})

test_that("the averaged line has the joint slopes of the stacked model", {
  set.seed(5)
  n <- 150
  long <- data.frame(id = rep(1:n, 2), y = rep(rnorm(n), 2),
                     drug = rep(c("a", "b"), each = n), policy = runif(2 * n, 0, 100))
  st <- p1_stacked(long, y = "y")
  avg <- p1_fitted(long, y = "y")
  avg <- avg[avg$drug == "Average", ]
  expect_equal(avg$fit[avg$policy == MID] - avg$fit[avg$policy == 0],
               MID * st$joint$estimate[st$joint$side == "lo"])
  expect_equal(avg$fit[avg$policy == 100] - avg$fit[avg$policy == MID],
               (100 - MID) * st$joint$estimate[st$joint$side == "hi"])
})

test_that("quantile regression on a simulated funnel rises at .10 and falls at .90", {
  set.seed(3)
  n <- 300
  inv <- runif(n, 0, 100)
  spread <- 45 - 0.35 * inv                      # narrows as involvement rises
  long <- data.frame(id = rep(1:n, 2), drug = rep(c("a", "b"), each = n),
                     involvement = rep(inv, 2),
                     policy = 50 + rep(spread, 2) * runif(2 * n, -1, 1))
  fit <- funnel_fit(long, taus = c(.1, .9), R = 50, seed = 1)
  expect_gt(fit$estimate[fit$tau == .1], 0)
  expect_lt(fit$estimate[fit$tau == .9], 0)
})

test_that("averaging raw sliders hides an extreme respondent; the distance does not", {
  pol <- matrix(c(0, 100), nrow = 1)
  expect_equal(rowMeans(pol), 50)
  expect_equal(rowMeans(mid_distance(pol)), 50)
})

test_that("the Bonett-Wright interval contains rho and is wider for a smaller n", {
  set.seed(4)
  x <- rnorm(200); y <- x + rnorm(200)
  a <- spearman_ci(x, y)
  b <- spearman_ci(x[1:50], y[1:50])
  expect_true(a$lower < a$estimate && a$estimate < a$upper)
  expect_gt(b$upper - b$lower, a$upper - a$lower)
})
