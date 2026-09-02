# Tests for R/time_analysis.R
#
# The response-pattern measures are asserted against HAND-BUILT respondents
# whose answer is known by construction - a perfect straightliner, someone who
# uses every scale point - rather than against whatever the current data
# happens to contain. A test that only says "the number did not change" would
# pass for a measure that was wrong from the start.

fake_pilot <- function() {
  # four respondents, five Likert items on a 1-7 scale, three sliders
  likert <- rbind(
    straightliner = c(4, 4, 4, 4, 4),   # no differentiation at all
    varied        = c(1, 3, 5, 7, 4),   # every answer different
    extremes      = c(1, 7, 1, 7, 1),   # only the endpoints
    partial_run   = c(2, 2, 2, 2, 6)    # straightlines, then changes
  )
  colnames(likert) <- paste0("item_", 1:5)
  slider <- rbind(c(50, 50, 50), c(10, 90, 40), c(50, 20, NA), c(NA, NA, NA))
  colnames(slider) <- paste0("slider_", 1:3)
  cbind(as.data.frame(likert), as.data.frame(slider))
}

patterns_of <- function()
  response_patterns(fake_pilot(), paste0("item_", 1:5), paste0("slider_", 1:3),
                    scale_min = 1, scale_max = 7)

test_that("non-differentiation is zero for a straightliner and positive otherwise", {
  p <- patterns_of()
  expect_equal(p$sd_likert[1], 0)
  expect_true(all(p$sd_likert[-1] > 0))
  expect_equal(p$n_options_used, c(1L, 5L, 2L, 2L))
})

test_that("the longest run catches a partial straightliner", {
  # respondent 4 answers 2,2,2,2,6: its SD is not zero, so only the run finds it
  p <- patterns_of()
  expect_equal(p$longest_run, c(5L, 1L, 1L, 4L))
  expect_gt(p$sd_likert[4], 0)
})

test_that("extreme and midpoint shares count the right cells", {
  p <- patterns_of()
  expect_equal(p$extreme_share, c(0, 2 / 5, 1, 0))   # scale 1-7: 1 and 7
  expect_equal(p$midpoint_share, c(1, 1 / 5, 0, 0))  # midpoint is 4
})

test_that("slider measures separate 'geen mening' from an untouched slider", {
  # a blank slider is "Geen mening"; one left at 50 is a different thing, and
  # counting them together would hide whichever mattered
  p <- patterns_of()
  expect_equal(p$geen_mening, c(0, 0, 1, 3))
  expect_equal(p$slider_default, c(3, 0, 1, 0))
})

test_that("the correlation table reports an interval and an n", {
  set.seed(1)
  patterns <- data.frame(flat = rep(1, 40), noisy = rnorm(40))
  out <- correlate_with_duration(patterns, duration = runif(40, 2, 30))
  expect_equal(out$maat, c("flat", "noisy"))
  # a measure with no variance cannot correlate with anything: NA, not an error
  expect_true(is.na(out$r[out$maat == "flat"]))
  expect_false(is.na(out$r[out$maat == "noisy"]))
  expect_true(all(c("laag", "hoog", "n") %in% names(out)))
  expect_lte(out$laag[2], out$r[2])
  expect_gte(out$hoog[2], out$r[2])
})

test_that("duration_by_group always carries its cell sizes", {
  # the UserLanguage trap: a median computed on one respondent must be visibly
  # computed on one respondent
  d <- c(rep(5, 20), 30)
  g <- factor(c(rep("veel", 20), "een"))
  out <- duration_by_group(d, g, "test")
  expect_true("n" %in% names(out))
  expect_equal(out$n[out$groep == "een"], 1L)
  expect_equal(out$mediaan[out$groep == "een"], 30)
})

test_that("nothing is capped: every respondent reaches the measures", {
  expect_equal(nrow(patterns_of()), nrow(fake_pilot()))
  expect_equal(nrow(response_patterns(pilot2$pilot, pilot2$likert_cols,
                                      pilot2$slider_cols, pilot2$SCALE_MIN,
                                      pilot2$SCALE_MAX)),
               nrow(pilot2$pilot))
})

test_that("speed groups partition the sample without dropping anyone", {
  items <- pilot2$scored_items
  out   <- quality_by_speed(items, pilot2$pilot$duration_min)
  expect_equal(sum(out$n), nrow(items))
  expect_equal(nrow(out), 3L)
  # ordered slowest last, so the medians must rise
  expect_true(all(diff(out$`mediane duur`) > 0))
})
