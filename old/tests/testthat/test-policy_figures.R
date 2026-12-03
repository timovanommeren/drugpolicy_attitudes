# policy_long(), the frame sections/policy_profiles.Rmd draws its ladder and
# profile lines from.
#
# The ordering is what these test hardest. It is invisible when it breaks: a
# wrongly ranked frame still looks like a plausible figure, it just answers a
# different question.
#
# `pilot` here is pilot 1 (see tests/run_tests.R).

test_that("substances are ordered by their median, most permissive first", {
  long <- policy_long(pilot)
  medians <- tapply(long$beleid, long$middel, median)
  expect_false(is.unsorted(rev(medians)))
})

test_that("a subgroup orders itself by its own medians", {
  half <- pilot[seq_len(floor(nrow(pilot) / 2)), ]
  long <- policy_long(half)
  medians <- tapply(long$beleid, long$middel, median)
  expect_false(is.unsorted(rev(medians)))
})

test_that("subsetting the substances subsets the frame and nothing else", {
  eight <- policy_long(pilot, LADDER_SUBSTANCES)
  expect_length(levels(eight$middel), length(LADDER_SUBSTANCES))
  expect_false(SUBSTANCE_LABELS[["pijnstillers"]] %in% levels(eight$middel))
  expect_setequal(unique(eight$ResponseId), pilot$ResponseId)
})

test_that("the rows partition over a split of the respondents", {
  cut <- floor(nrow(pilot) / 2)
  a <- policy_long(pilot[seq_len(cut), ])
  b <- policy_long(pilot[seq(cut + 1L, nrow(pilot)), ])
  expect_equal(nrow(a) + nrow(b), nrow(policy_long(pilot)))
})

test_that("missing slider answers are dropped rather than plotted", {
  gapped <- pilot
  gapped[1:3, POLICY_COLUMNS[["alcohol"]]] <- NA
  expect_equal(nrow(policy_long(gapped)), nrow(policy_long(pilot)) - 3L)
  expect_false(anyNA(policy_long(gapped)$beleid))
})

test_that("the levels are the readable labels, not the column stems", {
  expect_true(all(levels(policy_long(pilot)$middel) %in% SUBSTANCE_LABELS))
})

test_that("LADDER_SUBSTANCES is the nine minus painkillers", {
  expect_setequal(LADDER_SUBSTANCES,
                  setdiff(names(POLICY_COLUMNS), "pijnstillers"))
})
