# Tests for R/liss_data.R, R/liss_comparison.R, R/liss_stability.R and
# R/liss_analyses.R - the LISS layer and the three analyses built on it.
#
# The LISS microdata lives OUTSIDE this repository and a fresh checkout will not
# have it, so every test here skips when the files are absent. Nothing in the
# LISS layer is loaded by run_tests.R for that reason: it is sourced once, here,
# and only if the data is there.
#
# What is tested is the arithmetic that a reader of the report cannot check:
# that the joins are complete, that the recodes mean what their names say, and
# that the headline numbers in the report come out of the layer rather than out
# of a script somebody ran once.

liss_available <- all(file.exists(c(
  liss_file("ap08a"), liss_file("gd12a"), liss_file("ch25r"),
  liss_file("cv26r"), liss_file("avars08"), liss_file("avars12"))))

skip_no_liss <- function()
  skip_if_not(liss_available, "LISS-bestanden niet aanwezig (secondary_data/LISS/)")

if (liss_available) {
  # Sourced into a child environment and copied back, so that `liss` and friends
  # exist for the tests below without the pilot layers' `pilot` being touched.
  local({
    source(here::here("R", "liss_analyses.R"))
    source(here::here("R", "liss_comparison.R"))
    source(here::here("R", "liss_stability.R"))
  })
}


test_that("every wave reads with the size the report claims", {
  skip_no_liss()
  expect_equal(unname(LISS_N[["ap08a"]]), 5616L)
  expect_equal(unname(LISS_N[["gd12a"]]), 2793L)
  expect_equal(unname(LISS_N[["ch25r"]]), 4671L)
  expect_equal(unname(LISS_N[["cv26r"]]), 5100L)
  # The two CSVs are semicolon-separated with a BOM. Read with the wrong
  # separator they come back as ONE column, which is exactly what happened the
  # first time and is silent until something downstream asks for a variable.
  expect_gt(ncol(liss25), 200)
  expect_gt(ncol(liss26), 200)
  expect_true("nomem_encr" %in% names(liss25))
  expect_true("nomem_encr" %in% names(liss26))
})


test_that("the background join loses nobody", {
  skip_no_liss()
  # A silent drop here would bias every demographic split by exactly the people
  # the panel had trouble reaching. The layer stops the build over it; this is
  # the assertion behind that.
  expect_equal(sum(is.na(liss$geslacht)), 0L)
  expect_equal(sum(is.na(liss12$geslacht)), 0L)
  expect_true(all(c("oplcat", "sted", "lftdcat") %in% names(liss)))
})


test_that("the panel overlaps are the ones the report quotes", {
  skip_no_liss()
  ov <- liss_overlap()
  n <- function(a, b) ov$n[ov$wave_a == a & ov$wave_b == b]
  expect_equal(n("ap08a", "gd12a"), 1693L)
  expect_equal(n("ap08a", "ch25r"), 1373L)
  expect_equal(n("ap08a", "cv26r"), 1454L)
  expect_equal(n("ch25r", "cv26r"), 4533L)
})


test_that("missing codes are handled per file, and cv26r101 keeps 'weet niet'", {
  skip_no_liss()
  numeric_cols <- names(liss26)[vapply(liss26, is.numeric, logical(1))]
  # Everything except the one deliberate exception is cleaned.
  others <- setdiff(numeric_cols, c(LISS_KEEP_NEGATIVE, "cv26r101_num"))
  expect_true(all(vapply(liss26[others],
                         function(v) all(is.na(v) | v >= 0), logical(1))))
  # And the exception is genuinely still there: -9 is "weet niet", a substantive
  # answer, and dropping it would silently remove the people who decline the
  # left-right axis - the group most likely to differ from the rest.
  expect_true(any(liss26$cv26r101 < 0, na.rm = TRUE))
  expect_equal(sum(liss26$cv26r101_weetniet, na.rm = TRUE),
               sum(liss26$cv26r101 < 0, na.rm = TRUE))
  expect_true(all(is.na(liss26$cv26r101_num) | liss26$cv26r101_num >= 0))
  # ch25r has no negative codes at all, so nothing should have been touched.
  expect_equal(sum(liss25$ch25r160 < 0, na.rm = TRUE), 0L)
})


test_that("the harmonised demographics mean what their names say", {
  skip_no_liss()
  # Four levels, collapsed from LISS's six, because our own question does not
  # separate hbo from wo.
  expect_setequal(levels(liss$opleiding4), c("laag", "midden", "hbo", "wo"))
  expect_equal(sum(is.na(liss$opleiding4)), 0L)
  expect_equal(as.character(liss_opleiding4(c(1, 2, 3, 4, 5, 6))),
               c("laag", "laag", "midden", "midden", "hbo", "wo"))
  # sted 1-2 is the built-up half; 3-5 is not.
  expect_equal(as.character(liss_stad2(1:5)),
               c("stad", "stad", "geen stad", "geen stad", "geen stad"))
  # The 2008 party list has no BBB, JA21 or FvD to place, and non-voters,
  # blank votes and "would rather not say" are NA rather than a category.
  expect_setequal(levels(liss$politics), c("links", "midden", "rechts"))
  expect_true(is.na(liss_politics(1)))   # "ik zou niet stemmen"
  expect_equal(as.character(liss_politics(5)), "rechts")   # VVD
  expect_equal(as.character(liss_politics(7)), "links")    # GroenLinks
})


test_that("use_ever is the only clean common use variable", {
  skip_no_liss()
  ever <- liss_use_ever()
  expect_equal(ncol(ever), 6L)
  expect_true(all(vapply(ever, is.logical, logical(1))))
  # ap08a codes 1 = ja, 2 = nee. A recode that flipped these would put lifetime
  # cannabis use at 80% instead of 20% and nothing downstream would complain.
  expect_lt(mean(ever$heroine, na.rm = TRUE), mean(ever$cannabis, na.rm = TRUE))
  expect_lt(mean(ever$cannabis, na.rm = TRUE), mean(ever$alcohol, na.rm = TRUE))
  expect_gt(mean(ever$alcohol, na.rm = TRUE), 0.8)

  # The alcohol collapse can never produce our lowest level, because ch25r has
  # no lifetime gate: "never in life" and "not in the last year" are one answer
  # there. A mapping that pretended otherwise would invent abstainers.
  alc <- liss_alcohol_as_ours()
  expect_setequal(levels(alc),
                  c("niet (in het laatste jaar)", "wel eens", "vaak"))
  expect_false(any(as.integer(alc) == 0, na.rm = TRUE))
})


test_that("the comparison is set-to-set and stays on 0-1", {
  skip_no_liss()
  skip_if_not(file.exists(here::here("Data", "pilots_analysis.rds")),
              "Data/pilots_analysis.rds ontbreekt")
  ours <- ours_data()
  cs <- comparison_sets(ours)

  expect_gt(nrow(cs), 10)
  expect_equal(anyDuplicated(paste(cs$our_variable, cs$liss_study)), 0L)
  for (v in c("ons", "liss_ruw", "liss_gewogen"))
    expect_true(all(cs[[v]] >= 0 & cs[[v]] <= 1),
                info = paste(v, "valt buiten 0-1"))
  # A multi-item set reports the internal consistency of its own composite. A
  # set that does not hang together is a weak counterpart, and averaging it
  # would hide that unless the number comes out with it.
  expect_true(all(is.na(cs$alpha_liss[cs$n_liss_items == 1])))
  expect_true(all(!is.na(cs$alpha_liss[cs$n_liss_items > 1])))
  # beliefs_13's seven gd12a attribution items are the weakest set in the
  # table - PC1 explains only 26 % - and that has to be visible.
  expect_lt(cs$alpha_liss[cs$our_variable == "beliefs_13"], 0.6)
  expect_gt(cs$alpha_liss[cs$our_variable == "gedrag_beleid_p1_1"], 0.8)
})


test_that("raking actually matches our marginals, and says what it cost", {
  skip_no_liss()
  skip_if_not(file.exists(here::here("Data", "pilots_analysis.rds")),
              "Data/pilots_analysis.rds ontbreekt")
  ours <- ours_data()
  w <- liss_rake_weights(ours)

  expect_equal(mean(w), 1, tolerance = 1e-8)
  expect_true(all(w >= 0))
  expect_lte(max(w), attr(w, "afkap") * 1.001)
  # The cap is applied INSIDE the raking loop. Applied afterwards it pulled the
  # marginals up to 8 points off target, which is what the next block catches.
  expect_lt(attr(w, "max_afwijking"), 0.005)
  # The effective sample size is what the weighting cost, and it must be
  # reported rather than left for the reader to guess.
  n_eff <- attr(w, "n_effectief")
  expect_lt(n_eff, nrow(liss))
  expect_gt(n_eff, 1000)

  # THE TEST THAT MATTERS: after raking, LISS's weighted marginals reproduce
  # our own observed marginals. Without this the whole toggle is decoration.
  f <- rake_factors(ours, liss)
  for (m in RAKE_MARGINS) {
    target <- prop.table(table(f$ours[[m]][!is.na(f$ours[[m]])]))
    g <- f$liss[[m]]; obs <- !is.na(g)
    got <- vapply(names(target), function(lv)
      sum(w[obs & g == lv]) / sum(w[obs]), numeric(1))
    expect_equal(unname(got), unname(as.numeric(target)), tolerance = 0.005,
                 info = paste("marge", m, "matcht niet"))
  }
})


test_that("drift is tested only where a paired test means something", {
  skip_no_liss()
  fr <- stability_frame()
  dt <- drift_tests(fr)
  rp <- liss_repeats()

  expect_equal(nrow(dt), nrow(rp))
  # The four items whose scale went from seven points to five get no test: a
  # paired comparison of their means would be measuring the format change.
  expect_equal(dt$toetsbaar, rp$scale_changed == "no")
  expect_true(all(is.na(dt$p[!dt$toetsbaar])))
  expect_true(all(!is.na(dt$p[dt$toetsbaar])))
  # "Really moved" needs both bars. At n = 1 685 significance is nearly free,
  # so an item that is significant but trivial must not be flagged.
  expect_equal(dt$betekenisvol[dt$toetsbaar],
               dt$p[dt$toetsbaar] < 0.05 &
                 abs(dt$dz[dt$toetsbaar]) >= DRIFT_DZ_TRIVIAL)
  expect_true(any(dt$p < 0.05 & abs(dt$dz) < DRIFT_DZ_TRIVIAL, na.rm = TRUE))
  # The confidence interval brackets the estimate it belongs to.
  ok <- dt$toetsbaar
  expect_true(all(dt$onder[ok] <= dt$verschil[ok] &
                    dt$verschil[ok] <= dt$boven[ok]))
})


test_that("the 2008 x 2012 retest reproduces the report's numbers", {
  skip_no_liss()
  fr <- stability_frame()
  st <- stability_table(fr)

  expect_equal(attr(fr, "n_linked"), 1693L)
  expect_equal(nrow(st), 7L)
  expect_true(all(st$n > 1600))
  # Exact agreement only exists for the three items whose response scale
  # survived into 2012; the other four cannot have one.
  expect_equal(is.na(st$overeen), st$schaalwissel == "yes")
  # The headline: drift is small and stability is mediocre. Both are stated in
  # the report to two decimals, so both are pinned here.
  expect_equal(st$r[st$item == "ap08a049"], 0.60, tolerance = 0.01)
  expect_equal(st$delta[st$item == "ap08a091"], 0.101, tolerance = 0.005)
  expect_equal(sum(abs(st$delta) < 0.07), 6L)
  # Polychoric lifts the squashed items, which is the whole ceiling argument.
  expect_true(all(st$r_poly >= st$r - 0.01))
  expect_gt(st$r_poly[st$item == "ap08a050"] - st$r[st$item == "ap08a050"], 0.1)
})


test_that("the composite beats every single item", {
  skip_no_liss()
  cp <- stability_composite()
  expect_equal(cp$n_items, 6L)
  expect_equal(cp$r, 0.64, tolerance = 0.01)
  # The claim the report makes, asserted rather than described: aggregating
  # noisy items beats the best of them.
  expect_gt(cp$r, cp$r_items_best)
  expect_gt(cp$r_items_best, cp$r_items_mean)
  expect_gt(cp$alpha_2008, 0.65)
  expect_lt(abs(cp$delta), 0.06)
})


test_that("a long-horizon test with too few cases is marked, not dropped", {
  skip_no_liss()
  lh <- long_horizon()
  expect_true(any(lh$bruikbaar))
  expect_true(any(!lh$bruikbaar))
  # The failing rows are the substance-use ones, and they fail because of the
  # floor in ch25r rather than because of a missing merge.
  expect_true(all(lh$n[!lh$bruikbaar] > 1000))
  expect_true(all(lh$n_positief[!lh$bruikbaar] < LONG_HORIZON_MIN_CASES))
  # `rij` identifies a row on its own; a duplicated label cannot be a factor
  # level and would stop the coefficient plot.
  expect_equal(anyDuplicated(lh$rij), 0L)
  expect_equal(lh$schatting, lh$r)
})


test_that("the policy matrix is keyed and the analyses run on it", {
  skip_no_liss()
  m <- liss_policy_matrix()
  expect_equal(ncol(m), 23L)
  # Keyed against ap08a091, so no item may still lean AGAINST it by more than
  # the threshold. Items inside the band keep the direction they were asked in,
  # which is the point of the threshold: keying on the sign of a near-zero
  # correlation is keying on noise, and it used to split the care block in two.
  anchor <- harmonise(liss$ap08a091, 1, 7)
  r <- apply(m, 2, function(x) stats::cor(x, anchor, use = "complete.obs"))
  expect_true(all(r >= -LISS_KEY_THRESHOLD))
  expect_equal(unname(attr(m, "omgekeerd")[["ap08a091"]]), FALSE)
  # The care items (098-103) are the ones the threshold protects: they sit near
  # zero against the anchor, so none of them may be turned around.
  care <- sprintf("ap08a%03d", 98:103)
  expect_false(any(attr(m, "omgekeerd")[care]))

  q <- liss_scale_quality(m)
  expect_equal(nrow(q), 23L)
  expect_gt(attr(q, "alpha"), 0.75)

  # Bimodality: the coefficient is bounded, and a two-point distribution is
  # more bimodal than a normal one.
  expect_gt(bimodality_coefficient(rep(c(0, 1), 500)),
            bimodality_coefficient(stats::rnorm(1000)))
  expect_true(is.na(bimodality_coefficient(rep(1, 10))))
})


test_that("the stepwise models are fitted on one frame", {
  skip_no_liss()
  md <- liss_model_data()
  fits <- fit_liss_policy_models(md)

  expect_equal(length(fits), length(LISS_POLICY_OUTCOMES))
  # step() compares models by AIC, which is only meaningful when they are
  # fitted on the same rows. The frame is completed once, up front, for that
  # reason - and every model must have used all of it.
  expect_true(all(vapply(fits, function(f) stats::nobs(f) == md$n, logical(1))))
  expect_true(all(vapply(fits, function(f) summary(f)$r.squared > 0.15,
                         logical(1))))
  # No outcome may appear among its own predictors, or among another's.
  for (nm in names(fits)) {
    used <- names(stats::coef(fits[[nm]]))
    expect_false(any(unname(LISS_POLICY_OUTCOMES) %in% used))
  }
})


test_that("the 2012 outcomes are a separate group on their own respondents", {
  skip_no_liss()
  md12 <- liss_model_data_2012()
  fits <- fit_liss_policy_models(md12, LISS_GD12A_OUTCOMES)

  expect_equal(length(fits), 2L)
  # These predict a 2012 answer from 2008 beliefs, so they can only be fitted
  # on the panel members who answered both. Mixing their R-squared in with the
  # 5 151-respondent models would compare two different things.
  expect_lt(md12$n, liss_model_data()$n)
  expect_gt(md12$n, 1000)
  expect_true(all(vapply(fits, function(f) stats::nobs(f) == md12$n, logical(1))))
  # The 2008 counterparts of the outcomes ARE allowed as predictors here - that
  # is the point - but the outcome itself is not.
  for (nm in names(fits))
    expect_false(LISS_GD12A_OUTCOMES[[nm]] %in% names(stats::coef(fits[[nm]])))
})
