# =============================================================================
# liss_stability.R
# -----------------------------------------------------------------------------
# Stability and drift of Dutch drug-policy items, 2008 -> 2012, and what a 2008
# answer still predicts in 2025 and 2026.
#
# WHY THIS EXISTS AS ITS OWN ANALYSIS. It is the only place in this project
# where an attitude item is measured twice on the same person, so it is the only
# place a reliability figure can be produced at all. Our two pilots are
# cross-sections of different people; LISS asked seven of its 2008 drug-policy
# questions again in February 2012, and 1 693 panel members answered both.
#
# It also puts a number on the objection that hangs over the whole comparison
# report - that 2008 is too long ago to compare our 2026 instrument against.
# Four years of real time moved six of the seven items by less than 0.07 on a
# 0-1 scale. That is a measurement, not a reassurance.
#
# THE SCALE CHANGE IS NOT A NUISANCE, IT IS A SECOND FINDING. Three items kept
# their five-point scale in 2012 and four were re-fielded on five points having
# been seven. The second group is a within-LISS instance of exactly the problem
# this project has when it puts our 0-100 sliders beside LISS's agreement
# scales: same people, same words, different response format. Everything below
# that can be split on that flag, is.
# =============================================================================

library(here)

source(here("R", "liss_data.R"))       # liss, liss12, liss25, liss26, liss_link
source(here("R", "liss_crosswalk.R"))  # liss_repeats(), harmonise()


# -----------------------------------------------------------------------------
# stability_frame()
# -----------------------------------------------------------------------------
# The two waves side by side for the seven repeated items, one row per panel
# member present in both. Columns are suffixed `_08` and `_12` and are already
# on 0-1, so nothing downstream has to remember which item was seven-point.
stability_frame <- function(repeats = liss_repeats()) {
  m <- liss_link(liss[c("nomem_encr", repeats$ap08a_variable,
                        "ap08a001", "ap08a105", "ap08a108",
                        "opleiding4", "geslacht")],
                 liss12[c("nomem_encr", repeats$gd12a_variable)])

  out <- data.frame(nomem_encr = m$nomem_encr)
  for (i in seq_len(nrow(repeats))) {
    item <- repeats$ap08a_variable[i]
    out[[paste0(item, "_08")]] <- harmonise(m[[item]], 1, repeats$ap08a_max[i])
    out[[paste0(item, "_12")]] <- harmonise(m[[repeats$gd12a_variable[i]]],
                                            1, repeats$gd12a_max[i])
    # The raw codes are kept for the three items whose scale did not change,
    # because a transition table has to be in categories, not in a rescale.
    if (repeats$scale_changed[i] == "no") {
      out[[paste0(item, "_08_ruw")]] <- as.numeric(m[[item]])
      out[[paste0(item, "_12_ruw")]] <- as.numeric(m[[repeats$gd12a_variable[i]]])
    }
  }
  # Involvement, as the 2022 secondary analysis of this dataset defined it:
  # how often someone talked about drug policy plus how closely they followed
  # the news about it. Reused rather than reinvented so the two analyses of the
  # same dataset are answering with the same variable.
  out$betrokkenheid <- as.numeric(m$ap08a105) + as.numeric(m$ap08a108)
  out$leeftijd      <- as.numeric(m$ap08a001)
  out$opleiding4    <- m$opleiding4
  out$geslacht      <- m$geslacht
  attr(out, "n_linked") <- nrow(out)
  out
}


# -----------------------------------------------------------------------------
# stability_table()
# -----------------------------------------------------------------------------
# One row per item: where it sat in each wave, how far it moved, and how well
# the 2008 answer predicts the 2012 one.
#
# THREE CORRELATIONS, not one, because they answer different questions.
#   r          Pearson on the rescaled answers - what a reader means by "how
#              stable is this item as scored".
#   r_poly     polychoric - the same correlation with the effect of skewed
#              marginals taken out. Three of these items sit above 0.8 on a 0-1
#              scale, where a Pearson correlation is squeezed by the ceiling
#              rather than by the respondents changing their minds. The gap
#              between the two columns is the answer to "is this item unstable,
#              or merely squashed?", and that difference decides whether our
#              instrument should drop such items or widen their scale.
#   overeen    exact agreement, category for category. Only defined for the
#              three items whose response scale survived into 2012.
stability_table <- function(frame = stability_frame(), repeats = liss_repeats()) {
  rows <- lapply(seq_len(nrow(repeats)), function(i) {
    item <- repeats$ap08a_variable[i]
    a <- frame[[paste0(item, "_08")]]
    b <- frame[[paste0(item, "_12")]]
    ok <- !is.na(a) & !is.na(b)

    poly <- NA_real_
    if (requireNamespace("psych", quietly = TRUE)) {
      # polychoric() wants integer categories starting at 1, not the rescale.
      ai <- round(a[ok] * (repeats$ap08a_max[i] - 1)) + 1
      bi <- round(b[ok] * (repeats$gd12a_max[i] - 1)) + 1
      poly <- tryCatch(
        suppressWarnings(psych::polychoric(cbind(ai, bi))$rho[1, 2]),
        error = function(e) NA_real_)
    }

    agree <- NA_real_
    if (repeats$scale_changed[i] == "no") {
      ra <- frame[[paste0(item, "_08_ruw")]]
      rb <- frame[[paste0(item, "_12_ruw")]]
      k  <- !is.na(ra) & !is.na(rb)
      agree <- mean(ra[k] == rb[k])
    }

    data.frame(
      item        = item,
      label_nl    = repeats$label_nl[i],
      schaalwissel = repeats$scale_changed[i],
      richting    = repeats$richting[i],
      in_somscore = repeats$composite_role[i] != "excluded",
      n           = sum(ok),
      m_2008      = mean(a[ok]),
      m_2012      = mean(b[ok]),
      delta       = mean(b[ok]) - mean(a[ok]),
      sd_2008     = stats::sd(a[ok]),
      r           = stats::cor(a[ok], b[ok]),
      r_poly      = poly,
      overeen     = agree,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# drift_tests()
# -----------------------------------------------------------------------------
# Is the 2008 -> 2012 movement statistically distinguishable from zero, and is
# it large enough to care about? Two different questions, and at n = 1 685 they
# have different answers: a shift of 0.01 on a 0-1 scale is significant and
# means nothing.
#
# So both are reported - a paired t-test with a confidence interval on the mean
# difference, and Cohen's dz, which is the effect size for a paired design. An
# item counts as having really moved only if it clears both bars.
#
# THE FOUR RESCALED ITEMS GET NO TEST. Their response scale went from seven
# points to five between the waves, so a paired comparison of their means is
# measuring the format change as much as the respondents. Testing them anyway
# would be exactly the error this report warns about everywhere else, so they
# come back with NA and the chart draws them as untestable rather than as null
# results.
DRIFT_DZ_TRIVIAL <- 0.10

drift_tests <- function(frame = stability_frame(), repeats = liss_repeats()) {
  rows <- lapply(seq_len(nrow(repeats)), function(i) {
    item <- repeats$ap08a_variable[i]
    testable <- repeats$scale_changed[i] == "no"
    a <- frame[[paste0(item, "_08")]]
    b <- frame[[paste0(item, "_12")]]
    ok <- !is.na(a) & !is.na(b)

    out <- data.frame(item = item, toetsbaar = testable, n = sum(ok),
                      verschil = NA_real_, onder = NA_real_, boven = NA_real_,
                      p = NA_real_, dz = NA_real_, betekenisvol = NA,
                      stringsAsFactors = FALSE)
    if (!testable || sum(ok) < 3) return(out)

    d  <- b[ok] - a[ok]
    tt <- stats::t.test(d)
    out$verschil <- unname(tt$estimate)
    out$onder <- tt$conf.int[1]; out$boven <- tt$conf.int[2]
    out$p  <- tt$p.value
    out$dz <- unname(tt$estimate) / stats::sd(d)
    out$betekenisvol <- out$p < 0.05 && abs(out$dz) >= DRIFT_DZ_TRIVIAL
    out
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# stability_composite()
# -----------------------------------------------------------------------------
# The six keyed items as one pro-liberalisation score, retested.
#
# NOT SHOWN IN THE REPORT, AND DELIBERATELY SO. A six-item mean retests better
# than any of its members, but that is mostly a length effect: Spearman-Brown
# predicts it from the mean inter-item correlation alone, whether or not the
# items are any good. A LISS proposal is judged on marginal value per minute of
# panel time, so "our items are better together" argues for the wrong thing -
# they are better together because there are more of them. What informs which
# items to propose is the PER-ITEM retest table above, and that is what the
# report shows.
#
# It stays here because who_changed() needs a single per-respondent change
# score, and a composite is a less noisy one than any single item.
#
# Items keyed `anti` are reversed before averaging, so high always means more
# permissive. `ap08a051` is excluded: it has the weakest loading of the seven and
# is not about how strict policy should be - both camps support drug education.
stability_composite <- function(frame = stability_frame(), repeats = liss_repeats()) {
  keyed <- repeats[repeats$composite_role != "excluded", ]
  side <- function(suffix) {
    m <- vapply(seq_len(nrow(keyed)), function(i) {
      v <- frame[[paste0(keyed$ap08a_variable[i], suffix)]]
      if (keyed$composite_role[i] == "anti") 1 - v else v
    }, numeric(nrow(frame)))
    colnames(m) <- keyed$ap08a_variable
    m
  }
  A <- side("_08"); B <- side("_12")
  ca <- rowMeans(A, na.rm = TRUE); cb <- rowMeans(B, na.rm = TRUE)
  ok <- !is.na(ca) & !is.na(cb)

  # psych::alpha() prints a note about category counts on continuous input. The
  # input here is rescaled to 0-1 on purpose, so the note is about the rescale
  # and not about the data; it is suppressed rather than left to appear halfway
  # through a knitted table.
  alpha <- function(x) {
    if (!requireNamespace("psych", quietly = TRUE)) return(NA_real_)
    suppressMessages(suppressWarnings(
      psych::alpha(x, warnings = FALSE)$total$raw_alpha))
  }
  per_item <- vapply(seq_len(ncol(A)), function(j) {
    k <- !is.na(A[, j]) & !is.na(B[, j]); stats::cor(A[k, j], B[k, j])
  }, numeric(1))

  list(
    n            = sum(ok),
    n_items      = nrow(keyed),
    items        = keyed$ap08a_variable,
    r            = stats::cor(ca[ok], cb[ok]),
    r_items_mean = mean(per_item),
    r_items_best = max(per_item),
    alpha_2008   = alpha(A),
    alpha_2012   = alpha(B),
    m_2008       = mean(ca[ok]),
    m_2012       = mean(cb[ok]),
    delta        = mean(cb[ok]) - mean(ca[ok]),
    score_2008   = ca,
    score_2012   = cb
  )
}


# -----------------------------------------------------------------------------
# who_changed()
# -----------------------------------------------------------------------------
# Does change concentrate in the uninvolved? The literature this project builds
# on says involvement makes attitudes both more extreme and more entrenched, so
# absolute change on the composite should fall as involvement rises. Modelled on
# the composite rather than a single item, because a single item's change is
# mostly its own noise - which is the finding two functions up.
who_changed <- function(frame = stability_frame(),
                        composite = stability_composite(frame)) {
  d <- data.frame(
    verandering   = abs(composite$score_2012 - composite$score_2008),
    betrokkenheid = frame$betrokkenheid,
    leeftijd      = frame$leeftijd,
    opleiding4    = frame$opleiding4,
    geslacht      = as.numeric(frame$geslacht)
  )
  d <- d[stats::complete.cases(d), ]
  fit <- stats::lm(verandering ~ betrokkenheid + leeftijd + opleiding4 + geslacht,
                   data = d)
  ci <- stats::confint(fit)
  out <- data.frame(
    term     = rownames(ci),
    schatting = stats::coef(fit),
    onder    = ci[, 1],
    boven    = ci[, 2],
    stringsAsFactors = FALSE
  )
  out <- out[out$term != "(Intercept)", ]
  attr(out, "n") <- nrow(d)
  attr(out, "r2") <- summary(fit)$r.squared
  out
}


# -----------------------------------------------------------------------------
# long_horizon()
# -----------------------------------------------------------------------------
# What a 2008 drug-policy answer still predicts in 2025 and 2026. There is no
# other place in this project where an attitude item gets an external criterion
# measured nearly two decades later.
#
# ONE OF THESE TESTS FAILS, AND IT IS REPORTED AS A ROW RATHER THAN LEFT OUT.
# Past-month soft-drug use in 2025 is at the floor - 2.8 % of the whole wave -
# so among the people linked back to 2008 there are barely a dozen users and the
# correlation means nothing. The row carries `bruikbaar = FALSE` and the report
# draws it greyed out with its n, because a test that could not be run is more
# informative than a gap the reader has to notice.
LONG_HORIZON_MIN_CASES <- 50

long_horizon <- function() {
  base <- liss[c("nomem_encr", "ap08a049", "ap08a082", "ap08a091", "ap08a092",
                 "ap08a093")]
  for (v in c("ap08a049")) base[[v]] <- harmonise(base[[v]], 1, 5)
  for (v in c("ap08a082", "ap08a091", "ap08a092", "ap08a093"))
    base[[v]] <- harmonise(base[[v]], 1, 7)

  pol <- liss_link(base, liss26[c("nomem_encr", "cv26r101_num", "cv26r012")])
  use <- liss_link(base, liss25[c("nomem_encr", "ch25r160", "ch25r133")])
  use$softdrugs <- as.numeric(use$ch25r160) > 1

  row <- function(pred, uitkomst, data, label, uitkomst_label, minimum = NULL) {
    x <- data[[pred]]; y <- data[[uitkomst]]
    ok <- !is.na(x) & !is.na(y)
    n_pos <- if (is.logical(y)) sum(y[ok]) else NA_integer_
    bruikbaar <- is.na(n_pos) || n_pos >= LONG_HORIZON_MIN_CASES
    ct <- if (sum(ok) > 3) stats::cor.test(x[ok], as.numeric(y[ok])) else NULL
    data.frame(
      voorspeller = pred, label = label,
      uitkomst = uitkomst_label,
      n = sum(ok), n_positief = n_pos,
      r = if (is.null(ct)) NA_real_ else unname(ct$estimate),
      onder = if (is.null(ct)) NA_real_ else ct$conf.int[1],
      boven = if (is.null(ct)) NA_real_ else ct$conf.int[2],
      bruikbaar = bruikbaar,
      stringsAsFactors = FALSE
    )
  }

  out <- rbind(
    row("ap08a082", "cv26r101_num", pol, "straffen enorm verhogen",
        "links-rechts 2026"),
    row("ap08a049", "cv26r101_num", pol, "cannabis in coffeeshops",
        "links-rechts 2026"),
    row("ap08a091", "cv26r101_num", pol, "drugsgebruik zou legaal moeten zijn",
        "links-rechts 2026"),
    row("ap08a093", "cv26r101_num", pol, "burgers vrij in hun keuze",
        "links-rechts 2026"),
    row("ap08a091", "softdrugs", use, "drugsgebruik zou legaal moeten zijn",
        "softdrugsgebruik 2025"),
    row("ap08a049", "softdrugs", use, "cannabis in coffeeshops",
        "softdrugsgebruik 2025")
  )
  # Two predictors are each tested against two outcomes, so the predictor alone
  # does not identify a row. The plot needs one label per row and a factor
  # cannot carry a duplicated level.
  out$rij <- paste0(out$label, " (2008)  →  ", out$uitkomst)
  # plot_coefficients() draws whatever is in `schatting` with `onder`/`boven`
  # around it. Here the estimate is a correlation; the alias keeps the two
  # coefficient plots in this report on one function instead of two.
  out$schatting <- out$r
  out
}


# -----------------------------------------------------------------------------
# attrition_check()
# -----------------------------------------------------------------------------
# The long-horizon results are computed on whoever was still in the panel
# seventeen years later, which is a survivor group and could be an odd one. This
# is the check that lets a reader weigh them, and it is two numbers rather than
# a figure because the difference turns out to be small.
attrition_check <- function() {
  in_25 <- liss$nomem_encr %in% liss25$nomem_encr
  in_12 <- liss$nomem_encr %in% liss12$nomem_encr
  summarise <- function(keep, label) data.frame(
    groep = label, n = sum(keep),
    leeftijd_2008 = mean(as.numeric(liss$ap08a001)[keep], na.rm = TRUE),
    aandeel_hbo_wo = mean(liss$opleiding4[keep] %in% c("hbo", "wo"), na.rm = TRUE),
    aandeel_vrouw = mean(as.numeric(liss$geslacht)[keep] == 2, na.rm = TRUE),
    pro_legalisering = mean(harmonise(liss$ap08a091, 1, 7)[keep], na.rm = TRUE),
    stringsAsFactors = FALSE
  )
  rbind(
    summarise(rep(TRUE, nrow(liss)), "heel ap08a (2008)"),
    summarise(in_12, "ook in gd12a (2012)"),
    summarise(in_25, "ook in ch25r (2025)")
  )
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  fr <- stability_frame()
  st <- stability_table(fr)
  cat("Gekoppelde panelleden 2008 x 2012:", attr(fr, "n_linked"), "\n\n")
  print(format(st[c("item", "schaalwissel", "n", "m_2008", "m_2012", "delta",
                    "sd_2008", "r", "r_poly", "overeen")], digits = 2),
        row.names = FALSE)

  cp <- stability_composite(fr)
  cat("\nSomscore van", cp$n_items, "items (n =", cp$n, ")\n")
  cat(sprintf("  hertest r        %.2f   (beste los item %.2f, gemiddeld %.2f)\n",
              cp$r, cp$r_items_best, cp$r_items_mean))
  cat(sprintf("  alpha            %.2f (2008)  %.2f (2012)\n",
              cp$alpha_2008, cp$alpha_2012))
  cat(sprintf("  drift            %+.3f\n", cp$delta))

  cat("\nWie verandert (uitkomst: |verandering| op de somscore)\n")
  wc <- who_changed(fr, cp)
  print(format(wc, digits = 2), row.names = FALSE)
  cat("  n =", attr(wc, "n"), " R2 =", round(attr(wc, "r2"), 3), "\n")

  cat("\nLange horizon\n")
  print(format(long_horizon(), digits = 2), row.names = FALSE)

  cat("\nUitval\n")
  print(format(attrition_check(), digits = 3), row.names = FALSE)
}
