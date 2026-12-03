# =============================================================================
# middle_convergence.R
# -----------------------------------------------------------------------------
# Tests the "convergence to the middle" proto-theory on the two pilots.
#
# THE THEORY. People start from one of four naive or moral positions, two for
# criminalisation and two for legalisation. As they get more involved in the
# drug-regulation debate they move from either side towards the middle: strict
# regulation, "sale without profit". Three predictions:
#
#   P1  inverted V   agreement with beliefs_18 ("Sommige mensen gebruiken
#                    harddrugs zonder nadelige gevolgen", the knowledge marker)
#                    peaks at the middle of the policy slider. Pilot 1 only.
#   P2  item 18 goes with involvement. Pilot 1 only.
#   P3  convergence  more involvement, smaller distance to the middle, from BOTH
#                    sides: the spread of positions narrows like a funnel.
#                    Needs no item 18, so both pilots pooled.
#
# Everything here is exploratory: small n, several predictions, no correction
# for multiple testing. It is a rehearsal for the preregistered test on the
# main sample.
#
# RUNNING IT
#   Rscript middle_convergence/R/middle_convergence.R  - prints the results
#   source(...)                                        - defines; computes nothing
#
# The report is middle_convergence/middle_convergence.Rmd. Like theory_models/
# and pilot_report/ it stands on its own: it reads only the pooled export, and
# borrows from the shared R/ nothing but constants and the anchor reader.
# =============================================================================

library(here)

## ---- EDITABLE DECISIONS -----------------------------------------------------
# Fixed before any result was looked at.
MID <- 50                 # the middle: "verkoop zonder winst" (asserted below)
P1_MIN_ABOVE <- 20        # P1 is tested on a drug only if at least this many
                          #   pilot-1 respondents sit above MID: an inverted V
                          #   needs a right arm to estimate
TAUS <- c(.10, .25, .50, .75, .90)   # quantiles of the funnel test
BOOT_R <- 2000            # cluster-bootstrap resamples per quantile
SEED <- 20260928

CSV   <- here("Data", "export", "pilots_joined.csv")
QSF   <- here("qsf", "pilot2_2026-08-25.qsf")   # speaks for both pilots; see
                                                 #   the note in R/joined_data.R
CACHE <- here("middle_convergence", "cache", "middle_convergence.rds")
TWOLINES <- here("middle_convergence", "R", "twolines.R")
## -----------------------------------------------------------------------------

suppressMessages({
  source(here("R", "survey_plot_functions.R"))    # read_slider_anchors()
  source(here("R", "descriptives_interactive.R")) # SUBSTANCE_COLUMNS,
                                                  #   LEGAL_/ILLICIT_SUBSTANCES,
                                                  #   USE_NEVER
})
# The authors' own quartile split, the one involvement_bins("authors") in
# R/involvement.R calls. That file is not sourced: it computes on load.
source(here("involvement_polarization", "helper_functions", "split_involvement.R"))

POLICY <- setNames(paste0("beleid_", names(SUBSTANCE_COLUMNS)),
                   names(SUBSTANCE_COLUMNS))
INVOLVEMENT <- c(mean = "betrokkenheid_mean", omgeving = "betrokkenheid_1",
                 kennis = "betrokkenheid_2", stemkeuze = "betrokkenheid_3")


# ---- The middle and the band -------------------------------------------------
# The slider has seven equally spaced anchors from "verbod" (0) to "vrije
# verkoop" (100). MID must sit on "verkoop zonder winst"; if the instrument is
# ever reworded, this fails rather than moving the middle silently.
#
# The sensitivity band runs one anchor step either side of the middle, from
# "verbod, behalve op medicijnen" to "verkoop met winst, zonder reclame": the
# whole regulated range counts as the middle, and distance starts outside it.
ANCHORS <- read_slider_anchors(QSF, "beleid_voorkeur")
stopifnot(ANCHORS$label[ANCHORS$pos == MID] == "verkoop zonder winst")
BAND <- diff(ANCHORS$pos)[1]


# ---- Distance to the middle --------------------------------------------------
# The distance is computed per person x drug and only then averaged. Averaging
# the raw sliders first would make someone at "verbod" for heroin and "vrije
# verkoop" for cannabis look moderate (mean 50) while being maximally far from
# the middle on both (distance 50); the tests pin this down.
mid_distance <- function(x, mid = MID, band = 0) pmax(abs(x - mid) - band, 0)

# The two arms of an interrupted regression at xc: `lo` carries the slope left
# of the break, `hi` the slope right of it (Simonsohn, 2018). The break is fixed
# at the middle by the theory, not estimated; the estimated break is the
# robustness check.
hinge <- function(x, xc = MID) cbind(lo = pmin(x, xc), hi = pmax(x, xc))


# ---- The data ----------------------------------------------------------------
# One row per person. `extremity` is the mean distance to the middle over the
# drugs answered; `differentia` the SD of a person's nine positions.
mc_data <- function(csv = CSV) {
  d <- read.csv(csv, encoding = "UTF-8")
  pol <- as.matrix(d[POLICY])
  use <- as.matrix(d[paste0("gebruik_", ILLICIT_SUBSTANCES)])
  data.frame(
    id = d$ResponseId, wave = factor(d$pilot),
    d[c(POLICY, INVOLVEMENT, "beliefs_18_scored")],
    # ever used any illicit substance; painkillers are in neither group, as in
    # substance_ladder_group()
    illicit_ever = rowSums(use > USE_NEVER, na.rm = TRUE) > 0 &
                   rowSums(!is.na(use)) > 0,
    extremity      = rowMeans(mid_distance(pol), na.rm = TRUE),
    extremity_band = rowMeans(mid_distance(pol, band = BAND), na.rm = TRUE),
    differentia    = apply(pol, 1, sd, na.rm = TRUE),
    check.names = FALSE)
}

# Person x drug. Rows with no answer on the slider are dropped here, so every
# model below counts only real answers.
mc_long <- function(mc, drugs = names(POLICY)) {
  long <- do.call(rbind, lapply(drugs, function(dr) data.frame(
    id = mc$id, wave = mc$wave, drug = dr, policy = mc[[POLICY[[dr]]]],
    mc[c(INVOLVEMENT, "beliefs_18_scored")], check.names = FALSE)))
  long$drug <- factor(long$drug, levels = drugs)
  long$dist <- mid_distance(long$policy)
  long$dist_band <- mid_distance(long$policy, band = BAND)
  long[!is.na(long$policy), ]
}


# ---- Step 0: what the data allow ---------------------------------------------
# Item 18 was asked in pilot 1 only; everything that uses it is a pilot-1
# analysis. P1 needs a right arm on each drug it is tested on, so the drugs are
# chosen by count, never by name.
mc_checks <- function(mc) {
  p2 <- mc$wave == "2"
  stopifnot(all(is.na(mc$beliefs_18_scored[p2])),
            all(!is.na(mc$beliefs_18_scored[!p2])))
  inv <- as.matrix(mc[INVOLVEMENT])
  stopifnot(min(inv, na.rm = TRUE) >= 0, max(inv, na.rm = TRUE) <= 100)
  p1 <- mc[!p2, ]
  sides <- data.frame(
    drug  = names(POLICY),
    below = vapply(POLICY, function(v) sum(p1[[v]] < MID, na.rm = TRUE), 1L),
    at    = vapply(POLICY, function(v) sum(p1[[v]] == MID, na.rm = TRUE), 1L),
    above = vapply(POLICY, function(v) sum(p1[[v]] > MID, na.rm = TRUE), 1L),
    row.names = NULL)
  sides$p1_eligible <- sides$above >= P1_MIN_ABOVE
  list(sides = sides,
       eligible = sides$drug[sides$p1_eligible],
       n_wave = table(mc$wave),
       involvement_range = apply(inv, 2, range, na.rm = TRUE))
}


# ---- P1: the inverted V --------------------------------------------------------
# One two-line regression per eligible drug, fitted jointly as a stacked model:
# drug-specific intercepts and slopes, so each drug's estimates equal its own
# regression, with a covariance clustered by person because every person
# appears once per drug. The joint test is the average of the per-drug slopes,
# a linear contrast on that covariance (the stacked-model approach of Mize,
# Doan & Long, 2019, for comparing and combining estimates across models).
# This pools estimates, never positions.
p1_stacked <- function(long, y = "beliefs_18_scored") {
  long <- long[!is.na(long[[y]]), ]
  long$drug <- droplevels(factor(long$drug))
  fit <- lm(as.formula(paste(y, "~ 0 + drug + drug:hinge(policy)")), data = long)
  V <- sandwich::vcovCL(fit, cluster = long$id, type = "HC1")
  b <- coef(fit)
  slope <- grep(":hinge", names(b))
  drug <- sub("^drug(.*):hinge.*$", "\\1", names(b)[slope])
  side <- sub("^.*\\)", "", names(b)[slope])
  se <- sqrt(diag(V)[slope])
  per_drug <- data.frame(drug, side, estimate = unname(b[slope]), se = unname(se),
                         n = as.vector(table(long$drug)[drug]))
  joint <- do.call(rbind, lapply(c("lo", "hi"), function(s) {
    w <- setNames(numeric(length(b)), names(b))
    w[slope[side == s]] <- 1 / sum(side == s)
    data.frame(side = s, estimate = sum(w * b),
               se = sqrt(drop(t(w) %*% V %*% w)),
               n = length(unique(long$id)))
  }))
  add_z <- function(t) within(t, {
    lower <- estimate - qnorm(.975) * se
    upper <- estimate + qnorm(.975) * se
    p <- 2 * pnorm(-abs(estimate / se))
  })
  list(per_drug = add_z(per_drug), joint = add_z(joint))
}

# The per-drug two-line fits on a grid, and their average: the lines of all
# eligible drugs overlaid in one panel. Averaging fitted lines is averaging
# their coefficients, so the "Average" line has exactly the joint slopes of
# p1_stacked(); it averages estimates, never a person's positions.
p1_fitted <- function(long, y = "beliefs_18_scored", grid = 0:100) {
  long <- long[!is.na(long[[y]]), ]
  fits <- lapply(split(long, droplevels(factor(long$drug))), function(d)
    predict(lm(as.formula(paste(y, "~ hinge(policy)")), d),
            data.frame(policy = grid)))
  rbind(do.call(rbind, lapply(names(fits), function(dr)
          data.frame(drug = dr, policy = grid, fit = fits[[dr]]))),
        data.frame(drug = "Average", policy = grid, fit = rowMeans(do.call(cbind, fits))))
}

# Simonsohn's (2018) two-lines test with the break estimated from the data by
# the "Robin Hood" algorithm, run from his published code (v0.52). That code
# clears its environment and attach()es its data, so it lives in an environment
# of its own and is never sourced into the caller's.
twolines_env <- function() {
  if (!file.exists(TWOLINES))
    stop("twolines.R is missing. Download it from ",
         "http://webstimate.org/twolines/twolines.R into ", dirname(TWOLINES))
  env <- new.env()
  suppressMessages(sys.source(TWOLINES, envir = env))
  env
}

p1_twolines <- function(long, drugs, y = "beliefs_18_scored") {
  tl <- twolines_env()
  do.call(rbind, lapply(drugs, function(dr) {
    d <- long[long$drug == dr & !is.na(long[[y]]), c("policy", y)]
    names(d) <- c("policy", "y")
    r <- tl$twolines(y ~ policy, graph = 0, data = d)
    while ("d" %in% search()) detach("d")
    data.frame(drug = dr, break_at = unname(r$xc), b1 = r$b1, p1 = r$p1,
               b2 = r$b2, p2 = r$p2, u_sig = r$u.sig, n = nrow(d))
  }))
}


# ---- P2: item 18 and involvement ---------------------------------------------
# Spearman, because item 18 is a 7-point item and the sliders pile up at their
# ends. cor.test() gives no interval for rho; the Fisher-z interval with the
# Bonett & Wright (2000) standard error does.
spearman_ci <- function(x, y) {
  ok <- complete.cases(x, y)
  r <- cor(x[ok], y[ok], method = "spearman")
  n <- sum(ok)
  se <- sqrt((1 + r^2 / 2) / (n - 3))
  ci <- tanh(atanh(r) + c(-1, 1) * qnorm(.975) * se)
  p <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman", exact = FALSE)$p.value)
  data.frame(estimate = r, lower = ci[1], upper = ci[2], p = p, n = n)
}


# ---- P3: convergence -----------------------------------------------------------
# Distance model: person x drug, a random intercept per person, drug and wave
# fixed. Involvement is standardised, so the slope is slider points per SD.
distance_fit <- function(long, involvement = "betrokkenheid_mean", dist = "dist") {
  long$inv_z <- as.vector(scale(long[[involvement]]))
  long$y <- long[[dist]]
  f <- if (nlevels(droplevels(long$wave)) > 1) y ~ inv_z + drug + wave + (1 | id)
       else y ~ inv_z + drug + (1 | id)
  fit <- lmerTest::lmer(f, data = long)
  s <- summary(fit)$coefficients["inv_z", ]
  ci <- s[["Estimate"]] + c(-1, 1) * qt(.975, s[["df"]]) * s[["Std. Error"]]
  data.frame(estimate = s[["Estimate"]], lower = ci[1], upper = ci[2],
             p = s[["Pr(>|t|)"]], n = length(unique(long$id)))
}

# Funnel test. Quantile regression of the SIGNED position (Koenker & Bassett,
# 1978): if the spread narrows as involvement rises, the low quantiles rise and
# the high ones fall. This tests both sides at once without splitting people
# into "left" and "right" of the middle - a split on the outcome that would
# build regression to the middle into the result. The test is two-sided, so it
# would equally show the opposite, a spread that widens with involvement.
#
# The sliders are answered in whole points and tie heavily at 0, 50 and 100, so
# rq() warns that the solution "may be nonunique": the check function is flat
# over a small interval of slopes. That is expected with discrete outcomes
# (Koenker, 2005, sec. 2.2) and is silenced.
#
# Standard errors come from the cluster bootstrap for quantile regression
# (Hagemann, 2017; quantreg's bsmethod = "cluster"), since each person answers
# for several drugs.
funnel_fit <- function(long, taus = TAUS, R = BOOT_R, seed = SEED,
                       involvement = "involvement") {
  long$inv_z <- as.vector(scale(long[[involvement]]))
  f <- if (nlevels(factor(long$drug)) > 1) policy ~ inv_z + drug else policy ~ inv_z
  do.call(rbind, lapply(taus, function(tau) {
    set.seed(seed)
    fit <- suppressWarnings(quantreg::rq(f, tau = tau, data = long))
    s <- summary(fit, se = "boot", bsmethod = "cluster",
                 cluster = long$id, R = R)$coefficients["inv_z", ]
    data.frame(tau = tau, estimate = s[[1]], se = s[[2]],
               lower = s[[1]] - qnorm(.975) * s[[2]],
               upper = s[[1]] + qnorm(.975) * s[[2]],
               p = 2 * pnorm(-abs(s[[1]] / s[[2]])),
               n = length(unique(long$id)))
  }))
}


# ---- Everything, cached --------------------------------------------------------
# The funnel bootstrap is the slow part. The whole result is cached, keyed to the
# data, this file and the settings, following remode_stability_cache.rds: a knit
# never re-runs the bootstrap, and any change to what goes in recomputes it.
mc_results <- function(cache = CACHE) {
  key <- paste(c(tools::md5sum(c(CSV, TWOLINES, here("middle_convergence", "R",
                                                     "middle_convergence.R"))),
                 MID, P1_MIN_ABOVE, TAUS, BOOT_R, SEED), collapse = "|")
  if (file.exists(cache)) {
    old <- readRDS(cache)
    if (identical(old$key, key)) return(old)
  }

  mc <- mc_data()
  checks <- mc_checks(mc)
  long <- mc_long(mc)
  six <- ILLICIT_SUBSTANCES
  p1_long <- long[long$wave == "1" & long$drug %in% checks$eligible, ]
  p1_six <- p1_long[p1_long$drug %in% six, ]
  p1 <- mc[mc$wave == "1", ]

  inv_rows <- function(fun) do.call(rbind, lapply(names(INVOLVEMENT), function(k)
    cbind(involvement = k, fun(INVOLVEMENT[[k]]))))

  res <- list(
    key = key, mc = mc, checks = checks,
    p1 = p1_stacked(p1_long),
    p1_six = p1_stacked(p1_six),
    p1_twolines = p1_twolines(p1_long, checks$eligible),
    p2 = inv_rows(function(v) spearman_ci(p1$beliefs_18_scored, p1[[v]])),
    p2_confound = {
      fit <- lm(beliefs_18_scored ~ scale(betrokkenheid_mean) + illicit_ever, p1)
      ci <- confint(fit)
      data.frame(term = c("betrokkenheid_mean (per SD)", "illicit_ever"),
                 estimate = coef(fit)[2:3], lower = ci[2:3, 1], upper = ci[2:3, 2],
                 p = summary(fit)$coefficients[2:3, 4], n = nobs(fit),
                 row.names = NULL)
    },
    p3_distance = rbind(
      cbind(variant = "9 drugs", inv_rows(function(v) distance_fit(long, v))),
      cbind(variant = "6 illicit drugs", involvement = "mean",
            distance_fit(long[long$drug %in% six, ])),
      cbind(variant = "band", involvement = "mean",
            distance_fit(long, dist = "dist_band"))),
    p3_funnel = funnel_fit(transform(long, involvement = betrokkenheid_mean)),
    p3_funnel_six = funnel_fit(transform(long[long$drug %in% six, ],
                                         involvement = betrokkenheid_mean)),
    differentia = {
      fit <- lm(differentia ~ scale(betrokkenheid_mean) + wave, mc)
      ci <- confint(fit)[2, ]
      data.frame(estimate = coef(fit)[[2]], lower = ci[[1]], upper = ci[[2]],
                 p = summary(fit)$coefficients[2, 4], n = nobs(fit))
    })

  dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
  saveRDS(res, cache)
  res
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))
if (RUN_STANDALONE) {
  MC <- mc_results()
  print(MC$checks)
  for (k in c("p1", "p1_twolines", "p2", "p2_confound", "p3_distance",
              "p3_funnel", "p3_funnel_six", "differentia")) {
    cat("\n----", k, "\n"); print(MC[[k]])
  }
}
