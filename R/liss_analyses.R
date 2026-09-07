# =============================================================================
# liss_analyses.R
# -----------------------------------------------------------------------------
# The analyses our own reports run, re-run on LISS: correlation structure,
# dimensionality, scale quality, involvement against polarisation, and stepwise
# models of policy preference.
#
# THE POINT IS NOT TO DESCRIBE LISS. It is to ask whether the structure our
# instrument produces in 241 non-probability respondents also appears in 5 568
# probability-sampled ones. Where it does, the structure is a property of the
# attitude domain rather than of our samples. Where it does not, the difference
# is the finding.
#
# Everything here is deliberately the same analysis as its counterpart in the
# pilot reports - two components, alpha and item-rest, a bimodality coefficient
# by involvement, hybrid stepwise selection - so that the two sets of results
# can be laid beside each other without an argument about method.
# =============================================================================

library(here)

source(here("R", "liss_data.R"))
source(here("R", "liss_crosswalk.R"))


# -----------------------------------------------------------------------------
# liss_policy_matrix()
# -----------------------------------------------------------------------------
# The 23 drugsbeleid items on 0-1, keyed so that high means more permissive.
#
# Keyed against ap08a091 ("Drugsgebruik zou legaal moeten zijn"), the same
# anchor the comparison section uses, so a loading or an item-rest correlation
# means the same thing in both places. The anchor keys itself, which is
# harmless, and the flips are returned so a table can show them.
#
# THE THRESHOLD IS THE POINT. A plain `if (r < 0) flip` keys on the sign of a
# correlation that, for the care items, is a hair either side of zero: whether
# "politicians spend too little on treating drug users" gets flipped is then
# decided by noise. The consequence is visible - reversed care items
# anti-correlate with unreversed ones, and the block that should sit together in
# the correlation matrix splits in two. So an item is only turned around when it
# leans against the anchor by a margin. Items inside the band have no direction
# relative to the anchor and are left exactly as they were asked.
LISS_KEY_THRESHOLD <- 0.10

liss_policy_matrix <- function(data = liss, items = LISS_BLOCKS$drugsbeleid,
                               threshold = LISS_KEY_THRESHOLD) {
  anchor <- harmonise(data$ap08a091, 1, 7)
  flipped <- logical(length(items))
  m <- vapply(seq_along(items), function(i) {
    x <- harmonise(data[[items[i]]], 1, 7)
    ok <- !is.na(x) & !is.na(anchor)
    if (stats::cor(x[ok], anchor[ok]) < -threshold) {
      flipped[i] <<- TRUE; 1 - x
    } else x
  }, numeric(nrow(data)))
  colnames(m) <- items
  attr(m, "omgekeerd") <- stats::setNames(flipped, items)
  attr(m, "drempel") <- threshold
  m
}


# -----------------------------------------------------------------------------
# liss_scale_quality()
# -----------------------------------------------------------------------------
# Alpha and item-rest for a LISS pro-liberalisation scale over the same 23
# items. The counterpart of sections/item_scale.Rmd, and the number to hold
# against our own belief scale.
liss_scale_quality <- function(m = liss_policy_matrix()) {
  if (!requireNamespace("psych", quietly = TRUE)) return(NULL)
  a <- suppressMessages(suppressWarnings(psych::alpha(m, warnings = FALSE)))
  out <- data.frame(
    item      = rownames(a$item.stats),
    omgekeerd = unname(attr(m, "omgekeerd")[rownames(a$item.stats)]),
    r_rest    = a$item.stats$r.drop,
    gemiddelde = a$item.stats$mean,
    sd        = a$item.stats$sd,
    alpha_zonder = a$alpha.drop$raw_alpha,
    stringsAsFactors = FALSE
  )
  attr(out, "alpha") <- a$total$raw_alpha
  attr(out, "n_items") <- ncol(m)
  out[order(-out$r_rest), ]
}


# -----------------------------------------------------------------------------
# bimodality_coefficient()
# -----------------------------------------------------------------------------
# Sarle's BC. Above 5/9 = 0.555 the distribution is more bimodal than a uniform
# one; that threshold is the convention the involvement-polarisation literature
# this project builds on uses, so it is the one drawn on the chart.
bimodality_coefficient <- function(x) {
  x <- stats::na.omit(as.numeric(x))
  n <- length(x)
  if (n < 4) return(NA_real_)
  m <- mean(x); s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(NA_real_)
  g <- sum((x - m)^3) / (n * s^3)
  k <- sum((x - m)^4) / (n * s^4) - 3
  (g^2 + 1) / (k + 3 * (n - 1)^2 / ((n - 2) * (n - 3)))
}


# -----------------------------------------------------------------------------
# liss_involvement()
# -----------------------------------------------------------------------------
# Does involvement go with polarised attitudes? The prediction from the
# hierarchical Ising / cusp line of work is that it should: attention pushes an
# attitude towards one pole or the other, so high-involvement respondents should
# show more bimodal distributions than low-involvement ones.
#
# Involvement is ap08a105 (talked about drug policy) + ap08a108 (followed the
# news about it), the definition the 2022 secondary analysis of this same
# dataset used. Reused rather than reinvented, so that the two analyses are
# answering with the same variable and their conclusions can be compared.
liss_involvement <- function(data = liss, m = liss_policy_matrix(data),
                             items = c("ap08a091", "ap08a093", "ap08a062",
                                       "ap08a049", "ap08a082", "ap08a090")) {
  bet <- as.numeric(data$ap08a105) + as.numeric(data$ap08a108)
  # Thirds rather than the >7 / >9 / >11 cut-offs of the earlier analysis: those
  # were chosen on this data and the groups they make are very unequal.
  q <- stats::quantile(bet, c(1/3, 2/3), na.rm = TRUE)
  groep <- cut(bet, c(-Inf, q, Inf),
               labels = c("laag", "midden", "hoog"))

  rows <- lapply(items, function(v) {
    x <- if (v %in% colnames(m)) m[, v] else harmonise(data[[v]], 1, 7)
    do.call(rbind, lapply(levels(groep), function(g) data.frame(
      item = v, betrokkenheid = g,
      n = sum(!is.na(x[groep == g & !is.na(groep)])),
      bc = bimodality_coefficient(x[groep == g & !is.na(groep)]),
      extremiteit = mean(abs(x[groep == g & !is.na(groep)] - 0.5), na.rm = TRUE),
      stringsAsFactors = FALSE)))
  })
  out <- do.call(rbind, rows)
  attr(out, "r_extremiteit") <- {
    extreem <- rowMeans(abs(m - 0.5), na.rm = TRUE)
    ok <- !is.na(extreem) & !is.na(bet)
    stats::cor(bet[ok], extreem[ok])
  }
  attr(out, "grenzen") <- q
  out
}


# -----------------------------------------------------------------------------
# liss_policy_models()
# -----------------------------------------------------------------------------
# The counterpart of R/linear_models.R: which variables predict a policy
# preference, with the predictor set chosen by hybrid stepwise selection.
#
# Outcomes are the four items that are about the regime for a substance rather
# than about policy in general, which is the closest LISS gets to our nine
# sliders. Predictors are the belief block, the demographics and the Schwartz
# values - the last being LISS's own construct and the reason they are carried
# in the data layer at all.
#
# step() needs one fixed model frame or it compares models fitted on different
# numbers of rows, so the frame is completed once, up front, and its n is
# reported with the models.
LISS_POLICY_OUTCOMES <- c(
  cannabis_verkoop = "ap08a049",
  alcohol_verbod   = "ap08a061",
  cannabis_verbod  = "ap08a062",
  harddrugs_verbod = "ap08a063",
  legaal_2008      = "ap08a091"
)

# The two 2012 outcomes. They are a DIFFERENT WAVE, so a model of them on 2008
# predictors is fitted on the 1 693 panel members who answered both, and is
# reported as its own group with its own n. Mixing them into the ap08a models'
# 5 151 would compare an R-squared from 5 000 people with one from 1 600 as
# though they were the same quantity.
#
# It is also a different question: these predict an attitude four years LATER
# from the beliefs held in 2008, which is a small predictive-validity result
# rather than a cross-sectional one.
LISS_GD12A_OUTCOMES <- c(
  cannabis_verkoop_2012 = "gd12a001",
  legaal_2012           = "gd12a006"
)

liss_model_data <- function(data = liss, outcomes = unname(LISS_POLICY_OUTCOMES)) {
  beliefs  <- setdiff(LISS_BLOCKS$drugsbeleid, outcomes)
  values   <- LISS_BLOCKS$waarden
  demo     <- c("ap08a001", "geslacht", "oplcat", "sted")
  five_pt  <- intersect(outcomes, liss_var("ap08a", c(49, 50, 61, 62, 63)))

  d <- data.frame(lapply(c(outcomes, beliefs, values, demo), function(v) {
    x <- as.numeric(data[[v]])
    if (v %in% five_pt) harmonise(x, 1, 5) else
      if (v %in% c(outcomes, beliefs)) harmonise(x, 1, 7) else x
  }))
  names(d) <- c(outcomes, beliefs, values, demo)
  d <- d[stats::complete.cases(d), ]
  list(frame = d, outcomes = outcomes,
       predictors = c(beliefs, values, demo), n = nrow(d))
}

# Same predictors, 2012 outcomes, on the linked respondents.
liss_model_data_2012 <- function(data = liss, data12 = liss12,
                                 outcomes = unname(LISS_GD12A_OUTCOMES)) {
  beliefs <- LISS_BLOCKS$drugsbeleid
  values  <- LISS_BLOCKS$waarden
  demo    <- c("ap08a001", "geslacht", "oplcat", "sted")
  m <- liss_link(data[c("nomem_encr", beliefs, values, demo)],
                 data12[c("nomem_encr", outcomes)])

  d <- data.frame(lapply(c(outcomes, beliefs, values, demo), function(v) {
    x <- as.numeric(m[[v]])
    if (v %in% outcomes) harmonise(x, 1, 5) else
      if (v %in% beliefs) harmonise(x, 1, 7) else x
  }))
  names(d) <- c(outcomes, beliefs, values, demo)
  d <- d[stats::complete.cases(d), ]
  list(frame = d, outcomes = outcomes,
       predictors = c(beliefs, values, demo), n = nrow(d))
}

fit_liss_policy_models <- function(md = liss_model_data(),
                                   labels = LISS_POLICY_OUTCOMES) {
  labels <- labels[labels %in% md$outcomes]
  lapply(stats::setNames(names(labels), names(labels)), function(nm) {
    y <- labels[[nm]]
    f <- stats::as.formula(paste(y, "~", paste(md$predictors, collapse = " + ")))
    stats::step(stats::lm(f, data = md$frame), direction = "both", trace = 0)
  })
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  m <- liss_policy_matrix()
  cat("Beleidsmatrix:", ncol(m), "items, omgekeerd:",
      sum(attr(m, "omgekeerd")), "\n\n")

  q <- liss_scale_quality(m)
  cat("Schaalkwaliteit: alpha =", round(attr(q, "alpha"), 3), "over",
      attr(q, "n_items"), "items\n")
  print(format(head(q, 6), digits = 2), row.names = FALSE)
  cat("... zwakste:\n")
  print(format(utils::tail(q, 3), digits = 2), row.names = FALSE)

  iv <- liss_involvement()
  cat("\nBetrokkenheid x bimodaliteit (grenzen",
      paste(round(attr(iv, "grenzen"), 1), collapse = " / "), ")\n")
  print(format(iv, digits = 3), row.names = FALSE)
  cat("correlatie betrokkenheid met extremiteit:",
      round(attr(iv, "r_extremiteit"), 3), "\n")

  md <- liss_model_data()
  cat("\nRegressies op n =", md$n, "met", length(md$predictors),
      "kandidaat-voorspellers\n")
  fits <- fit_liss_policy_models(md)
  for (nm in names(fits))
    cat(sprintf("  %-18s R2 = %.3f, %d voorspellers behouden\n", nm,
                summary(fits[[nm]])$r.squared,
                length(stats::coef(fits[[nm]])) - 1))
}
