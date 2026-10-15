# =============================================================================
# theory_models.R
# -----------------------------------------------------------------------------
# Theory-driven selection of predictors for the nine policy sliders.
#
#   theory_data()      the pooled dataset and the candidate table: which item
#                      may enter which slider's model, with which expected sign
#   fit_ols()          a fast OLS fit: beta, SE, t, residual df
#   select_path()      one run of the selection algorithm in one random order
#   select_stable()    many runs, each on its own seed, and their frequencies
#   best_model()       the final model of the runs that BIC prefers
#
# Sourcing defines; nothing is computed. The report is
# theory_models/theory_models.Rmd; it shares no code with pilot_report/.
# =============================================================================


# ---- The instrument ---------------------------------------------------------
SUBSTANCES <- c(alcohol      = "Alcohol",
                nicotine     = "Nicotine",
                cannabis     = "Cannabis",
                psychedelica = "Psychedelics",
                mdma         = "MDMA",
                cocaine      = "Cocaine / crack",
                speed        = "Speed",
                heroine      = "Heroin",
                pijnstillers = "Painkillers / sleeping pills")
POLICY <- setNames(paste0("beleid_", names(SUBSTANCES)), names(SUBSTANCES))


# ---- Expected signs of the emotions -------------------------------------------
# The sliders run from ban (0) to free sale (100), so a positive coefficient is
# an item that goes with wanting a looser policy.
#
# An emotion about a substance enters only the sliders of that substance, as own
# use does: anger at alcohol says nothing about how heroin should be regulated.
# Soft drugs are cannabis; hard drugs are the substances on list I of the
# Opium Act, taken here to include the psychedelics. No emotion was asked about
# painkillers. Anger and fear about a substance go with wanting it restricted,
# joy with wanting it free.
#
# The emotions about legalisation and about the war on drugs are about policy
# itself, so they enter every slider. They point in opposite directions: anger
# and fear about legalisation go with restriction, anger and fear about the war
# on drugs with liberalisation.
#
# Left out: hope (asked in pilot 1 only), the pilot 1 emotions about current
# drug policy (anger or fear about the status quo can come from either side),
# and "none of these", which is not an emotion.
EMOTION_SLIDERS <- list(alc  = "alcohol",
                        tab  = "nicotine",
                        soft = "cannabis",
                        hard = c("psychedelica", "mdma", "cocaine", "speed", "heroine"),
                        leg  = names(SUBSTANCES),
                        wod  = names(SUBSTANCES))
EMOTION_SIGNS <- c(boos = -1, bang_bezorgd = -1, blij = 1)
EMOTION_FLIPPED <- "wod"


# ---- The dataset and its candidates -----------------------------------------
# Built from the cleaned export alone, as pilot_report_data() in
# pilot_report/R/pilot_report.R does; the two steps repeated from there are the
# dichotomised nicotine use and the dummy-variable adjustment.
theory_data <- function(path, codebook) {
  d <- read.csv(path, encoding = "UTF-8")
  d$pilot2 <- as.integer(d$pilot == 2)

  # Nicotine use is dichotomised as use in the past year against no use in the
  # past year: the slider steps once between those groups rather than moving
  # along the ladder (appendix A of data_analysis_both_pilots.Rmd).
  d$gebruik_nicotine_dichotomized <- as.integer(d$gebruik_nicotine >= 2)

  cb <- as.data.frame(readxl::read_excel(codebook))
  wording <- setNames(sub("^\\[[^]]*\\] ", "", cb$label), cb$variable)

  # Beliefs and behaviour: the expected sign comes from the codebook. A Pro item
  # favours liberalisation, an Anti item opposes it, and a reverse-scored copy
  # (labelled "[omgepoold]") turns the sign round. Every scored copy therefore
  # expects +, but the rule is derived rather than assumed.
  scored <- cb[grepl("_scored$", cb$variable) & cb$richting %in% c("Pro", "Anti") &
                 cb$variable %in% names(d), ]
  sign <- ifelse(scored$richting == "Pro", 1, -1) *
          ifelse(grepl("^\\[omgepoold\\]", scored$label), -1, 1)
  signed <- data.frame(item   = rep(scored$variable, each = length(SUBSTANCES)),
                       slider = names(SUBSTANCES),
                       sign   = rep(sign, each = length(SUBSTANCES)),
                       block  = ifelse(grepl("^beliefs", rep(scored$variable,
                                        each = length(SUBSTANCES))), "beliefs", "behaviour"),
                       # The wording is the original; a reversed item marks
                       # that agreeing with it scores low.
                       row    = rep(paste0(wording[sub("_scored$", "", scored$variable)],
                                           ifelse(grepl("^\\[omgepoold\\]", scored$label),
                                                  " (reversed)", "")),
                                    each = length(SUBSTANCES)))

  # Own use of the slider's own substance, expected +.
  use <- setNames(paste0("gebruik_", names(SUBSTANCES)), names(SUBSTANCES))
  use[["nicotine"]] <- "gebruik_nicotine_dichotomized"
  own <- data.frame(item = unname(use), slider = names(use), sign = 1,
                    block = "own use", row = "own use of this substance")

  emo <- do.call(rbind, lapply(names(EMOTION_SLIDERS), function(target) {
    s <- EMOTION_SIGNS * if (target %in% EMOTION_FLIPPED) -1 else 1
    items <- paste0("emo_", target, "_", names(s))
    general <- length(EMOTION_SLIDERS[[target]]) == length(SUBSTANCES)
    row <- if (general) wording[items] else paste("this substance:", sub("^[^:]*: ", "", wording[items]))
    data.frame(item   = rep(items, each = length(EMOTION_SLIDERS[[target]])),
               slider = EMOTION_SLIDERS[[target]],
               sign   = rep(unname(s), each = length(EMOTION_SLIDERS[[target]])),
               block  = "emotions",
               row    = rep(unname(row), each = length(EMOTION_SLIDERS[[target]])))
  }))
  candidates <- rbind(signed, own, emo)
  candidates <- candidates[candidates$item %in% names(d), ]
  rownames(candidates) <- NULL

  # Dummy-variable adjustment: an item one pilot did not ask is set to zero for
  # that pilot's respondents, and the pilot indicator, which is in every model,
  # absorbs the constant. Such an item is estimated on its own pilot only.
  for (j in unique(candidates$item)) for (p in 1:2)
    if (all(is.na(d[[j]][d$pilot == p]))) d[[j]][d$pilot == p] <- 0

  list(data = d, candidates = candidates, wording = wording)
}


# ---- OLS --------------------------------------------------------------------
# One selection run fits a few hundred models and the report runs eighteen
# thousand, so lm() is too slow; .lm.fit does the same QR decomposition without
# the model frame. A design that is not of full rank (a constant column in a
# bootstrap resample, or an exact duplicate) returns NULL, and the candidate
# that caused it fails.
fit_ols <- function(y, X) {
  q <- .lm.fit(X, y)
  p <- ncol(X)
  if (q$rank < p) return(NULL)
  df <- length(y) - p
  rss <- sum(q$residuals^2)
  se <- sqrt(diag(chol2inv(q$qr[seq_len(p), seq_len(p), drop = FALSE])) * rss / df)
  beta <- setNames(q$coefficients, colnames(X))
  list(beta = beta, t = beta / se, df = df, rss = rss)
}


# ---- One path -----------------------------------------------------------------
# The algorithm as specified: predictors are offered one at a time in random
# order, and a predictor stays only when
#   (a) its coefficient has the sign theory predicts and is significant, tested
#       one-sided because the hypothesis is directional; and
#   (b) it leaves every predictor already in the model intact: none flips sign,
#       none loses one-sided significance, and none changes by more than a share
#       tau of its size. That is the change-in-estimate criterion
#       (Maldonado & Greenland 1993, Am J Epidemiol 138:923), here with
#       tau = 0.25, looser than their 10%, because the belief items are
#       correlated and part of any belief's coefficient is shared with the next.
#
# When (a) holds but (b) fails, the new predictor and the ones it disturbs are
# in conflict, and a coin flip keeps either the old model or the new predictor
# without the disturbed ones. The loser of the flip is not offered again in this
# path; without that rule two items could replace each other for ever.
#
# A candidate that fails (a) is offered again on the next pass, because a
# changed model can reveal it (suppression). The path stops after a full pass
# in which the model did not change: then every member passes, and no outsider
# can join without failing (a) or (b). That is the stable solution of one path.
# It always arrives: the model only shrinks through a swap, and every swap
# makes at least one item tabu, so there can be at most K swaps and K additions
# between them. max_passes is a safety net whose use is recorded.
#
# Every model contains an intercept and the forced columns Z (the pilot dummy).
select_path <- function(y, X, sign, Z = NULL, alpha = 0.05, tau = 0.25,
                        max_passes = 100) {
  base <- cbind(matrix(1, length(y), 1, dimnames = list(NULL, "(Intercept)")), Z)
  fit <- function(set) fit_ols(y, cbind(base, X[, set, drop = FALSE]))
  passes <- function(f, set) all(sign[set] * f$t[set] > qt(1 - alpha, f$df))

  M <- character(0)
  fM <- fit(M)
  tabu <- character(0)
  n_pass <- 0
  converged <- FALSE
  while (n_pass < max_passes) {
    n_pass <- n_pass + 1
    changed <- FALSE
    pool <- setdiff(colnames(X), c(M, tabu))
    for (x in pool[sample.int(length(pool))]) {
      if (x %in% c(M, tabu)) next
      set <- c(M, x)
      f <- fit(set)
      if (is.null(f) || !passes(f, x)) next

      moved <- abs(f$beta[M] - fM$beta[M]) > tau * abs(fM$beta[M])
      failed <- !(sign[M] * f$t[M] > qt(1 - alpha, f$df))
      disturbed <- M[moved | failed]
      if (length(disturbed) == 0) {
        M <- set; fM <- f; changed <- TRUE
        next
      }

      if (runif(1) < 0.5) {
        tabu <- c(tabu, x)
        next
      }
      swap <- setdiff(set, disturbed)
      f2 <- fit(swap)
      if (!is.null(f2) && passes(f2, swap)) {
        M <- swap; fM <- f2; tabu <- c(tabu, disturbed); changed <- TRUE
      } else {
        tabu <- c(tabu, x)
      }
    }
    if (!changed) { converged <- TRUE; break }
  }
  list(set = sort(M), passes = n_pass, converged = converged)
}


# ---- Many paths -----------------------------------------------------------------
# One path is replicable through its seed but arbitrary: which items survive
# depends on the order they were offered in, and stepwise selection is unstable
# under small changes in the data (Harrell 2015, Regression Modeling Strategies,
# section 4.3; Heinze, Wallisch & Dunkler 2018, Biom J 60:431). The answer is
# therefore taken over R paths. Path r sets the seed SEED + r and, when
# `bootstrap`, draws a resample of the respondents before its order, so the
# inclusion frequency of an item reflects both the order of entry and sampling
# variability: the bootstrap inclusion frequency Heinze et al. recommend, and
# the stability selection of Meinshausen & Buehlmann (2010, JRSS B 72:417).
# Without `bootstrap`, the default and what the report uses, every path sees the
# full data and only the order varies: the paths are then a search that collects
# the models the theory rules admit, and best_model() chooses among them.
select_stable <- function(y, X, sign, Z = NULL, R = 1000, seed = 1,
                          bootstrap = FALSE, ...) {
  n <- length(y)
  paths <- lapply(seq_len(R), function(r) {
    set.seed(seed + r)
    rows <- if (bootstrap) sample.int(n, n, replace = TRUE) else seq_len(n)
    select_path(y[rows], X[rows, , drop = FALSE], sign,
                if (!is.null(Z)) Z[rows, , drop = FALSE], ...)
  })
  chosen <- vapply(paths, function(p) colnames(X) %in% p$set,
                   logical(ncol(X)))
  sets <- vapply(paths, function(p) paste(p$set, collapse = " + "), character(1))
  list(freq      = setNames(rowMeans(matrix(chosen, ncol(X))), colnames(X)),
       sets      = sets,
       passes    = vapply(paths, `[[`, numeric(1), "passes"),
       converged = vapply(paths, `[[`, logical(1), "converged"),
       paths     = paths)
}


# ---- The best of the final models -------------------------------------------
# Every final model of a path meets the theory rules, but the paths end in many
# different ones, and no frequency cut-off picks one of them without being
# arbitrary. Among the admissible models the one with the lowest BIC is taken:
# BIC trades fit against size with a penalty that grows with n (Schwarz 1978,
# Ann Stat 6:461), so it favours the smaller of two models that fit about as
# well, and among a set of candidates that contains the true model it selects
# it with probability going to one. AIC aims at prediction instead and favours
# larger models (Burnham & Anderson 2004, Sociol Methods Res 33:261); it is
# returned alongside as a check on how much the criterion matters.
#
# Both are computed from the residual sum of squares, n log(RSS/n) + k penalty,
# which differs from BIC(lm()) by a constant that is the same for every model
# on the same rows. A tie is broken by the share of paths ending in the model.
#
# `sets` are the final models of the paths as " + "-joined strings; the empty
# string is the model with the forced columns only.
best_model <- function(sets, y, X, Z = NULL) {
  base <- cbind(matrix(1, length(y), 1, dimnames = list(NULL, "(Intercept)")), Z)
  n <- length(y)
  share <- table(sets) / length(sets)
  out <- do.call(rbind, Map(function(k, sh) {
    items <- if (k == "") character(0) else strsplit(k, " + ", fixed = TRUE)[[1]]
    f <- fit_ols(y, cbind(base, X[, items, drop = FALSE]))
    p <- ncol(base) + length(items)
    data.frame(set = k, k = length(items), share = sh,
               bic = n * log(f$rss / n) + p * log(n),
               aic = n * log(f$rss / n) + 2 * p)
  }, names(share), as.numeric(share)))
  out <- out[order(out$bic, -out$share), ]
  rownames(out) <- NULL
  out
}
