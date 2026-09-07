# =============================================================================
# liss_comparison.R
# -----------------------------------------------------------------------------
# Our two pilots against the LISS probability panel, on the constructs that pair.
#
# WHAT CAN AND CANNOT BE ASKED HERE. Nobody answered both questionnaires, so the
# usual convergent-validity test - correlate an item with its twin inside one
# respondent - does not exist. Three things do:
#
#   1 marginal comparison   does the same construct get the same answer
#                           distribution in a probability sample?
#   2 structural replication does the same PAIR of constructs relate to each
#                           other the same way in both datasets? This is the
#                           stronger of the two, because it survives any
#                           difference in level between the samples.
#   3 known groups          do age, education, urbanicity and vote sort people
#                           the same way in both?
#
# Only 1 is affected by our samples being young and highly educated, and that is
# what the post-stratification below is for.
#
# NO EQUATING AND NO IRT LINKING. Different samples, different years, no anchor
# persons: a formal link between our sliders and LISS's agreement scales would
# be a claim the data cannot support. Everything here is a comparison of two
# separately estimated quantities, and the report says which is which.
# =============================================================================

library(here)

source(here("R", "liss_data.R"))
source(here("R", "liss_crosswalk.R"))


# -----------------------------------------------------------------------------
# Our side
# -----------------------------------------------------------------------------
# The pooled pilot dataset, read from the file the joined layer writes rather
# than by sourcing that layer. joined_data.R snapshots and wipes the global
# environment to build both pilots in one session; sourcing it from inside a
# report that is already holding LISS objects would take them with it.
ours_data <- function() {
  rds <- here("Data", "pilots_analysis.rds")
  if (!file.exists(rds))
    stop("Data/pilots_analysis.rds ontbreekt. Draai eerst: Rscript R/joined_data.R",
         call. = FALSE)
  readRDS(rds)
}

# Our response formats, by block. Written out rather than read from the .qsf
# because this file needs only the endpoints, and because a comparison that got
# them wrong would be silently off by a constant.
OURS_SCALES <- list(
  c(pattern = "^beliefs_|^gedrag_beleid", min = 1, max = 7),
  c(pattern = "^beleid_|^betrokkenheid_", min = 0, max = 100),
  c(pattern = "^gebruik_",                min = 0, max = 3)
)

ours_range <- function(variable) {
  for (s in OURS_SCALES)
    if (grepl(s[["pattern"]], variable))
      return(c(min = as.numeric(s[["min"]]), max = as.numeric(s[["max"]])))
  NULL
}

# LISS's response format, READ FROM THE DATA rather than listed here. ap08a
# mixes five-point items (012-063) with seven-point ones (064-109) and gd12a is
# five-point throughout; a hand-kept list of which is which was fine when the
# crosswalk named five LISS items and is a liability now that it names fifty.
liss_item_max <- function(v, data) {
  labs <- attr(data[[v]], "labels")
  if (is.null(labs)) return(7)
  max(as.numeric(labs))
}


# -----------------------------------------------------------------------------
# Post-stratification by raking
# -----------------------------------------------------------------------------
# Our pilots are young, urban and highly educated; LISS runs from 16 to 95 with
# a median of 47. Comparing raw marginals therefore measures two things at once
# - the instrument and the sample - and the toggle in the report exists to
# separate them.
#
# RAKING, NOT CELL WEIGHTING. Age x education x politics x city is 6*3*2*3 = 108
# cells for 241 respondents; most would be empty and the few that were not would
# carry enormous weights. Iterative proportional fitting matches the four
# MARGINAL distributions instead, which is the standard answer and needs no
# package.
#
# MISSINGNESS IS HANDLED PER MARGIN, AND IT MATTERS. `opleiding` was asked only
# in pilot 2, so 121 of our 241 have no value, while LISS has one for everyone.
# "Unknown" therefore cannot be a category to match on - matching it would
# require weighting LISS's zero unknowns up to half the sample. Instead each
# margin's target is computed over OUR respondents who answered it, and a LISS
# respondent missing that variable keeps weight 1 on that margin. That is a
# missing-at-random assumption within each margin, and the report states it
# rather than burying it here.
RAKE_MARGINS <- c("leeftijd", "opleiding", "politiek", "stad")

rake_factors <- function(ours, data) {
  list(
    ours = list(
      leeftijd  = as.character(ours_ageband(ours)),
      opleiding = as.character(ours_opleiding3(ours)),
      politiek  = as.character(ours$politics),
      stad      = as.character(ours_stad2(ours))
    ),
    liss = list(
      leeftijd  = as.character(as.numeric(data$lftdcat)),
      opleiding = as.character(liss_opleiding3(data$opleiding4)),
      politiek  = as.character(data$politics),
      stad      = as.character(data$stad2)
    )
  )
}

#
# THE CAP GOES INSIDE THE LOOP, and finding that out is what the test was for.
# Trimming a converged solution afterwards pulls the marginals straight back
# off target - by up to 8 percentage points on age here - so the weights no
# longer do the one thing they exist to do. Capping on every iteration instead
# lets the remaining iterations re-fit around the cap, and the result is the
# closest match achievable under it.
#
# The cap costs nothing here and buys precision. Inside the loop it does not
# distort the fit - IPF simply redistributes onto other members of the same cell
# - so the marginals still match exactly, and a TIGHTER cap gives a HIGHER
# effective sample size: 5 leaves n_eff at about 1 750 where no cap at all
# leaves it at 1 560. The residual is measured anyway, in `max_afwijking`,
# because a future margin with a genuinely unreachable cell would show up there
# instead of silently.
liss_rake_weights <- function(ours = ours_data(), data = liss,
                              margins = RAKE_MARGINS, trim = 5,
                              iterations = 200, tol = 1e-7) {
  f <- rake_factors(ours, data)
  w <- rep(1, nrow(data))

  targets <- lapply(margins, function(m) {
    g <- f$ours[[m]]
    prop.table(table(g[!is.na(g)]))
  })
  names(targets) <- margins

  for (it in seq_len(iterations)) {
    before <- w
    for (m in margins) {
      g   <- f$liss[[m]]
      obs <- !is.na(g)
      tot <- sum(w[obs])
      if (!tot) next
      for (lv in names(targets[[m]])) {
        sel <- obs & g == lv
        # A level our sample has and LISS does not would need an infinite
        # weight; a level LISS has and we do not gets zero, which is correct -
        # we have nothing to say about how that group would answer our
        # questionnaire.
        cur <- sum(w[sel]) / tot
        if (!sum(sel) || cur == 0) next
        w[sel] <- w[sel] * as.numeric(targets[[m]][lv]) / cur
      }
    }
    # Trimming stops a handful of respondents in a thin cell from carrying the
    # whole weighted estimate; renormalising keeps a weighted mean on the same
    # scale as an unweighted one.
    w <- pmin(w, trim * mean(w))
    w <- w / mean(w)
    if (max(abs(w - before)) < tol) break
  }

  # How far off the marginals still are, per level, after the cap.
  gaps <- unlist(lapply(margins, function(m) {
    g <- f$liss[[m]]; obs <- !is.na(g)
    vapply(names(targets[[m]]), function(lv)
      abs(sum(w[obs & g == lv]) / sum(w[obs]) - as.numeric(targets[[m]][lv])),
      numeric(1))
  }))
  attr(w, "n_effectief")   <- sum(w)^2 / sum(w^2)
  attr(w, "iteraties")     <- it
  attr(w, "marges")        <- margins
  attr(w, "max_afwijking") <- max(gaps)
  attr(w, "afkap")         <- trim
  w
}

weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  sum(x[ok] * w[ok]) / sum(w[ok])
}

weighted_cor <- function(x, y, w) {
  ok <- !is.na(x) & !is.na(y) & !is.na(w) & w > 0
  if (sum(ok) < 3) return(NA_real_)
  x <- x[ok]; y <- y[ok]; w <- w[ok]
  mx <- sum(w * x) / sum(w); my <- sum(w * y) / sum(w)
  cov <- sum(w * (x - mx) * (y - my)) / sum(w)
  cov / sqrt(sum(w * (x - mx)^2) / sum(w) * sum(w * (y - my)^2) / sum(w))
}


# -----------------------------------------------------------------------------
# Keying
# -----------------------------------------------------------------------------
# Our item is turned so that high means more permissive, against our own
# pro-liberalisation score. The LISS side is then turned to match OUR item via
# the crosswalk's `relation` column, and finally flipped with our item if ours
# was flipped. That composes correctly and, unlike keying both sides against
# their own anchors, it does not quietly re-derive a direction the crosswalk
# already states.
ours_pro_score <- function(ours) {
  rowMeans(ours[c("beleid_cannabis", "beleid_psychedelica", "beleid_mdma",
                  "beleid_cocaine", "beleid_speed", "beleid_heroine")],
           na.rm = TRUE) / 100
}

# The threshold: an item is only turned around when it leans against the anchor
# by a margin, because keying on the sign of a near-zero correlation is keying
# on noise.
LISS_KEY_BAND <- 0.10

key_to <- function(x, anchor, threshold = LISS_KEY_BAND) {
  ok <- !is.na(x) & !is.na(anchor)
  if (sum(ok) < 3 || stats::sd(x[ok]) == 0)
    return(list(x = x, flipped = FALSE, r = NA_real_))
  r <- stats::cor(x[ok], anchor[ok])
  if (r < -threshold) list(x = 1 - x, flipped = TRUE, r = r)
  else list(x = x, flipped = FALSE, r = r)
}


# -----------------------------------------------------------------------------
# comparison_sets()
# -----------------------------------------------------------------------------
# One row per (our item x LISS study): our mean, the LISS composite's raw mean
# and its raked mean, all on 0-1, plus the composite's alpha.
#
# `component_of` and `different_object` sets are excluded, as before. A
# conceptual link is not two measurements of one quantity, and putting their
# means side by side would invite a comparison the pairing does not support.
# Own-use items are excluded separately: our window is the past year and LISS's
# the past month, so they are shown in their own block with both windows named.
comparison_sets <- function(ours = ours_data(), data = liss, data12 = liss12,
                            sets = liss_sets(),
                            pairs = liss_pairs(),
                            weights = NULL) {
  s <- sets[sets$liss_study %in% c("ap08a", "gd12a") &
              sets$our_block %in% c("beleid", "beliefs", "betrokkenheid",
                                    "gedrag"), ]
  if (!nrow(s)) return(NULL)
  if (is.null(weights)) weights <- liss_rake_weights(ours, data)
  ours_anchor <- ours_pro_score(ours)

  rows <- lapply(seq_len(nrow(s)), function(i) {
    ov    <- s$our_variable[i]
    study <- s$liss_study[i]
    src   <- if (study == "gd12a") data12 else data
    # gd12a respondents are a different, smaller set of people; the raking
    # weights are estimated on ap08a and do not apply to them.
    w     <- if (study == "gd12a") rep(1, nrow(src)) else weights

    if (ov %in% names(DERIVED_OUR_VARIABLES)) {
      x <- ours_anchor; flip_ours <- FALSE; r_ours <- 1
    } else {
      rng <- ours_range(ov)
      if (is.null(rng) || !ov %in% names(ours)) return(NULL)
      k <- key_to(harmonise(ours[[ov]], rng[["min"]], rng[["max"]]), ours_anchor)
      x <- k$x; flip_ours <- k$flipped; r_ours <- k$r
    }

    members <- liss_set_members(ov, study, pairs)
    Y <- vapply(seq_len(nrow(members)), function(j) {
      v  <- members$liss_variable[j]
      y  <- harmonise(src[[v]], 1, liss_item_max(v, src))
      if (members$relation[j] == "reversed") 1 - y else y
    }, numeric(nrow(src)))
    colnames(Y) <- members$liss_variable
    y <- rowMeans(Y, na.rm = TRUE)
    y[is.nan(y)] <- NA_real_
    if (flip_ours) y <- 1 - y

    # The composite's own internal consistency. A set that does not hang
    # together is a weak counterpart, and averaging it hides that unless the
    # number is printed.
    alpha <- NA_real_
    if (ncol(Y) > 1 && requireNamespace("psych", quietly = TRUE))
      alpha <- suppressMessages(suppressWarnings(
        psych::alpha(Y, warnings = FALSE, check.keys = FALSE)$total$raw_alpha))

    data.frame(
      our_variable = ov, our_block = s$our_block[i], liss_study = study,
      tier = s$tier[i], n_liss_items = s$n_items[i],
      liss_items = s$liss_items[i], liss_kort = s$liss_kort[i],
      liss_text_nl = s$liss_text_nl[i],
      omgekeerd_ons = flip_ours, r_anker_ons = r_ours, alpha_liss = alpha,
      n_ons = sum(!is.na(x)), n_liss = sum(!is.na(y)),
      ons = mean(x, na.rm = TRUE),
      liss_ruw = mean(y, na.rm = TRUE),
      liss_gewogen = weighted_mean(y, w),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$verschil_ruw     <- out$ons - out$liss_ruw
  out$verschil_gewogen <- out$ons - out$liss_gewogen
  out[order(-abs(out$verschil_ruw)), ]
}


# -----------------------------------------------------------------------------
# structural_replication()
# -----------------------------------------------------------------------------
# The stronger test. For every pair of comparable constructs, the correlation
# between them in our data and the correlation between their LISS composites. If
# the two agree, the constructs relate to each other the same way in both
# samples, whatever the level difference between them.
#
# ap08a only: a correlation needs both constructs measured on the same people,
# and mixing a 2008 composite with a 2012 one would silently restrict every pair
# to the 1 693 who answered both.
structural_replication <- function(ours = ours_data(), data = liss,
                                   sets = NULL, pairs = liss_pairs(),
                                   weights = NULL, weighted = FALSE) {
  if (is.null(sets)) sets <- liss_sets()
  s <- sets[sets$liss_study == "ap08a" &
              sets$our_block %in% c("beleid", "beliefs", "betrokkenheid",
                                    "gedrag"), ]
  if (is.null(s) || nrow(s) < 2) return(NULL)
  if (is.null(weights)) weights <- liss_rake_weights(ours, data)
  ours_anchor <- ours_pro_score(ours)

  # THE FLIP IS DECIDED ONCE, FROM THE RAW ITEM. Deciding it a second time from
  # the already-keyed vector always answers "no" - it has just been turned the
  # right way round - so the LISS composite was left pointing the other way and
  # every pair involving an anti-worded item came out at r = -0.5 or worse.
  # That is what this two-step exists to prevent.
  flips <- vapply(s$our_variable, function(v) {
    if (v %in% names(DERIVED_OUR_VARIABLES)) return(FALSE)
    rng <- ours_range(v)
    key_to(harmonise(ours[[v]], rng[["min"]], rng[["max"]]), ours_anchor)$flipped
  }, logical(1))

  ours_vec <- function(v) {
    if (v %in% names(DERIVED_OUR_VARIABLES)) return(ours_anchor)
    rng <- ours_range(v)
    x <- harmonise(ours[[v]], rng[["min"]], rng[["max"]])
    if (flips[[v]]) 1 - x else x
  }
  liss_vec <- function(v) {
    members <- liss_set_members(v, "ap08a", pairs)
    Y <- vapply(seq_len(nrow(members)), function(j) {
      nm <- members$liss_variable[j]
      y  <- harmonise(data[[nm]], 1, liss_item_max(nm, data))
      if (members$relation[j] == "reversed") 1 - y else y
    }, numeric(nrow(data)))
    out <- rowMeans(Y, na.rm = TRUE); out[is.nan(out)] <- NA_real_
    if (flips[[v]]) 1 - out else out
  }

  O <- sapply(s$our_variable, ours_vec)
  L <- sapply(s$our_variable, liss_vec)

  care <- character(0)
  dim <- tryCatch(dimensionality(data), error = function(e) NULL)
  if (!is.null(dim)) care <- dim$item[abs(dim$RC2) > abs(dim$RC1)]

  combos <- utils::combn(nrow(s), 2)
  out <- data.frame(
    ons_a = s$our_variable[combos[1, ]], ons_b = s$our_variable[combos[2, ]],
    liss_a = s$liss_items[combos[1, ]],  liss_b = s$liss_items[combos[2, ]],
    r_ons = apply(combos, 2, function(k)
      stats::cor(O[, k[1]], O[, k[2]], use = "pairwise.complete.obs")),
    r_liss = apply(combos, 2, function(k)
      if (weighted) weighted_cor(L[, k[1]], L[, k[2]], weights)
      else stats::cor(L[, k[1]], L[, k[2]], use = "pairwise.complete.obs")),
    stringsAsFactors = FALSE
  )
  # Which sets sit on the CARE dimension rather than the repression-tolerance
  # one, decided by the LISS items' own loadings. Marking the pairs that involve
  # one is what turns the scatter from a cloud into a mechanism.
  in_care <- vapply(s$our_variable, function(v)
    any(strsplit(s$liss_items[s$our_variable == v][1], ",")[[1]] %in% care),
    logical(1))
  out$zorgpaar <- in_care[out$ons_a] | in_care[out$ons_b]
  out$verschil <- out$r_ons - out$r_liss
  out
}


# -----------------------------------------------------------------------------
# known_groups()
# -----------------------------------------------------------------------------
# Does the same kind of person come out more permissive in both datasets? The
# outcome is each dataset's own general pro-liberalisation measure: for LISS
# ap08a091, for us the mean of the six illegal-drug sliders. They are different
# questions, so what is compared is the SHAPE of the gradient across groups, not
# the height of it - which is why each series is centred on its own mean.
known_groups <- function(ours = ours_data(), data = liss) {
  ours$.score <- ours_pro_score(ours)
  liss_score <- harmonise(data$ap08a091, 1, 7)

  band_label <- c("2" = "18-24", "3" = "25-34", "4" = "35-44", "5" = "45-54",
                  "6" = "55-64", "7" = "65+")
  grab <- function(groep, ons_g, liss_g) {
    lv <- intersect(unique(stats::na.omit(as.character(ons_g))),
                    unique(stats::na.omit(as.character(liss_g))))
    if (!length(lv)) return(NULL)
    do.call(rbind, lapply(lv, function(l) data.frame(
      groep = groep, niveau = l,
      n_ons  = sum(as.character(ons_g) == l, na.rm = TRUE),
      n_liss = sum(as.character(liss_g) == l, na.rm = TRUE),
      ons  = mean(ours$.score[as.character(ons_g) == l], na.rm = TRUE),
      liss = mean(liss_score[as.character(liss_g) == l], na.rm = TRUE),
      stringsAsFactors = FALSE)))
  }
  # Each grouping is centred on the mean of the respondents who HAVE that
  # grouping variable, not on the pooled mean. `opleiding` was asked only in
  # pilot 2, which is also the less permissive of the two pilots; centring its
  # levels on the pooled mean would push every education group below zero and
  # read as an education effect that is really a pilot effect.
  centre <- function(groep, ons_g, liss_g) {
    d <- grab(groep, ons_g, liss_g)
    if (is.null(d)) return(NULL)
    d$ons_gecentreerd  <- d$ons  - mean(ours$.score[!is.na(ons_g)], na.rm = TRUE)
    d$liss_gecentreerd <- d$liss - mean(liss_score[!is.na(liss_g)], na.rm = TRUE)
    d
  }

  rbind(
    centre("leeftijd", band_label[as.character(ours_ageband(ours))],
           band_label[as.character(as.numeric(data$lftdcat))]),
    centre("opleiding", as.character(ours_opleiding3(ours)),
           as.character(liss_opleiding3(data$opleiding4))),
    centre("stad", as.character(ours_stad2(ours)), as.character(data$stad2)),
    centre("politiek", as.character(ours$politics), as.character(data$politics))
  )
}

# Our age bands, read off the answer LABELS rather than a code that changed
# between the pilots. Ours starts at 18-24 and splits 65-74 from 75+; LISS
# starts at 15-24 and stops at 65+, so the two agree on six bands once our top
# two are merged.
ours_ageband <- function(ours) {
  lab <- as.character(ours$leeftijd)
  band <- rep(NA_real_, length(lab))
  band[grepl("^18",  lab)] <- 2; band[grepl("^25", lab)] <- 3
  band[grepl("^35",  lab)] <- 4; band[grepl("^45", lab)] <- 5
  band[grepl("^55",  lab)] <- 6; band[grepl("^65|^75", lab)] <- 7
  band
}

# Education, on the three levels the two instruments actually agree on. NOT
# four: LISS separates hbo from wo, our question puts "hbo/wo-bachelor" in one
# option, so a wo bachelor is indistinguishable from an hbo bachelor on our
# side. Asked only in pilot 2, so half the pooled sample is NA here.
ours_opleiding3 <- function(ours) {
  lab <- as.character(ours$opleiding)
  out <- rep(NA_character_, length(lab))
  out[grepl("basisonderwijs", lab)]               <- "laag"
  out[grepl("^havo|mbo-2", lab)]                  <- "midden"
  out[grepl("bachelor|master|gepromoveerd", lab)] <- "hoog"
  factor(out, levels = c("laag", "midden", "hoog"))
}

liss_opleiding3 <- function(opleiding4) {
  factor(c(laag = "laag", midden = "midden", hbo = "hoog",
           wo = "hoog")[as.character(opleiding4)],
         levels = c("laag", "midden", "hoog"))
}

ours_stad2 <- function(ours) {
  lab <- as.character(ours$stad)
  factor(ifelse(grepl("^Ja", lab), "stad", ifelse(grepl("^Nee", lab), "geen stad", NA)),
         levels = c("stad", "geen stad"))
}


# -----------------------------------------------------------------------------
# dimensionality()
# -----------------------------------------------------------------------------
# Does LISS's own policy-attitude block resolve into something like the two
# components our pilots produce - moral tolerance and expected consequences?
# Returns the loadings so the section can print them beside the interpretation
# in subscale_labels.csv rather than describing them in prose.
dimensionality <- function(data = liss, items = LISS_BLOCKS$drugsbeleid,
                           nfactors = 2) {
  x <- sapply(items, function(v) harmonise(data[[v]], 1, 7))
  r <- stats::cor(x, use = "pairwise.complete.obs")
  if (!requireNamespace("psych", quietly = TRUE)) return(NULL)
  fit <- suppressMessages(suppressWarnings(
    psych::principal(r, nfactors = nfactors, rotate = "varimax")))
  load <- unclass(fit$loadings)
  out <- data.frame(item = items, stringsAsFactors = FALSE)
  for (j in seq_len(ncol(load))) out[[colnames(load)[j]]] <- as.numeric(load[, j])
  out$verklaard <- fit$communality
  attr(out, "variantie") <- fit$Vaccounted["Proportion Var", ]
  attr(out, "n_items") <- length(items)
  out[order(-out[[2]]), ]
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  ours <- ours_data()
  w <- liss_rake_weights(ours)
  cat("Onze gepoolde steekproef:", nrow(ours), "respondenten\n")
  cat("Weging op", paste(attr(w, "marges"), collapse = " + "), "-",
      attr(w, "iteraties"), "iteraties, effectieve n =",
      round(attr(w, "n_effectief")), "van", nrow(liss),
      sprintf("(%.0f%%)\n", 100 * attr(w, "n_effectief") / nrow(liss)))
  cat("gewichten: min", round(min(w), 2), " max", round(max(w), 2), "\n\n")

  cs <- comparison_sets(ours, weights = w)
  cat("Vergelijkbare sets:", nrow(cs), "\n")
  print(format(cs[c("our_variable", "liss_study", "tier", "n_liss_items",
                    "alpha_liss", "ons", "liss_ruw", "liss_gewogen",
                    "verschil_gewogen")], digits = 2), row.names = FALSE)

  sr <- structural_replication(ours, sets = liss_sets(), weights = w)
  cat("\nStructurele replicatie:", nrow(sr), "setparen, r(ons) vs r(LISS) =",
      round(stats::cor(sr$r_ons, sr$r_liss, use = "complete.obs"), 2),
      " zonder zorgparen:",
      round(stats::cor(sr$r_ons[!sr$zorgpaar], sr$r_liss[!sr$zorgpaar],
                       use = "complete.obs"), 2), "\n")
}
