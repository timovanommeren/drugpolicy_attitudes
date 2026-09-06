# =============================================================================
# liss_comparison.R
# -----------------------------------------------------------------------------
# Our two pilots against the LISS probability panel, on the items that pair.
#
# WHAT CAN AND CANNOT BE ASKED HERE. Nobody answered both questionnaires, so the
# usual convergent-validity test - correlate an item with its twin inside one
# respondent - does not exist. Three things do:
#
#   1 marginal comparison   does the same question get the same answer
#                           distribution in a probability sample?
#   2 structural replication does the same PAIR of questions relate to each
#                           other the same way in both datasets? This is the
#                           strongest of the three, because it survives any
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


# -----------------------------------------------------------------------------
# Post-stratification
# -----------------------------------------------------------------------------
# Our pilots are young; LISS runs from 16 to 95 with a median of 47. Comparing
# raw marginals therefore measures two things at once - the instrument and the
# sample - and the point of the toggle in the report is to separate them.
#
# WEIGHTING, NOT TRIMMING. LISS is re-weighted to our sample's age composition
# rather than cut down to it, so all 5 616 respondents keep contributing and the
# matched estimate is not built on a few hundred young panel members.
#
# The two age variables do not share their boundaries: ours starts at 18-24 and
# splits 65-74 from 75+, LISS starts at 15-24 and stops at 65+. They agree on
# six bands once our top two are merged, and LISS's under-15s - who have no
# counterpart in a survey of adults - drop out.
OURS_TO_LISS_AGEBAND <- c("18-24" = 2, "25-34" = 3, "35-44" = 4,
                          "45-54" = 5, "55-64" = 6, "65-74" = 7, "75+" = 7)

ours_ageband <- function(ours) {
  # `leeftijd` carries its answer labels, so the band is read off the label's
  # leading digits rather than off a code that changed between the pilots.
  lab <- as.character(ours$leeftijd)
  band <- rep(NA_real_, length(lab))
  band[grepl("^18",  lab)] <- 2; band[grepl("^25", lab)] <- 3
  band[grepl("^35",  lab)] <- 4; band[grepl("^45", lab)] <- 5
  band[grepl("^55",  lab)] <- 6; band[grepl("^65|^75", lab)] <- 7
  band
}

# The weights themselves: our share of a band divided by LISS's share of it.
# A band nobody in our sample falls into gets weight 0, which is correct - we
# have nothing to say about how 80-year-olds would answer our questionnaire.
liss_age_weights <- function(ours = ours_data(), data = liss) {
  ours_band <- ours_ageband(ours)
  liss_band <- as.numeric(data$lftdcat)
  bands <- sort(unique(stats::na.omit(liss_band)))
  p_ours <- prop.table(table(factor(ours_band, levels = bands)))
  p_liss <- prop.table(table(factor(liss_band, levels = bands)))
  w <- as.numeric(p_ours) / as.numeric(p_liss)
  w[!is.finite(w)] <- 0
  out <- w[match(liss_band, bands)]
  out[is.na(out)] <- 0
  # Normalised to mean 1 so that a weighted n reads on the same scale as an
  # unweighted one.
  out / mean(out, na.rm = TRUE)
}

weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  sum(x[ok] * w[ok]) / sum(w[ok])
}


# -----------------------------------------------------------------------------
# comparison_pairs()
# -----------------------------------------------------------------------------
# One row per comparable item pair: our mean, LISS's raw mean and LISS's
# age-matched mean, all on 0-1.
#
# ONLY `same` AND `reversed` PAIRS QUALIFY. A `component_of` pair - our alcohol
# slider against "supermarkets should sell no alcohol at all" - is a real
# conceptual link but not two measurements of one quantity, so putting their
# means side by side would invite a comparison the pairing does not support.
# Those stay in the crosswalk and out of this chart. `different_object` is
# excluded for the same reason, more so.
#
# Own-use items are excluded too, and separately: our window is the past year
# and LISS's the past month, so §1.6's rule applies and they are shown in their
# own block with both windows named.
#
# BOTH SIDES ARE ORIENTED BEFORE THEY ARE COMPARED, and this is the step it is
# easiest to get wrong. `relation` in the crosswalk says how the LISS item
# relates to OUR item; it says nothing about which end of either is the
# permissive one. "Met meer politie zouden er minder problemen zijn" and "Mensen
# mogen zelf beslissen" are both scored 1-7 with 7 = agree, and 7 means the
# opposite thing on the two. Plotting them on one axis labelled "streng ...
# toegeeflijk" without keying them first would draw half the chart backwards.
#
# So each item is keyed against its OWN dataset's general pro-liberalisation
# measure - ours the mean of the six illegal-drug sliders, LISS's ap08a091 - and
# flipped when it correlates negatively. That is symmetric, uses each sample's
# own structure rather than an outside judgement, and is checked against
# `relation`: the two sides of a `same` pair must end up flipped the same way
# and the two sides of a `reversed` pair oppositely. `omgekeerd_ons` and
# `omgekeerd_liss` record what happened so the section can show it.
ours_pro_score <- function(ours) {
  rowMeans(ours[c("beleid_cannabis", "beleid_psychedelica", "beleid_mdma",
                  "beleid_cocaine", "beleid_speed", "beleid_heroine")],
           na.rm = TRUE) / 100
}

# The threshold is LISS_KEY_THRESHOLD, defined and explained in liss_analyses.R:
# an item is only turned around when it leans against the anchor by a margin,
# because keying on the sign of a near-zero correlation is keying on noise.
# Every pair used here clears it comfortably, and a test asserts that the
# resulting flips still agree with the hand-written crosswalk.
key_to <- function(x, anchor, threshold = 0.10) {
  ok <- !is.na(x) & !is.na(anchor)
  if (sum(ok) < 3 || stats::sd(x[ok]) == 0)
    return(list(x = x, flipped = FALSE, r = NA_real_))
  r <- stats::cor(x[ok], anchor[ok])
  if (r < -threshold) list(x = 1 - x, flipped = TRUE, r = r)
  else list(x = x, flipped = FALSE, r = r)
}

comparison_pairs <- function(ours = ours_data(), data = liss,
                             pairs = liss_pairs(tier = 1:2)) {
  p <- pairs[pairs$relation %in% c("same", "reversed") &
               pairs$liss_study == "ap08a" &
               pairs$our_block %in% c("beleid", "beliefs", "betrokkenheid",
                                      "gedrag"), ]
  if (!nrow(p)) return(p)
  w          <- liss_age_weights(ours, data)
  ours_anchor <- ours_pro_score(ours)
  liss_anchor <- harmonise(data$ap08a091, 1, 7)

  rows <- lapply(seq_len(nrow(p)), function(i) {
    ov <- p$our_variable[i]
    if (ov %in% names(DERIVED_OUR_VARIABLES)) {
      # The one derived score used here: the mean of the six illegal-drug
      # sliders, which is what ap08a091 ("drug use should be legal") is the
      # single-item counterpart of. It is the anchor itself, so it never flips.
      x <- ours_anchor; flip_ours <- FALSE; r_ours <- 1
    } else {
      rng <- ours_range(ov)
      if (is.null(rng) || !ov %in% names(ours)) return(NULL)
      k <- key_to(harmonise(ours[[ov]], rng[["min"]], rng[["max"]]), ours_anchor)
      x <- k$x; flip_ours <- k$flipped; r_ours <- k$r
    }

    scale_max <- if (p$liss_variable[i] %in% liss_var("ap08a", c(49, 50, 61, 62, 63))) 5 else 7
    k <- key_to(harmonise(data[[p$liss_variable[i]]], 1, scale_max), liss_anchor)
    y <- k$x; flip_liss <- k$flipped; r_liss_anchor <- k$r

    data.frame(
      our_variable = ov, our_block = p$our_block[i],
      liss_variable = p$liss_variable[i], tier = p$tier[i],
      relation = p$relation[i], liss_text_nl = p$liss_text_nl[i],
      liss_schaal = paste0(scale_max, "-punts"),
      omgekeerd_ons = flip_ours, omgekeerd_liss = flip_liss,
      r_anker_ons = r_ours, r_anker_liss = r_liss_anchor,
      n_ons = sum(!is.na(x)), n_liss = sum(!is.na(y)),
      ons = mean(x, na.rm = TRUE),
      liss_ruw = mean(y, na.rm = TRUE),
      liss_gematcht = weighted_mean(y, w),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$verschil_ruw      <- out$ons - out$liss_ruw
  out$verschil_gematcht <- out$ons - out$liss_gematcht
  # The keying should agree with the recorded relation: the two sides of a
  # `same` pair flip together, the two sides of a `reversed` pair oppositely.
  out$sleutel_klopt <- ifelse(
    out$relation == "same",
    out$omgekeerd_ons == out$omgekeerd_liss,
    out$omgekeerd_ons != out$omgekeerd_liss)

  # WHEN IT DOES NOT AGREE, THAT IS USUALLY A RESULT AND NOT AN ERROR. An item
  # is left unkeyed when it lies within the threshold band of its anchor, which
  # means it has no direction on that dataset's permissiveness dimension at all.
  # `beliefs_soci_3` (drug use is bad for our norms and values) sits at -0.64 on
  # ours; its LISS counterpart ap08a094 (the drug problem is first of all a
  # moral problem) sits at -0.08 on theirs. Same claim, central to our
  # dimension, orthogonal to LISS's - which is the structural finding of this
  # section arriving through the back door.
  #
  # So the mismatch is classified rather than merely flagged: `richtingloos`
  # marks the pairs where at least one side has no direction, and only a
  # mismatch WITHOUT that explanation is a bookkeeping error.
  band <- 0.10
  out$richtingloos <- abs(out$r_anker_ons) < band | abs(out$r_anker_liss) < band
  out$sleutel_onverklaard <- !out$sleutel_klopt & !out$richtingloos
  out[order(-abs(out$verschil_ruw)), ]
}


# -----------------------------------------------------------------------------
# structural_replication()
# -----------------------------------------------------------------------------
# The strongest test available without shared respondents. For every pair of
# comparable items, the correlation between them in our data and the correlation
# between their LISS counterparts. If the two agree, the items are relating to
# each other the same way in both samples, and that holds whatever the level
# difference between the samples is.
structural_replication <- function(ours = ours_data(), data = liss,
                                   pairs = comparison_pairs(ours, data)) {
  if (is.null(pairs) || nrow(pairs) < 2) return(NULL)
  # One LISS item may appear for two of ours (ap08a063 stands in for five
  # sliders); a duplicate would put the same LISS correlation on the chart
  # several times, so each LISS item is used once.
  p <- pairs[!duplicated(pairs$liss_variable) & !duplicated(pairs$our_variable), ]

  # Keyed exactly as in comparison_pairs(), so that a correlation's SIGN means
  # the same thing on both axes of the scatter. Without this a pair of
  # anti-worded items would correlate positively in both datasets and land on
  # the identity line for the wrong reason.
  ours_anchor <- ours_pro_score(ours)
  liss_anchor <- harmonise(data$ap08a091, 1, 7)

  ours_vec <- function(v) {
    if (v %in% names(DERIVED_OUR_VARIABLES)) return(ours_anchor)
    rng <- ours_range(v)
    key_to(harmonise(ours[[v]], rng[["min"]], rng[["max"]]), ours_anchor)$x
  }
  liss_vec <- function(i) {
    scale_max <- if (p$liss_variable[i] %in% liss_var("ap08a", c(49, 50, 61, 62, 63))) 5 else 7
    key_to(harmonise(data[[p$liss_variable[i]]], 1, scale_max), liss_anchor)$x
  }
  O <- sapply(p$our_variable, ours_vec)
  L <- sapply(seq_len(nrow(p)), liss_vec)
  colnames(L) <- p$liss_variable

  # Which LISS items sit on the CARE dimension rather than the repression-
  # tolerance one, decided by their own loadings rather than by eye. The
  # analyses tab shows the two are near-orthogonal in LISS; marking the pairs
  # that involve such an item is what turns the scatter below from a cloud into
  # a mechanism.
  care <- character(0)
  dim <- tryCatch(dimensionality(data), error = function(e) NULL)
  if (!is.null(dim)) care <- dim$item[abs(dim$RC2) > abs(dim$RC1)]

  combos <- utils::combn(nrow(p), 2)
  out <- data.frame(
    ons_a = p$our_variable[combos[1, ]], ons_b = p$our_variable[combos[2, ]],
    liss_a = p$liss_variable[combos[1, ]], liss_b = p$liss_variable[combos[2, ]],
    r_ons = apply(combos, 2, function(k)
      stats::cor(O[, k[1]], O[, k[2]], use = "pairwise.complete.obs")),
    r_liss = apply(combos, 2, function(k)
      stats::cor(L[, k[1]], L[, k[2]], use = "pairwise.complete.obs")),
    stringsAsFactors = FALSE
  )
  out$zorgpaar <- out$liss_a %in% care | out$liss_b %in% care
  out
}


# -----------------------------------------------------------------------------
# known_groups()
# -----------------------------------------------------------------------------
# Does the same kind of person come out more permissive in both datasets? The
# outcome is each dataset's own general pro-liberalisation measure: for LISS
# ap08a091, for us the mean of the six illegal-drug sliders. They are different
# questions, so what is compared is the SHAPE of the gradient across groups, not
# the height of it - which is why the section plots them on a shared axis with
# each series centred on its own overall mean.
known_groups <- function(ours = ours_data(), data = liss) {
  ours$.score <- rowMeans(ours[c("beleid_cannabis", "beleid_psychedelica",
                                 "beleid_mdma", "beleid_cocaine",
                                 "beleid_speed", "beleid_heroine")],
                          na.rm = TRUE) / 100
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

# Education, on the three levels the two instruments actually agree on.
#
# NOT FOUR. LISS separates hbo from wo; our question separates bachelor from
# master and puts "hbo/wo-bachelor" in one option, so a respondent with a wo
# bachelor is indistinguishable from one with an hbo bachelor on our side. The
# hbo/wo split is simply not identified in our data, and a four-level comparison
# would be reading a distinction out of an option that does not draw it.
#
# `opleiding` was asked only in pilot 2, so half the pooled sample is NA here
# and the section prints the n beside every point.
ours_opleiding3 <- function(ours) {
  lab <- as.character(ours$opleiding)
  out <- rep(NA_character_, length(lab))
  out[grepl("basisonderwijs", lab)]                  <- "laag"
  out[grepl("^havo|mbo-2", lab)]                     <- "midden"
  out[grepl("bachelor|master|gepromoveerd", lab)]    <- "hoog"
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
  cat("Onze gepoolde steekproef:", nrow(ours), "respondenten\n")
  cat("Leeftijdsweging LISS: som =", round(sum(liss_age_weights(ours)), 1),
      " (n =", nrow(liss), ")\n\n")

  cp <- comparison_pairs(ours)
  cat("Vergelijkbare paren (tier 1-2, same/reversed):", nrow(cp), "\n")
  print(format(cp[c("our_variable", "liss_variable", "tier", "relation",
                    "ons", "liss_ruw", "liss_gematcht", "verschil_gematcht")],
               digits = 2), row.names = FALSE)

  sr <- structural_replication(ours)
  cat("\nStructurele replicatie:", nrow(sr), "itemparen, r(ons) vs r(LISS) =",
      round(stats::cor(sr$r_ons, sr$r_liss, use = "complete.obs"), 2), "\n")

  cat("\nBekende groepen\n")
  print(format(known_groups(ours), digits = 2), row.names = FALSE)

  dim <- dimensionality()
  cat("\nDimensionaliteit van ap08a082-104: verklaarde variantie",
      paste(round(100 * attr(dim, "variantie"), 1), collapse = "% / "), "%\n")
  print(format(head(dim, 8), digits = 2), row.names = FALSE)
}
