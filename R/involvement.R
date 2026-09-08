# =============================================================================
# involvement.R
# -----------------------------------------------------------------------------
# The involvement x bimodality analysis: does a more involved respondent hold
# a less nuanced, more polarised view? Bimodality is the operationalisation -
# two peaks at the ends of a belief scale rather than one central hump.
#
# Follows Hoffstadt et al. (2025) step for step, using their published code
# where it exists:
#   1 split      split_involvement()      [authors' repository]
#   2 modality   remode::remode()         [ReMoDe package]
#   3 classify   polarization_class()     [their Fig. 3 criteria]
#   4 dispersion mid_prop(), median_AD()  [authors' code]
#   5-6 compare  their Table 3 indicators
#
# The stability check jackknifes every distribution and is slow, so it is
# cached in IV_STAB_CACHE. Delete that file to recompute.
#
# Produces `iv_data`, serialised to JSON by sections/involvement.Rmd and drawn
# in the browser. Needs `pilot` and `wording` from R/pilot_data.R, and the
# remode package.
# =============================================================================

## ---- EDITABLE DECISIONS for the involvement analysis ------------------------
IV_BIN_METHOD <- "authors"   # "authors"     = split_involvement() from the
                             #                 authors' repository -> 4 quartiles
                             # "quantile"    = equal-sized quintiles (5 groups)
                             # "equal_width" = fixed 0-20 / 20-40 / ... bins
# The two paths below are the only ones this file resolves for itself, and both
# are settable from outside. The LISS analysis lives in its own repository and
# calls build_involvement_data() from there, where `here()` points somewhere
# else entirely; it sets these before sourcing, and a caller that does not care
# gets the same defaults as always.
if (!exists("IV_REPO"))
  IV_REPO     <- here("involvement_polarization")  # local clone of
                             # github.com/mfhstdt/involvement_polarization
IV_MIN_N      <- 20          # a subgroup must have at least this many
                             #   respondents to enter the ranking
IV_N_BOOT     <- 2000        # bootstrap resamples for remode() (package default
                             #   is 10000; 2000 keeps knitting fast)
## Stability check (remode::remode_stability). It jackknifes each distribution,
## so it is slow; results are cached in IV_STAB_CACHE and only the two subgroups
## that drive the ranking are checked. Delete the cache file to recompute.
IV_STABILITY  <- TRUE
IV_STABLE_MIN <- 40          # a classification counts as stable if it survives
                             #   at least this % of the data being removed
IV_STAB_ITER  <- 100         # jackknife resamples per removal step
IV_STAB_STEPS <- 10          # removal steps (10 -> 0,10,20,...,100 %)
IV_STAB_TEST  <- "binomial"  # significance test used INSIDE the jackknife.
                             #   "binomial"  ~1 min for the whole grid
                             #   "bootstrap" more exact at small N, ~23 min
                             #   (the displayed mode counts always use bootstrap)
if (!exists("IV_STAB_CACHE"))
  IV_STAB_CACHE <- here("remode_stability_cache.rds")
## -----------------------------------------------------------------------------

# Build the full data cube (belief x involvement-definition x subgroup).
#   step 1 (split)      -> split_involvement()  [authors' code]
#   step 2 (modality)   -> remode::remode()     [ReMoDe package]
#   step 3 (classify)   -> polarization_class() [their Fig. 3 criteria]
#   step 4 (dispersion) -> mid_prop(), median_AD() [authors' code]
#   steps 5-6 (compare) -> their Table 3 indicators
# The charts are drawn client-side from this JSON.

# Splits a 0-100 involvement score into ordered subgroups. method = "authors"
# calls split_involvement() from the authors' repository (-> 4 quartiles);
# their code does not tolerate NA, so it is fed the complete cases only and
# the quartiles are mapped back onto the original rows. "equal_width" cuts at
# fixed 0-20/20-40/... points; "quantile" cuts at the empirical quantiles of
# the observed scores. Equal-sized groups (authors/quantile) matter because
# ReMoDe only declares a mode when a peak is SIGNIFICANTLY higher than its
# neighbours, so a small subgroup returns few modes for lack of power rather
# than because it is flat.
involvement_bins <- function(x, method = c("authors", "quantile", "equal_width"),
                             n_bins = 5) {
  method <- match.arg(method)
  if (method == "authors") {
    out <- rep(NA_integer_, length(x))
    ok  <- !is.na(x)
    if (any(ok)) out[ok] <- as.integer(split_involvement(x[ok]))
    return(out)
  }
  if (method == "equal_width") {
    b <- floor(x / (100 / n_bins)) + 1
    b[is.na(x) | x < 0] <- NA
    b[!is.na(b) & b > n_bins] <- n_bins      # a score of exactly 100 -> last bin
    return(as.integer(b))
  }
  qs <- stats::quantile(x, probs = seq(0, 1, length.out = n_bins + 1), na.rm = TRUE)
  qs[1] <- -Inf; qs[length(qs)] <- Inf
  qs <- unique(qs)                            # guard against tied quantiles
  as.integer(cut(x, breaks = qs, include.lowest = TRUE, labels = FALSE))
}

# Wrapper around remode::remode_stability(), which jackknifes a distribution:
# at each step it deletes a growing share of the data, re-runs remode() many
# times, and reports the largest share that can be removed while the
# majority of resamples still recover the original number of modes
# ("stable_until", in %). Slow (seconds per distribution), so results are
# memoised in `cache` and written to disk between knits by the caller.
# NOTE: the package's `location_stability` element comes back empty because
# remode_stability() reads `remode_result$modes` while remode() returns
# `mode_indeces`; only `stable_until` is used here.
stability_of <- function(counts, cache, alpha = 0.05, n_boot = 2000,
                         iterations = 100, percentage_steps = 10,
                         test = c("binomial", "bootstrap")) {
  test <- match.arg(test)
  if (sum(counts) == 0) return(NA_real_)
  key <- paste0(paste(counts, collapse = ","), "|", alpha, "|", n_boot, "|",
                iterations, "|", percentage_steps, "|", test)
  if (!is.null(cache[[key]])) return(cache[[key]])

  # The displayed mode count always comes from the bootstrap test, which the
  # ReMoDe paper recommends at small N. For the *resampling* the binomial test
  # is substituted: ~130x faster (whole grid in ~1 min instead of ~23 min) and
  # on this data the more conservative of the two, i.e. it errs towards
  # flagging a classification as unstable.
  fit <- remode::remode(counts, alpha = alpha, n_boot = n_boot)
  out <- if (fit$nr_of_modes == 0) NA_real_ else {
    fit_for_stab <- fit
    fit_for_stab$sign_test <- test        # reference count stays the bootstrap one
    s <- try(remode::remode_stability(fit_for_stab, iterations = iterations,
                                      percentage_steps = percentage_steps,
                                      plot = FALSE), silent = TRUE)
    if (inherits(s, "try-error")) NA_real_ else as.numeric(s$stable_until)
  }
  cache[[key]] <- out
  out
}

# Sources the authors' own helper functions (split_involvement(), median_AD(),
# mid_prop()) from a local clone of their replication repository, so this
# analysis runs THEIR code rather than a re-implementation for steps 1 and 4.
load_involvement_authors_code <- function(repo_path = "involvement_polarization") {
  hf <- file.path(repo_path, "helper_functions")
  needed <- c("split_involvement.R", "compute_median_AD.R", "compute_mid_prop.R")
  missing <- needed[!file.exists(file.path(hf, needed))]
  if (length(missing)) {
    stop("Cannot find the authors' helper functions in '", hf, "'. Missing: ",
         paste(missing, collapse = ", "),
         ". Clone https://github.com/mfhstdt/involvement_polarization into the ",
         "project folder, or set repo_path.")
  }
  for (f in needed) source(file.path(hf, f))
  invisible(TRUE)
}

# Classification criteria of Hoffstadt et al. (2025, Figure 3): 0 = not
# polarised (unimodal); 1 = weakly polarised (multimodal, but a mode still
# sits at the middle category); 2 = strongly polarised (multimodal, no mode
# at the middle category).
polarization_class <- function(n_modes, mode_positions, middle_index) {
  if (is.na(n_modes) || n_modes < 2) return(0L)
  if (middle_index %in% mode_positions) return(1L)
  2L
}

# Compact axis labels for an ordered k-point scale, so a Likert distribution
# reads at a glance (two humps = bimodal). Full labels are shown in a legend.
short_scale_codes <- function(k) {
  if (k == 7) return(c("−−−", "−−", "−", "0",
                       "+", "++", "+++"))
  if (k == 5) return(c("−−", "−", "0", "+", "++"))
  as.character(seq_len(k))
}

# Modality is estimated with the official ReMoDe package (remode::remode);
# `set.seed` once so its bootstrap p-values are reproducible.
stopifnot(requireNamespace("remode", quietly = TRUE))
# steps 1 and 4 use the authors' own helper functions
load_involvement_authors_code(IV_REPO)
set.seed(1)

# memoisation store for the (slow) stability checks, persisted between knits
stab_cache <- new.env(parent = emptyenv())
if (IV_STABILITY && file.exists(IV_STAB_CACHE)) {
  old <- readRDS(IV_STAB_CACHE)
  for (nm in names(old)) assign(nm, old[[nm]], envir = stab_cache)
}

# -----------------------------------------------------------------------------
# build_involvement_data()
# -----------------------------------------------------------------------------
# The analysis itself, over whatever items and involvement measures it is
# given. Everything above is a helper; everything below this function is the
# pilot-specific caller that hands it `pilot`'s objects.
#
# WHY IT IS A FUNCTION. It used to be a top-level script reading `pilot`,
# `wording`, `POLICY_COLUMNS` and `QSF_PATH` out of the global environment,
# which meant the LISS secondary analysis could not run the same analysis on the
# LISS panel without a copy of two hundred lines of ReMoDe loop. A copy would
# have drifted from this one within a month. The pilot reports call it with
# exactly the arguments the script used to build for itself, and produce a
# byte-identical `iv_data`.
#
# THAT CALLER IS IN ANOTHER REPOSITORY. The LISS microdata is licensed and this
# one is public, so the analysis lives beside its data in secondary_data/LISS/
# and sources this file across the gap. Two constants below - IV_REPO and
# IV_STAB_CACHE - are settable from outside for that reason: from there, here()
# points there.
#
# Arguments
#   items        respondent x item matrix of ordinal codes
#   inv          named list of involvement scores, one vector per definition
#   def_labels   named list, one readable label per definition
#   valid_codes  the ordinal codes an answer may take
#   scale_labels the full answer labels for those codes
#   titles       named character vector, item -> chart title
#   item_scales  optional named list, item -> its own answer labels, for items
#                measured on a different scale with the same number of points
#                (the pilots' binned policy sliders)
#   stability    run the jackknife stability check. FALSE for large samples,
#                where remode_stability() costs ~1 000 ReMoDe calls per
#                subgroup and modality estimates are not fragile anyway.
build_involvement_data <- function(items, inv, def_labels, valid_codes,
                                   scale_labels, titles, item_scales = NULL,
                                   stability = IV_STABILITY,
                                   bin_method = IV_BIN_METHOD,
                                   min_n = IV_MIN_N, n_boot = IV_N_BOOT,
                                   cache_file = IV_STAB_CACHE) {
  belief_cols <- colnames(items)
  def_names   <- names(inv)
  k           <- length(valid_codes)
  iv_items    <- items

  # 1..n_bins per respondent, per involvement definition. With bin_method =
  # "authors" this calls split_involvement() and therefore yields 4 quartiles,
  # so n_bins is taken from the result rather than assumed.
  n_bins  <- 5
  bins_of <- lapply(inv, involvement_bins, method = bin_method, n_bins = n_bins)
  if (identical(bin_method, "authors")) n_bins <- 4L

  middle_index <- (k + 1) / 2          # central category (4 on a 1-7 scale)
  midpoint_val <- (min(valid_codes) + max(valid_codes)) / 2

  beliefs <- list()
  for (bcol in belief_cols) {
    belief_values <- iv_items[, bcol]

    states    <- list()
    crit      <- list()
    max_props <- numeric(0)
    for (dn in def_names) {
      grp <- bins_of[[dn]]
      per_subgroup <- vector("list", n_bins)
      for (g in seq_len(n_bins)) {
        keep  <- which(grp == g & !is.na(belief_values) &
                       belief_values %in% valid_codes)
        codes <- belief_values[keep]
        n     <- length(codes)
        counts <- tabulate(match(codes, valid_codes), nbins = k)
        prop   <- if (n > 0) round(100 * counts / n, 1) else rep(0, k)

        # ---- modality via the official ReMoDe package ----
        if (n > 0) {
          rm_fit  <- remode::remode(counts, alpha = 0.05, n_boot = n_boot)
          n_modes <- rm_fit$nr_of_modes
          m_pos   <- sort(as.integer(rm_fit$mode_indeces))
        } else { n_modes <- 0L; m_pos <- integer(0) }

        per_subgroup[[g]] <- list(
          n     = n,
          sd    = if (n >= 2) round(sd(codes), 2) else NA_real_,
          modes = n_modes,
          modePos = m_pos,
          # Hoffstadt et al. (2025) polarisation class from modality + whether
          # a mode sits at the neutral middle category
          pol   = polarization_class(n_modes, m_pos, middle_index),
          midAt = as.integer(middle_index %in% m_pos),
          # supporting dispersion measures, computed with the AUTHORS' OWN
          # functions (mid_prop / median_AD from their repository).
          # mid_prop() looks the middle category up by NAME in table(x), so we
          # hand it a factor with every scale point present - otherwise a
          # subgroup in which nobody used a category would shift the lookup.
          # median_AD() gets `mid` explicitly for the same reason.
          pctMid = if (n > 0) {
            p <- mid_prop(factor(codes, levels = valid_codes),
                          mid = as.character(midpoint_val))
            round(100 * ifelse(is.na(p), 0, as.numeric(p)), 1)
          } else NA_real_,
          madMid = if (n > 0) {
            round(median_AD(codes, mid = midpoint_val)[[2]], 2)
          } else NA_real_,
          prop  = prop
        )
        if (n >= 10) max_props <- c(max_props, max(prop))
      }
      states[[dn]] <- per_subgroup

      # ---- ranking score: how many of the six HIOM indicators of
      # "involvement polarises this item" are satisfied, comparing the lowest
      # with the highest subgroup that has enough respondents to be informative
      # (Hoffstadt et al., 2025, Table 3).
      elig <- which(vapply(per_subgroup, function(s) s$n >= min_n, logical(1)))
      if (length(elig) >= 2) {
        lo <- per_subgroup[[min(elig)]]; hi <- per_subgroup[[max(elig)]]
        checks <- c(
          multimodal_high = hi$modes >= 2,
          unimodal_low    = lo$modes <  2,
          sd_higher_high  = isTRUE(hi$sd     >  lo$sd),
          pctmid_lower_hi = isTRUE(hi$pctMid <  lo$pctMid),
          madmid_high     = isTRUE(hi$madMid >  lo$madMid),
          no_mid_mode_hi  = hi$midAt == 0
        )
        # Stability of the two classifications the ranking rests on. Only these
        # two subgroups are checked, because remode_stability() is expensive and
        # they are the ones that decide the polarisation change.
        sLo <- sNa <- NA_real_; sHi <- NA_real_
        if (stability) {
          iLo <- min(elig); iHi <- max(elig)
          cLo <- tabulate(match(
            belief_values[which(grp == iLo & !is.na(belief_values) &
                                belief_values %in% valid_codes)], valid_codes), nbins = k)
          cHi <- tabulate(match(
            belief_values[which(grp == iHi & !is.na(belief_values) &
                                belief_values %in% valid_codes)], valid_codes), nbins = k)
          sLo <- stability_of(cLo, stab_cache, n_boot = n_boot,
                              iterations = IV_STAB_ITER, percentage_steps = IV_STAB_STEPS,
                              test = IV_STAB_TEST)
          sHi <- stability_of(cHi, stab_cache, n_boot = n_boot,
                              iterations = IV_STAB_ITER, percentage_steps = IV_STAB_STEPS,
                              test = IV_STAB_TEST)
          per_subgroup[[iLo]]$stableUntil <- sLo
          per_subgroup[[iHi]]$stableUntil <- sHi
          states[[dn]] <- per_subgroup      # refresh with the stability values
        }
        # the comparison is flagged as unstable when either end fails to survive
        # `stable_min` percent of the data being removed
        unstable <- as.integer(isTRUE(sLo < IV_STABLE_MIN) || isTRUE(sHi < IV_STABLE_MIN) ||
                               is.na(sLo) || is.na(sHi))

        crit[[dn]] <- list(score = sum(checks), checks = as.integer(checks),
                           polLow = lo$pol, polHigh = hi$pol,
                           loGrp = min(elig), hiGrp = max(elig),
                           stabLow = sLo, stabHigh = sHi, unstable = unstable)
      } else {
        crit[[dn]] <- list(score = NA_integer_, checks = rep(NA_integer_, 6),
                           polLow = NA_integer_, polHigh = NA_integer_,
                           loGrp = NA_integer_, hiGrp = NA_integer_,
                           stabLow = NA_real_, stabHigh = NA_real_,
                           unstable = NA_integer_)
      }
    }

    # shared, stable y-axis (%) for this item's small multiples
    y_limit <- if (length(max_props))
      min(100, max(30, ceiling(max(max_props) / 10) * 10)) else 100

    is_slider <- startsWith(bcol, "__bin_")
    src_col   <- sub("^__bin_", "", bcol)
    entry <- list(
      title  = paste0(length(beliefs) + 1, ". ",
                      if (is_slider) paste0("[beleid] ", titles[[src_col]])
                      else titles[[bcol]]),
      yLimit = y_limit,
      # slider items are on the policy scale, not the agreement scale
      scaleLabels = if (!is.null(item_scales)) item_scales[[bcol]] else NULL,
      scaleShort  = if (!is.null(item_scales) && !is.null(item_scales[[bcol]]))
        as.character(seq_len(k)) else NULL,
      states = states,
      crit   = crit
    )
    # jsonlite turns a NULL list element into an empty object {}, which is
    # truthy in JavaScript, so drop the unused fields entirely.
    beliefs[[length(beliefs) + 1]] <- entry[!vapply(entry, is.null, logical(1))]
  }

  # labels describing each subgroup, which depend on how the bins were formed
  bin_labels <- if (identical(bin_method, "equal_width")) {
    edges <- seq(0, 100, length.out = n_bins + 1)
    paste0(round(edges[-length(edges)]), "–", round(edges[-1]))
  } else if (identical(bin_method, "authors")) {
    paste0("quartile ", seq_len(n_bins))
  } else {
    paste0("Q", seq_len(n_bins))
  }
  # observed involvement range per quantile bin, per definition (for the readout)
  bin_ranges <- lapply(def_names, function(dn) {
    vapply(seq_len(n_bins), function(g) {
      v <- inv[[dn]][which(bins_of[[dn]] == g)]
      if (!length(v)) "" else paste0(round(min(v, na.rm = TRUE)), "–",
                                     round(max(v, na.rm = TRUE)))
    }, character(1))
  })
  names(bin_ranges) <- def_names

  # write the memoised stability results back to disk so later knits are instant
  if (stability && length(ls(stab_cache))) {
    saveRDS(as.list(stab_cache), cache_file)
  }

  iv_data <- list(
    scaleLabels = scale_labels,
    scaleShort  = short_scale_codes(k),
    middleIndex = middle_index,      # central category, used to colour its mode
    stability   = stability,
    stableMin   = IV_STABLE_MIN,
    stabSteps   = IV_STAB_STEPS,
    stabTest    = IV_STAB_TEST,
    binLabels   = bin_labels,
    binRanges   = bin_ranges,
    binMethod   = bin_method,
    minNRank    = min_n,
    critNames   = c("multimodal at high", "unimodal at low", "SD higher at high",
                    "% middle lower at high", "dispersion higher at high",
                    "no middle mode at high"),
    polNames    = c("not polarised", "weakly polarised", "strongly polarised"),
    defs        = def_names,
    defLabels   = def_labels,
    beliefs     = beliefs
  )
}


# -----------------------------------------------------------------------------
# The pilot caller
# -----------------------------------------------------------------------------
# Everything above is reusable; everything below builds the arguments out of a
# pilot data layer and calls the function with them.
#
# GUARDED, because the LISS analysis (secondary_data/LISS/R/
# liss_involvement_browser.R) sources this file for build_involvement_data()
# alone and has no `pilot` to offer it. Without the guard that source() dies on
# select_items("beliefs", names(pilot)), which is a confusing way to learn that
# a file has two jobs.
if (exists("pilot") && is.data.frame(pilot)) {

  # The ordinal items this analysis runs on: the belief items as they stand,
  # plus the 0-100 policy sliders binned onto the seven labelled policy options
  # from the .qsf, so ReMoDe sees an ordinal distribution with the same number of
  # categories as the beliefs. A "Geen mening" answer is not on that ordinal
  # scale and stays NA. Held in one respondent x item matrix local to this
  # analysis; the binned sliders are not needed anywhere else in the report.
  belief_cols <- select_items("beliefs", names(pilot))
  scale       <- question_scale(belief_cols)
  valid_codes <- as.numeric(scale$code)
  k           <- length(valid_codes)

  iv_items <- as.matrix(pilot[belief_cols])

  slider_labels <- NULL
  anchors <- read_slider_anchors(QSF_PATH, "beleid_voorkeur")
  if (!is.null(anchors) && nrow(anchors) == k) {
    edges  <- c(-Inf, (anchors$pos[-k] + anchors$pos[-1]) / 2, Inf)
    binned <- vapply(unname(POLICY_COLUMNS),
                     function(cl) as.numeric(cut(pilot[[cl]], breaks = edges,
                                                 labels = FALSE)),
                     numeric(nrow(pilot)))
    colnames(binned) <- paste0("__bin_", colnames(binned))
    iv_items      <- cbind(iv_items, binned)
    slider_labels <- unname(anchors$label)
  }
  belief_cols <- colnames(iv_items)

  # involvement definitions: each individual item, plus the combined mean
  inv_cols <- select_items("betrokkenheid", names(pilot))
  inv <- as.list(pilot[inv_cols])
  inv[["combined"]] <- pilot$betrokkenheid_mean
  def_names <- names(inv)

  # readable label per definition (item wording, or a note for the combination)
  def_labels <- lapply(inv_cols, function(col) item_title(wording[[col]]))
  names(def_labels) <- inv_cols
  def_labels[["combined"]] <- "Alle drie samen (gemiddelde)"


  # The chart title for every item. Keyed by BOTH the matrix column and, for the
  # binned sliders, the policy column they came from, because the function labels
  # a slider from its source column.
  titles <- stats::setNames(
    lapply(belief_cols, function(col) {
      src <- sub("^__bin_", "", col)
      item_title(wording[[src]])
    }), belief_cols)
  for (col in belief_cols[startsWith(belief_cols, "__bin_")])
    titles[[sub("^__bin_", "", col)]] <- item_title(wording[[sub("^__bin_", "", col)]])

  # The sliders are on the policy scale, not the agreement scale, so they carry
  # their own answer labels. Everything else uses the block's scale.
  item_scales <- NULL
  if (!is.null(slider_labels)) {
    bins <- belief_cols[startsWith(belief_cols, "__bin_")]
    item_scales <- stats::setNames(rep(list(slider_labels), length(bins)), bins)
  }

  iv_data <- build_involvement_data(
    items        = iv_items,
    inv          = inv,
    def_labels   = def_labels,
    valid_codes  = valid_codes,
    scale_labels = scale$label,
    titles       = titles,
    item_scales  = item_scales
  )
}
