# =============================================================================
# involvement_analysis.R
# -----------------------------------------------------------------------------
# Everything for the "Involvement x bimodality" tab: does an item's attitude
# distribution become more polarised as respondents get more involved?
#
# The method follows Hoffstadt, Smal, van der Maas & Garcia-Bernardo (2025),
# "Involvement as a Polarizing Factor?" (Eur. J. Soc. Psychol., 55, 193-212),
# and where possible it literally runs THEIR code, sourced from a local clone of
# their replication repository (github.com/mfhstdt/involvement_polarization):
#
#   step 1  split respondents into involvement groups .... split_involvement()
#   step 2  number + location of modes per subgroup ...... remode::remode()
#   step 3  classify polarisation (their Figure 3) ....... polarization_class()
#   step 4  supporting dispersion measures ............... mid_prop(), median_AD()
#   step 5  pick the lowest / highest eligible subgroup .. build_involvement_data()
#   step 6  score their six Table-3 indicators ........... build_involvement_data()
#   extra   jackknife stability of each classification ... remode::remode_stability()
#
# Only step 2 departs from their code: they used their own ANAM density method,
# whereas we use ReMoDe - the successor method by the same group - because it
# also returns the LOCATION of each mode, which lets step 3 be evaluated
# automatically instead of read off density plots by eye.
#
# The charts themselves are drawn in the browser (see involvement_browser.js in
# the Rmd) so that browsing across subgroups is instant and the HTML stays
# small; these functions only produce the numbers.
#
# DEPENDENCIES
#   * survey_plot_functions.R must be sourced FIRST - this file uses its
#     select_items(), build_scale() and item_title() helpers.
#   * the remode package:  install.packages("remode")
#   * a local clone of the authors' repository (see load_involvement_authors_code)
# =============================================================================

# -----------------------------------------------------------------------------
# involvement_bins()
# -----------------------------------------------------------------------------
# Splits a 0-100 involvement score into `n_bins` ordered subgroups.
#
#   method = "quantile"    -> equal-sized groups (quintiles for n_bins = 5).
#        This is what Hoffstadt, Smal, van der Maas & Garcia-Bernardo (2025)
#        do (they use involvement QUARTILES). Equal group sizes matter because
#        ReMoDe only declares a mode when a peak is SIGNIFICANTLY higher than
#        its neighbouring minima, so a small subgroup returns few modes for
#        lack of statistical power rather than because it is flat. Equal-sized
#        groups remove that confound by construction.
#
#   method = "equal_width" -> fixed cut-points 0-20, 20-40, ..., 80-100.
#        Easier to describe, but subgroup sizes can differ wildly.
#
# Returns an integer 1..n_bins (NA for missing scores).
# -----------------------------------------------------------------------------
involvement_bins <- function(x, method = c("authors", "quantile", "equal_width"),
                             n_bins = 5) {
  method <- match.arg(method)
  if (method == "authors") {
    # split_involvement() from the authors' own repository -> 4 quartiles.
    # Their scripts call na.omit() on the data before splitting, so the function
    # itself does not tolerate NA; we therefore feed it the complete cases only
    # and map the quartiles back onto the original rows.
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
  # quantile binning: cut at the empirical quantiles of the observed scores
  qs <- stats::quantile(x, probs = seq(0, 1, length.out = n_bins + 1), na.rm = TRUE)
  qs[1] <- -Inf; qs[length(qs)] <- Inf
  qs <- unique(qs)                            # guard against tied quantiles
  as.integer(cut(x, breaks = qs, include.lowest = TRUE, labels = FALSE))
}


# -----------------------------------------------------------------------------
# stability_of()
# -----------------------------------------------------------------------------
# Wrapper around remode::remode_stability(), which jackknifes a distribution:
# at each step it deletes a growing share of the data, re-runs remode() many
# times, and reports the largest share that can be removed while the majority of
# resamples still recover the original number of modes ("stable_until", in %).
#
# Two practical points:
#   * it is slow (seconds per distribution), so results are memoised in `cache`
#     - an environment keyed by the count vector plus the settings - and the
#     caller writes that cache to disk between sessions;
#   * it errors when no modes were found, so that case returns NA.
#
# NOTE: the package's `location_stability` element comes back empty because
# remode_stability() reads `remode_result$modes` while remode() returns
# `mode_indeces`; only `stable_until` is used here.
# -----------------------------------------------------------------------------
stability_of <- function(counts, cache, alpha = 0.05, n_boot = 2000,
                         iterations = 100, percentage_steps = 10,
                         test = c("binomial", "bootstrap")) {
  test <- match.arg(test)
  if (sum(counts) == 0) return(NA_real_)
  key <- paste0(paste(counts, collapse = ","), "|", alpha, "|", n_boot, "|",
                iterations, "|", percentage_steps, "|", test)
  if (!is.null(cache[[key]])) return(cache[[key]])

  # The displayed mode count always comes from the bootstrap test, which the
  # ReMoDe paper recommends at small N. remode_stability() re-runs remode() many
  # hundreds of times and inherits the test from the object it is given, so for
  # the *resampling* we may substitute the binomial test: it is ~130x faster
  # (whole grid in ~1 min instead of ~23 min) and on our data it is the more
  # conservative of the two, i.e. it errs towards flagging a classification as
  # unstable. Set test = "bootstrap" to use the slower, more exact route.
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


# -----------------------------------------------------------------------------
# load_involvement_authors_code()
# -----------------------------------------------------------------------------
# Sources the original helper functions from the authors' replication repository
# (https://github.com/mfhstdt/involvement_polarization), so that the analysis
# below runs THEIR code rather than a re-implementation:
#
#   split_involvement()  - step 1: split the sample into involvement quartiles
#   median_AD()          - step 4: median absolute deviation from the middle
#                          category
#   mid_prop()           - step 4: proportion choosing the middle category
#
# Modality (step 2) is taken from the ReMoDe package instead of their ANAM
# function: ReMoDe is the successor method by the same group, and unlike ANAM it
# returns the LOCATION of each mode, which lets us evaluate their "is there a
# mode at the middle category?" criterion automatically instead of by eye.
# -----------------------------------------------------------------------------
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


# -----------------------------------------------------------------------------
# polarization_class()
# -----------------------------------------------------------------------------
# Classification criteria of Hoffstadt et al. (2025, Figure 3): an ordinal
# attitude distribution is classified from its modality AND from whether a mode
# sits at the central (neutral) category.
#
#   0 = not polarised     unimodal
#   1 = weakly polarised  multimodal, but a mode still sits at the middle
#                         category (a moderate "common ground" survives)
#   2 = strongly polarised multimodal with NO mode at the middle category
#                         (the population splits into opposing camps)
# -----------------------------------------------------------------------------
polarization_class <- function(n_modes, mode_positions, middle_index) {
  if (is.na(n_modes) || n_modes < 2) return(0L)
  if (middle_index %in% mode_positions) return(1L)
  2L
}


# -----------------------------------------------------------------------------
# short_scale_codes()
# -----------------------------------------------------------------------------
# Compact axis labels for an ordered k-point scale, so a Likert distribution
# reads at a glance (two humps = bimodal). Full labels are shown in a legend.
# -----------------------------------------------------------------------------
short_scale_codes <- function(k) {
  if (k == 7) return(c("−−−", "−−", "−", "0",
                       "+", "++", "+++"))
  if (k == 5) return(c("−−", "−", "0", "+", "++"))
  as.character(seq_len(k))
}


# -----------------------------------------------------------------------------
# build_involvement_data()
# -----------------------------------------------------------------------------
# Builds the full data cube for the involvement browser: for every belief item,
# every involvement definition, and every 1..5 subgroup, the distribution of
# answers across the scale points (as PERCENTAGES of that subgroup, so groups
# of different size are comparable), plus the subgroup n and SD.
#
# Involvement is defined FOUR ways: once for each individual involvement item,
# and once as the combined score (the mean of the items, kept on the same
# 0-100 scale so the same 5 subgroups apply).
#
# Percentages are used (not counts) because the whole point is to compare the
# SHAPE of the distribution across subgroups of unequal size. The y-axis limit
# per belief is derived from the busiest reasonably-sized subgroup so all of an
# item's small multiples share a stable, readable scale.
#
# Returns a nested list ready to be serialised to JSON for the browser.
# -----------------------------------------------------------------------------
build_involvement_data <- function(values_clean, values_all, labels_all, wording,
                                   belief_prefix = "beliefs",
                                   involvement_prefix = "betrokkenheid",
                                   slider_prefix = NULL, qsf_path = NULL,
                                   remode_boot = 2000, seed = 1,
                                   bin_method = "authors", n_bins = 5,
                                   min_n_rank = 20,
                                   authors_repo = "involvement_polarization",
                                   stability = TRUE, stable_min = 40,
                                   stab_iterations = 100, stab_steps = 10,
                                   stab_test = "binomial",
                                   stability_cache = "remode_stability_cache.rds") {
  # Modality is estimated with the official ReMoDe package (remode::remode);
  # `set.seed` once so its bootstrap p-values are reproducible.
  stopifnot(requireNamespace("remode", quietly = TRUE))
  # steps 1 and 4 use the authors' own helper functions
  load_involvement_authors_code(authors_repo)
  set.seed(seed)

  # memoisation store for the (slow) stability checks, persisted between knits
  stab_cache <- new.env(parent = emptyenv())
  if (stability && file.exists(stability_cache)) {
    old <- readRDS(stability_cache)
    for (nm in names(old)) assign(nm, old[[nm]], envir = stab_cache)
  }
  belief_cols <- select_items(belief_prefix, names(values_clean))
  scale       <- build_scale(values_all, labels_all, belief_cols)
  valid_codes <- as.numeric(scale$code)
  k           <- length(valid_codes)

  # Optionally add the 0-100 policy sliders. They are binned onto the seven
  # labelled policy options from the .qsf so that ReMoDe sees an ordinal
  # distribution with the same number of categories as the belief items; a
  # "Geen mening" answer is not on that ordinal scale and stays NA. The binned
  # values are written into `values_clean` under a temporary name and carry
  # their own category labels, which the browser uses instead of the shared
  # agreement scale.
  slider_labels <- NULL
  if (!is.null(slider_prefix) && !is.null(qsf_path)) {
    anchors <- read_slider_anchors(qsf_path, slider_prefix)
    if (!is.null(anchors) && nrow(anchors) == k) {
      edges <- c(-Inf, (anchors$pos[-k] + anchors$pos[-1]) / 2, Inf)
      slider_cols <- select_items(slider_prefix, names(values_clean))
      for (cl in slider_cols) {
        v <- suppressWarnings(as.numeric(values_clean[[cl]]))
        values_clean[[paste0("__bin_", cl)]] <-
          as.character(cut(v, breaks = edges, labels = FALSE))
      }
      belief_cols   <- c(belief_cols, paste0("__bin_", slider_cols))
      slider_labels <- anchors$label
      names(slider_labels) <- NULL
    }
  }

  # involvement definitions: each individual item, plus the combined mean
  inv_cols <- select_items(involvement_prefix, names(values_clean))
  inv <- lapply(inv_cols, function(col) suppressWarnings(as.numeric(values_clean[[col]])))
  names(inv) <- inv_cols
  combined <- rowMeans(do.call(cbind, inv), na.rm = TRUE)
  combined[is.nan(combined)] <- NA
  inv[["combined"]] <- combined
  def_names <- names(inv)

  # readable label per definition (item wording, or a note for the combination)
  def_labels <- lapply(inv_cols, function(col) item_title(wording[[col]]))
  names(def_labels) <- inv_cols
  def_labels[["combined"]] <- "Alle drie samen (gemiddelde)"

  # 1..n_bins per respondent, per involvement definition. With bin_method =
  # "authors" this calls split_involvement() and therefore yields 4 quartiles,
  # so n_bins is taken from the result rather than assumed.
  bins_of <- lapply(inv, involvement_bins, method = bin_method, n_bins = n_bins)
  if (identical(bin_method, "authors")) n_bins <- 4L

  middle_index <- (k + 1) / 2          # central category (4 on a 1-7 scale)
  midpoint_val <- (min(valid_codes) + max(valid_codes)) / 2

  beliefs <- list()
  for (bcol in belief_cols) {
    belief_values <- suppressWarnings(as.numeric(values_clean[[bcol]]))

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
          rm_fit  <- remode::remode(counts, alpha = 0.05, n_boot = remode_boot)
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
      elig <- which(vapply(per_subgroup, function(s) s$n >= min_n_rank, logical(1)))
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
          sLo <- stability_of(cLo, stab_cache, n_boot = remode_boot,
                              iterations = stab_iterations, percentage_steps = stab_steps,
                              test = stab_test)
          sHi <- stability_of(cHi, stab_cache, n_boot = remode_boot,
                              iterations = stab_iterations, percentage_steps = stab_steps,
                              test = stab_test)
          per_subgroup[[iLo]]$stableUntil <- sLo
          per_subgroup[[iHi]]$stableUntil <- sHi
          states[[dn]] <- per_subgroup      # refresh with the stability values
        }
        # the comparison is flagged as unstable when either end fails to survive
        # `stable_min` percent of the data being removed
        unstable <- as.integer(isTRUE(sLo < stable_min) || isTRUE(sHi < stable_min) ||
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
                      if (is_slider) paste0("[beleid] ", item_title(wording[[src_col]]))
                      else item_title(wording[[bcol]])),
      yLimit = y_limit,
      # slider items are on the policy scale, not the agreement scale
      scaleLabels = if (is_slider) slider_labels else NULL,
      scaleShort  = if (is_slider) as.character(seq_len(k)) else NULL,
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
    saveRDS(as.list(stab_cache), stability_cache)
  }

  list(
    scaleLabels = scale$label,
    scaleShort  = short_scale_codes(k),
    middleIndex = middle_index,      # central category, used to colour its mode
    stability   = stability,
    stableMin   = stable_min,
    stabSteps   = stab_steps,
    stabTest    = stab_test,
    binLabels   = bin_labels,
    binRanges   = bin_ranges,
    binMethod   = bin_method,
    minNRank    = min_n_rank,
    critNames   = c("multimodal at high", "unimodal at low", "SD higher at high",
                    "% middle lower at high", "dispersion higher at high",
                    "no middle mode at high"),
    polNames    = c("not polarised", "weakly polarised", "strongly polarised"),
    defs        = def_names,
    defLabels   = def_labels,
    beliefs     = beliefs
  )
}
