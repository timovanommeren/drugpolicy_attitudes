# =============================================================================
# descriptives_interactive.R
# -----------------------------------------------------------------------------
# Prepares the data for the interactive descriptive charts on the report's first
# tab. Every item question is summarised as counts per response category, both
# overall and split by demographic group, and handed to the browser as JSON; the
# charts themselves are drawn client-side as SVG (see descriptives_browser.js in
# the Rmd). Drawing in the browser is what makes the demographic buttons instant
# and keeps the HTML small - pre-rendering every question x every split would
# otherwise mean hundreds of images.
#
# What each block contributes:
#   beliefs / gedrag_beleid   ordered Likert categories
#   gebruik_ooit              frequency categories + an explicit "overgeslagen"
#                             (skipped) category, so non-response stays visible
#   beleid_voorkeur           the 0-100 slider binned into the 7 policy options
#                             from the .qsf, plus a "Geen mening" category and a
#                             smoothed density of the underlying continuous values
#   betrokkenheid             0-100 slider binned into 5 equal parts, plus density
#   emotions                  the binary emotion variables, per topic
#
# `emotion_topics` / `emotion_names` / `emotion_labels` are the topic list, the
# sanitised emotion suffixes used in the column names, and the readable emotion
# labels - passed in because several emotion labels contain underscores and so
# cannot be parsed back out of the column names.
#
# DEPENDENCIES: survey_plot_functions.R (build_scale, select_items, item_title,
# read_slider_anchors) must be sourced first.
# =============================================================================


# -----------------------------------------------------------------------------
# Substance-use grouping: which column is which substance
# -----------------------------------------------------------------------------
# The nine `gebruik_ooit_*` items in survey order. Named here once so the
# grouping below reads in words rather than in column numbers, and so that
# changing the item order in Qualtrics only requires editing this one vector.
# -----------------------------------------------------------------------------
SUBSTANCE_COLUMNS <- c(
  alcohol   = "gebruik_ooit_1",
  nicotine  = "gebruik_ooit_2",
  cannabis  = "gebruik_ooit_3",
  psychedelica = "gebruik_ooit_4",
  mdma      = "gebruik_ooit_5",
  cocaine   = "gebruik_ooit_6",
  speed     = "gebruik_ooit_7",
  heroine   = "gebruik_ooit_8",
  pijnstillers = "gebruik_ooit_9"
)

# Which substances count as legal, and which as illicit, for the grouping.
# Heavy painkillers / sleeping pills are deliberately in NEITHER set: they are
# legal on prescription, most respondents would not call them a drug, and
# including them only blurred the groups when this was tested.
LEGAL_SUBSTANCES   <- c("alcohol", "nicotine")
ILLICIT_SUBSTANCES <- c("cannabis", "psychedelica", "mdma", "cocaine",
                        "speed", "heroine")


# -----------------------------------------------------------------------------
# substance_intensity()
# -----------------------------------------------------------------------------
# Turns the four answer options into an INTENSITY per substance:
#
#   1 "nooit"                          -> 0  not used in the last year
#   2 "niet (in het laatste jaar)"     -> 0  not used in the last year
#   3 "wel eens (in het laatste jaar)" -> 1  incidental
#   4 "vaak (in het laatste jaar)"     -> 2  frequent
#
# Returns a respondents x 9 integer matrix, columns named after the substances.
# The appendix works from the UNCOLLAPSED codes; this collapse is only used for
# the grouping.
# -----------------------------------------------------------------------------
substance_intensity <- function(values_clean) {
  vapply(SUBSTANCE_COLUMNS, function(column) {
    code <- suppressWarnings(as.numeric(values_clean[[column]]))
    ifelse(is.na(code), NA_integer_,
           ifelse(code <= 2, 0L, ifelse(code == 3, 1L, 2L)))
  }, integer(nrow(values_clean)))
}


# -----------------------------------------------------------------------------
# substance_use_group()
# -----------------------------------------------------------------------------
# Splits respondents into four strata of substance involvement, working from the
# intensities above:
#
#   1 legaal soms    no illicit substance at all, and legal substances at most
#                    incidentally
#   2 legaal vaak    regular alcohol and/or nicotine, but no illicit substance
#   3 illegaal soms  uses illicit substances, but never "vaak"
#   4 illegaal vaak  uses at least one illicit substance "vaak"
#
# The evidence behind these cut-points - the full frequency table, the reason a
# literal non-user group cannot be built, and the comparison against alternative
# definitions - is on the Appendix tab of the report.
#
# Respondents who skipped the substance questions get NA and are reported as
# excluded under the charts rather than being silently dropped.
#
# Returns an integer vector of 1..4 (or NA), the same length as `values_clean`.
# -----------------------------------------------------------------------------
substance_use_group <- function(values_clean) {
  intensity <- substance_intensity(values_clean)

  # highest intensity reached on any substance of each kind
  max_of <- function(substances)
    apply(intensity[, substances, drop = FALSE], 1, max, na.rm = FALSE)
  peak_illicit <- max_of(ILLICIT_SUBSTANCES)
  peak_legal   <- max_of(LEGAL_SUBSTANCES)

  group <- rep(NA_integer_, nrow(values_clean))
  group[peak_illicit == 0 & peak_legal <= 1] <- 1L   # legaal soms
  group[peak_illicit == 0 & peak_legal == 2] <- 2L   # legaal vaak
  group[peak_illicit == 1]                   <- 3L   # illegaal soms
  group[peak_illicit == 2]                   <- 4L   # illegaal vaak
  group
}

# Each label names the HEAVIEST use the group reaches: someone in "legaal vaak"
# uses a legal substance frequently and nothing illegal, someone in "illegaal
# soms" uses illegal substances but never frequently (their legal use may well
# be frequent).
SUBSTANCE_GROUP_LABELS <- c("legaal soms", "legaal vaak",
                            "illegaal soms", "illegaal vaak")


# -----------------------------------------------------------------------------
# substance_history_group()
# -----------------------------------------------------------------------------
# A second, alternative grouping over the same respondents: one ladder of
# involvement with ILLEGAL substances, in four steps.
#
#   1 illegaal nooit    never used any illegal substance                (n = 13)
#   2 illegaal vroeger  used one at some point, but not in the last year (n = 25)
#   3 illegaal soms     uses illegal substances, but never "vaak"        (n = 49)
#   4 illegaal vaak     uses at least one illegal substance "vaak"       (n = 29)
#
# The difference with substance_use_group() is confined to the FIRST TWO GROUPS.
# Both groupings set the same 38 people aside as having used no illegal
# substance in the last year; this one divides them by whether they ever used
# one at all, while substance_use_group() divides them by how heavily they drink
# and smoke. Groups 3 and 4 are exactly the same people in both.
#
# Note this grouping needs the RAW codes, not the intensities: the intensities
# deliberately merge "nooit" with "niet in het laatste jaar", which is precisely
# the distinction this grouping is built on.
# -----------------------------------------------------------------------------
substance_history_group <- function(values_clean) {
  code <- vapply(SUBSTANCE_COLUMNS, function(column)
    suppressWarnings(as.numeric(values_clean[[column]])), numeric(nrow(values_clean)))
  ever_illicit  <- rowSums(code[, ILLICIT_SUBSTANCES, drop = FALSE] >= 2) > 0
  recent_peak   <- apply(substance_intensity(values_clean)[, ILLICIT_SUBSTANCES,
                                                           drop = FALSE], 1, max)
  group <- rep(NA_integer_, nrow(values_clean))
  group[!ever_illicit]                     <- 1L   # illegaal nooit
  group[ever_illicit & recent_peak == 0]   <- 2L   # illegaal vroeger
  group[recent_peak == 1]                  <- 3L   # illegaal soms
  group[recent_peak == 2]                  <- 4L   # illegaal vaak
  group
}

SUBSTANCE_HISTORY_LABELS <- c("illegaal nooit", "illegaal vroeger",
                              "illegaal soms", "illegaal vaak")


# -----------------------------------------------------------------------------
# build_demographics()
# -----------------------------------------------------------------------------
# Defines the demographic splits. Each returns a factor over the respondents,
# with NA for anyone who falls outside the groups being compared; those people
# are counted and reported under the charts rather than silently dropped.
#
# The splits fall into three families, which the report colours differently:
#
#   DEMOGRAFIE
#     politics  : the seven party options collapsed to links / midden / rechts,
#                 following the grouping agreed for this project. Non-voters and
#                 "Anders" have no left-right position and become NA.
#     gender    : Man / Vrouw. "Anders" (n = 1 here) is too small to plot as its
#                 own bar and becomes NA.
#     age       : all seven original age bands, shown stacked.
#   MIDDELEN
#     substance : four strata of substance involvement (see above).
#     history   : four steps of illegal-substance involvement (see above).
#   EMOTIE     (defined in emotion_appendix.R, documented in Appendix B)
#     affect    : affect balance over the two illegal-drug topics.
#     angerfear : which negative emotion was ticked, over all five topics.
#     doubleneg : positive about alcohol but negative about hard drugs.
#     policyemo : anger and/or hope about the drug policy itself.
#
# `emotions_binary` is only needed for the emotion splits; when it is NULL those
# four splits are omitted, so the function still works before the emotion
# variables have been built.
# -----------------------------------------------------------------------------
build_demographics <- function(values_clean, values_all, labels_all,
                               emotions_binary = NULL) {
  code <- function(v) suppressWarnings(as.numeric(values_clean[[v]]))

  pol <- rep(NA_integer_, nrow(values_clean))
  pol[code("stemgedrag") == 1]              <- 1L   # PRO / GroenLinks-PvdA of linkser
  pol[code("stemgedrag") == 2]              <- 2L   # D66
  pol[code("stemgedrag") %in% c(3, 4, 5)]   <- 3L   # CDA/CU/SGP + VVD + JA21/PVV/FvD

  gen <- rep(NA_integer_, nrow(values_clean))
  gen[code("geslacht") == 1] <- 1L
  gen[code("geslacht") == 2] <- 2L

  age_scale <- build_scale(values_all, labels_all, "leeftijd")
  age <- match(values_clean[["leeftijd"]], age_scale$code)

  splits <- list(
    politics = list(label = "Politieke voorkeur", mode = "grouped",
                    groups = c("links", "midden", "rechts"), assign = pol),
    gender   = list(label = "Geslacht", mode = "grouped",
                    groups = c("Man", "Vrouw"), assign = gen),
    age      = list(label = "Leeftijd", mode = "stacked",
                    groups = age_scale$label, assign = age),
    substance = list(label = "Middelengebruik", mode = "grouped",
                     groups = SUBSTANCE_GROUP_LABELS,
                     assign = substance_use_group(values_clean)),
    history   = list(label = "Gebruiksgeschiedenis", mode = "grouped",
                     groups = SUBSTANCE_HISTORY_LABELS,
                     assign = substance_history_group(values_clean))
  )

  # ---- emotion splits -------------------------------------------------------
  # One split per emotion topic, each showing the same six mutually exclusive
  # states (see emotion_topic_split()). Deliberately NOT the composite indices
  # documented in Appendix B: those need a paragraph to explain, whereas a bar
  # here is simply "the people who ticked this emotion about this topic".
  if (!is.null(emotions_binary)) {
    for (topic in EMOTION_TOPICS) {
      # The RAW answers, not a derived state: one group per answer option, and a
      # respondent who ticked two emotions appears under both. See
      # emotion_topic_membership().
      membership <- emotion_topic_membership(emotions_binary, topic)
      splits[[paste0("emo_", topic)]] <-
        list(label = paste("Emotie:", topic), mode = "grouped",
             groups = colnames(membership), membership = membership)
    }
    # Drugsaffect summarises the two drug topics at once: the one composite kept
    # on the charts, because it answers a question the per-topic splits cannot -
    # how someone feels about illegal drugs overall. Defined in Appendix B2.
    splits$affect <- list(label = "Drugsaffect", mode = "grouped",
                          groups = AFFECT_GROUP_LABELS$fourB,
                          assign = affect_group(emotions_binary, "fourB"))
  }

  splits
}


# -----------------------------------------------------------------------------
# counts_by_group()
# -----------------------------------------------------------------------------
# Counts how often each response category occurs, overall and within every
# demographic group. `codes` is an integer vector already mapped onto 1..k.
# -----------------------------------------------------------------------------
# Which respondents belong to group `g` of a split. Most splits assign everyone
# to exactly one group and carry an `assign` vector; the raw emotion splits
# carry a `membership` matrix instead, because their groups OVERLAP - a
# respondent who ticked two emotions belongs to two of them.
split_rows <- function(spec, g) {
  if (!is.null(spec$membership)) return(spec$membership[, g])
  !is.na(spec$assign) & spec$assign == g
}

split_sizes <- function(spec)
  vapply(seq_along(spec$groups), function(g) sum(split_rows(spec, g)), numeric(1))


counts_by_group <- function(codes, k, demographics) {
  out <- list(all = as.integer(tabulate(codes, nbins = k)))
  for (d in names(demographics)) {
    spec <- demographics[[d]]
    out[[d]] <- lapply(seq_along(spec$groups), function(g)
      as.integer(tabulate(codes[split_rows(spec, g)], nbins = k)))
  }
  out
}


# -----------------------------------------------------------------------------
# wilson_ci() / ci_by_group()
# -----------------------------------------------------------------------------
# Uncertainty for the percentages shown when the charts are split by group.
#
# The bars are PROPORTIONS, so the relevant uncertainty is the standard error of
# a proportion (which shrinks with n), not the standard deviation of the answers
# (which does not - it is essentially the same for n = 59 and n = 17 and would
# therefore hide exactly the difference we want to show).
#
# The interval used is Wilson's score interval rather than the textbook
# p +/- 1.96*SE (Wald). At these group sizes Wald behaves badly: it runs below 0%
# or above 100% for the many near-empty categories here, and its coverage is
# poor for small n and extreme p. Wilson always stays inside [0, 100] and has
# much better coverage (Brown, Cai & DasGupta, 2001).
#
# Returned on the PERCENTAGE scale (0-100); the browser rescales to counts where
# the bars show counts.
# -----------------------------------------------------------------------------
wilson_ci <- function(x, n, conf = 0.95) {
  z <- stats::qnorm(1 - (1 - conf) / 2)
  if (n == 0) return(c(NA_real_, NA_real_))
  p <- x / n
  denom  <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / denom
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denom
  100 * c(max(0, centre - half), min(1, centre + half))
}

ci_by_group <- function(counts, demographics, n_all) {
  one <- function(cnt, n) {
    m <- vapply(cnt, wilson_ci, numeric(2), n = n)
    list(lo = round(m[1, ], 1), hi = round(m[2, ], 1))
  }
  out <- list(all = one(counts$all, n_all))
  for (d in names(demographics)) {
    ns <- split_sizes(demographics[[d]])
    out[[d]] <- lapply(seq_along(ns), function(g) one(counts[[d]][[g]], ns[g]))
  }
  out
}


# -----------------------------------------------------------------------------
# density_by_group()
# -----------------------------------------------------------------------------
# Smoothed distribution of the underlying continuous slider values, overall and
# per demographic group, so the bars can be drawn over a continuous curve. The
# curve is scaled to counts (density x n x binwidth) so it is directly
# comparable with the bar heights.
# -----------------------------------------------------------------------------
density_by_group <- function(values, demographics, from = 0, to = 100,
                             binwidth = 100 / 7, n_points = 96) {
  curve <- function(x) {
    x <- x[!is.na(x)]
    # A group of one or two people has no density worth drawing. Returning NULL
    # here would be natural in R, but jsonlite renders an empty list as `{}`,
    # which is TRUTHY in JavaScript - the browser then sails past its "no curve"
    # guard and fails on the missing coordinates. Returning empty coordinate
    # vectors instead keeps the shape of the object intact, so the browser draws
    # a path with no points and simply shows nothing.
    if (length(x) < 3)
      return(list(x = numeric(0), y = numeric(0)))
    d <- stats::density(x, from = from, to = to, n = n_points)
    list(x = round(d$x, 1), y = round(d$y * length(x) * binwidth, 2))
  }
  out <- list(all = curve(values))
  for (d in names(demographics)) {
    spec <- demographics[[d]]
    out[[d]] <- lapply(seq_along(spec$groups), function(g)
      curve(values[split_rows(spec, g)]))
  }
  out
}


# -----------------------------------------------------------------------------
# build_descriptives_data()
# -----------------------------------------------------------------------------
# Assembles the whole cube: one entry per block, each holding its response
# categories and, per item, the counts overall and per demographic group.
# -----------------------------------------------------------------------------
build_descriptives_data <- function(values_clean, values_all, labels_all, wording,
                                    emotions_binary, qsf_path,
                                    emotion_topics, emotion_names, emotion_labels,
                                    slider_bins_involvement = 5) {

  dem <- build_demographics(values_clean, values_all, labels_all, emotions_binary)
  blocks <- list()
  # Names carried over from `wording` would make jsonlite emit a JSON *object*
  # where the browser expects an *array*, so strip them up front.
  emotion_topics <- unname(emotion_topics)
  emotion_names  <- unname(emotion_names)
  emotion_labels <- unname(emotion_labels)

  # ---- ordered Likert blocks ------------------------------------------------
  for (spec in list(list("beliefs", "Opvattingen (beliefs)"),
                    list("gedrag_beleid", "Gedrag"))) {
    cols  <- select_items(spec[[1]], names(values_clean))
    scale <- build_scale(values_all, labels_all, cols)
    items <- lapply(cols, function(cl) {
      codes <- match(values_clean[[cl]], scale$code)
      # mean / SD on the scale points, so the browser can offer the same
      # "order by SD / by mean" toggle as before
      cnt <- counts_by_group(codes, nrow(scale), dem)
      list(title = numbered_item_title(cl, wording),
           mean = round(mean(codes, na.rm = TRUE), 2),
           sd   = round(stats::sd(codes, na.rm = TRUE), 2),
           counts = cnt, ci = ci_by_group(cnt, dem, nrow(values_clean)))
    })
    blocks[[length(blocks) + 1]] <- list(
      id = spec[[1]], title = spec[[2]], categories = scale$label,
      orderable = TRUE, items = items)
  }

  # ---- substance use: an explicit "skipped" category -------------------------
  # This question is the only one without ForceResponse, so a blank is a genuine
  # refusal. Giving it its own category keeps it visible instead of vanishing.
  cols  <- select_items("gebruik_ooit", names(values_clean))
  scale <- build_scale(values_all, labels_all, cols)
  cats  <- c(scale$label, "overgeslagen")
  items <- lapply(cols, function(cl) {
    codes <- match(values_clean[[cl]], scale$code)
    codes[is.na(codes)] <- nrow(scale) + 1L          # blank -> the skipped bin
    valid <- codes[codes <= nrow(scale)]        # exclude "skipped" from mean/SD
    cnt <- counts_by_group(codes, length(cats), dem)
    list(title = numbered_item_title(cl, wording),
         mean = round(mean(valid, na.rm = TRUE), 2),
         sd   = round(stats::sd(valid, na.rm = TRUE), 2),
         counts = cnt, ci = ci_by_group(cnt, dem, nrow(values_clean)))
  })
  blocks[[length(blocks) + 1]] <- list(
    id = "gebruik_ooit", title = "Middelengebruik", categories = cats,
    orderable = TRUE, items = items)

  # ---- policy sliders: 7 policy bins + "Geen mening" + density ---------------
  anchors <- read_slider_anchors(qsf_path, "beleid_voorkeur")
  cols    <- select_items("beleid_voorkeur", names(values_clean))
  k_pol   <- nrow(anchors)
  # bin edges sit half-way between the labelled anchor positions, so every bin
  # is centred on one policy option
  edges <- c(-Inf, (anchors$pos[-k_pol] + anchors$pos[-1]) / 2, Inf)
  items <- lapply(cols, function(cl) {
    val   <- suppressWarnings(as.numeric(values_clean[[cl]]))
    codes <- as.integer(cut(val, breaks = edges, labels = FALSE))
    codes[is.na(val)] <- k_pol + 1L                  # blank = "Geen mening"
    cnt <- counts_by_group(codes, k_pol + 1L, dem)
    list(title = item_title(wording[[cl]]),
         counts  = cnt, ci = ci_by_group(cnt, dem, nrow(values_clean)),
         density = density_by_group(val, dem))
  })
  blocks[[length(blocks) + 1]] <- list(
    id = "beleid_voorkeur", title = "Beleidsvoorkeur",
    categories = c(anchors$label, "Geen mening"),
    anchorPos = anchors$pos, hasDensity = TRUE, items = items)

  # ---- involvement sliders: equal-width bins + density -----------------------
  cols <- select_items("betrokkenheid", names(values_clean))
  nb   <- slider_bins_involvement
  ed   <- seq(0, 100, length.out = nb + 1)
  items <- lapply(cols, function(cl) {
    val   <- suppressWarnings(as.numeric(values_clean[[cl]]))
    codes <- pmin(floor(val / (100 / nb)) + 1L, nb)
    cnt <- counts_by_group(codes, nb, dem)
    list(title = item_title(wording[[cl]]),
         counts  = cnt, ci = ci_by_group(cnt, dem, nrow(values_clean)),
         density = density_by_group(val, dem, binwidth = 100 / nb))
  })
  blocks[[length(blocks) + 1]] <- list(
    id = "betrokkenheid", title = "Betrokkenheid",
    categories = paste0(ed[-length(ed)], "–", ed[-1]),
    anchorPos = (ed[-length(ed)] + ed[-1]) / 2, hasDensity = TRUE, items = items)

  # ---- emotions: share endorsing each emotion, per topic ---------------------
  # The topic and emotion lists are passed in rather than parsed back out of the
  # column names, because several emotion labels themselves contain underscores
  # ("bang_bezorgd", "geen_van_deze") and could not be split off reliably.
  items <- lapply(emotion_topics, function(tp) {
    cls <- paste0(tp, "_", emotion_names)
    # counts here are "number endorsing"; each emotion is its own binary item
    cnt <- list(all = as.integer(colSums(emotions_binary[cls], na.rm = TRUE)))
    for (d in names(dem)) {
      a <- dem[[d]]$assign
      cnt[[d]] <- lapply(seq_along(dem[[d]]$groups), function(g)
        as.integer(colSums(emotions_binary[!is.na(a) & a == g, cls], na.rm = TRUE)))
    }
    list(title = tp, counts = cnt, ci = ci_by_group(cnt, dem, nrow(values_clean)))
  })
  blocks[[length(blocks) + 1]] <- list(
    id = "emotions", title = "Emoties", categories = emotion_labels,
    multi = TRUE, items = items)

  # ---- group sizes and how many respondents fall outside each split ---------
  dem_out <- lapply(names(dem), function(d) {
    spec <- dem[[d]]
    # `overlapping` tells the browser that the groups are not a partition of the
    # sample, so it must show counts: percentages of overlapping groups invite
    # being added up, and they do not add up to anything.
    list(label = spec$label, mode = spec$mode, groups = spec$groups,
         n = as.integer(split_sizes(spec)),
         overlapping = !is.null(spec$membership),
         excluded = as.integer(if (is.null(spec$membership))
                                 sum(is.na(spec$assign))
                               else sum(rowSums(spec$membership) == 0)))
  })
  names(dem_out) <- names(dem)

  list(N = nrow(values_clean), demographics = dem_out, blocks = blocks)
}
