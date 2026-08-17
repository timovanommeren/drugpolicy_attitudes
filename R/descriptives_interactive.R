# =============================================================================
# descriptives_interactive.R
# -----------------------------------------------------------------------------
# Substance-use grouping and demographic-split definitions shared across the
# report: the interactive descriptive charts (built inline in the
# descriptives-data chunk of pilot_descriptive_plots.Rmd, which used to call a
# build_descriptives_data() defined here), the Appendix's substance tables,
# and B7's "politiek" grouping.
#
# The substance-grouping functions are called once each while `pilot` is being
# assembled; build_demographics() then attaches display metadata (label,
# grouped vs stacked) to the grouping columns pilot already carries.
#
# DEPENDENCIES: survey_plot_functions.R (build_scale, select_items, item_title,
# read_slider_anchors) must be sourced first. build_demographics() also uses
# the emotion constants from emotion_appendix.R, which is sourced later - fine,
# since it is only ever called after every source() has run.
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
build_demographics <- function(pilot) {
  # Each split just wraps a grouping column that `pilot` already carries; this
  # function only adds the display metadata the charts need (a label, and
  # whether the bars are grouped or stacked).
  #
  # NOTE `assign` must be the INTEGER group index, not the factor itself:
  # split_rows() compares it to a bare integer with `==`, and comparing a
  # factor to an integer compares against the LABEL ("links" == "1"), which is
  # never true - every group would silently come out empty. Taking `groups`
  # from levels() keeps the labels and the 1..k codes in lockstep by
  # construction.
  grouped <- function(label, column, mode = "grouped")
    list(label = label, mode = mode,
         groups = levels(column), assign = as.integer(column))

  splits <- list(
    politics  = grouped("Politieke voorkeur",   pilot$politics),
    gender    = grouped("Geslacht",             pilot$gender),
    age       = grouped("Leeftijd",             pilot$age_band, mode = "stacked"),
    substance = grouped("Middelengebruik",      pilot$substance_group),
    history   = grouped("Gebruiksgeschiedenis", pilot$substance_history)
  )

  # ---- emotion splits -------------------------------------------------------
  # One split per emotion topic, on the RAW answers: one group per answer
  # option, and a respondent who ticked two emotions appears under both. These
  # groups therefore OVERLAP, so the split carries a membership matrix instead
  # of an assign vector - sliced straight out of pilot's binary columns.
  # Deliberately NOT the composite indices documented in Appendix B: those need
  # a paragraph to explain, whereas a bar here is simply "the people who ticked
  # this emotion about this topic".
  emotion_options <- c(EMOTION_TYPES, EMOTION_NONE)
  for (topic in EMOTION_TOPICS) {
    membership <- as.matrix(pilot[paste0(topic, "_", emotion_options)]) == 1
    colnames(membership) <- EMOTION_RAW_LABELS
    splits[[paste0("emo_", topic)]] <-
      list(label = paste("Emotie:", topic), mode = "grouped",
           groups = colnames(membership), membership = membership)
  }
  # Drugsaffect summarises the two drug topics at once: the one composite kept
  # on the charts, because it answers a question the per-topic splits cannot -
  # how someone feels about illegal drugs overall. Defined in Appendix B2.
  splits$affect <- grouped("Drugsaffect", pilot$affect_group)

  splits
}
