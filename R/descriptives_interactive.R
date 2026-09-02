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

# Where support for regulating MDMA starts, on the 0-100 policy slider whose
# anchors run from a ban to free sale. Used by the chart split of the same name.
MDMA_SUPPORT_MIN <- 40


# -----------------------------------------------------------------------------
# substance_gebruik()
# -----------------------------------------------------------------------------
# The four answer options as a 0-based use level per substance:
#
#   1 "nooit"                          -> 0  never used it
#   2 "niet (in het laatste jaar)"     -> 1  used it, but not in the last year
#   3 "wel eens (in het laatste jaar)" -> 2  incidental
#   4 "vaak (in het laatste jaar)"     -> 3  frequent
#
# ALL FOUR LEVELS ARE KEPT. This used to merge 1 and 2 into a single "no use in
# the last year", on the reasoning that the step from never to not-recently is
# a lifetime distinction rather than a frequency one. It is kept apart now
# because that distinction is one of the things the survey is meant to measure:
# someone who stopped years ago and someone who never started are not the same
# respondent, and the substance ladder is built on exactly that difference.
#
# The consequence is that this is now a re-basing of the raw code rather than a
# collapse. `pilot` therefore carries ONE set of substance columns rather than
# two: these levels, named after the substance. SUBSTANCE_COLUMNS still names
# the raw items in the EXPORT, which is what this function reads.
#
# Returns a respondents x 9 integer matrix, columns named after the substances.
# -----------------------------------------------------------------------------
substance_gebruik <- function(values_clean) {
  out <- vapply(SUBSTANCE_COLUMNS, function(column) {
    code <- suppressWarnings(as.numeric(values_clean[[column]]))
    ifelse(is.na(code), NA_integer_, as.integer(code) - 1L)
  }, integer(nrow(values_clean)))

  # vapply drops to a named VECTOR when there is only one respondent, and every
  # grouping below indexes the result as a matrix - `[, substances]` on a vector
  # silently selects the wrong thing or errors. Restored here rather than
  # guarded at each of the three call sites.
  if (is.null(dim(out)))
    out <- matrix(out, nrow = 1L, dimnames = list(NULL, names(out)))
  out
}

# The use levels above, named, so a threshold reads as what it means rather
# than as a number. Every comparison against `substance_gebruik()` below and in
# the report goes through these.
USE_NEVER  <- 0L   # nooit
USE_PAST   <- 1L   # niet in het laatste jaar
USE_SOME   <- 2L   # wel eens in het laatste jaar
USE_OFTEN  <- 3L   # vaak in het laatste jaar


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
  gebruik <- substance_gebruik(values_clean)

  # highest gebruik level reached on any substance of each kind
  max_of <- function(substances)
    apply(gebruik[, substances, drop = FALSE], 1, max, na.rm = FALSE)
  peak_illicit <- max_of(ILLICIT_SUBSTANCES)
  peak_legal   <- max_of(LEGAL_SUBSTANCES)

  # The group definitions are unchanged; only the levels they are read against
  # are. "No illicit use in the last year" is now two levels (never and past)
  # rather than one, which is why the first two lines test `<= USE_PAST`.
  group <- rep(NA_integer_, nrow(values_clean))
  group[peak_illicit <= USE_PAST & peak_legal <= USE_SOME]  <- 1L  # legaal soms
  group[peak_illicit <= USE_PAST & peak_legal == USE_OFTEN] <- 2L  # legaal vaak
  group[peak_illicit == USE_SOME]                           <- 3L  # illegaal soms
  group[peak_illicit == USE_OFTEN]                          <- 4L  # illegaal vaak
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
# The never / not-recently distinction this grouping is built on now survives
# substance_gebruik(), so both steps read off the one use level rather than the
# raw codes being fetched separately for the first.
# -----------------------------------------------------------------------------
substance_history_group <- function(values_clean) {
  peak <- apply(substance_gebruik(values_clean)[, ILLICIT_SUBSTANCES,
                                                  drop = FALSE], 1, max)
  group <- rep(NA_integer_, nrow(values_clean))
  group[peak == USE_NEVER] <- 1L   # illegaal nooit
  group[peak == USE_PAST]  <- 2L   # illegaal vroeger
  group[peak == USE_SOME]  <- 3L   # illegaal soms
  group[peak == USE_OFTEN] <- 4L   # illegaal vaak
  group
}

SUBSTANCE_HISTORY_LABELS <- c("illegaal nooit", "illegaal vroeger",
                              "illegaal soms", "illegaal vaak")


# -----------------------------------------------------------------------------
# substance_ladder_group()
# -----------------------------------------------------------------------------
# Four ordered groups, built for the second pilot, where the split above leaves
# eight people in `illegaal vaak`:
#
#   nooit             has used nothing at all
#   legaal            alcohol or nicotine, never cannabis, never a hard drug
#   cannabis          has used cannabis, never a hard drug
#   overig illegaal   has used psychedelica, MDMA, cocaine, speed or heroine
#
# WHAT IT CLASSIFIES ON. Which substances a person has used, not how often.
# That is the dimension these data actually have: use is close to a perfect
# cumulative ladder - nearly everyone who has used a hard drug has also used
# cannabis and alcohol, and a Guttman scan over the illicit substances ordered
# by prevalence leaves almost no exceptions. A person's highest rung therefore
# summarises their answers with very little loss, whereas a split on frequency
# cuts across that ladder and mixes people who have used quite different things.
#
# WHY CANNABIS IS ITS OWN RUNG rather than grouped either way. Grouped with the
# hard drugs it would dominate them - it is much the most common illicit
# substance here, so "illegal use" would mostly mean "has used cannabis".
# Grouped with alcohol and nicotine it does no work at all: it then decides
# almost nobody's group, because the people it would move are already moved by
# their drinking. On its own rung it separates a group that the other splits
# scatter across their legal categories.
#
# READ THE LABEL CAREFULLY. `cannabis` means "has used cannabis", mostly not
# recently - most of this group last used it more than a year ago. It is not a
# group of current users.
#
# Heavy painkillers are excluded, as in the two splits above: they are legal on
# prescription and the item cannot separate prescribed use from the rest.
# -----------------------------------------------------------------------------
HARD_SUBSTANCES <- c("psychedelica", "mdma", "cocaine", "speed", "heroine")

substance_ladder_group <- function(values_clean) {
  # every rung asks "ever used", which is any level above "nooit" - the
  # distinction substance_gebruik() now keeps
  code <- substance_gebruik(values_clean)
  ever <- function(substances)
    apply(code[, substances, drop = FALSE] > USE_NEVER, 1, any)

  hard     <- ever(HARD_SUBSTANCES)
  cannabis <- ever("cannabis")
  legal    <- ever(LEGAL_SUBSTANCES)

  # assigned from the top rung down, so each respondent lands on the highest one
  # they reach
  group <- rep(NA_integer_, nrow(values_clean))
  group[!hard & !cannabis & !legal] <- 1L
  group[!hard & !cannabis &  legal] <- 2L
  group[!hard &  cannabis]          <- 3L
  group[ hard]                      <- 4L
  group
}

SUBSTANCE_LADDER_LABELS <- c("nooit", "legaal", "cannabis", "hard drugs")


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
    politics  = grouped("Politieke voorkeur", pilot$politics),
    gender    = grouped("Geslacht",           pilot$gender),
    age       = grouped("Leeftijd",           pilot$age_band, mode = "stacked")
  )

  # Which substance split the charts offer depends on which the dataset carries.
  # The second pilot has the substance ladder and uses that alone; the first has
  # the two frequency-based splits it was built on, and keeps both. The buttons
  # in sections/descriptives.Rmd are generated from whatever appears here, so
  # neither report offers a split its data cannot support.
  if (is.null(pilot$substance_ladder)) {

    # ---- pilot 1 --------------------------------------------------------------
    splits$substance <- grouped("Middelengebruik",      pilot$substance_group)
    splits$history   <- grouped("Gebruiksgeschiedenis", pilot$substance_history)

    # One split per emotion topic, on the RAW answers: one group per answer
    # option, and a respondent who ticked two emotions appears under both. These
    # groups therefore OVERLAP, so the split carries a membership matrix instead
    # of an assign vector - sliced straight out of pilot's binary columns.
    emotion_options <- c(EMOTION_TYPES, EMOTION_NONE)
    for (topic in EMOTION_TOPICS) {
      membership <- as.matrix(pilot[paste0(topic, "_", emotion_options)]) == 1
      colnames(membership) <- unname(EMOTION_LABELS[emotion_options])
      splits[[paste0("emo_", topic)]] <-
        list(label = paste("Emotie:", topic), mode = "grouped",
             groups = colnames(membership), membership = membership)
    }
    # Drugsaffect summarises the two drug topics at once. Defined in Appendix B2.
    splits$affect <- grouped("Drugsaffect", pilot$affect_group)

  } else {

    # ---- pilot 2 --------------------------------------------------------------
    splits$substance <- grouped("Middelengebruik", pilot$substance_ladder)

    # The emotion splits are NOT offered here. Their groups overlap - one
    # respondent can tick three emotions and appear in three bars - so they never
    # sum to the sample and a reader cannot compare their heights to anything.
    # The emotion binaries are still on `pilot`; only the chart split is gone.

    # Highest completed education, as the six answer options the survey offers.
    # NOT collapsed: the charts show the answers respondents actually gave, and
    # the smallest of them (gepromoveerd, n = 3) is visible as a small group in
    # the legend rather than folded into a larger one. Stacked for the same
    # reason as the age bands - six series of side-by-side bars over a 7-point
    # scale is 42 bars per chart, which nobody can read.
    splits$opleiding <- grouped("Opleiding", pilot$opleiding_niveau,
                                mode = "stacked")

    # Asked directly by the survey ("Woon je in een middelgrote tot grote
    # stad?"), so this is the answer itself, not a derived grouping.
    splits$stad <- grouped("Woonplaats",
      factor(pilot$stad, levels = 1:2, labels = c("grote stad", "geen grote stad")))

    # Support for regulating MDMA, at the midpoint-ish cut of 40 on the 0-100
    # slider. The two respondents who answered "Geen mening" are NA and appear
    # in neither group rather than being counted as opponents.
    splits$mdma <- grouped("MDMA-regulering",
      factor(ifelse(pilot$beleid_mdma >= MDMA_SUPPORT_MIN, 2L, 1L),
             levels = 1:2, labels = c("tegen", "voor")))
  }

  splits
}
