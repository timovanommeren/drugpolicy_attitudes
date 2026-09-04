# =============================================================================
# joined_data.R
# -----------------------------------------------------------------------------
# The data layer for the TWO PILOTS POOLED: 242 respondents, on the questions
# both instruments asked. Exports the same names as R/pilot_data.R and
# R/pilot2_data.R, so every section under sections/ works against it unchanged.
#
# Read R/pilot2_data.R first: this file builds nothing from an export, it
# combines what those two layers produce.
#
# RUNNING IT
#   Rscript R/joined_data.R    - builds `pilot` and prints its shape
#   source("R/joined_data.R")  - builds `pilot` if not already in scope
#
# -----------------------------------------------------------------------------
# TWO COLUMN SETS, AND WHICH ANALYSIS GETS WHICH
# -----------------------------------------------------------------------------
# `pilot` is the WHOLE joined dataset. A question only one wave asked is NA for
# the other's rows and is kept, because most of the report can still use it.
#
# ANALYSIS_COLUMNS is the subset every respondent answered. It exists because no
# respondent answered both questionnaires: a pilot-1-only item and a
# pilot-2-only item have literally ZERO overlapping observations, so their
# correlation is undefined rather than small, and an analysis needing complete
# cases across them would be handed an empty matrix.
#
# Which analyses can take the whole dataset was decided one at a time, not by
# rule:
#
#   descriptives, frequency tables   ALL - every chart is one item
#   correlation matrices             ALL - cor(use = "pairwise.complete.obs");
#                                    a cross-pilot cell comes out NA and the
#                                    matrix already draws those grey
#   involvement x bimodality         ALL - per item, within involvement
#                                    subgroups, on whoever answered it
#   linearity (trend)                n/a - reads only shared blocks
#
#   PCA, factor structure            SHARED - psych::principal() and
#   item & sub-scale analysis        fa.parallel() both REFUSE a correlation
#                                    matrix containing NA ("missing values in
#                                    the correlation matrix do not allow me to
#                                    continue"), which is what a cross-pilot
#                                    pair produces
#   stepwise regressions             SHARED - step() needs the model frame to
#                                    stay fixed as terms enter and leave
#
# WHAT POOLS AND WHAT DOES NOT
#   beleidsvoorkeur   9 of 9      middelengebruik  9 of 9
#   betrokkenheid     3 of 3      demografie       5 of 7
#   beliefs          12 of 21     emotie          16 of 33
#   gedrag            0 of 13  <- the whole block was rewritten between pilots
#
# An empty `gedrag` block in a shared-only analysis is not an error; those
# analyses skip a block with fewer than two items.
# =============================================================================

library(here)
source(here("R", "survey_plot_functions.R"))     # select_items(), build_scale()
source(here("R", "descriptives_interactive.R"))  # substance groupings
source(here("R", "emotion_appendix.R"))          # emotion constants
source(here("R", "qualtrics_qsf.R"))             # answer labels from the .qsf
source(here("R", "codebook.R"))                  # ITEM_CROSSWALK, join_pilots()

SCALE_MIN <- 1
SCALE_MAX <- 7


if (!exists("pilot")) {

# ---- Build both pilots -------------------------------------------------------
# Each data layer builds an object called `pilot` and skips the build if one is
# already in scope, so they cannot be sourced one after the other. Pilot 2 is
# built FIRST, its objects are snapshotted, and the global environment is wiped
# before pilot 1 is built there as usual - the same manoeuvre tests/run_tests.R
# and R/export_datasets.R perform.
#
# The snapshot cannot be avoided by sourcing into an environment of its own:
# each layer calls source() on the shared R/ files, and source() evaluates in
# the GLOBAL environment regardless of where its caller lives.
#
# WHATEVER THE CALLER PUT THERE IS SAVED AND PUT BACK. The wipe below is
# indiscriminate, and the report keeps state in the global environment too -
# `PILOT_DATA`, the name of the data layer to load. Destroying it was not
# harmless: each section's setup reads
#
#     if (!exists("PILOT_DATA")) PILOT_DATA <- "pilot_data.R"
#
# so with it gone the FIRST section quietly fell back to pilot 1's layer, which
# skipped the build (a `pilot` was already in scope) but reset the emotion
# constants to pilot 1's five topics - and the descriptive cube then asked the
# pooled dataset for an `emo_beleid_boos` column it does not have. The symptom
# was three sections away from the cause.
.caller_state <- mget(ls(envir = globalenv()), envir = globalenv())

.p2 <- local({
  source(here("R", "pilot2_data.R"))
  snapshot <- mget(ls(envir = globalenv()), envir = globalenv())
  rm(list = ls(envir = globalenv()), envir = globalenv())
  list2env(snapshot, parent = globalenv())
})
.p1 <- local({
  source(here("R", "pilot_data.R"))
  snapshot <- mget(ls(envir = globalenv()), envir = globalenv())
  rm(list = ls(envir = globalenv()), envir = globalenv())
  list2env(snapshot, parent = globalenv())
})
# The wipe took this file's own sources with it, and the caller's state.
source(here("R", "survey_plot_functions.R"))
source(here("R", "descriptives_interactive.R"))
source(here("R", "emotion_appendix.R"))
source(here("R", "qualtrics_qsf.R"))
source(here("R", "codebook.R"))
list2env(.caller_state, envir = globalenv())
SCALE_MIN <- 1
SCALE_MAX <- 7


# ---- Pool, then keep only what both pilots asked ------------------------------
# join_pilots() renames pilot 1's shared items to their pilot 2 names, suffixes
# any name the two pilots used for DIFFERENT questions, and stacks the two.
# What is kept afterwards is decided by asking each source dataset, not by
# reading a list written out here: an item that stops being shared disappears
# from this layer by itself.
.joined <- join_pilots(.p1$pilot, .p2$pilot)

# A column is shared when it resolves to a real column in BOTH source datasets.
# Asking whether it has no NAs would be a different and wrong test: it would
# also pass a column only one pilot asked but everybody there answered.
# column_origin() already knows how a joined name maps back - through the
# crosswalk for a paired item, through the `_p1`/`_p2` suffix for a collision.
.in_both <- function(column) {
  origin <- column_origin(column, .p1$pilot, .p2$pilot)
  isTRUE(origin$in_1) && isTRUE(origin$in_2)
}
# `pilot` IS THE WHOLE JOINED DATASET. A question only one wave asked is NA for
# the other's rows and is kept, because most of the report can still use it: a
# descriptive chart, a frequency row, a correlation column and an involvement
# subgroup are all computed per item, on whoever answered it.
#
# What cannot use it is any analysis needing COMPLETE CASES across items, and
# those read ANALYSIS_COLUMNS below instead. The distinction is the point: it
# used to be enforced by dropping the columns from the dataset, which also took
# them out of the descriptives, where nothing was wrong with them.
pilot <- .joined

# The columns every respondent answered - what a complete-case analysis may use.
# Both single-pilot layers set this to names(pilot), so the contract is the same
# in all three and a section never has to ask which pilot it is looking at.
#
# `pilot` (the wave marker) is in it by construction and is named first, or the
# vector would carry it twice.
ANALYSIS_COLUMNS <- c("pilot", setdiff(Filter(.in_both, names(.joined)), "pilot"))

# Item-level missingness that was in the source data survives; nothing may be
# introduced by the pooling itself.
stopifnot(nrow(pilot) == nrow(.p1$pilot) + nrow(.p2$pilot),
          !anyDuplicated(pilot$ResponseId))


# ---- The column blocks, resolved once ----------------------------------------
# item_meta describes the twelve items that pooled. Taken from pilot 2's
# metadata, because a shared item carries its pilot 2 name and its pilot 2
# wording, and the direction is the same in both (asserted below).
item_meta <- .p2$item_meta[.p2$item_meta$variable %in% ANALYSIS_COLUMNS, ]
rownames(item_meta) <- item_meta$variable
stopifnot(setequal(item_meta$variable,
                   intersect(names(ITEM_CROSSWALK), ANALYSIS_COLUMNS)))

# The two pilots must agree about which way an item points; if they ever stop
# agreeing, the reverse-scored copies mean different things in the two halves
# of the pooled column and nothing downstream can tell.
.direction_1 <- .p1$item_meta[unname(ITEM_CROSSWALK[item_meta$variable]),
                              "direction_used"]
stopifnot(identical(unname(.direction_1), unname(item_meta$direction_used)))

likert_cols  <- item_meta$variable
slider_cols  <- unname(.p2$POLICY_COLUMNS)
invol_cols   <- select_items("betrokkenheid", names(pilot))
subst_cols   <- unname(.p2$USE_COLUMNS)
reverse_cols <- item_meta$variable[item_meta$reverse_coded == "yes"]
# The demographic questions both instruments asked: `opleiding` is pilot 2's
# and `Q22` ("hoe heb je deze survey gevonden?") pilot 1's, so neither pools.
demo_cols    <- intersect(.p1$demo_cols, .p2$demo_cols)

POLICY_COLUMNS    <- .p2$POLICY_COLUMNS
USE_COLUMNS       <- .p2$USE_COLUMNS
SUBSTANCE_COLUMNS <- .p2$SUBSTANCE_COLUMNS
stopifnot(all(c(slider_cols, subst_cols, invol_cols) %in% names(pilot)))


# ---- The instrument ----------------------------------------------------------
# Pilot 2's pinned .qsf describes every pooled column. The two instruments offer
# the SAME options for the policy sliders, the involvement sliders, the
# gebruik_ooit levels, the age bands and the 7-point agreement scale - which is
# what made pooling them defensible in the first place - so one of them can
# speak for both. Pilot 2's is the one with a snapshot beside its data.
QSF_PATH  <- .p2$QSF_PATH
questions <- qsf_questions(QSF_PATH)
QSF_TAGS  <- .p2$QSF_TAGS

question_scale <- function(columns, multi = FALSE) {
  # THE TWO PILOTS NAME THEIR ATTITUDE ITEMS DIFFERENTLY. Pilot 2's are
  # `beliefs_<block>_<n>`, which strip to a real .qsf tag; pilot 1's are
  # `beliefs_<n>`, which strip to "beliefs" - a tag no instrument has, and
  # pilot 1's own .qsf is gone (see the note in R/pilot_data.R).
  #
  # It does not matter, because every attitude item in either pilot uses the
  # SAME 7-point agreement scale. That was checked when the two were pooled, and
  # it is what makes the items stackable at all, so one lookup answers for all
  # of them rather than a tag being invented for the ones that have none.
  if (length(columns) && all(grepl("^(beliefs|gedrag_beleid)_", columns)))
    return(qsf_scale(QSF_TAGS[["beliefs_crim"]], questions))

  tags   <- unique(sub("_[0-9]+$", "", columns))
  tags   <- ifelse(tags %in% names(QSF_TAGS), QSF_TAGS[tags], tags)
  scales <- lapply(tags, qsf_scale, questions = questions)
  stopifnot(all(vapply(scales, identical, logical(1), scales[[1]])))
  scales[[1]]
}
substance_scale <- .p2$substance_scale

# Wording for EVERY column, under the name it carries here. Pilot 2's text wins
# where both asked the question, because a shared item takes pilot 2's name and
# should read as pilot 2 phrased it; a column only one pilot asked takes that
# pilot's text, under its joined name - which for the rewritten behaviour block
# is `gedrag_beleid_1_p1` and `_p2`, two different questions that would
# otherwise share one entry.
#
# column_origin() is what resolves a joined name back to its source name in each
# pilot, and is the same function the codebook uses, so the two cannot disagree.
wording <- vapply(names(pilot), function(column) {
  origin <- column_origin(column, .p1$pilot, .p2$pilot)
  from_2 <- if (!is.na(origin$name_2)) .p2$wording[origin$name_2] else NA
  from_1 <- if (!is.na(origin$name_1)) .p1$wording[origin$name_1] else NA
  hit <- c(from_2, from_1)
  hit <- hit[!is.na(hit)]
  if (length(hit)) unname(hit[1]) else NA_character_
}, character(1))
names(wording) <- names(pilot)


# ---- Emotions ----------------------------------------------------------------
# The topics and options both instruments offered. Pilot 1 asked five topics
# with four emotions; pilot 2 split `drugsbeleid` into two and dropped "hoop",
# so four topics and three emotions survive into the pooled set.
#
# `geen van deze` IS kept, but it is the one emotion column that does not mean
# quite the same thing in the two halves: in pilot 1 it means "not boos, bang,
# hoop or blij" and in pilot 2 "not boos, bang or blij", because pilot 1 offered
# a fourth option that pilot 2 does not. A pilot-1 respondent could stay out of
# it by ticking `hoop`, which a pilot-2 respondent had no way to express. It is
# already excluded from the correlation block and from the regressions; treat it
# with care in the descriptives, where it does appear.
# Saved under their own names as well, so the re-assert at the bottom of this
# file has something stable to restore from on every later source().
# EVERY topic and emotion the pooled dataset carries, not just the shared ones:
# the descriptive charts and the frequency tables should show all of them. An
# analysis that needs complete cases intersects with ANALYSIS_COLUMNS instead.
JOINED_EMOTION_TOPICS <- union(.p1$EMOTION_TOPICS, .p2$EMOTION_TOPICS)
JOINED_EMOTION_TYPES  <- union(.p1$EMOTION_TYPES,  .p2$EMOTION_TYPES)
EMOTION_TOPICS <- JOINED_EMOTION_TOPICS
EMOTION_TYPES  <- JOINED_EMOTION_TYPES
POSITIVE_EMOTIONS <- intersect(c("hoop", "blij"), EMOTION_TYPES)
NEGATIVE_EMOTIONS <- intersect(c("boos", "bang_bezorgd"), EMOTION_TYPES)
DRUG_TOPICS       <- intersect(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")],
                               EMOTION_TOPICS)
emotion_cols  <- EMOTION_TOPICS

# PILOT 1'S answer scale, which is the UNION of the two: it lists all five
# options (boos, bang/bezorgd, hoop, blij, geen van deze) where pilot 2 dropped
# "hoop" and kept the remaining codes 1, 2, 4, 5. Every code either instrument
# can produce is therefore in it.
#
# Pilot 2's scale would leave pilot-1 respondents who ticked `hoop` decoding to
# NA in the raw-combination chart, which reads as a data fault rather than as
# what it is - an option the first instrument offered and the second did not.
# `hoop` has no shared BINARY, so it appears only in that one descriptive chart.
emotion_scale <- .p1$emotion_scale
stopifnot(all(.p2$emotion_scale$code %in% emotion_scale$code))

# Every binary the pooled dataset holds. A combination one instrument never
# offered - `emo_beleid_hoop` is pilot 1's, `emo_wod_boos` pilot 2's - simply is
# not a column, so the outer product is intersected with what is there.
emotions_binary <- pilot[c("ResponseId",
  intersect(as.vector(outer(EMOTION_TOPICS, c(EMOTION_TYPES, EMOTION_NONE),
                            paste, sep = "_")), names(pilot)))]
stopifnot(length(DRUG_TOPICS) == 2, ncol(emotions_binary) > 1)


# ---- The sample --------------------------------------------------------------
# n_genuine is the two waves' genuine responses summed, so the descriptives
# section's "of N genuine responses, M completed every question" stays true of
# the pooled sample. `dropped` is empty because nobody is dropped HERE - both
# layers applied listwise deletion before this file saw them - and the exclusion
# table in sections/descriptives.Rmd is guarded on exactly that.
n_pilot   <- nrow(pilot)
n_genuine <- .p1$n_genuine + .p2$n_genuine

# Respondents excluded by hand, carried through so the pooled report says so
# too. Only the second pilot has an exclusion list - the first is a convenience
# sample with no Prolific IDs - so this is its count, and `EXCLUDED_IDS_FILE`
# names the file the reader would have to look in.
n_excluded        <- .p2$n_excluded
EXCLUDED_IDS_FILE <- .p2$EXCLUDED_IDS_FILE
dropped   <- .p1$dropped[0, intersect(names(.p1$dropped), names(.p2$dropped)),
                         drop = FALSE]

# `values_clean` is deliberately NOT defined. It is the cleaned RAW export of one
# survey and there is no such thing for two pooled waves. Its only readers are
# three block_frequencies() calls in sections/descriptives.Rmd, which take any
# data frame carrying the columns they name - and are handed `pilot` instead.


# ---- Guards ------------------------------------------------------------------
stopifnot(
  # ANALYSIS_COLUMNS is exactly the columns both pilots asked - no more, so a
  # complete-case analysis cannot pick up a half-empty column, and no fewer, so
  # nothing shared is withheld from one
  all(vapply(setdiff(ANALYSIS_COLUMNS, "pilot"), .in_both, logical(1))),
  setequal(ANALYSIS_COLUMNS,
           c("pilot", Filter(.in_both, names(pilot)))),
  # and every one of them is a real column of the dataset
  all(ANALYSIS_COLUMNS %in% names(pilot)),
  # a column outside it was asked by exactly one wave, so it is NA for the other
  all(vapply(setdiff(names(pilot), ANALYSIS_COLUMNS),
             function(column) anyNA(pilot[[column]]), logical(1))),
  # the twelve analysable items and their scored copies are all present
  all(c(likert_cols, paste0(likert_cols, "_scored")) %in% ANALYSIS_COLUMNS),
  # reverse scoring is its own inverse on the flipped items
  all.equal(pilot[[reverse_cols[1]]],
            (SCALE_MIN + SCALE_MAX) - pilot[[paste0(reverse_cols[1], "_scored")]]),
  # and a no-op on the others
  identical(pilot[[item_meta$variable[item_meta$reverse_coded == "no"][1]]],
            pilot[[paste0(item_meta$variable[item_meta$reverse_coded == "no"][1],
                          "_scored")]]))

rm(.joined, .direction_1, .caller_state)


# ---- Matrix views ------------------------------------------------------------
raw_items    <- as.matrix(pilot[item_meta$variable])
scored_items <- as.matrix(pilot[paste0(item_meta$variable, "_scored")])
colnames(scored_items) <- item_meta$variable
n_complete   <- sum(complete.cases(raw_items))

# ---- Export ------------------------------------------------------------------
# Written out like the other two layers do, so the report's dataset-checks chunk
# can assert that the file a network analysis would load is exactly the dataset
# the report was rendered from. Respondent-level, so .gitignore covers it.
PILOT_RDS <- "pilots_analysis.rds"
saveRDS(pilot, here("Data", PILOT_RDS))
readr::write_csv(pilot, here("Data", "pilots_analysis.csv"))

cat(sprintf("Pooled: %d respondents (%d + %d), %d columns.\n",
            n_pilot, sum(pilot$pilot == 1L), sum(pilot$pilot == 2L), ncol(pilot)))
cat(sprintf("  %d columns asked by both pilots - what a complete-case analysis uses.\n",
            length(ANALYSIS_COLUMNS)))
cat(sprintf("  %d of the %d attitude items pooled; the rest are described and\n",
            length(likert_cols),
            length(unique(c(.p1$item_meta$variable, .p2$item_meta$variable)))))
cat("  correlated, but left out of PCA, the factor structure, the item analysis\n",
    "  and the regressions.\n", sep = "")

} else if (!isTRUE(getOption("knitr.in.progress"))) {
  message("`pilot` is already in scope, so it was NOT rebuilt. ",
          "Run rm(pilot) first (or restart R) to pick up changes to this file.")
}


# ---- Re-asserted on EVERY source() -------------------------------------------
# Every section sources this file again, and this file sources
# emotion_appendix.R at the top, which restores pilot 1's five topics and four
# emotion types. Without this the second section to run would be looking for an
# `emo_beleid_hoop` that the pooled dataset does not carry.
#
# Restored from constants saved during the build rather than re-derived from
# `names(pilot)`. Deriving them looked tidier and was wrong: a topic stem has an
# underscore in it, so stripping the emotion suffix off `emo_alc_boos` by
# pattern also ate the topic, and EMOTION_TOPICS came back EMPTY - which showed
# up only as the emotion chart splits silently disappearing.
EMOTION_TOPICS    <- JOINED_EMOTION_TOPICS
EMOTION_TYPES     <- JOINED_EMOTION_TYPES
POSITIVE_EMOTIONS <- intersect(c("hoop", "blij"), EMOTION_TYPES)
NEGATIVE_EMOTIONS <- intersect(c("boos", "bang_bezorgd"), EMOTION_TYPES)
DRUG_TOPICS       <- unname(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")])
stopifnot(length(EMOTION_TOPICS) > 0, length(EMOTION_TYPES) > 0,
          all(DRUG_TOPICS %in% EMOTION_TOPICS))
