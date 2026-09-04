# =============================================================================
# emotion_appendix.R
# -----------------------------------------------------------------------------
# Shared constants and cross-cutting helpers for the emotion question (section
# B of the Appendix, plus the emotion splits on the descriptive charts).
#
# Most of section B's tables are written inline in the appendix-emo-* chunks of
# pilot_descriptive_plots.Rmd (each was called from exactly one chunk). What's
# kept here are the pieces reused across several call sites, or reused by
# descriptives_interactive.R and the inlined descriptives-data chunk (which is
# sourced/knitted before the appendix-emo-* chunks, so it can only call
# functions defined here, not the other way round).
#
# The emotion question asks, for each of several topics, which emotions the
# respondent feels (multi-select, with an explicit "geen van deze"). The report
# turns that into one topic x emotion binary per combination plus one "geen van
# deze" binary per topic; everything here works from those. The two instruments
# differ: pilot 1 asked 5 topics x 4 emotions, pilot 2 asked 6 x 3 ("hoop" was
# dropped and `drugsbeleid` was split in two), so nothing here hard-codes a
# count.
#
# DEPENDENCIES: survey_plot_functions.R must be sourced first.
# =============================================================================


# -----------------------------------------------------------------------------
# Topic names: the SHORT CODE is the column stem, the label is for display
# -----------------------------------------------------------------------------
# The emotion question's topics become column names, and the survey's own names
# for them are too long and too varied to use directly - two of pilot 2's are
# whole phrases ("war on drugs", "legalisering van drugs"). Every emotion column
# therefore carries a short stem: `emo_alc`, `emo_soft`, and so on, both for the
# raw multi-select column and for the binaries derived from it
# (`emo_alc_boos`). One prefix makes the whole block selectable at a glance in a
# dataset that a supervisor has to read.
#
# Keyed by the SYNTACTIC form of the survey's own topic text, so each data layer
# looks its topics up here rather than hard-coding the codes. The table spans
# both instruments: pilot 1 asked about `drugsbeleid`, which pilot 2 split into
# `war on drugs` and `legalisering van drugs`.
EMOTION_TOPIC_CODES <- c(
  alcohol                = "emo_alc",
  tabak                  = "emo_tab",
  softdrugs              = "emo_soft",
  harddrugs              = "emo_hard",
  drugsbeleid            = "emo_beleid",   # pilot 1 only
  war_on_drugs           = "emo_wod",      # pilot 2 only
  legalisering_van_drugs = "emo_leg"       # pilot 2 only
)

# The other direction: stem -> readable text, for chart and table labels.
EMOTION_TOPIC_LABELS <- stats::setNames(
  gsub("_", " ", names(EMOTION_TOPIC_CODES)), unname(EMOTION_TOPIC_CODES))

# EMOTION_TOPICS holds the column STEMS, not the display names, so that
# paste0(topic, "_", emotion) is a real column name everywhere it appears.
# Each data layer overrides this with the topics its own instrument asked.
EMOTION_TOPICS <- unname(EMOTION_TOPIC_CODES[
  c("alcohol", "tabak", "softdrugs", "harddrugs", "drugsbeleid")])
EMOTION_TYPES  <- c("boos", "bang_bezorgd", "hoop", "blij")
EMOTION_NONE   <- "geen_van_deze"

# Which emotions count as positive and which as negative. "hoop" is grouped with
# the positive emotions because it is positively valenced, but see B2: for the
# drugsbeleid topic it behaves ambiguously, which is why the affect index is not
# built on that topic.
POSITIVE_EMOTIONS <- c("hoop", "blij")
NEGATIVE_EMOTIONS <- c("boos", "bang_bezorgd")

# The two illegal-drug topics. B2 showed why they are the ones worth singling
# out: emotions about alcohol, tabak and drugsbeleid carry no signal about
# drug-policy attitudes.
DRUG_TOPICS <- unname(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")])

EMOTION_LABELS <- c(boos = "boos", bang_bezorgd = "bang / bezorgd",
                    hoop = "hoop", blij = "blij",
                    geen_van_deze = "geen van deze")

EMOTION_STATE_LABELS <- c("boos", "bang / bezorgd", "ambivalent",
                          "hoop", "blij", "geen van deze")

EMOTION_RAW_LABELS <- c("boos", "bang / bezorgd", "hoop", "blij", "geen van deze")


# convenience: the 0/1 column for one topic x emotion combination
emotion_col <- function(emotions_binary, topic, emotion)
  emotions_binary[[paste0(topic, "_", emotion)]]

# how many of a set of emotions the respondent ticked, summed over a set of topics
#
# Indexing by an explicit vector of column names rather than nesting sapply():
# sapply() drops to a plain vector when handed a single topic or a single
# emotion, and rowSums() then fails with "must be an array of at least two
# dimensions". That is not hypothetical - the second pilot removed the "hoop"
# option, leaving POSITIVE_EMOTIONS one element long. Data-frame `[` keeps its
# shape whatever the length, and names a missing column loudly instead of
# silently contributing NULL.
emotion_count <- function(emotions_binary, topics, emotions)
  rowSums(emotions_binary[as.vector(outer(topics, emotions, paste, sep = "_"))])


# -----------------------------------------------------------------------------
# The emotion items as an item BLOCK, for the correlation screen
# -----------------------------------------------------------------------------
# Every topic x emotion binary, ordered topic-major so the emotions belonging to
# one topic sit next to each other. That ordering is the whole point in a matrix:
# the block is crossed, and adjacency is what lets a within-topic cluster be told
# apart from a within-emotion one by eye.
#
# "geen van deze" is NOT an item here. It is 1 exactly when its topic's other
# boxes are all 0, so its correlations with them are arithmetic rather than
# findings - the same exclusion R/linear_models.R makes, and for the same reason.
#
# Built from EMOTION_TOPICS and EMOTION_TYPES rather than by pattern-matching
# column names: both data layers set those two constants to their own
# instrument's, so this is correct for either pilot without a branch. Pilot 1
# has 5 topics x 4 emotions, pilot 2 has 6 x 3.
emotion_item_columns <- function(topics   = EMOTION_TOPICS,
                                 emotions = EMOTION_TYPES)
  as.vector(t(outer(topics, emotions, paste, sep = "_")))

# Readable labels for those columns: "alcohol - boos".
#
# WHY THE TOPIC HALF IS NOT TAKEN FROM `wording`. The binaries are derived
# columns and `wording` has no entry for them - it is keyed by the EXPORT
# columns, which for this question are the six topic columns Q28_1..Q28_6. The
# topic text is read from those and the emotion half from EMOTION_LABELS, which
# already carries the readable forms ("bang / bezorgd" for bang_bezorgd).
#
# The two pilots' exports disagree about what `wording` holds here: pilot 1
# keeps the full question stem followed by " - <topic>", pilot 2 the bare topic.
# Stripping up to the first " - " is the same idiom the correlation screen
# already uses on item wording, and it leaves a bare topic untouched.
emotion_item_labels <- function(emotion_cols, wording,
                                topics   = EMOTION_TOPICS,
                                emotions = EMOTION_TYPES,
                                sep      = " - ") {
  # EMOTION_TOPICS is built from these columns in survey order by both data
  # layers, so position i of one is position i of the other. Asserted rather
  # than assumed: if it ever stops holding, every label is silently wrong.
  stopifnot(length(emotion_cols) == length(topics))
  topic_text <- sub("^.*? - ", "", gsub("[\r\n]+", " ", unname(wording[emotion_cols])))
  as.vector(t(outer(topic_text, unname(EMOTION_LABELS[emotions]),
                    paste, sep = sep)))
}

# -----------------------------------------------------------------------------
# phi_max(): how large a correlation between two binary items could possibly be
# -----------------------------------------------------------------------------
# cor() on 0/1 columns is the phi coefficient, and phi is bounded by the two base
# rates: two items reach 1.0 only if they are ticked equally often. With base
# rates p <= q,
#
#     max phi = sqrt( p(1-q) / (q(1-p)) )
#
# This matters for reading the emotion matrix rather than for computing it. The
# emotion base rates span .04 to .46, so a large share of the pairs cannot come
# anywhere near the |r| >= 0.5 the other blocks are screened at - a low cell
# there can mean "unrelated" or it can mean "these are ticked too differently
# often for phi to be large", and the two are not the same finding.
phi_max <- function(p, q) {
  lo <- pmin(p, q); hi <- pmax(p, q)
  sqrt((lo * (1 - hi)) / (hi * (1 - lo)))
}

# -----------------------------------------------------------------------------
# What used to live below this line
# -----------------------------------------------------------------------------
# The affect index (affect_balance / affect_group / AFFECT_GROUP_LABELS) and the
# four derived emotion groupings (emotion_groupings, emotion_topic_membership,
# emotion_group_items_table) were removed along with the appendix sections that
# were their only readers - B2 for the affect score, B3-B5 for the groupings and
# B7 for the overlap table between them.
#
# They were summaries built on top of the binaries rather than measurements: the
# affect score in particular counted positive minus negative emotions over the
# two drug topics, which the second instrument made incomparable to the first by
# dropping the "hoop" option. The binaries themselves are untouched and are what
# any of this can be rebuilt from.
