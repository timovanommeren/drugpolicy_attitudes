# =============================================================================
# emotion_appendix.R
# -----------------------------------------------------------------------------
# Shared constants and cross-cutting helpers for the emotion question (section
# B of the Appendix, plus the emotion splits on the descriptive charts).
#
# Most of section B's tables are now written inline in the appendix-emo-*
# chunks of pilot_descriptive_plots.Rmd (each was called from exactly one
# chunk). What's kept here are the pieces reused across multiple call sites,
# or reused by descriptives_interactive.R and the inlined descriptives-data
# chunk (which is sourced/knitted before the appendix-emo-* chunks, so it can
# only call functions defined here, not the other way round) --
# affect_group()/emotion_topic_membership() are called from there, for the
# "emotie" splits on the descriptive charts.
#
# The emotion question asks, for each of five topics, which of four emotions
# the respondent feels (multi-select, with an explicit "geen van deze"). The
# report turns that into 20 emotion x topic binaries plus 5 "geen van deze"
# binaries in the cleaning step; everything here works from those.
#
# DEPENDENCIES: survey_plot_functions.R must be sourced first.
# =============================================================================


EMOTION_TOPICS <- c("alcohol", "tabak", "softdrugs", "harddrugs", "drugsbeleid")
EMOTION_TYPES  <- c("boos", "bang_bezorgd", "hoop", "blij")
EMOTION_NONE   <- "geen_van_deze"

# Which emotions count as positive and which as negative. "hoop" is grouped with
# the positive emotions because it is positively valenced, but see B2: for the
# drugsbeleid topic it behaves ambiguously, which is why the affect index is not
# built on that topic.
POSITIVE_EMOTIONS <- c("hoop", "blij")
NEGATIVE_EMOTIONS <- c("boos", "bang_bezorgd")

# The topics the affect index is built on - the two illegal-drug topics. B2
# shows why: emotions about alcohol, tabak and drugsbeleid carry no signal about
# drug-policy attitudes, and including them only adds noise.
DRUG_TOPICS <- c("softdrugs", "harddrugs")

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
# affect_balance()
# -----------------------------------------------------------------------------
# The affect index defined in B2:
#
#   score = (positive emotions) - (negative emotions), counted over `topics`
#
# Each topic contributes between -2 and +2 (two positive and two negative
# emotions are available), so over the two drug topics the score runs from -4 to
# +4. It is a simple count difference rather than a weighted score: the twenty
# binaries have no latent structure that would justify weights (KMO = .48, alpha
# = .44, strongest inter-item correlation .38), so any weighting would be fitted
# to noise.
# -----------------------------------------------------------------------------
affect_balance <- function(emotions_binary, topics = DRUG_TOPICS)
  emotion_count(emotions_binary, topics, POSITIVE_EMOTIONS) -
  emotion_count(emotions_binary, topics, NEGATIVE_EMOTIONS)


# -----------------------------------------------------------------------------
# affect_group()
# -----------------------------------------------------------------------------
# The four candidate groupings as functions of the score, so each is defined in
# one place. `cut` selects which one. Used by the descriptives-data chunk's
# inlined build (the "emotie" splits on the descriptive charts) and by the
# appendix-emo-setup chunk (the drugsaffect grouping in B7).
#
#   "two"    1 niet-positief   score <= 0
#            2 positief        score > 0
#   "three"  1 negatief        score < 0
#            2 neutraal        score = 0
#            3 positief        score > 0
#   "fourA"  as "three", but the positives are split at score = 1 vs >= 2
#   "fourB"  1 negatief        score < 0
#            2 onverschillig   score = 0 and no emotion ticked on either topic
#            3 gemengd         score = 0 but positive AND negative both ticked
#            4 positief        score > 0
# -----------------------------------------------------------------------------
affect_group <- function(emotions_binary, cut = c("fourB", "three", "fourA", "two")) {
  cut <- match.arg(cut)
  score <- affect_balance(emotions_binary)
  n_pos <- emotion_count(emotions_binary, DRUG_TOPICS, POSITIVE_EMOTIONS)
  switch(cut,
    two   = ifelse(score <= 0, 1L, 2L),
    three = ifelse(score < 0, 1L, ifelse(score == 0, 2L, 3L)),
    fourA = ifelse(score < 0, 1L, ifelse(score == 0, 2L,
            ifelse(score == 1, 3L, 4L))),
    fourB = ifelse(score < 0, 1L,
            ifelse(score == 0 & n_pos == 0, 2L,
            ifelse(score == 0, 3L, 4L))))
}

AFFECT_GROUP_LABELS <- list(
  two   = c("niet-positief", "positief"),
  three = c("negatief", "neutraal", "positief"),
  fourA = c("negatief", "neutraal", "licht positief", "positief"),
  fourB = c("negatief", "onverschillig", "gemengd", "positief"))


# -----------------------------------------------------------------------------
# emotion_topic_membership()
# -----------------------------------------------------------------------------
# The RAW answers to one topic: a respondents x 5 logical matrix, one column per
# answer option, TRUE where that option was ticked. Used by the
# descriptives-data chunk's inlined build for the "emotie" descriptive-chart
# splits.
#
# Unlike the exclusive six-state split (see the appendix-emo-states chunk) the
# columns OVERLAP - a respondent who ticked both "boos" and "bang" is TRUE in
# both, and someone who ticked a positive and a negative emotion appears under
# each rather than being moved to a separate ambivalent group. This is what the
# descriptive charts split on: it shows the answers as given, with no tie-break
# rule to reconstruct, and ambivalence is visible as a respondent appearing in
# two bars rather than as a category of its own.
#
# The consequence is that the groups no longer sum to the sample, which is why
# any split built from this matrix is shown in COUNTS rather than percentages.
# -----------------------------------------------------------------------------
emotion_topic_membership <- function(emotions_binary, topic) {
  options <- c(EMOTION_TYPES, EMOTION_NONE)
  m <- vapply(options, function(e)
    emotion_col(emotions_binary, topic, e) == 1, logical(nrow(emotions_binary)))
  colnames(m) <- unname(EMOTION_LABELS[options])
  m
}


# =============================================================================
# The four additional groupings (B3 - B6)
# =============================================================================
# Each is a rule over the binaries, stated once here so the appendix text and
# every table draw on the same definition (5 call sites across the appendix
# chunks, plus B7's overlap table). All four are returned as factors with
# their levels in a deliberate order, so that group means read left to right.
# -----------------------------------------------------------------------------
emotion_groupings <- function(emotions_binary) {
  has <- function(topics, emotions)
    emotion_count(emotions_binary, topics, emotions) > 0

  list(
    # B3 - which negative emotion, over ALL five topics. Restricting this to the
    # drug topics leaves only 4 anger-only respondents; over all five topics the
    # contrast is estimable, and B3 shows anger is mostly not about drugs anyway.
    `angst versus woede` = factor(
      ifelse(!has(EMOTION_TOPICS, "boos") & !has(EMOTION_TOPICS, "bang_bezorgd"), "geen van beide",
      ifelse(!has(EMOTION_TOPICS, "boos"), "alleen bang",
      ifelse(!has(EMOTION_TOPICS, "bang_bezorgd"), "alleen boos", "bang en boos"))),
      levels = c("geen van beide", "alleen bang", "alleen boos", "bang en boos")),

    # B4 - positive about a legal substance while negative about hard drugs,
    # against the two consistent positions.
    `dubbele maat` = factor(
      ifelse(has("alcohol", POSITIVE_EMOTIONS) & has("harddrugs", NEGATIVE_EMOTIONS), "dubbele maat",
      ifelse(has("alcohol", POSITIVE_EMOTIONS) & has("harddrugs", POSITIVE_EMOTIONS), "consistent positief",
      ifelse(has("alcohol", NEGATIVE_EMOTIONS) & has("harddrugs", NEGATIVE_EMOTIONS), "consistent negatief",
             "overig"))),
      levels = c("consistent negatief", "dubbele maat", "overig", "consistent positief")),

    # B5 - emotion aimed at the policy rather than at a substance.
    `emotie over beleid` = factor(
      ifelse(emotion_col(emotions_binary, "drugsbeleid", "boos") == 1 &
             emotion_col(emotions_binary, "drugsbeleid", "hoop") == 1, "boos en hoopvol",
      ifelse(emotion_col(emotions_binary, "drugsbeleid", "boos") == 1, "alleen boos",
      ifelse(emotion_col(emotions_binary, "drugsbeleid", "hoop") == 1, "alleen hoopvol",
             "geen van beide"))),
      levels = c("geen van beide", "alleen hoopvol", "alleen boos", "boos en hoopvol")),

    # B6 - on how many of the five topics "geen van deze" was chosen. A
    # response-STYLE candidate rather than a substantive grouping, which is why
    # B6 tests it as one. The group names carry the count so the middle group is
    # not left to be guessed at.
    `emotionele betrokkenheid` = {
      n_none <- rowSums(sapply(EMOTION_TOPICS, function(t)
        emotion_col(emotions_binary, t, EMOTION_NONE)))
      factor(ifelse(n_none >= 3, "3-5 keer geen emotie",
             ifelse(n_none == 0, "0 keer geen emotie", "1-2 keer geen emotie")),
             levels = c("3-5 keer geen emotie", "1-2 keer geen emotie",
                        "0 keer geen emotie"))}
  )
}


# -----------------------------------------------------------------------------
# emotion_group_items_table()
# -----------------------------------------------------------------------------
# For one grouping, the items it separates most strongly, with the group means.
# This is what shows that each grouping lights up a different PART of the survey
# rather than being a weaker version of the same thing. 3 call sites (B3, B4,
# B5), so kept as a shared helper rather than duplicated three times.
#
# `items` is a respondents x items numeric matrix (attitude items scored so that
# higher = more pro-liberalisation, plus the policy sliders); `labels` maps
# column names to readable text.
# -----------------------------------------------------------------------------
emotion_group_items_table <- function(group, items, labels, top_n = 4) {
  epsilon_squared <- function(y) {
    ok <- !is.na(y) & !is.na(group); y <- y[ok]; g <- droplevels(factor(group[ok]))
    k <- nlevels(g)
    if (k < 2) return(NA_real_)
    H <- suppressWarnings(stats::kruskal.test(y, g)$statistic)
    max(0, (H - k + 1) / (length(y) - k))
  }
  e <- apply(items, 2, epsilon_squared)
  pick <- order(-e)[seq_len(top_n)]
  out <- data.frame(
    Item = vapply(colnames(items)[pick], function(v)
      if (!is.na(labels[v])) substr(labels[v], 1, 70) else v, character(1)),
    `eps2` = round(e[pick], 3), check.names = FALSE, row.names = NULL)
  means <- t(vapply(pick, function(k)
    round(tapply(items[, k], group, mean, na.rm = TRUE), 1), numeric(nlevels(group))))
  cbind(out, as.data.frame(means, check.names = FALSE))
}
