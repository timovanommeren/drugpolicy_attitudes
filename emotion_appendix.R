# =============================================================================
# emotion_appendix.R
# -----------------------------------------------------------------------------
# Everything behind section B of the Appendix: what respondents answered to the
# emotion question, whether those answers contain any natural grouping, and how
# the candidate groupings are defined.
#
# The emotion question asks, for each of five topics, which of four emotions the
# respondent feels (multi-select, with an explicit "geen van deze"). The report
# turns that into 20 emotion x topic binaries plus 5 "geen van deze" binaries in
# the cleaning step; everything here works from those.
#
# The emphasis is on DEFINITIONS. Each candidate grouping below is stated as an
# explicit rule over the binaries, so that a grouping can be judged on whether
# it means something before it is judged on how much variance it explains.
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


# convenience: the 0/1 column for one topic x emotion combination
emotion_col <- function(emotions_binary, topic, emotion)
  emotions_binary[[paste0(topic, "_", emotion)]]

# how many of a set of emotions the respondent ticked, summed over a set of topics
emotion_count <- function(emotions_binary, topics, emotions)
  rowSums(sapply(topics, function(t)
    rowSums(sapply(emotions, function(e) emotion_col(emotions_binary, t, e)))))


# -----------------------------------------------------------------------------
# emotion_frequency_table()
# -----------------------------------------------------------------------------
# How often each emotion was ticked for each topic. Rows are topics, so each row
# shows that topic's emotional signature. Percentages are of the whole sample and
# do not sum to 100, because the question is multi-select.
# -----------------------------------------------------------------------------
emotion_frequency_table <- function(emotions_binary, n_total = nrow(emotions_binary)) {
  rows <- lapply(EMOTION_TOPICS, function(topic) {
    counts <- vapply(c(EMOTION_TYPES, EMOTION_NONE), function(e)
      sum(emotion_col(emotions_binary, topic, e)), numeric(1))
    out <- data.frame(Onderwerp = topic, check.names = FALSE, row.names = NULL)
    for (e in c(EMOTION_TYPES, EMOTION_NONE))
      out[[EMOTION_LABELS[e]]] <- sprintf("%d (%.0f%%)", counts[e], 100 * counts[e] / n_total)
    out
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# emotion_valence_table()
# -----------------------------------------------------------------------------
# Per topic, each respondent is placed in exactly one of four states:
#
#   alleen negatief   ticked boos and/or bang, no positive emotion
#   alleen positief   ticked hoop and/or blij, no negative emotion
#   ambivalent        ticked at least one of each
#   geen emotie       ticked neither (i.e. "geen van deze")
#
# This is the simplest complete summary of the question, and the basis for the
# groupings in B3 to B6.
# -----------------------------------------------------------------------------
emotion_valence_table <- function(emotions_binary) {
  rows <- lapply(EMOTION_TOPICS, function(topic) {
    pos <- emotion_count(emotions_binary, topic, POSITIVE_EMOTIONS) > 0
    neg <- emotion_count(emotions_binary, topic, NEGATIVE_EMOTIONS) > 0
    data.frame(Onderwerp = topic,
               `alleen negatief` = sum(neg & !pos),
               `alleen positief` = sum(pos & !neg),
               `ambivalent`      = sum(pos & neg),
               `geen emotie`     = sum(!pos & !neg),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}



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
# affect_topic_table()
# -----------------------------------------------------------------------------
# The same index computed over different sets of topics, each correlated with
# the attitude total. This is what identifies WHICH emotions carry information:
# the index only works when it is restricted to the illegal-drug topics.
# -----------------------------------------------------------------------------
affect_topic_table <- function(emotions_binary, attitude_total) {
  subsets <- list(
    `softdrugs + harddrugs`   = DRUG_TOPICS,
    `alleen harddrugs`        = "harddrugs",
    `alleen softdrugs`        = "softdrugs",
    `soft + hard + beleid`    = c("softdrugs", "harddrugs", "drugsbeleid"),
    `alle vijf onderwerpen`   = EMOTION_TOPICS,
    `alleen tabak`            = "tabak",
    `alcohol + tabak`         = c("alcohol", "tabak"),
    `alleen alcohol`          = "alcohol",
    `alleen drugsbeleid`      = "drugsbeleid")
  rows <- lapply(names(subsets), function(nm) {
    score <- affect_balance(emotions_binary, subsets[[nm]])
    data.frame(`Index berekend over` = nm,
               `r met attitude` = sprintf("%.2f",
                 stats::cor(score, attitude_total, method = "spearman")),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}



# -----------------------------------------------------------------------------
# affect_group()
# -----------------------------------------------------------------------------
# The four candidate groupings as functions of the score, so each is defined in
# one place. `cut` selects which one.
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
# emotion_topic_split()
# -----------------------------------------------------------------------------
# The emotional state of each respondent on ONE topic, as six mutually
# exclusive groups: the four emotions, an ambivalent group, and no emotion.
# This is the split the descriptive charts offer, because it needs no index and
# no arithmetic - a bar is simply "the people who ticked this emotion".
#
#   boos           ticked boos, no positive emotion
#   bang/bezorgd   ticked bang, not boos, no positive emotion
#   ambivalent     ticked at least one positive AND at least one negative
#   hoop           ticked hoop, no negative emotion
#   blij           ticked blij, not hoop, no negative emotion
#   geen van deze  ticked none of the four
#
# The question is multi-select, so a respondent can tick two emotions of the
# same valence; the bars have to be mutually exclusive for the percentages and
# confidence intervals to mean anything. Such respondents are placed under the
# RARER of the two - boos before bang, hoop before blij - so that the marked
# emotion is the one that shows. This affects few people (2 to 9 per topic;
# boos+bang: alcohol 2, tabak 9, softdrugs 3, harddrugs 6, drugsbeleid 4).
# Anyone ticking both a positive and a negative emotion goes to "ambivalent"
# regardless, which is the case the ordering below handles first.
# -----------------------------------------------------------------------------
EMOTION_STATE_LABELS <- c("boos", "bang / bezorgd", "ambivalent",
                          "hoop", "blij", "geen van deze")


# -----------------------------------------------------------------------------
# emotion_topic_membership()
# -----------------------------------------------------------------------------
# The RAW answers to one topic: a respondents x 5 logical matrix, one column per
# answer option, TRUE where that option was ticked.
#
# Unlike emotion_topic_split() the columns OVERLAP - a respondent who ticked
# both "boos" and "bang" is TRUE in both, and someone who ticked a positive and
# a negative emotion appears under each rather than being moved to a separate
# ambivalent group. This is what the descriptive charts split on: it shows the
# answers as given, with no tie-break rule to reconstruct, and ambivalence is
# visible as a respondent appearing in two bars rather than as a category of its
# own.
#
# The consequence is that the groups no longer sum to the sample, which is why
# any split built from this matrix is shown in COUNTS rather than percentages.
# -----------------------------------------------------------------------------
EMOTION_RAW_LABELS <- c("boos", "bang / bezorgd", "hoop", "blij", "geen van deze")

emotion_topic_membership <- function(emotions_binary, topic) {
  options <- c("boos", "bang_bezorgd", "hoop", "blij", EMOTION_NONE)
  m <- vapply(options, function(e)
    emotion_col(emotions_binary, topic, e) == 1, logical(nrow(emotions_binary)))
  colnames(m) <- EMOTION_RAW_LABELS
  m
}


emotion_topic_split <- function(emotions_binary, topic) {
  angry   <- emotion_col(emotions_binary, topic, "boos") == 1
  afraid  <- emotion_col(emotions_binary, topic, "bang_bezorgd") == 1
  hopeful <- emotion_col(emotions_binary, topic, "hoop") == 1
  glad    <- emotion_col(emotions_binary, topic, "blij") == 1
  negative <- angry | afraid
  positive <- hopeful | glad

  state <- ifelse(negative & positive, 3L,      # ambivalent, checked first
           ifelse(angry,   1L,
           ifelse(afraid,  2L,
           ifelse(hopeful, 4L,
           ifelse(glad,    5L, 6L)))))
  factor(state, levels = 1:6, labels = EMOTION_STATE_LABELS)
}


# =============================================================================
# The four additional groupings (B3 - B6)
# =============================================================================
# Each is a rule over the binaries, stated once here so the appendix text and
# every table draw on the same definition. All four are returned as factors with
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
# emotion_grouping_overview()
# -----------------------------------------------------------------------------
# One row per grouping: its rule and its group sizes. The overview table at the
# head of B3.
# -----------------------------------------------------------------------------
emotion_grouping_overview <- function(emotions_binary) {
  rules <- c(
    `angst versus woede` = "welke negatieve emotie is aangevinkt, over alle vijf onderwerpen",
    `dubbele maat` = "positief over alcohol maar negatief over harddrugs, tegenover consistente oordelen",
    `emotie over beleid` = "boos en/of hoopvol over het drugsbeleid zelf",
    `emotionele betrokkenheid` = "op hoeveel van de vijf onderwerpen 'geen van deze' is gekozen")
  groups <- emotion_groupings(emotions_binary)
  rows <- lapply(names(groups), function(nm) {
    tab <- table(groups[[nm]])
    data.frame(Indeling = nm, Regel = unname(rules[nm]),
               Groepen = paste(sprintf("%s (%d)", names(tab), as.integer(tab)), collapse = ", "),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# anger_fear_topic_table()
# -----------------------------------------------------------------------------
# Where anger and fear actually occur. The point of B3: anger is far more often
# about tabak than about hard drugs, and almost never about soft drugs.
# -----------------------------------------------------------------------------
anger_fear_topic_table <- function(emotions_binary) {
  data.frame(
    Onderwerp = EMOTION_TOPICS,
    boos = vapply(EMOTION_TOPICS, function(t)
      sum(emotion_col(emotions_binary, t, "boos")), numeric(1)),
    `bang / bezorgd` = vapply(EMOTION_TOPICS, function(t)
      sum(emotion_col(emotions_binary, t, "bang_bezorgd")), numeric(1)),
    check.names = FALSE, row.names = NULL)
}


# -----------------------------------------------------------------------------
# emotion_group_items_table()
# -----------------------------------------------------------------------------
# For one grouping, the items it separates most strongly, with the group means.
# This is what shows that each grouping lights up a different PART of the survey
# rather than being a weaker version of the same thing.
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


# -----------------------------------------------------------------------------
# emotion_grouping_overlap()
# -----------------------------------------------------------------------------
# Cramer's V between every pair of groupings, including the substance and
# political splits. Answers whether the emotion groupings are just restating
# something the report already has.
# -----------------------------------------------------------------------------
emotion_grouping_overlap <- function(groupings) {
  cramers_v <- function(x, y) {
    tab <- table(x, y)
    if (min(dim(tab)) < 2) return(NA_real_)
    sqrt(suppressWarnings(stats::chisq.test(tab)$statistic) /
           (sum(tab) * (min(dim(tab)) - 1)))
  }
  n <- length(groupings)
  m <- matrix(NA_real_, n, n, dimnames = list(names(groupings), names(groupings)))
  for (i in seq_len(n)) for (j in seq_len(n))
    if (i < j) m[i, j] <- round(cramers_v(groupings[[i]], groupings[[j]]), 2)
  out <- as.data.frame(m[-n, -1, drop = FALSE], check.names = FALSE)
  out[is.na(out)] <- ""
  out
}


# -----------------------------------------------------------------------------
# response_quality_table()
# -----------------------------------------------------------------------------
# A battery of standard data-quality / satisficing indicators, compared across
# the groups of `group`. Used in B6 to test whether respondents who tick "geen
# van deze" everywhere are disengaged from the SURVEY or merely unemotional
# about the TOPIC.
#
# Arguments are the pieces the indicators are computed from:
#   raw_items    respondents x items, ORIGINAL codes (not reverse-scored), so
#                that yes-saying can be measured
#   scored_items the same items scored in a common direction, for person fit
#   sliders      the 0-100 policy sliders
#   duration     completion time in seconds
#
# The p-values are Kruskal-Wallis and are NOT corrected for multiple testing;
# with this many indicators roughly one significant result is expected by chance,
# which is the point the section makes.
# -----------------------------------------------------------------------------
response_quality_table <- function(group, raw_items, scored_items, sliders,
                                   duration, involvement = NULL) {
  n <- nrow(raw_items)
  share <- function(mat) rowMeans(matrix(mat, nrow = n), na.rm = TRUE)
  profile <- colMeans(scored_items, na.rm = TRUE)

  indicators <- list(
    `invultijd (minuten, max 40)`        = pmin(duration / 60, 40),
    `langste reeks gelijke antwoorden`   = apply(raw_items, 1, function(r) {
                                              r <- r[!is.na(r)]; max(rle(r)$lengths) }),
    `aantal gebruikte schaalpunten`      = apply(raw_items, 1, function(r)
                                              length(unique(r[!is.na(r)]))),
    `SD over de attitude-items`          = apply(raw_items, 1, stats::sd, na.rm = TRUE),
    `aandeel middenantwoorden (4)`       = share(raw_items == 4),
    `aandeel schaaluiteinden (1 of 7)`   = share(raw_items %in% c(1, 7)),
    `ja-zeggen (ruw gemiddelde)`         = rowMeans(raw_items, na.rm = TRUE),
    `persoon-fit (r met groepsprofiel)`  = apply(scored_items, 1, function(r)
                                              suppressWarnings(stats::cor(r, profile,
                                                use = "complete.obs"))),
    `aandeel sliders op rond getal`      = share(sliders %% 10 == 0),
    `aandeel sliders exact op 50`        = share(sliders == 50),
    `SD over de beleidssliders`          = apply(sliders, 1, stats::sd, na.rm = TRUE),
    `aantal keer 'geen mening'`          = rowSums(is.na(sliders))
  )
  if (!is.null(involvement))
    indicators[["betrokkenheidsslider (0-100)"]] <- involvement

  rows <- lapply(names(indicators), function(nm) {
    x <- indicators[[nm]]
    means <- tapply(x, group, mean, na.rm = TRUE)
    p <- suppressWarnings(stats::kruskal.test(x, group)$p.value)
    data.frame(Indicator = nm,
               setNames(as.data.frame(t(round(means, 2))), levels(group)),
               p = sprintf("%.3f%s", p, ifelse(p < .05, " *", "")),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# emotion_topic_split_table()
# -----------------------------------------------------------------------------
# The six states of emotion_topic_split() for every topic at once - the table
# behind the emotion buttons on the descriptive charts.
# -----------------------------------------------------------------------------
emotion_topic_split_table <- function(emotions_binary) {
  rows <- lapply(EMOTION_TOPICS, function(topic) {
    tab <- table(emotion_topic_split(emotions_binary, topic))
    data.frame(Onderwerp = topic,
               setNames(as.data.frame(t(as.integer(tab))), EMOTION_STATE_LABELS),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}
