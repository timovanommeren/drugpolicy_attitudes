# ---------------------------------------------------------------------------
# Recruitment monitoring: Prolific participant metadata against the study quotas
#
# Prolific's demographic export lists every submission ever made to the study,
# including the ones that never produced data (RETURNED, TIMED-OUT).  Only
# APPROVED and AWAITING REVIEW submissions occupy a quota slot, so those two
# statuses - and only those - define the collected sample.
#
# The quota targets are the per-cell participant counts entered in Prolific
# (the "Participants" column of the study's quota screens), which sum to the
# full sample of 150.  Because recruitment is only part-way through, a cell is
# not "behind" merely because it sits below its final target: the meaningful
# comparison is against the target pro-rated to the number collected so far.
# Both are carried here so the plots can show observed, pro-rated and final.
# ---------------------------------------------------------------------------

PROLIFIC_EXPORT <- file.path(
  "Data", "metadata_prolific",
  "prolific_demographic_export_6a8832a84fd31a0963c5bb7f.csv"
)

COLLECTED_STATUSES <- c("APPROVED", "AWAITING REVIEW")

QUOTA_TOTAL <- 150

# Quota cells as entered in Prolific.  Education keeps Prolific's own ordering
# (least to most formal schooling); the age quota is a two-bin split.
QUOTA_SEX <- c(Male = 75, Female = 75)

QUOTA_AGE <- c(`18-50` = 75, `51-100` = 75)

QUOTA_EDUCATION <- c(
  `No formal qualifications`                = 2,
  `Secondary education (e.g. GED/GCSE)`     = 23,
  `High school diploma/A-levels`            = 21,
  `Technical/community college`             = 31,
  `Undergraduate degree (BA/BSc/other)`     = 36,
  `Graduate degree (MA/MSc/MPhil/other)`    = 33,
  `Doctorate degree (PhD/other)`            = 1,
  `Don't know / not applicable`             = 3
)

# Prolific exports this label with stray quote characters inside the
# parenthesis; shortened here so it fits on an axis.
EMPLOYMENT_RELABEL <- c(
  "Not in paid work (e.g. homemaker', 'retired or disabled)" =
    "Not in paid work (homemaker/retired/disabled)",
  "Due to start a new job within the next month" =
    "Due to start a new job (<1 month)"
)

read_prolific_metadata <- function(path = PROLIFIC_EXPORT) {
  meta <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  meta <- meta[meta$Status %in% COLLECTED_STATUSES, ]

  meta$age <- as.numeric(meta$Age)
  meta$age_band <- cut(meta$age,
    breaks = c(18, 51, 101), right = FALSE,
    labels = names(QUOTA_AGE)
  )

  employment <- meta$`Employment status`
  hit <- employment %in% names(EMPLOYMENT_RELABEL)
  employment[hit] <- EMPLOYMENT_RELABEL[employment[hit]]
  meta$employment <- employment

  # DATA_EXPIRED is Prolific withdrawing a stale profile answer, not a refusal;
  # it is relabelled rather than dropped so the bars still sum to n.
  expired <- function(x) ifelse(x == "DATA_EXPIRED", "Not disclosed (profile answer expired)", x)
  meta$employment <- expired(meta$employment)
  meta$student <- expired(meta$`Student status`)
  meta$education <- meta$`Highest education level completed`
  meta$ethnicity <- meta$`Ethnicity simplified`
  meta$sex <- meta$Sex
  meta
}

# --- counts ---------------------------------------------------------------

# A quota'd variable: observed count per level, beside the target pro-rated to
# the sample collected so far and the final target for the full 150.
quota_counts <- function(values, quota, n_collected = length(values)) {
  levels_ordered <- union(names(quota), setdiff(sort(unique(values)), names(quota)))
  observed <- table(factor(values, levels = levels_ordered))
  target <- quota[levels_ordered]
  target[is.na(target)] <- 0

  data.frame(
    level = factor(levels_ordered, levels = rev(levels_ordered)),
    observed = as.integer(observed),
    expected_now = unname(target) / QUOTA_TOTAL * n_collected,
    target_final = unname(target),
    row.names = NULL
  )
}

# An unquota'd variable: counts, largest first.
plain_counts <- function(values) {
  observed <- sort(table(values), decreasing = TRUE)
  data.frame(
    level = factor(names(observed), levels = rev(names(observed))),
    observed = as.integer(observed),
    share = as.integer(observed) / length(values),
    row.names = NULL
  )
}

# --- age crossed with education -------------------------------------------

# Prolific enforces quotas one variable at a time: the age quota and the
# education quota are each satisfied on their own margin, and nothing keeps the
# two from being filled by the same people.  These two helpers open up the
# joint table the quota screens never show.

# Education x age band, education kept in the quota's own ordering.
joint_counts <- function(meta) {
  levels_ordered <- names(QUOTA_EDUCATION)
  tab <- table(
    education = factor(meta$education, levels = levels_ordered),
    age_band = meta$age_band
  )
  counts <- as.data.frame(tab, responseName = "n")
  counts$education <- factor(counts$education, levels = rev(levels_ordered))
  counts
}

# ---------------------------------------------------------------------------
# What the participants still to be recruited must look like.
#
# Marginal quotas normally leave the joint profile of the remaining slots
# undetermined - a shortfall on education could be met by a respondent of any
# age.  Here it is determined, but only by an accident of the current counts:
# the 18-50 cell is already at its full target, so every remaining slot has to
# fall in the older band.  The moment that stops being true this function's
# `age_band` column stops being a fact about the remaining respondents and
# becomes an assumption, so it is recomputed from the counts rather than
# hard-coded, and returns NA when more than one age cell still has room.
# ---------------------------------------------------------------------------
remaining_demand <- function(meta) {
  collected <- table(factor(meta$education, levels = names(QUOTA_EDUCATION)))
  shortfall <- pmax(QUOTA_EDUCATION - as.integer(collected), 0)

  age_room <- QUOTA_AGE - table(meta$age_band)[names(QUOTA_AGE)]
  open_bands <- names(QUOTA_AGE)[age_room > 0]

  data.frame(
    education = factor(names(QUOTA_EDUCATION), levels = rev(names(QUOTA_EDUCATION))),
    n = unname(shortfall),
    age_band = if (length(open_bands) == 1) open_bands else NA_character_,
    row.names = NULL
  )
}
