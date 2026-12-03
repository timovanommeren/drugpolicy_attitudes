# =============================================================================
# policy_figures.R
# -----------------------------------------------------------------------------
# The frame behind the policy-slider figures in sections/policy_profiles.Rmd:
#
#   policy_long()        one row per respondent per substance
#   LADDER_SUBSTANCES    which substances those figures cover
#
# NO ggplot CALLS LIVE HERE. The plots are written out in the chunks of
# sections/policy_profiles.Rmd with echo = TRUE, the same split
# sections/linearity.Rmd already makes: the figure is the thing a reader wants
# to see the code for, and a plot built behind a function call is a plot nobody
# can check.
#
# The ridgeline and the explained-variance figure used to be built from here
# too. They now live in data_analysis_both_pilots.Rmd, which computes them from
# the cleaned dataset alone.
# =============================================================================

library(here)

if (!exists("pilot")) source(here("R", "pilot2_data.R"))
source(here("R", "substance_appendix.R"))   # SUBSTANCE_LABELS

RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))


## ---- EDITABLE DECISIONS -----------------------------------------------------
# PIJNSTILLERS IS LEFT OUT OF THE LADDER AND THE CLASS MODEL. Three quarters of
# the sample puts it within one anchor of "alleen op recept", which is where it
# already legally sits, so as an indicator it carries almost no variance and
# would only add a near-constant dimension to the class model. This follows
# POLICY_OUTCOME_SETS in R/linear_models.R, which leaves it out of every outcome
# for a related reason.
LADDER_SUBSTANCES <- setdiff(names(POLICY_COLUMNS), "pijnstillers")
## -----------------------------------------------------------------------------


# ---- One row per respondent per substance -----------------------------------
# Long rather than wide because every figure here is a per-substance panel or a
# per-substance line, and ggplot wants the substance as a column.
#
# `substances` rather than a hard-coded list: a caller may want the eight of
# LADDER_SUBSTANCES or all nine, and that is the only difference between their
# frames.
policy_long <- function(data, substances = names(POLICY_COLUMNS),
                        policy_columns = POLICY_COLUMNS,
                        labels = SUBSTANCE_LABELS) {
  columns <- policy_columns[substances]
  stopifnot(!anyNA(columns), all(columns %in% names(data)))

  long <- data.frame(
    ResponseId = rep(data$ResponseId, length(columns)),
    middel     = rep(substances, each = nrow(data)),
    beleid     = unlist(data[unname(columns)], use.names = FALSE),
    stringsAsFactors = FALSE)
  long <- long[!is.na(long$beleid), ]

  # Ordered by the median of the substance, computed on this frame, so a figure
  # drawn on a subgroup orders itself by that subgroup.
  #
  # DESCENDING: the most permissive substance is level 1. That is the order the
  # ladder plot reads left to right, and the order the profile table reads.
  ranked <- names(sort(tapply(long$beleid, long$middel, median),
                       decreasing = TRUE))
  long$middel <- factor(long$middel, levels = ranked, labels = labels[ranked],
                        ordered = TRUE)
  long
}


if (RUN_STANDALONE) {
  long <- policy_long(pilot, LADDER_SUBSTANCES)
  cat("policy_long():", nrow(long), "rows,", nlevels(long$middel),
      "substances\n\n")
  print(round(tapply(long$beleid, long$middel, median), 1))
}
