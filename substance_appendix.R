# =============================================================================
# substance_appendix.R
# -----------------------------------------------------------------------------
# Everything behind the two substance splits, for the report's Appendix tab.
#
# The Appendix answers three questions:
#   1. What did respondents actually answer?  -> the full, UNCOLLAPSED frequency
#      table and the prevalence / co-use plots
#   2. How do the two splits cut that up?     -> the peak cross-tabulation, which
#      collapses nothing, and the two splits tabulated against each other
#   3. Does the choice matter?                -> the group profiles and the
#      attitude means, reported for both splits side by side
#
# Every number quoted in the report is produced by these functions, so nothing
# has to be updated by hand when more data arrives.
#
# DEPENDENCIES: survey_plot_functions.R and descriptives_interactive.R must be
# sourced first (SUBSTANCE_COLUMNS, LEGAL_SUBSTANCES, ILLICIT_SUBSTANCES,
# substance_intensity(), substance_use_group(), substance_history_group() and
# their label vectors).
# =============================================================================


# Readable substance names, in survey order, for tables and axis labels.
SUBSTANCE_LABELS <- c(alcohol = "Alcohol", nicotine = "Nicotine",
                      cannabis = "Cannabis", psychedelica = "Psychedelica",
                      mdma = "MDMA", cocaine = "Cocaine / crack",
                      speed = "Speed", heroine = "Heroïne",
                      pijnstillers = "Zware pijnstillers / slaappillen")


# -----------------------------------------------------------------------------
# substance_frequency_table()
# -----------------------------------------------------------------------------
# The full answer distribution per substance, with all four options kept APART.
# "nooit" and "niet (in het laatste jaar)" are collapsed for the grouping, so
# this table is the place to see what that collapse costs: the split between the
# two is exactly the lifetime-versus-current distinction.
#
# `skipped` counts respondents who left the item blank. Percentages are of the
# whole sample, so each row sums to 100%.
# -----------------------------------------------------------------------------
substance_frequency_table <- function(values_clean) {
  n_total <- nrow(values_clean)
  rows <- lapply(names(SUBSTANCE_COLUMNS), function(substance) {
    code <- suppressWarnings(as.numeric(values_clean[[SUBSTANCE_COLUMNS[substance]]]))
    n <- vapply(1:4, function(k) sum(code == k, na.rm = TRUE), numeric(1))
    data.frame(
      Middel                    = SUBSTANCE_LABELS[substance],
      `nooit`                   = n[1],
      `niet in het laatste jaar`= n[2],
      `wel eens`                = n[3],
      `vaak`                    = n[4],
      `overgeslagen`            = sum(is.na(code)),
      `ooit gebruikt %`         = round(100 * sum(n[2:4]) / n_total, 1),
      `afgelopen jaar %`        = round(100 * sum(n[3:4]) / n_total, 1),
      check.names = FALSE, row.names = NULL
    )
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# plot_substance_prevalence()
# -----------------------------------------------------------------------------
# Three nested prevalences per substance: ever used, used in the last year, and
# used often. The two gaps are the two splits: the gap between "ooit" and
# "afgelopen jaar" is what gebruiksgeschiedenis cuts on, the gap between
# "afgelopen jaar" and "vaak" is what both splits use for their top two groups.
# -----------------------------------------------------------------------------
plot_substance_prevalence <- function(values_clean) {
  n_total <- nrow(values_clean)
  long <- do.call(rbind, lapply(names(SUBSTANCE_COLUMNS), function(substance) {
    code <- suppressWarnings(as.numeric(values_clean[[SUBSTANCE_COLUMNS[substance]]]))
    data.frame(
      middel = SUBSTANCE_LABELS[substance],
      niveau = factor(c("ooit gebruikt", "afgelopen jaar", "vaak"),
                      levels = c("ooit gebruikt", "afgelopen jaar", "vaak")),
      pct = 100 * c(sum(code >= 2, na.rm = TRUE), sum(code >= 3, na.rm = TRUE),
                    sum(code == 4, na.rm = TRUE)) / n_total,
      row.names = NULL)
  }))
  # order substances by lifetime prevalence, so the drop-off pattern is readable
  order_by <- long[long$niveau == "ooit gebruikt", ]
  long$middel <- factor(long$middel,
                        levels = order_by$middel[order(order_by$pct)])

  ggplot(long, aes(x = middel, y = pct, fill = niveau)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    geom_text(aes(label = round(pct)), position = position_dodge(width = 0.75),
              hjust = -0.25, size = 2.7, colour = "grey25") +
    coord_flip() +
    scale_fill_manual(values = c("ooit gebruikt"  = "#B8CCE4",
                                 "afgelopen jaar" = "#4F76AB",
                                 "vaak"           = "#27496B")) +
    scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
    labs(x = NULL, y = "% van de respondenten", fill = NULL,
         title = "Prevalentie per middel") +
    theme_minimal(base_size = 10) +
    theme(legend.position = "top",
          panel.grid.major.y = element_blank())
}


# -----------------------------------------------------------------------------
# substance_bottleneck_table()
# -----------------------------------------------------------------------------
# How many respondents qualify as a "non-user" under progressively looser
# readings of the word. This is what constrains both splits: the strictest
# readings are far too small to plot, so the first group of either split is a
# compromise rather than a literal group of abstainers.
#
# The last two rows are the first groups of the two splits as implemented.
# -----------------------------------------------------------------------------
substance_bottleneck_table <- function(values_clean) {
  code <- vapply(SUBSTANCE_COLUMNS, function(cl)
    suppressWarnings(as.numeric(values_clean[[cl]])), numeric(nrow(values_clean)))
  all_sub <- names(SUBSTANCE_COLUMNS)

  none_of <- function(substances, threshold)
    sum(rowSums(code[, substances, drop = FALSE] >= threshold, na.rm = TRUE) == 0)

  data.frame(
    `Mogelijke definitie van "niet-gebruiker"` = c(
      "nooit enig middel gebruikt",
      "geen enkel middel in het afgelopen jaar",
      "nooit een illegaal middel gebruikt",
      "geen illegaal middel in het afgelopen jaar",
      "geen illegaal middel afgelopen jaar, legaal hooguit soms"),
    n = c(none_of(all_sub, 2), none_of(all_sub, 3),
          none_of(ILLICIT_SUBSTANCES, 2), none_of(ILLICIT_SUBSTANCES, 3),
          sum(substance_use_group(values_clean) == 1, na.rm = TRUE)),
    `gebruikt als` = c("", "", "gebruiksgeschiedenis groep 1", "",
                       "middelengebruik groep 1"),
    check.names = FALSE, row.names = NULL
  )
}


# -----------------------------------------------------------------------------
# substance_peak_crosstab()
# -----------------------------------------------------------------------------
# Heaviest legal use against heaviest illegal use, on the ORIGINAL four answer
# options - nothing is collapsed, so "nooit" keeps its own row and column.
#
# "Heaviest" means the maximum over a SET of substances, not one substance: the
# rows are the higher of alcohol and nicotine, the columns the highest of the
# six illegal substances. So "vaak" in the columns means at least one illegal
# substance is used often, not all of them.
#
# Both groupings are readable off this single table, which is the point of it:
#   middelengebruik      splits the first two COLUMNS by whether the row is
#                        "vaak" or lighter
#   gebruiksgeschiedenis splits those same people by whether the column is
#                        "nooit" or "vroeger"
# -----------------------------------------------------------------------------
substance_peak_crosstab <- function(values_clean) {
  code <- vapply(SUBSTANCE_COLUMNS, function(cl)
    suppressWarnings(as.numeric(values_clean[[cl]])), numeric(nrow(values_clean)))
  peak <- function(substances)
    factor(apply(code[, substances, drop = FALSE], 1, max), levels = 1:4,
           labels = c("nooit", "vroeger", "soms", "vaak"))
  tab <- table(`zwaarste legale gebruik` = peak(LEGAL_SUBSTANCES),
               `zwaarste illegale gebruik` = peak(ILLICIT_SUBSTANCES))
  out <- as.data.frame.matrix(addmargins(tab))
  names(out)[ncol(out)] <- "totaal"
  rownames(out)[nrow(out)] <- "totaal"
  out
}


# -----------------------------------------------------------------------------
# substance_split_crosstab()
# -----------------------------------------------------------------------------
# The two groupings against each other. Everything off the shared diagonal sits
# in the top-left corner: the two splits agree completely on who uses illegal
# substances currently, and disagree only about how to divide the rest.
# -----------------------------------------------------------------------------
substance_split_crosstab <- function(values_clean) {
  tab <- table(
    middelengebruik = factor(substance_use_group(values_clean), levels = 1:4,
                             labels = SUBSTANCE_GROUP_LABELS),
    gebruiksgeschiedenis = factor(substance_history_group(values_clean),
                                  levels = 1:4, labels = SUBSTANCE_HISTORY_LABELS))
  out <- as.data.frame.matrix(addmargins(tab))
  names(out)[ncol(out)] <- "totaal"
  rownames(out)[nrow(out)] <- "totaal"
  out
}


# -----------------------------------------------------------------------------
# substance_group_profile()
# -----------------------------------------------------------------------------
# What each group actually does, per substance: the percentage using it at all
# in the last year, and the percentage using it often. Confirms the groups mean
# what their labels say.
#
# `group` / `labels` are supplied by the caller, so the same function serves
# both splits.
# -----------------------------------------------------------------------------
substance_group_profile <- function(values_clean, group, labels) {
  intensity <- substance_intensity(values_clean)
  pct <- function(rows, substance, min_level)
    round(100 * mean(intensity[rows, substance] >= min_level, na.rm = TRUE))

  out <- data.frame(Middel = SUBSTANCE_LABELS[names(SUBSTANCE_COLUMNS)],
                    check.names = FALSE, row.names = NULL)
  for (g in seq_along(labels)) {
    rows <- which(group == g)
    out[[paste0(labels[g], " (n=", length(rows), ")")]] <-
      vapply(names(SUBSTANCE_COLUMNS), function(s)
        sprintf("%d%% / %d%%", pct(rows, s, 1), pct(rows, s, 2)), character(1))
  }
  out
}



# -----------------------------------------------------------------------------
# plot_substance_cooccurrence()
# -----------------------------------------------------------------------------
# Spearman correlations between the nine substance items. Spearman rather than
# Pearson because the answers are ordinal with only four points.
#
# This is the empirical case for treating the illicit substances as one bundle
# rather than ranking them by hardness: they correlate strongly with each other
# and weakly with the legal substances.
# -----------------------------------------------------------------------------
plot_substance_cooccurrence <- function(values_clean) {
  mat <- vapply(SUBSTANCE_COLUMNS, function(cl)
    suppressWarnings(as.numeric(values_clean[[cl]])), numeric(nrow(values_clean)))
  colnames(mat) <- SUBSTANCE_LABELS[names(SUBSTANCE_COLUMNS)]
  r <- stats::cor(mat, use = "pairwise.complete.obs", method = "spearman")

  long <- expand.grid(row = rownames(r), col = colnames(r),
                      stringsAsFactors = FALSE)
  long$r <- as.vector(r)
  lev <- colnames(r)
  long$row <- factor(long$row, levels = rev(lev))
  long$col <- factor(long$col, levels = lev)
  long$label <- ifelse(long$row == long$col, "", sprintf("%.2f", long$r))

  ggplot(long, aes(x = col, y = row, fill = r)) +
    geom_tile(colour = "white", size = 0.5) +
    geom_text(aes(label = label), size = 2.6,
              colour = ifelse(abs(long$r) > 0.5, "white", "grey20")) +
    scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                         midpoint = 0, limits = c(-1, 1)) +
    labs(x = NULL, y = NULL, fill = "Spearman r",
         title = "Samenhang tussen middelen") +
    theme_minimal(base_size = 9) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank())
}


# -----------------------------------------------------------------------------
# substance_attitude_table()
# -----------------------------------------------------------------------------
# Mean attitude per group, on the total scale and on both PCA sub-scales, with
# the gaps between adjacent groups. The gaps are the interesting column: they
# show which group boundaries actually matter for attitudes.
#
# `scored_items` is the reverse-scored item matrix built on the Analyses tab;
# `component` is the final component assignment (1 / 2 / NA) for those items.
# -----------------------------------------------------------------------------
substance_attitude_table <- function(values_clean, scored_items, component,
                                     group, labels) {
  score <- function(columns) rowMeans(scored_items[, columns, drop = FALSE], na.rm = TRUE)
  scales <- list(
    `Totaal (alle items)` = score(colnames(scored_items)),
    `C1 morele tolerantie` = score(names(component)[!is.na(component) & component == 1]),
    `C2 verwachte gevolgen` = score(names(component)[!is.na(component) & component == 2])
  )
  gap_names <- paste0("Δ ", labels[-length(labels)], " → ", labels[-1])
  rows <- lapply(names(scales), function(nm) {
    m <- tapply(scales[[nm]], group, mean, na.rm = TRUE)
    data.frame(Schaal = nm,
               setNames(as.data.frame(t(round(m, 2))), labels),
               setNames(as.data.frame(t(round(diff(m), 2))), gap_names),
               check.names = FALSE, row.names = NULL)
  })
  do.call(rbind, rows)
}


