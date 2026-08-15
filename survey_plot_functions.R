# =============================================================================
# survey_plot_functions.R
# -----------------------------------------------------------------------------
# Reusable helper functions for the pilot inspection of the drug-policy
# attitude survey. These functions are generic: they do not contain any
# hard-coded question wording or answer labels. Everything survey-specific is
# read straight from the two Qualtrics exports:
#
#   * the VALUES export  -> supplies the actual data we plot (numeric codes)
#   * the LABELS export  -> supplies the human-readable text for those codes
#                           and the question wording (read once as a codebook)
#
# Because the labels are derived from the export rather than typed into the
# report, changing an item in Qualtrics and re-exporting is enough: the plots
# update themselves. In day-to-day use only the VALUES file needs refreshing;
# the LABELS file is only needed as the codebook.
#
# Pipeline per question:
#   read data -> filter response type -> build code->label scale from labels
#   -> map numeric codes to ordered labels -> count -> plot.
# =============================================================================

library(readr)    # fast, predictable CSV reading
library(dplyr)    # data manipulation
library(tidyr)    # reshaping
library(stringr)  # tidy string handling (splitting, wrapping labels)
library(forcats)  # factor level handling
library(ggplot2)  # plotting


# -----------------------------------------------------------------------------
# read_qualtrics_data()
# -----------------------------------------------------------------------------
# A Qualtrics CSV export has THREE header rows before the data:
#   row 1: short variable names (e.g. "beliefs_1")   <- we keep these as names
#   row 2: the full human-readable question text     <- skipped here
#   row 3: a JSON string with import metadata         <- skipped here
# This reads the file, keeps row 1 as column names, and drops rows 2-3. Every
# column is read as text so numeric codes and labels are handled uniformly;
# we convert to numbers only where needed.
# -----------------------------------------------------------------------------
read_qualtrics_data <- function(path) {
  # Read the WHOLE file (first line becomes the column names) so that quoted
  # cells containing embedded newlines -- e.g. the slider instructions in the
  # question-text row -- are parsed correctly. Then drop the two remaining
  # Qualtrics metadata rows (question text + import JSON) by position. Skipping
  # by physical line instead would cut into those multi-line quoted cells.
  raw <- read_csv(
    path,
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  )
  raw[-(1:2), ]
}


# -----------------------------------------------------------------------------
# read_question_wording()
# -----------------------------------------------------------------------------
# Reads ONLY the second line of a Qualtrics export (the full question text) and
# returns it as a named character vector: variable name -> question text. This
# lets us title every plot with wording taken from the export instead of
# hard-coding it.
# -----------------------------------------------------------------------------
read_question_wording <- function(path) {
  # The wording is the first row after the header. Reading with n_max = 1 (and
  # letting the header supply the names) parses any embedded newlines correctly.
  wording_row <- read_csv(path, n_max = 1,
                          col_types = cols(.default = col_character()),
                          show_col_types = FALSE)
  wording <- as.character(unlist(wording_row[1, ]))
  names(wording) <- names(wording_row)
  wording
}


# -----------------------------------------------------------------------------
# item_title()
# -----------------------------------------------------------------------------
# Matrix questions store their wording as "Shared stem - Sub-item"
# (e.g. "In hoeverre ben je het eens...? - Regulering ..."). For a plot title
# we only want the sub-item, so we drop everything up to and including the
# first " - ". Questions without that separator are returned unchanged.
# -----------------------------------------------------------------------------
item_title <- function(question_text) {
  # Flatten any embedded newlines (e.g. the slider instructions) to spaces,
  # then drop everything up to and including the first " - " so only the
  # matrix sub-item (or the whole question, if there is no separator) remains.
  cleaned <- str_replace_all(question_text, "[\r\n]+", " ")
  cleaned <- str_squish(cleaned)
  str_trim(str_replace(cleaned, "^.*? - ", ""))
}


# -----------------------------------------------------------------------------
# read_slider_anchors()
# -----------------------------------------------------------------------------
# Reads the labelled anchor points of a slider question from the Qualtrics
# survey definition (.qsf). These anchor texts (e.g. the 7 policy definitions
# from "verbod" to "vrije verkoop") are NOT in the data CSV, so they have to
# come from the survey file. Reading them here keeps them in sync: change the
# wording in Qualtrics, re-export the .qsf, and the plots follow.
#
# The anchors are assumed to be spaced evenly across the slider's numeric range
# (Qualtrics places labelled ticks at equal intervals), so their positions are
# seq(min, max, length.out = number_of_labels).
#
# Arguments:
#   qsf_path        : path to the .qsf survey-definition file
#   data_export_tag : the question's export tag (e.g. "beleid_voorkeur")
# Returns:
#   a data frame with columns `pos` (0-100 position) and `label`, or NULL if
#   the question or its labels are not found
# -----------------------------------------------------------------------------
read_slider_anchors <- function(qsf_path, data_export_tag) {
  qsf <- jsonlite::fromJSON(qsf_path, simplifyVector = FALSE)

  for (element in qsf$SurveyElements) {
    if (!identical(element$Element, "SQ")) next
    payload <- element$Payload
    if (!identical(payload$DataExportTag, data_export_tag)) next

    labels <- payload$Labels
    if (is.null(labels)) return(NULL)

    # keep only numeric-keyed anchors (drops the "NA" / no-opinion entry) and
    # order them by their numeric key so the labels run in slider order
    keys     <- names(labels)
    key_nums <- suppressWarnings(as.numeric(keys))
    keys     <- keys[!is.na(key_nums)]
    keys     <- keys[order(key_nums[!is.na(key_nums)])]

    texts <- vapply(keys, function(k) labels[[k]]$Display, character(1))

    slider_min <- as.numeric(payload$Configuration$CSSliderMin %||% 0)
    slider_max <- as.numeric(payload$Configuration$CSSliderMax %||% 100)

    return(data.frame(
      pos   = seq(slider_min, slider_max, length.out = length(texts)),
      label = texts,
      stringsAsFactors = FALSE
    ))
  }
  NULL
}

# small helper: default value when the left side is NULL (like rlang's %||%)
`%||%` <- function(a, b) if (is.null(a)) b else a


# -----------------------------------------------------------------------------
# keep_real_responses()
# -----------------------------------------------------------------------------
# Qualtrics tags each response with a Status code describing how it was made:
#   0 = "IP Address"     -> a genuine response through the distribution link
#   1 = "Survey Preview" -> generated while previewing (not real)
#   2 = "Survey Test"    -> generated by the test tool (not real)
# For a pilot we keep only genuine responses (Status == 0) and drop previews
# and tests. The number removed is reported so the step is transparent.
# Works on the VALUES export, where Status holds the numeric code.
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------
# keep_complete_cases()
# -----------------------------------------------------------------------------
# Listwise deletion: keeps only respondents who answered EVERY survey question,
# i.e. people who completed the survey.
#
# Only genuine answer columns are tested. Qualtrics metadata columns are
# excluded -- in particular "Last Seen Question IDs", which is blank precisely
# for the people who DID finish, so leaving it in would delete everybody.
#
# Note that a blank can also mean a deliberate "Geen mening" / no-opinion click
# (the policy-preference sliders offer one), so listwise deletion removes those
# respondents too. The function reports how many rows it drops and where the
# missings were, so the cost is visible.
#
# Arguments:
#   data      : the (already response-type filtered) values data
#   meta_cols : column names to treat as metadata rather than answers
# Returns:
#   the data with incomplete respondents removed
# -----------------------------------------------------------------------------
QUALTRICS_META_COLS <- c(
  "StartDate", "EndDate", "Status", "IPAddress", "Progress",
  "Duration (in seconds)", "Finished", "RecordedDate", "ResponseId",
  "RecipientLastName", "RecipientFirstName", "RecipientEmail",
  "ExternalReference", "LocationLatitude", "LocationLongitude",
  "DistributionChannel", "UserLanguage", "Q_RecaptchaScore", "Q_Language",
  # Qualtrics writes these two only for people who did NOT finish, so they are
  # blank exactly for the completers. Treating them as answers would delete the
  # whole sample; they must stay on the metadata list.
  "Last Seen Question IDs", "Last Seen Flow Element ID"
)

# `valid_blank_cols` names columns where an empty cell is a REAL answer rather
# than missing data. The policy-preference sliders are the case here: they carry
# a "Geen mening" (no opinion) option, which Qualtrics exports as an empty cell,
# so deleting those rows would throw away valid respondents.
keep_complete_cases <- function(data, meta_cols = QUALTRICS_META_COLS,
                                valid_blank_cols = character(0)) {
  answer_cols <- setdiff(names(data), c(meta_cols, valid_blank_cols))
  is_missing  <- sapply(data[answer_cols], function(x) {
    x[x == ""] <- NA
    is.na(x)
  })
  complete <- rowSums(is_missing) == 0

  message(sprintf(
    "Listwise deletion: kept %d complete respondents, removed %d with missing data (of %d).",
    sum(complete), sum(!complete), nrow(data)
  ))
  data[complete, , drop = FALSE]
}


keep_real_responses <- function(data_values) {
  n_before <- nrow(data_values)
  real <- data_values %>% filter(Status == "0")
  message(sprintf(
    "Response-type filter: kept %d genuine responses, removed %d preview/test rows.",
    nrow(real), n_before - nrow(real)
  ))
  real
}


# -----------------------------------------------------------------------------
# build_scale()
# -----------------------------------------------------------------------------
# Builds an ordered code -> label lookup ("scale") for a set of columns by
# matching the numeric VALUES export to the text LABELS export ON ResponseId.
# Matching on the respondent id (rather than by row position) means the two
# files do NOT have to contain the same rows: you can refresh the values file
# with more responses while keeping an older labels file as the codebook, and
# the mapping is still built from whatever respondents the two files share.
#
# Pooling several columns that share the same answer scale (e.g. all 19 belief
# items) guarantees every scale point is recovered, even if a single item never
# used it. The scale is ordered by the numeric code, which is exactly the
# intended answer order in Qualtrics (1 = most negative ... k = most positive).
#
# Unmapped artefacts are dropped: entries whose label is empty, or whose label
# is simply the code again (a value that had no label, e.g. a stray code left
# over from a test response).
#
# Arguments:
#   values_df, labels_df : the two exports (need NOT be row-aligned)
#   columns              : character vector of column names sharing one scale
#   multi                : TRUE for "check all that apply" columns whose cells
#                          hold several comma-separated codes/labels
# Returns:
#   a tibble with columns `code` (character) and `label`, ordered by code
# -----------------------------------------------------------------------------
build_scale <- function(values_df, labels_df, columns, multi = FALSE) {
  # long form of the codes (values file) and labels (labels file), keyed by
  # respondent and item, then joined so each code meets its label.
  codes_long <- values_df %>%
    select(ResponseId, all_of(columns)) %>%
    pivot_longer(-ResponseId, names_to = "item", values_to = "code")
  labels_long <- labels_df %>%
    select(ResponseId, all_of(columns)) %>%
    pivot_longer(-ResponseId, names_to = "item", values_to = "label")

  paired <- inner_join(codes_long, labels_long, by = c("ResponseId", "item"))

  if (multi) {
    # each cell may hold several comma-separated codes/labels: split and pair
    # them element-by-element within each respondent x item.
    paired <- paired %>%
      mutate(pair = Map(function(cc, ll) {
        tibble(code = str_trim(str_split(cc, ",")[[1]]),
               label = str_trim(str_split(ll, ",")[[1]]))
      }, code, label)) %>%
      select(pair) %>%
      tidyr::unnest(pair)
  } else {
    paired <- paired %>%
      transmute(code = str_trim(code), label = str_trim(label))
  }

  scale <- paired %>%
    filter(code != "", !is.na(code)) %>%
    filter(label != "", label != code) %>%          # drop unmapped artefacts
    count(code, label, name = "freq") %>%
    group_by(code) %>%
    slice_max(freq, n = 1, with_ties = FALSE) %>%    # modal label per code
    ungroup() %>%
    select(code, label)

  # Safety net for the "refresh values only" workflow: if the values file
  # contains a code that the (possibly older) labels file never labelled, keep
  # the answer visible with a clear placeholder instead of silently dropping
  # it. This flags an out-of-date codebook rather than hiding a respondent.
  value_codes <- values_df %>%
    select(all_of(columns)) %>%
    unlist(use.names = FALSE)
  if (multi) value_codes <- unlist(str_split(value_codes, ","))
  value_codes <- str_trim(value_codes)
  value_codes <- value_codes[value_codes != "" & !is.na(value_codes)]
  missing_codes <- setdiff(unique(value_codes), scale$code)
  if (length(missing_codes) > 0) {
    scale <- bind_rows(
      scale,
      tibble(code = missing_codes,
             label = paste0("(code ", missing_codes, " - not in labels file)"))
    )
  }

  scale %>%
    mutate(code_num = suppressWarnings(as.numeric(code))) %>%
    arrange(code_num) %>%
    select(code, label)
}


# -----------------------------------------------------------------------------
# tabulate_question()
# -----------------------------------------------------------------------------
# Turns one question column (numeric codes from the VALUES export) into a tidy
# count table using a scale from build_scale(). Every scale point appears, even
# with a count of 0, so bars are comparable across items. Missing answers
# (blank cells) are excluded and reported via the `n_valid` attribute.
#
# Arguments:
#   values_df : the VALUES export (filtered to real responses)
#   column    : the column to tabulate
#   scale     : a code -> label tibble from build_scale()
#   multi     : TRUE for "check all that apply" columns
# Returns:
#   a tibble (category, n); attribute "n_valid" holds the number of respondents
# -----------------------------------------------------------------------------
tabulate_question <- function(values_df, column, scale, multi = FALSE) {
  raw <- values_df[[column]]
  raw[raw == ""] <- NA

  if (multi) {
    n_valid <- sum(!is.na(raw))
    codes   <- str_trim(unlist(str_split(raw[!is.na(raw)], ",")))
  } else {
    n_valid <- sum(!is.na(raw))
    codes   <- raw[!is.na(raw)]
  }

  # translate numeric codes to their ordered labels
  labelled <- factor(
    scale$label[match(codes, scale$code)],
    levels = scale$label
  )

  counts <- as_tibble(as.data.frame(table(category = labelled),
                                    stringsAsFactors = FALSE)) %>%
    rename(n = Freq) %>%
    mutate(category = factor(category, levels = scale$label))

  attr(counts, "n_valid") <- n_valid
  counts
}


# -----------------------------------------------------------------------------
# plot_bar_vertical()
# -----------------------------------------------------------------------------
# Vertical bar plot for ordered-scale (Likert / frequency) items: the answer
# options run along the x-axis at a 45-degree angle, counts on the y-axis. A
# shared y-axis limit (`y_limit`) is passed in so a whole block of items uses
# the SAME scale, which makes the small multiples easy to scan and compare.
#
# Arguments:
#   count_table : output of tabulate_question()
#   title       : plot title (the item wording)
#   y_limit     : upper limit of the y-axis, shared across the block
#   n_valid     : number of respondents who answered (shown in subtitle)
#   stats_text  : optional "mean = .., SD = .." string appended to the subtitle
#   mean_pos    : optional x-position (in scale-point space) for a dashed mean
#                 reference line
# Returns:
#   a ggplot object
# -----------------------------------------------------------------------------
plot_bar_vertical <- function(count_table, title, y_limit, n_valid = NULL,
                              stats_text = NULL, mean_pos = NULL) {
  subtitle <- if (!is.null(n_valid)) paste0("n = ", n_valid, " respondents") else NULL
  if (!is.null(stats_text)) {
    subtitle <- paste0(c(subtitle, stats_text), collapse = "  |  ")
  }

  p <- ggplot(count_table, aes(x = category, y = n)) +
    geom_col(fill = "#3B6EA5", width = 0.75) +
    geom_text(aes(label = n), vjust = -0.4, size = 3, colour = "grey20")

  # dashed line at the mean response (positioned in scale-point space)
  if (!is.null(mean_pos)) {
    p <- p + geom_vline(xintercept = mean_pos, linetype = "dashed",
                        colour = "#B22222")
  }

  p +
    scale_y_continuous(limits = c(0, y_limit),
                       breaks = scales::breaks_pretty(),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(
      title = str_wrap(title, width = 60),
      subtitle = subtitle,
      x = NULL,
      y = "Number of respondents"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 11),
      plot.subtitle = element_text(colour = "grey40", size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.y = element_blank()
    )
}


# -----------------------------------------------------------------------------
# plot_bar_horizontal()
# -----------------------------------------------------------------------------
# Horizontal bar plot, kept for questions with long answer labels (background
# questions, and the "check all that apply" emotion question) where turning the
# labels vertical would be unreadable. Bars are ordered by the scale; the count
# is printed at the end of each bar.
#
# Arguments:
#   count_table : output of tabulate_question()
#   title       : plot title
#   n_valid     : number of respondents who answered
#   subtitle    : optional custom subtitle (used for multi-answer note)
# Returns:
#   a ggplot object
# -----------------------------------------------------------------------------
plot_bar_horizontal <- function(count_table, title, n_valid = NULL,
                                subtitle = NULL) {
  if (is.null(subtitle) && !is.null(n_valid)) {
    subtitle <- paste0("n = ", n_valid, " respondents")
  }

  ggplot(count_table, aes(x = n, y = fct_rev(category))) +
    geom_col(fill = "#3B6EA5", width = 0.7) +
    geom_text(aes(label = n), hjust = -0.3, size = 3.3, colour = "grey20") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(
      title = str_wrap(title, width = 70),
      subtitle = subtitle,
      x = "Number of respondents",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 11),
      plot.subtitle = element_text(colour = "grey40", size = 9),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.text.y = element_text(colour = "grey10")
    )
}


# -----------------------------------------------------------------------------
# count_values()
# -----------------------------------------------------------------------------
# Counts a plain character column that is already its own label (e.g. the
# metadata columns UserLanguage), without needing a code -> label scale.
# Missing values are excluded and reported via the "n_valid" attribute.
#
# Arguments:
#   x              : a character vector to count
#   ordered_levels : optional display order; if NULL, ordered by frequency
# Returns:
#   a tibble (category, n); attribute "n_valid" holds the number answered
# -----------------------------------------------------------------------------
count_values <- function(x, ordered_levels = NULL) {
  x[x == ""] <- NA
  n_valid <- sum(!is.na(x))
  x <- x[!is.na(x)]

  if (is.null(ordered_levels)) {
    counts <- as_tibble(as.data.frame(table(category = x),
                                      stringsAsFactors = FALSE)) %>%
      rename(n = Freq) %>%
      arrange(desc(n)) %>%
      mutate(category = fct_inorder(category))
  } else {
    x <- factor(x, levels = ordered_levels)
    counts <- as_tibble(as.data.frame(table(category = x),
                                      stringsAsFactors = FALSE)) %>%
      rename(n = Freq) %>%
      mutate(category = factor(category, levels = ordered_levels))
  }

  attr(counts, "n_valid") <- n_valid
  counts
}


# -----------------------------------------------------------------------------
# plot_duration_bars()
# -----------------------------------------------------------------------------
# One bar per respondent showing how long they took to complete the survey,
# sorted from fastest to slowest and expressed in minutes. This makes speeders
# (implausibly fast) and long-tail outliers (left the tab open) easy to spot.
#
# Completion times are very heavy-tailed: a few respondents leave the tab open
# for hours, which would flatten everyone else onto the axis. So the y-axis is
# capped at a sensible threshold; respondents above it are drawn at the cap in
# orange and counted in the subtitle, keeping the bulk of the distribution
# readable while still flagging the extreme cases. A dashed line marks the
# median of the within-cap responses (the capped outliers are excluded from
# that median). Sorted respondent ids carry no meaning, so the x-axis is blank.
#
# Arguments:
#   durations_seconds : the "Duration (in seconds)" column (character/numeric)
#   title             : plot title
#   cap_minutes       : y-axis cap; if NULL, uses the 85th percentile rounded
#                       up to the nearest 5 minutes (at least 20). The tail of
#                       completion times is so long (tab left open) that a
#                       higher percentile would still flatten the bulk.
# Returns:
#   a ggplot object
# -----------------------------------------------------------------------------
plot_duration_bars <- function(durations_seconds,
                               title = "Completion time per respondent",
                               cap_minutes = NULL) {
  minutes <- suppressWarnings(as.numeric(durations_seconds)) / 60
  minutes <- sort(minutes[!is.na(minutes)])
  n   <- length(minutes)

  # data-driven cap so the readable bulk is not flattened by extreme outliers
  if (is.null(cap_minutes)) {
    cap_minutes <- max(20, ceiling(as.numeric(quantile(minutes, 0.85)) / 5) * 5)
  }

  df <- data.frame(
    respondent = seq_len(n),
    shown      = pmin(minutes, cap_minutes),   # bar HEIGHT only (display clip)
    over_cap   = minutes > cap_minutes
  )
  n_over <- sum(df$over_cap)

  # Median of the WITHIN-CAP responses only: the capped (slowest) respondents
  # are EXCLUDED, so the median reflects the typical completion time among the
  # bulk drawn to scale, not the long tab-left-open tail.
  med <- median(minutes[minutes <= cap_minutes])

  subtitle <- paste0("n = ", n, " respondents; median ", round(med, 1),
                     " min (excluding capped)")
  if (n_over > 0) {
    subtitle <- paste0(subtitle, "; ", n_over, " took > ", cap_minutes,
                       " min (clipped, shown in orange)")
  }

  ggplot(df, aes(x = respondent, y = shown, fill = over_cap)) +
    geom_col(width = 0.85) +
    geom_hline(yintercept = med, linetype = "dashed", colour = "grey40") +
    scale_fill_manual(values = c(`FALSE` = "#3B6EA5", `TRUE` = "#D9822B"),
                      guide = "none") +
    coord_cartesian(ylim = c(0, cap_minutes)) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Respondent (each bar = one respondent, sorted fastest to slowest)",
      y = "Completion time (minutes)"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 11),
      plot.subtitle = element_text(colour = "grey40", size = 9),
      axis.text.x = element_blank(),          # sorted ids are not meaningful
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank()
    )
}


# -----------------------------------------------------------------------------
# plot_slider_histogram()
# -----------------------------------------------------------------------------
# Slider questions produce a (near-)continuous value from 0 to 100, so the
# bar-plot equivalent is a histogram. This shows whether answers spread out,
# clump at the ends, or all sit in the middle -- exactly what you want when
# checking whether a slider item behaves well.
#
# Arguments:
#   values   : character vector of slider values for one item (VALUES export)
#   title    : plot title (item wording)
#   binwidth : width of each bin (default 10 -> ten bins across 0-100)
#   anchors  : optional data frame (pos, label) from read_slider_anchors(). When
#              supplied, the labelled anchor points are drawn as the x-axis tick
#              labels (angled) with a faint guide line at each, so the reader can
#              read a slider value directly as a policy definition. When NULL the
#              axis stays a plain 0-100 numeric scale.
#   x_lab    : x-axis title used only when no anchors are supplied
# Returns:
#   a ggplot object
# -----------------------------------------------------------------------------
plot_slider_histogram <- function(values, title, binwidth = 10,
                                  anchors = NULL, x_lab = "Slider value") {
  numeric_values <- suppressWarnings(as.numeric(values))
  numeric_values <- numeric_values[!is.na(numeric_values)]
  n  <- length(numeric_values)
  m  <- mean(numeric_values)
  sd <- if (n >= 2) sd(numeric_values) else NA_real_

  subtitle <- paste0("n = ", n, " (slider 0-100)  |  mean = ", round(m, 1),
                     ", SD = ", ifelse(is.na(sd), "-", round(sd, 1)))

  p <- ggplot(data.frame(value = numeric_values), aes(x = value))

  # faint guide lines at the labelled anchor positions (drawn under the bars)
  if (!is.null(anchors)) {
    p <- p + geom_vline(xintercept = anchors$pos, colour = "grey88")
  }

  p <- p +
    geom_histogram(binwidth = binwidth, boundary = 0,
                   fill = "#3B6EA5", colour = "white") +
    geom_vline(xintercept = m, linetype = "dashed", colour = "#B22222") +
    coord_cartesian(xlim = c(0, 100)) +
    labs(title = str_wrap(title, width = 70), subtitle = subtitle,
         y = "Number of respondents")

  if (is.null(anchors)) {
    # plain numeric axis (e.g. the involvement sliders)
    p <- p +
      scale_x_continuous(breaks = seq(0, 100, 20)) +
      labs(x = x_lab) +
      theme_minimal(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(colour = "grey40", size = 9),
        panel.grid.minor = element_blank()
      )
  } else {
    # replace the axis ticks with the policy-definition anchor labels
    p <- p +
      scale_x_continuous(breaks = anchors$pos,
                         labels = str_wrap(anchors$label, width = 14)) +
      labs(x = NULL) +
      theme_minimal(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(colour = "grey40", size = 9),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank()
      )
  }

  p
}


# -----------------------------------------------------------------------------
# select_items()
# -----------------------------------------------------------------------------
# Selects all columns of a matrix block by their variable-name prefix and
# returns them in numeric order (beliefs_1, beliefs_2, ... not beliefs_1,
# beliefs_10). Matching on the variable name means adding or removing items in
# Qualtrics needs no code change here.
#
# Arguments:
#   prefix    : the shared variable-name stem (e.g. "beliefs")
#   all_names : the column names to search (e.g. names(values_clean))
# Returns:
#   a character vector of matching column names, ordered by their number
# -----------------------------------------------------------------------------
select_items <- function(prefix, all_names) {
  # match "<prefix>_<number>" (e.g. beliefs_1). The [0-9] class works in both
  # the base and stringr regex engines.
  cols <- grep(paste0("^", prefix, "_[0-9]+$"), all_names, value = TRUE)
  cols[order(as.numeric(str_extract(cols, "[0-9]+$")))]
}


# -----------------------------------------------------------------------------
# scale_point_stats()
# -----------------------------------------------------------------------------
# Descriptive statistics for one ordered-scale (Likert / frequency) item. The
# numeric answer codes ARE the scale points (1..k), so their mean and SD are
# the item mean and SD on the response scale. Returns both a ready-to-print
# text label and the x-position of the mean in scale-point space (for drawing a
# mean reference line on the discrete bar-chart axis).
#
# Arguments:
#   values      : the item's column of numeric codes (character or numeric)
#   valid_codes : the numeric scale points that count (from build_scale());
#                 codes outside this set (blanks, stray artefacts) are ignored
# Returns:
#   a list with: mean, sd, text (subtitle string), mean_pos (axis position)
# -----------------------------------------------------------------------------
scale_point_stats <- function(values, valid_codes) {
  valid_codes <- sort(valid_codes)
  codes <- suppressWarnings(as.numeric(values))
  codes <- codes[!is.na(codes) & codes %in% valid_codes]

  m   <- mean(codes)
  sdv <- if (length(codes) >= 2) sd(codes) else NA_real_

  text <- sprintf("mean = %.2f, SD = %s (scale %d–%d)",
                  m, ifelse(is.na(sdv), "-", sprintf("%.2f", sdv)),
                  min(valid_codes), max(valid_codes))

  # position of the mean along the discrete x-axis: map the mean code onto the
  # 1..k scale-point positions (handles non-contiguous codes too).
  mean_pos <- approx(valid_codes, seq_along(valid_codes), m, rule = 2)$y

  list(mean = m, sd = sdv, text = text, mean_pos = mean_pos)
}


# -----------------------------------------------------------------------------
# render_vertical_block()
# -----------------------------------------------------------------------------
# Draws a whole block of ordered-scale items (all columns sharing a variable
# prefix, e.g. every beliefs_* item) as vertical bar charts that all share ONE
# y-axis, so the small multiples are easy to scan and compare. The shared scale,
# the shared y-limit, and each item's mean/SD are all derived from the data.
#
# Data is passed in explicitly (no reliance on global objects) so this function
# lives cleanly in the helpers file rather than the report.
#
# Arguments:
#   prefix       : the block's variable-name stem (e.g. "beliefs")
#   values_clean : the filtered VALUES data (genuine responses only)
#   values_all   : the full VALUES data (for building the scale)
#   labels_all   : the full LABELS data (for building the scale)
#   wording      : named vector of question wording (from read_question_wording)
#   multi        : TRUE for "check all that apply" blocks
#   order_by     : order of the items within the block --
#                    "sd"     : most divergent (highest SD) first -- best for
#                               spotting non-discriminating or ambiguous items
#                               (the default, for the pilot item check)
#                    "mean"   : highest mean (most endorsed) first -- best for
#                               reading the substantive content
#                    "survey" : keep the original survey order
# Returns:
#   invisibly NULL; prints one ggplot per item as a side effect
# -----------------------------------------------------------------------------
render_vertical_block <- function(prefix, values_clean, values_all,
                                  labels_all, wording, multi = FALSE,
                                  order_by = c("sd", "mean", "survey")) {
  order_by <- match.arg(order_by)

  cols  <- select_items(prefix, names(values_clean))
  scale <- build_scale(values_all, labels_all, cols, multi = multi)

  # tabulate every item first so we can find the tallest bar in the block
  counts_list <- lapply(cols, function(col)
    tabulate_question(values_clean, col, scale, multi = multi))
  y_max   <- max(vapply(counts_list, function(t) max(t$n), numeric(1)))
  y_limit <- y_max + max(1, ceiling(0.10 * y_max))   # head-room for labels

  valid_codes <- as.numeric(scale$code)

  # compute mean / SD once per item, then decide the display order
  stats_list <- lapply(cols, function(col)
    scale_point_stats(values_clean[[col]], valid_codes))
  order_index <- switch(
    order_by,
    sd     = order(vapply(stats_list, function(s) s$sd,   numeric(1)),
                   decreasing = TRUE),   # most variable first
    mean   = order(vapply(stats_list, function(s) s$mean, numeric(1)),
                   decreasing = TRUE),   # most endorsed first
    survey = seq_along(cols)             # as presented in the survey
  )

  for (i in order_index) {
    ct    <- counts_list[[i]]
    stats <- stats_list[[i]]
    print(plot_bar_vertical(ct, numbered_item_title(cols[i], wording),
                            y_limit = y_limit,
                            n_valid = attr(ct, "n_valid"),
                            stats_text = stats$text,
                            mean_pos   = stats$mean_pos))
  }
  invisible(NULL)
}


# -----------------------------------------------------------------------------
# numbered_item_title()
# -----------------------------------------------------------------------------
# Prefixes an item's wording with its number inside the block, taken from the
# variable name (beliefs_13 -> "13. ..."). The Involvement tab numbers its
# items the same way, so the two tabs and the results spreadsheet can be read
# side by side.
# -----------------------------------------------------------------------------
numbered_item_title <- function(variable, wording) {
  n <- sub("^.*_", "", variable)
  paste0(n, ". ", item_title(wording[[variable]]))
}


# -----------------------------------------------------------------------------
# render_vertical_block_html()
# -----------------------------------------------------------------------------
# Interactive HTML version of render_vertical_block(): instead of fixing the
# order at knit time, it emits each item's chart as an <img> tagged with that
# item's mean and SD (data-mean / data-sd attributes) inside a container div.
# A small script in the report can then re-sort the container in the browser,
# so the reader flips between "by SD" and "by mean" with a button -- no re-knit.
#
# The images are embedded as self-contained data URIs, so the single HTML file
# stays portable. Use inside a chunk with results = 'asis'.
#
# Arguments:
#   prefix       : the block's variable-name stem (e.g. "beliefs")
#   values_clean : the filtered VALUES data (genuine responses only)
#   values_all   : the full VALUES data (for building the scale)
#   labels_all   : the full LABELS data (for building the scale)
#   wording      : named vector of question wording
#   block_id     : the DOM id given to the container div (the button targets it)
#   fig_width/fig_height/dpi : size of each rendered chart
# Returns:
#   invisibly NULL; cats an HTML block as a side effect
# -----------------------------------------------------------------------------
render_vertical_block_html <- function(prefix, values_clean, values_all,
                                       labels_all, wording, block_id,
                                       fig_width = 7, fig_height = 3.1,
                                       dpi = 110) {
  cols  <- select_items(prefix, names(values_clean))
  scale <- build_scale(values_all, labels_all, cols)

  counts_list <- lapply(cols, function(col)
    tabulate_question(values_clean, col, scale))
  y_max   <- max(vapply(counts_list, function(t) max(t$n), numeric(1)))
  y_limit <- y_max + max(1, ceiling(0.10 * y_max))

  valid_codes <- as.numeric(scale$code)
  stats_list  <- lapply(cols, function(col)
    scale_point_stats(values_clean[[col]], valid_codes))

  cat(sprintf('<div class="plot-block" id="%s">\n', block_id))
  for (i in seq_along(cols)) {          # emitted in survey order; JS re-sorts
    ct <- counts_list[[i]]
    st <- stats_list[[i]]
    p  <- plot_bar_vertical(ct, numbered_item_title(cols[i], wording),
                            y_limit = y_limit,
                            n_valid = attr(ct, "n_valid"),
                            stats_text = st$text, mean_pos = st$mean_pos)

    sd_attr   <- if (is.na(st$sd)) "NaN" else formatC(st$sd, format = "f", digits = 4)
    mean_attr <- formatC(st$mean, format = "f", digits = 4)
    cat(sprintf('<div class="plot-item" data-sd="%s" data-mean="%s">%s</div>\n',
                sd_attr, mean_attr, ggplot_svg(p, fig_width, fig_height)))
  }
  cat('</div>\n')
  invisible(NULL)
}


# -----------------------------------------------------------------------------
# ggplot_svg()
# -----------------------------------------------------------------------------
# Renders a ggplot as INLINE SVG markup rather than as a raster image. Vector
# output stays sharp at any zoom (the charts on the Involvement tab are drawn as
# SVG too, which is why they look crisper than embedded PNGs), and for bar
# charts the markup is usually no larger than a high-DPI PNG.
#
# The fixed pt width/height that the svg device writes are replaced by a
# responsive style, so the chart scales to the page; the viewBox preserves the
# aspect ratio.
# -----------------------------------------------------------------------------
ggplot_svg <- function(plot, width, height) {
  tmp <- tempfile(fileext = ".svg")
  on.exit(unlink(tmp), add = TRUE)
  # svglite writes labels as real <text> elements, so chart text stays
  # selectable and searchable and the file is far smaller. The cairo svg()
  # device is the fallback: it outlines every glyph into a path, which both
  # bloats the file and makes the text unselectable.
  if (requireNamespace("svglite", quietly = TRUE)) {
    svglite::svglite(tmp, width = width, height = height, bg = "white")
  } else {
    grDevices::svg(tmp, width = width, height = height, bg = "white")
  }
  print(plot)
  grDevices::dev.off()

  svg_txt <- paste(readLines(tmp, warn = FALSE), collapse = "\n")
  svg_txt <- sub("^.*?<svg", "<svg", svg_txt)              # drop xml/doctype
  sub("<svg([^>]*?)width=\"[^\"]*\" height=\"[^\"]*\"",
      "<svg\\1style=\"width:100%;height:auto;\"", svg_txt)
}



# -----------------------------------------------------------------------------
# cap_text()
# -----------------------------------------------------------------------------
# Shortens long item wording so it fits an axis, ending with a real ellipsis so
# it is obvious the text was cut rather than the item simply being terse. Where
# possible the cut falls on a word boundary, which reads better than slicing
# mid-word.
#
# Used for the correlation-matrix axes, where the alternative - item numbers
# plus a lookup table underneath - meant no cell could be read on its own.
# -----------------------------------------------------------------------------
cap_text <- function(x, max_chars = 46) {
  vapply(as.character(x), function(s) {
    s <- trimws(gsub("\\s+", " ", s))
    if (is.na(s) || nchar(s) <= max_chars) return(s)
    cut <- substr(s, 1, max_chars - 1)
    space <- regexpr("[^ ]*$", cut)                 # start of the trailing word
    if (space > max_chars * 0.6) cut <- substr(cut, 1, space - 1)
    paste0(trimws(cut), "…")
  }, character(1), USE.NAMES = FALSE)
}
