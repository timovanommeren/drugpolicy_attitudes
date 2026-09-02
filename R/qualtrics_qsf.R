# =============================================================================
# qualtrics_qsf.R
# -----------------------------------------------------------------------------
# Answer labels read from the survey definition (.qsf) instead of from a second
# CSV export.
#
# WHY THIS EXISTS. The v1 pipeline reads two exports: a VALUES file for the
# numeric codes and a LABELS file whose only job is to say what those codes
# mean. Keeping the two in step is manual, and `build_scale()` already carries a
# placeholder branch for the case where the labels file is older than the values
# file. The .qsf is the instrument itself, so it cannot drift from the survey -
# it can only drift from the DATA, and that shows up as a code with no label,
# which is asserted rather than papered over.
#
# Only the code -> label map comes from here. Question WORDING does not: every
# Qualtrics export writes it into row 2 of the file itself, so the values export
# supplies it without any help.
#
# HOW A .qsf IS SHAPED. `SurveyElements` holds one entry per question, with
# `Element == "SQ"`. Inside `Payload`:
#
#   DataExportTag  the column stem, e.g. "beliefs_1" -> beliefs_1_1, _2, _3
#   Choices        keyed by SUB-ITEM for a matrix or slider (the number after
#                  the underscore), and by ANSWER CODE for a single-answer
#                  multiple choice
#   Answers        keyed by answer code, matrix questions only
#
# So where the code -> label map lives depends on the question type, which is
# what `qsf_scale()` resolves.
#
# Codes are NOT always 1..n. Q28's answers are coded 1, 2, 4, 5: the "hoop"
# option was removed between pilots and Qualtrics kept the surviving codes
# where they were. Anything that assumes consecutive codes is wrong.
# =============================================================================


# Qualtrics stores rich text, so a label can arrive wrapped in markup. Strip it
# back to what the CSV exports would have shown.
qsf_text <- function(x) {
  x <- as.character(x)[1]
  if (is.na(x)) return(NA_character_)
  x <- gsub("<[^>]*>", " ", x)                    # tags
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", x))
}


# Every question in the file, keyed by export tag.
#
# A tag can appear twice - `Q23` is both a slider and a leftover text-entry box.
# The one that carries choices is the one the data came from, so entries without
# any are dropped rather than being allowed to win the name.
qsf_questions <- function(path = here::here("Attitudeonderzoek_2026.qsf")) {
  survey <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  qs <- Filter(function(e) identical(e$Element, "SQ"), survey$SurveyElements)
  qs <- Filter(function(e) {
    p <- e$Payload
    !is.null(p$DataExportTag) && (length(p$Choices) > 0 || length(p$Answers) > 0)
  }, qs)
  stats::setNames(lapply(qs, `[[`, "Payload"),
                  vapply(qs, function(e) e$Payload$DataExportTag, character(1)))
}


# The code -> label map for one question, in the shape build_scale() returns:
# a data.frame of character `code` and `label`, one row per answer option.
#
# Matrix    - Answers holds the response options; Choices holds the sub-items,
#             which become columns, not codes.
# MC        - there are no Answers, so Choices IS the response options.
# Slider    - a numeric range, so there is no discrete scale to build; returns
#             zero rows, which is the honest answer rather than an error.
qsf_scale <- function(tag, questions = qsf_questions()) {
  p <- questions[[tag]]
  if (is.null(p)) stop("no question tagged '", tag, "' in the .qsf", call. = FALSE)

  options <- if (identical(p$QuestionType, "Matrix")) p$Answers else
             if (identical(p$QuestionType, "MC"))     p$Choices else NULL

  if (is.null(options) || !length(options))
    return(data.frame(code = character(0), label = character(0)))

  data.frame(code  = names(options),
             label = vapply(options, function(o) qsf_text(o$Display), character(1)),
             row.names = NULL, stringsAsFactors = FALSE)
}


# The sub-item labels of a matrix or slider question, keyed by the export column
# they produce. Used to name the emotion topics and the policy sliders.
qsf_items <- function(tag, questions = qsf_questions()) {
  p <- questions[[tag]]
  if (is.null(p)) stop("no question tagged '", tag, "' in the .qsf", call. = FALSE)
  stats::setNames(vapply(p$Choices, function(c) qsf_text(c$Display), character(1)),
                  paste0(tag, "_", names(p$Choices)))
}
