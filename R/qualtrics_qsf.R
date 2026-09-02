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

  # Named and numeric entities, because the export shows the CHARACTER and the
  # .qsf stores the entity: the consent text reads "&euro;2,33" here and
  # "€2,33" there. Left undecoded, every wording comparison against an
  # export fails on punctuation rather than on content.
  named <- c("&nbsp;" = " ", "&amp;" = "&", "&lt;" = "<", "&gt;" = ">",
             "&quot;" = "\"", "&#39;" = "'", "&apos;" = "'",
             "&euro;" = "€", "&eacute;" = "é", "&euml;" = "ë",
             "&iuml;" = "ï", "&ouml;" = "ö", "&uuml;" = "ü",
             "&hellip;" = "…", "&ndash;" = "–", "&mdash;" = "—",
             "&rsquo;" = "’", "&lsquo;" = "‘",
             "&ldquo;" = "“", "&rdquo;" = "”")
  for (entity in names(named)) x <- gsub(entity, named[[entity]], x, fixed = TRUE)

  # numeric entities, e.g. &#8364; for the euro sign
  for (entity in unique(regmatches(x, gregexpr("&#[0-9]+;", x))[[1]]))
    x <- gsub(entity, intToUtf8(as.integer(gsub("[^0-9]", "", entity))),
              x, fixed = TRUE)

  x <- gsub("[[:space:]]+", " ", x)

  # Tags become a space rather than nothing, so that "regel1<br>regel2" does not
  # run together. The cost is a stray space wherever a tag sat before
  # punctuation - the consent text links an email address, giving "...@uva.nl ,
  # of Han..." where the export reads "...@uva.nl, of Han...". Closed up here so
  # the two sources agree character for character.
  trimws(gsub(" +([,.;:!?])", "\\1", x))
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
# they produce. Used to name the emotion topics and the policy sliders, and to
# supply item wording.
#
# THE COLUMN NUMBER IS A POSITION, NOT THE CHOICE KEY. Qualtrics keeps a
# choice's original key forever - delete the third item of a five-item matrix
# and the keys left behind are 1, 2, 4, 5 - but the CSV export renumbers the
# columns consecutively from 1. Two questions in this survey are already in
# that state:
#
#   beliefs_1      keys 1, 2, 4   ->  columns beliefs_1_1, beliefs_1_2, beliefs_1_3
#   gedrag_beleid  keys 1, 3, 4   ->  columns gedrag_beleid_1, _2, _3
#
# Naming by key therefore pointed at columns that do not exist, and worse,
# pointed one item off for everything after the gap. It went unnoticed because
# the two questions this function was written for (Q28, gebruik_ooit) have no
# gaps. Items are ordered by ChoiceOrder, which is the order the export
# numbers them in.
qsf_items <- function(tag, questions = qsf_questions()) {
  p <- questions[[tag]]
  if (is.null(p)) stop("no question tagged '", tag, "' in the .qsf", call. = FALSE)

  order <- if (length(p$ChoiceOrder)) as.character(unlist(p$ChoiceOrder))
           else names(p$Choices)
  stopifnot(all(order %in% names(p$Choices)))

  stats::setNames(
    vapply(order, function(k) qsf_text(p$Choices[[k]]$Display), character(1)),
    paste0(tag, "_", seq_along(order)))
}
