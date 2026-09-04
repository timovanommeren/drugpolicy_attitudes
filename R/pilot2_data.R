# =============================================================================
# pilot2_data.R
# -----------------------------------------------------------------------------
# The data layer for the SECOND pilot (Prolific, August 2026): Qualtrics export
# -> `pilot`. Exports the same names as R/pilot_data.R, so every section under
# sections/ and every analysis script works against either pilot unchanged.
#
# Read R/pilot_data.R first: this file mirrors it, and only the differences are
# commented here.
#
# RUNNING IT
#   Rscript R/pilot2_data.R    - rebuilds and rewrites Data/pilot2_analysis.*
#   source("R/pilot2_data.R")  - builds `pilot` if not already in scope
#
# WHAT IS DIFFERENT FROM PILOT 1
#   sample      Prolific respondents only, identified by PROLIFIC_PID
#   labels      read from the .qsf, because no LABELS export exists for v2
#   items       beliefs are 14 items in 4 matrix blocks, not 19 flat ones;
#               gedrag_beleid is 3, not 4
#   metadata    direction/category come from drugsbeleid_itempool.xlsx, since
#               item_metadata.csv still describes the v1 items
#   emotions    6 topics, not 5, and the "hoop" option was removed
#
# WHAT IS THE SAME, verified rather than assumed
#   the Likert scale (1-7), the nine policy sliders, the three involvement
#   sliders, the four gebruik_ooit levels and the seven leeftijd bands - the
#   answer labels for the latter two are IDENTICAL to v1's, which is why
#   substance_gebruik() and the age banding are reused rather than rewritten.
# =============================================================================

library(here)
source(here("R", "survey_plot_functions.R"))     # select_items(), build_scale()
source(here("R", "descriptives_interactive.R"))  # substance groupings
source(here("R", "emotion_appendix.R"))          # affect + emotion groupings
source(here("R", "qualtrics_qsf.R"))             # answer labels from the .qsf

RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))


## ---- EDITABLE DECISIONS -----------------------------------------------------
COMPLETE_CASES_ONLY <- TRUE   # listwise deletion over REQUIRED_COLS
SCALE_MIN <- 1                # lowest response code on the Likert items
SCALE_MAX <- 7                # highest
PILOT2_EXPORT <- "Attitudeonderzoek 2026_September 4, 2026_02.44.csv"
# The INSTRUMENT that produced that export, snapshotted under qsf/. Pinned
# beside the data rather than read from Attitudeonderzoek_2026.qsf in the repo
# root, because that root file is whatever Qualtrics has today: it is
# redownloaded whenever the survey changes, and it has already been overwritten
# once (commit 97f9ce8), taking pilot 1's instrument with it.
#
# The failure this prevents is silent. A renamed or deleted question throws
# ("no question tagged ... in the .qsf"), but an answer option ADDED OR
# REORDERED under an unchanged tag returns new labels for old codes with no
# error at all - and Qualtrics does not renumber codes when an option is
# removed, which is why this survey's emotion codes are 1, 2, 4, 5. Reading
# pilot 2's data through next year's instrument would relabel it quietly.
#
# The file name is the instrument's own SurveyEntry$LastModified, so which
# version this is can be checked rather than trusted.
PILOT2_QSF <- "pilot2_2026-08-25.qsf"

# Respondents to leave out, listed by Prolific ID, one per line. Paste new IDs
# into that file rather than here: it is ignored by git, and a Prolific ID
# identifies a participant in a repository that is public. An ID that matches
# no response stops the build - see the exclusion step below for why.
EXCLUDED_IDS_FILE <- "excluded_prolific_ids.txt"
## -----------------------------------------------------------------------------


if (!exists("pilot")) {

# ---- Import ------------------------------------------------------------------
# One export, three header rows, as in v1. There is no LABELS file this time:
# the code -> label map comes from the .qsf instead (see R/qualtrics_qsf.R).
# Question WORDING still comes from the export itself - every Qualtrics file
# carries it in row 2, so no second source is needed for that.
#
# Read as a TIBBLE by read_csv() and converted to an ordinary data.frame right
# here, at the front door, so every frame downstream is a plain data.frame -
# dplyr keeps whatever class it is given. Nothing in the report depends on
# tibble behaviour: columns are taken with [[ ]] and blocks with [cols], which
# behave the same either way. check.names is left off deliberately, because
# Qualtrics column names are not syntactic ("Duration (in seconds)") and the
# whole codebase addresses them as they come.
export_path <- here("Data", "pilot_prolific", PILOT2_EXPORT)
raw <- as.data.frame(
  readr::read_csv(export_path,
                  col_types = readr::cols(.default = readr::col_character()),
                  show_col_types = FALSE))

data_values <- raw[-(1:2), ]


#data_values <- data_values[as.numeric(data_values[["Duration (in seconds)"]]) <= 270, , drop = FALSE]


# Resolved once here and exported: the shared analysis files (descriptives_cube,
# involvement) read the policy-slider anchors from QSF_PATH rather than naming a
# file, so they follow whichever pilot is loaded.
QSF_PATH  <- here("qsf", PILOT2_QSF)
questions <- qsf_questions(QSF_PATH)


# ---- Item wording, from the instrument -------------------------------------
# Row 2 of a Qualtrics export carries the question text, and that is where this
# used to come from. The trouble is WHEN that text is captured: it is whatever
# the survey says at DOWNLOAD time, not at response time. Re-download last
# year's responses after rewording an item and the old data arrives under the
# new question text, silently. The .qsf pinned above cannot do that, because it
# is a file in the repository that changes only when someone changes it.
#
# So the instrument is the source and the export is the check. Every question
# column takes its wording from the .qsf; anything the .qsf does not describe
# (Qualtrics metadata: StartDate, Duration, UserLanguage) keeps the export's
# text, since it is not survey content.
#
# `qsf_survey_wording()` numbers matrix sub-items by POSITION, matching how the
# export numbers its columns - see the note in qsf_items() about Choice keys
# with gaps in them, which two questions in this survey already have.
export_wording <- stats::setNames(as.character(unlist(raw[1, ])), names(raw))

qsf_wording <- unlist(lapply(names(questions), function(tag) {
  items <- tryCatch(qsf_items(tag, questions), error = function(e) character(0))
  if (length(items)) items
  else stats::setNames(qsf_text(questions[[tag]]$QuestionText), tag)
}))

wording <- export_wording
overlap <- intersect(names(qsf_wording), names(wording))
wording[overlap] <- qsf_wording[overlap]

# The export and the instrument must agree on every column they share. They do
# today, character for character, across all 36 question columns. A mismatch
# means the pinned .qsf is not the survey this export came from, which is worth
# stopping for rather than rendering a report labelled by the wrong instrument.
#
# The export's text for a matrix sub-item is "stem - sub-item" and the .qsf
# gives the sub-item alone, so the stem is stripped before comparing - the same
# non-greedy strip item_title() applies for display.
squish <- function(x) trimws(gsub("[[:space:]]+", " ", x))
mismatched <- overlap[squish(sub("^.*? - ", "", export_wording[overlap])) !=
                      squish(qsf_wording[overlap])]
if (length(mismatched))
  stop("the pinned .qsf (", PILOT2_QSF, ") disagrees with the export on ",
       length(mismatched), " column(s): ",
       paste(utils::head(mismatched, 5), collapse = ", "),
       ". Is it the instrument this export came from?", call. = FALSE)

# The 14 belief items live in four matrix questions, which Qualtrics tags
# beliefs_1 .. beliefs_4, so the items arrive as beliefs_<block>_<item>. The
# block NUMBER carries no meaning - every reader has to look up what block 3
# was - while its subject does. The columns are renamed further down, once the
# data is read; this is the list the rename and the alias below both work from.
#
# Listed in SURVEY ORDER, which is the order Qualtrics numbered them in. The
# comment on each line is the item pool's category for that block; that the two
# line up is asserted in tests/testthat/test-pilot2_data.R rather than trusted.
BELIEF_BLOCKS <- c(crim = 1L,   # Criminaliteit en handhaving
                   heal = 2L,   # Gebruik en hulp
                   soci = 3L,   # Drugs en de samenleving
                   harm = 4L)   # Hoe gevaarlijk zijn drugs

# Whole questions renamed for the report, as report name -> EXPORT column. Just
# the one: the education question was added to v2 without a DataExportTag of
# its own, so it arrives as `Q31` while every other demographic arrives under
# its own name. (Renaming the tag in Qualtrics instead would rename the column
# only in FUTURE exports and break this one.)
RENAMED_QUESTIONS <- c(opleiding = "Q31")

# Report name -> the tag the .qsf knows that question by. The survey definition
# is keyed by Qualtrics' own DataExportTag whatever the columns are called
# here, so anything renamed above would otherwise lose its answer labels.
#
# The belief blocks are here but NOT above: their columns are renamed a block
# at a time further down (beliefs_1_2 -> beliefs_heal_2), so what needs
# aliasing is the block tag rather than a whole question.
QSF_TAGS <- c(RENAMED_QUESTIONS,
              setNames(paste0("beliefs_", BELIEF_BLOCKS),
                       paste0("beliefs_", names(BELIEF_BLOCKS))))

# The same contract as pilot 1's question_scale(): given the export columns of a
# question, return its code -> label map. There the labels come from a second
# CSV; here from the survey definition. Callers never see the difference.
#
# The export column carries the sub-item index (`beliefs_crim_1`, `Q28_3`), while
# the .qsf is keyed by the question's tag, so the index is stripped off.
#
# A question RENAMED for the report is looked up under its original tag, via
# QSF_TAGS above - the .qsf still knows it by the name Qualtrics gave it.
# Several questions can share one answer scale: the beliefs items live in four
# separate matrix questions that all offer the same 7 points, and callers ask
# for the block as a whole. Pooling them is only meaningful if the scales really
# are identical, which is asserted rather than assumed.

question_scale <- function(columns, multi = FALSE) {
  tags   <- unique(sub("_[0-9]+$", "", columns))
  tags   <- ifelse(tags %in% names(QSF_TAGS), QSF_TAGS[tags], tags)
  scales <- lapply(tags, qsf_scale, questions = questions)
  stopifnot(all(vapply(scales, identical, logical(1), scales[[1]])))
  scales[[1]]
}

# Qualtrics bookkeeping, not a survey question, so it is not in the .qsf. These
# are Qualtrics' own fixed status codes.
status_scale <- data.frame(code  = c("0", "1", "2"),
                           label = c("IP Address", "Survey Preview", "Survey Test"),
                           stringsAsFactors = FALSE)


# ---- Which sample is this? ---------------------------------------------------
# The redownload holds BOTH pilots: the survey was updated before the Prolific
# launch, so the convenience sample and the Prolific sample overlap in time and
# share the v2 items. Neither a row number nor a date separates them - the
# recording dates interleave, and the file has more lines than responses because
# text answers contain newlines.
#
# PROLIFIC_PID does separate them cleanly: it is written by the Prolific panel
# link and is empty for everyone who arrived any other way. (`prolific_ID`, the
# self-report text field, is empty for every respondent and is not usable.)
#
# ORDER MATTERS. The identifier is used to select the sample and is then
# dropped, exactly as in v1 - only the boolean survives, and no participant
# identifier ever reaches `pilot`.
is_prolific <- !(is.na(data_values$PROLIFIC_PID) | data_values$PROLIFIC_PID == "")
message(sprintf("Sample: %d Prolific responses of %d in the export.",
                sum(is_prolific), nrow(data_values)))
data_values <- data_values[is_prolific, , drop = FALSE]


# ---- Respondents excluded by hand --------------------------------------------
# The IDs listed in EXCLUDED_IDS_FILE, one per line. Paste new ones there; the
# file explains its own format and holds the reason beside each ID.
#
# IT HAS TO HAPPEN HERE, in the four lines between selecting the Prolific sample
# and dropping the identifiers. After this point no participant identifier
# exists anywhere in the pipeline, so there is nothing left to match an ID
# against - `pilot` is keyed by ResponseId alone, by design.
#
# THE LIST IS NOT IN VERSION CONTROL and neither is this exclusion, in the sense
# that the repository cannot tell you who was removed - only how many. That is
# deliberate: a Prolific ID identifies a participant and this repository is
# public. The count is reported here and in the report's cleaning section, so
# the exclusion is visible even though the names are not.
EXCLUDED_IDS_PATH <- here("Data", EXCLUDED_IDS_FILE)
excluded_ids <- if (file.exists(EXCLUDED_IDS_PATH)) {
  lines <- trimws(sub("#.*$", "", readLines(EXCLUDED_IDS_PATH, warn = FALSE)))
  lines[nzchar(lines)]
} else character(0)

# A LISTED ID THAT MATCHES NOTHING IS AN ERROR, not a no-op. A mistyped ID looks
# exactly like a working one - the build succeeds, the counts look plausible,
# and the respondent is still in the analysis. Stopping is the only way that
# difference is ever noticed.
unmatched <- setdiff(excluded_ids, data_values$PROLIFIC_PID)
if (length(unmatched))
  stop(length(unmatched), " ID(s) in ", EXCLUDED_IDS_FILE,
       " match no response in this export: ",
       paste(substr(unmatched, 1, 8), collapse = ", "),
       " (shown truncated). Check for typos, or for an ID from another wave.",
       call. = FALSE)

n_excluded <- sum(data_values$PROLIFIC_PID %in% excluded_ids)
if (n_excluded > 0) {
  message(sprintf("Excluded by ID: removed %d response%s listed in %s.",
                  n_excluded, if (n_excluded == 1) "" else "s", EXCLUDED_IDS_FILE))
  data_values <- data_values[!(data_values$PROLIFIC_PID %in% excluded_ids), ,
                             drop = FALSE]
}

ID_COLUMNS  <- c("PROLIFIC_PID", "STUDY_ID", "SESSION_ID", "prolific_ID")
data_values <- data_values |> dplyr::select(!dplyr::any_of(ID_COLUMNS))
wording     <- wording[setdiff(names(wording), ID_COLUMNS)]


# ---- Which columns are questions ---------------------------------------------
# Same positive-list rule as v1, over v2's families. beliefs are now nested one
# level deeper (beliefs_<block>_<item>), and Q22 is gone while Q31 is new.
REQUIRED_COLS <- c(
  "consent",
  grep("^beliefs_[0-9]+_[0-9]+$", names(data_values), value = TRUE),
  grep("^gedrag_beleid_[0-9]+$",  names(data_values), value = TRUE),
  grep("^Q28_[0-9]+$",            names(data_values), value = TRUE),  # emoties
  grep("^betrokkenheid_[0-9]+$",  names(data_values), value = TRUE),
  "leeftijd", "stad", "stemgedrag", "geslacht",
  "Q31"            # hoogst afgeronde opleiding; renamed to `opleiding` below
)

# Sliders may be left alone, so a blank is an answer rather than a missing one.
# Q23_1/Q23_4 (ADHD-pillen, koffie en thee) are sliders on the same footing as
# the nine policy sliders.
OPTIONAL_COLS <- c(
  grep("^beleid_voorkeur_[0-9]+$", names(data_values), value = TRUE),
  grep("^gebruik_ooit_[0-9]+$",    names(data_values), value = TRUE),
  "Q23_1", "Q23_4"
)

QUALTRICS_META_COLS <- c(
  "StartDate", "EndDate", "Status", "Progress", "Duration (in seconds)",
  "Finished", "RecordedDate", "ResponseId", "DistributionChannel",
  "UserLanguage", "Q_RecaptchaScore", "Q_Language",
  "Last Seen Question IDs", "Last Seen Flow Element ID"
)
unaccounted <- setdiff(names(data_values),
                       c(REQUIRED_COLS, OPTIONAL_COLS, QUALTRICS_META_COLS))
if (length(unaccounted)) {
  message(sprintf("Columns in the export not treated as questions: %s.",
                  paste(unaccounted, collapse = ", ")))
}
stopifnot(all(c(REQUIRED_COLS, OPTIONAL_COLS) %in% names(data_values)))


# ---- Two cleaning steps ------------------------------------------------------
n_before       <- nrow(data_values)
values_genuine <- data_values |> dplyr::filter(Status == "0")
n_genuine      <- nrow(values_genuine)
message(sprintf(
  "Response-type filter: kept %d genuine responses, removed %d preview/test rows.",
  n_genuine, n_before - n_genuine))

blank_is_na <- function(x) { x[x == ""] <- NA; is.na(x) }

values_clean <- if (COMPLETE_CASES_ONLY) {
  complete <- rowSums(sapply(values_genuine[REQUIRED_COLS], blank_is_na)) == 0
  message(sprintf(
    "Listwise deletion: kept %d complete respondents, removed %d with missing data (of %d).",
    sum(complete), sum(!complete), n_genuine))
  values_genuine[complete, , drop = FALSE]
} else values_genuine

n_pilot <- nrow(values_clean)
dropped <- values_genuine[!(values_genuine$ResponseId %in% values_clean$ResponseId), ]


# ---- Q31 -> opleiding --------------------------------------------------------
# The one question that arrives under a Qualtrics tag rather than a name (see
# RENAMED_QUESTIONS above). Renamed here, once, where the export becomes
# the analysis data - the same treatment the policy sliders get further down -
# so nothing after this line has to know the question as `Q31`. The selection
# above still uses the export name, because that is what the file contains.
for (nm in names(RENAMED_QUESTIONS)) {
  names(values_clean)[names(values_clean) == RENAMED_QUESTIONS[[nm]]] <- nm
  wording[[nm]] <- wording[[RENAMED_QUESTIONS[[nm]]]]
}
wording <- wording[setdiff(names(wording), unname(RENAMED_QUESTIONS))]

# ---- beliefs blocks: 1-4 -> named after their subject ------------------------
# BELIEF_BLOCKS, at the top of this file, says which number is which subject.
# Renamed here, with the rest of the cleaning, so nothing downstream deals in
# block numbers; QSF_TAGS keeps the answer labels reachable under the new name.
for (nm in names(BELIEF_BLOCKS)) {
  from <- grep(sprintf("^beliefs_%d_[0-9]+$", BELIEF_BLOCKS[[nm]]),
               names(values_clean), value = TRUE)
  stopifnot(length(from) > 0)     # a block matching nothing would rename nothing
  to   <- sub(sprintf("^beliefs_%d_", BELIEF_BLOCKS[[nm]]),
              paste0("beliefs_", nm, "_"), from)
  names(values_clean)[match(from, names(values_clean))] <- to
  wording[to] <- wording[from]
  wording     <- wording[setdiff(names(wording), from)]
}
# Nothing may still be addressed by block number - including a fifth block added
# in Qualtrics but not listed above.
stopifnot(!any(grepl("^beliefs_[0-9]+_", names(values_clean))))


# ---- Emotions ----------------------------------------------------------------
# As in v1, but two things changed and both bite.
#
# 1. The "hoop" option was removed, and Qualtrics did NOT renumber what was
#    left: the codes are 1, 2, 4, 5. Anything assuming 1..n is wrong, which is
#    why the codes come from the .qsf rather than being generated.
# 2. There are six topics now, and two of them are phrases ("war on drugs",
#    "legalisering van drugs"), so topic names are made syntactic before they
#    become column names.
emotion_cols  <- grep("^Q28_[0-9]+$", names(values_clean), value = TRUE)
emotion_scale <- qsf_scale("Q28", questions)

syntactic <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
# The survey's own topic text, then the short column stem it is stored under.
# EMOTION_TOPIC_CODES spans both instruments, so an unmatched topic means the
# survey grew one this file has never seen - which must fail here rather than
# produce a column named NA_boos.
topic_text <- unname(syntactic(qsf_items("Q28", questions)[emotion_cols]))
topics     <- unname(EMOTION_TOPIC_CODES[topic_text])
stopifnot(!anyNA(topics))
emotions   <- syntactic(emotion_scale$label)

# The raw multi-select columns are renamed off their Qualtrics tag at the same
# time, so `Q28_5` is `emo_wod` everywhere downstream and the whole emotion
# block - raw columns and binaries alike - shares one `emo_` prefix.
names(values_clean)[match(emotion_cols, names(values_clean))] <- topics
wording[topics] <- wording[emotion_cols]
wording      <- wording[setdiff(names(wording), emotion_cols)]
emotion_cols <- topics

emotions_binary <- data.frame(ResponseId = values_clean$ResponseId)
for (i in seq_along(emotion_cols)) {
  answers <- values_clean[[emotion_cols[i]]]
  for (j in seq_along(emotions)) {
    ticked <- grepl(paste0("(^|,)", emotion_scale$code[j], "(,|$)"), answers)
    ticked[is.na(answers) | answers == ""] <- NA
    emotions_binary[[paste0(topics[i], "_", emotions[j])]] <- as.integer(ticked)
  }
}
stopifnot(identical(
  as.integer(rowSums(emotions_binary[grep(paste0("^", topics[1], "_"),
                                          names(emotions_binary))])),
  as.integer(lengths(strsplit(values_clean[[emotion_cols[1]]], ",")))))

# The emotion constants in emotion_appendix.R describe pilot 1. Overriding them
# here - after that file is sourced - is what lets the shared appendix code run
# unchanged against a different instrument.
EMOTION_TOPICS    <- topics
EMOTION_TYPES     <- setdiff(emotions, EMOTION_NONE)
POSITIVE_EMOTIONS <- intersect(c("hoop", "blij"), EMOTION_TYPES)
NEGATIVE_EMOTIONS <- intersect(c("boos", "bang_bezorgd"), EMOTION_TYPES)
DRUG_TOPICS       <- intersect(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")],
                               EMOTION_TOPICS)
stopifnot(length(POSITIVE_EMOTIONS) > 0, length(NEGATIVE_EMOTIONS) > 0,
          length(DRUG_TOPICS) == 2)


# ---- Item metadata, derived from the item pool -------------------------------
# item_metadata.csv describes the v1 items and has not been updated, so the
# direction and category of each v2 item come from drugsbeleid_itempool.xlsx -
# the pool the items were drawn from.
#
# The pool is also the better source now: v1 overrode it for six items, and the
# pool has since been corrected the same way (the heroin item reads Pro, and the
# Gedrag items carry directions).
#
# Matching is by item text. Most items match the pool exactly; four were
# reworded for v2 and are pinned below, because an unmatched item would silently
# lose its reverse-coding.
pool <- openxlsx::read.xlsx(here("drugsbeleid_itempool.xlsx"), sheet = "Items")
names(pool)[1:3] <- c("item_nl", "richting", "categorie")
pool <- pool[!is.na(pool$item_nl), ]

POOL_PINS <- c(          # v2 column -> distinctive fragment of the pool's text
  beliefs_heal_2  = "zoeken eerder hulp",
  beliefs_soci_2  = "problemen met andere landen",
  beliefs_harm_3  = "minder gevaarlijk voor de gebruiker",
  gedrag_beleid_3 = "een drug gebruikt die ik niet ken"
)

normalise <- function(s)
  trimws(gsub("[^a-z ]", "", tolower(gsub("[[:space:]]+", " ", s))))

item_text <- function(column) sub(".* - ", "", gsub("[[:space:]]+", " ", wording[[column]]))

pool_row <- function(column) {
  if (column %in% names(POOL_PINS)) {
    hit <- grep(POOL_PINS[[column]], pool$item_nl, fixed = TRUE)
    stopifnot(length(hit) == 1)
    return(hit)
  }
  target <- normalise(item_text(column))
  d <- utils::adist(target, normalise(pool$item_nl))[1, ]
  best <- which.min(d)
  if (d[best] / max(nchar(target), 1) > 0.25)
    stop("no item-pool match for '", column, "': ", item_text(column), call. = FALSE)
  best
}

scored_cols <- c(select_items("beliefs",       names(values_clean)),
                 select_items("gedrag_beleid", names(values_clean)))
rows <- vapply(scored_cols, pool_row, integer(1))
stopifnot(!anyDuplicated(rows), !any(is.na(pool$richting[rows])))

item_meta <- data.frame(
  variable     = scored_cols,
  block        = sub("_[0-9]+$", "", sub("^(beliefs)_[a-z]+_[0-9]+$", "\\1", scored_cols)),
  item_text_nl = vapply(scored_cols, item_text, character(1)),
  category     = pool$categorie[rows],
  # Two columns with the same content here, on purpose. Pilot 1 overrode the
  # pool's label for six items and needed both to show where and why; pilot 2
  # takes the pool as given, so the item/scale section's "where the analysis
  # departs from the item pool" table is correctly empty rather than missing.
  direction_itempool = pool$richting[rows],
  direction_used     = pool$richting[rows],
  # "Anti" means the item is worded against liberalisation, so a high answer is
  # a LOW score on the underlying attitude. This reproduces v1's rule exactly.
  reverse_coded  = ifelse(pool$richting[rows] == "Anti", "yes", "no"),
  note = "", row.names = NULL, stringsAsFactors = FALSE
)
rownames(item_meta) <- item_meta$variable


# ---- The column blocks, resolved once ----------------------------------------
likert_cols <- item_meta$variable
slider_cols <- select_items("beleid_voorkeur", names(values_clean))
invol_cols  <- select_items("betrokkenheid",   names(values_clean))
subst_cols  <- select_items("gebruik_ooit",    names(values_clean))
demo_cols   <- c("consent", "leeftijd", "stad", "stemgedrag", "geslacht",
                 "opleiding")

POLICY_COLUMNS <- setNames(paste0("beleid_", names(SUBSTANCE_COLUMNS)),
                           names(SUBSTANCE_COLUMNS))
stopifnot(length(slider_cols) == length(POLICY_COLUMNS))


# ---- Assemble `pilot` --------------------------------------------------------
num <- function(x) suppressWarnings(as.numeric(x))

pilot <- values_clean |>
  dplyr::transmute(
    ResponseId,
    duration_sec = num(`Duration (in seconds)`),
    duration_min = duration_sec / 60,
    UserLanguage,
    dplyr::across(dplyr::all_of(demo_cols), num),
    dplyr::across(dplyr::all_of(c(likert_cols, slider_cols, invol_cols)), num),
    dplyr::across(dplyr::all_of(emotion_cols), as.character)
  ) |>
  dplyr::rename(dplyr::all_of(setNames(slider_cols, POLICY_COLUMNS)))

wording[POLICY_COLUMNS] <- wording[slider_cols]
slider_cols <- unname(POLICY_COLUMNS)

reverse_cols <- item_meta$variable[item_meta$reverse_coded == "yes"]
pilot[paste0(likert_cols, "_scored")]  <- pilot[likert_cols]
pilot[paste0(reverse_cols, "_scored")] <- (SCALE_MIN + SCALE_MAX) - pilot[reverse_cols]

pilot$betrokkenheid_mean <- rowMeans(pilot[invol_cols], na.rm = TRUE)
pilot$betrokkenheid_mean[is.nan(pilot$betrokkenheid_mean)] <- NA

# ---- Substance use: one set of columns ---------------------------------------
# The raw `gebruik_ooit_<n>` items and the derived use levels used to sit side
# by side on `pilot` under two names, carrying the same information: once the
# levels stopped merging "nooit" with "niet in het laatste jaar" they became
# the raw code re-based to zero, and keeping both invited reading one where the
# other was meant. Only the levels survive, named after the substance.
#
# SUBSTANCE_COLUMNS still names the EXPORT columns; that is where
# substance_gebruik() and the groupings read them from. The assertion ties the
# two together: it is the item ORDER in the export that makes
# `gebruik_ooit_3` -> `gebruik_cannabis` correct, and nothing else checks it.
stopifnot(identical(subst_cols, unname(SUBSTANCE_COLUMNS)))
USE_COLUMNS <- setNames(paste0("gebruik_", names(SUBSTANCE_COLUMNS)),
                        names(SUBSTANCE_COLUMNS))

gebruik <- substance_gebruik(values_clean)
colnames(gebruik) <- USE_COLUMNS
pilot <- dplyr::bind_cols(pilot, as.data.frame(gebruik))

wording[USE_COLUMNS] <- wording[subst_cols]
subst_cols <- unname(USE_COLUMNS)

# The answer scale re-based to match. The columns run 0-3 now, so a scale still
# keyed 1-4 would label every respondent one option too high - or, since the
# codes are matched rather than indexed, label nobody at all.
substance_scale <- question_scale(unname(SUBSTANCE_COLUMNS))
substance_scale$code <- as.character(as.numeric(substance_scale$code) - 1)

stopifnot(identical(emotions_binary$ResponseId, pilot$ResponseId))
pilot <- dplyr::bind_cols(
  pilot, emotions_binary[setdiff(names(emotions_binary), "ResponseId")])


# ---- Derived groupings -------------------------------------------------------
age_scale <- qsf_scale("leeftijd", questions)

# Derived from the NUMERIC codes, so it is computed before the demographic
# columns are relabelled below. `politics` survives the relabelling because it
# is not a relabelling: it collapses seven parties into three positions and
# leaves non-voters and "Anders" as NA, which is a different variable rather
# than a second spelling of `stemgedrag`.
pol <- rep(NA_integer_, nrow(pilot))
pol[pilot$stemgedrag == 1]            <- 1L
pol[pilot$stemgedrag == 2]            <- 2L
pol[pilot$stemgedrag %in% c(3, 4, 5)] <- 3L

pilot$substance_group   <- factor(substance_use_group(values_clean),
                                  levels = 1:4, labels = SUBSTANCE_GROUP_LABELS)
# Added alongside the other two rather than replacing them: the split above
# leaves eight people in `illegaal vaak` here, which is why this one exists. It
# classifies on WHICH substances a person has used rather than how often - see
# R/descriptives_interactive.R for why that is the dimension these data have.
pilot$substance_ladder  <- factor(substance_ladder_group(values_clean),
                                  levels = 1:4, labels = SUBSTANCE_LADDER_LABELS)
pilot$politics          <- factor(pol, levels = 1:3,
                                  labels = c("links", "midden", "rechts"))

# ---- The demographic questions carry their own answer options ----------------
# One column per question, holding the answer rather than its code: `opleiding`
# reads "hbo/wo-bachelor", not 4. There used to be two columns for each of these
# - the numeric one and a labelled copy under a second name (`gender`,
# `age_band`, `opleiding_niveau`) - which meant a standing question of which one
# any given line meant, and three chances for them to disagree.
#
# The labels come from the .qsf rather than being written out here, so an option
# reworded in Qualtrics cannot leave a stale label behind, and every option is
# kept whether or not anyone chose it: these are the answers the survey offered.
#
# `gender` was also LOSSY, which is the other reason it is gone - it mapped only
# codes 1 and 2 and left whoever answered "Anders" as NA. `geslacht` keeps them.
# All five demographic questions, so the dataset is uniform: every one of them
# reads as the answer somebody gave. `politics` is derived above, from
# `stemgedrag`'s NUMBERS, which is why the order of these two blocks matters.
pilot$leeftijd   <- label_from_scale(pilot$leeftijd,   age_scale)
pilot$opleiding  <- label_from_scale(pilot$opleiding,  question_scale("opleiding"))
pilot$geslacht   <- label_from_scale(pilot$geslacht,   question_scale("geslacht"))
pilot$stad       <- label_from_scale(pilot$stad,       question_scale("stad"))
pilot$stemgedrag <- label_from_scale(pilot$stemgedrag, question_scale("stemgedrag"))


# ---- Guards ------------------------------------------------------------------
stopifnot(!any(grepl("^(gedrag_beleid|gebruik_ooit|beleid_voorkeur|betrokkenheid)_[0-9]+$",
                     setdiff(names(pilot),
                             c(likert_cols, slider_cols, invol_cols, subst_cols)))))
stopifnot(all(paste0(rep(EMOTION_TOPICS, each = length(c(EMOTION_TYPES, EMOTION_NONE))),
                     "_", c(EMOTION_TYPES, EMOTION_NONE)) %in% names(pilot)))
stopifnot(!any(ID_COLUMNS %in% names(pilot)))


# ---- Matrix views ------------------------------------------------------------
raw_items    <- as.matrix(pilot[item_meta$variable])
scored_items <- as.matrix(pilot[paste0(item_meta$variable, "_scored")])
colnames(scored_items) <- item_meta$variable
n_complete   <- sum(complete.cases(raw_items))


# ---- Export ------------------------------------------------------------------
# Every respondent answered every question in this dataset, so a complete-case
# analysis may use all of it. The pooled layer (R/joined_data.R) is where this
# is a real restriction; defining it here too means a section never has to ask
# which pilot it is looking at.
ANALYSIS_COLUMNS <- names(pilot)

PILOT_RDS <- "pilot2_analysis.rds"  # the file the checks below verify
saveRDS(pilot, here("Data", PILOT_RDS))
readr::write_csv(pilot, here("Data", "pilot2_analysis.csv"))

}  else if (!isTRUE(getOption("knitr.in.progress"))) {
  # Skipping the build is the point of the guard - the report's sections source
  # this file over and over and must not rebuild the dataset each time - but
  # the skip is silent, so an interactive session that already holds a `pilot`
  # picks up NO changes to this file and gives no hint of it. Editing the
  # cleaning and re-sourcing then appears to do nothing at all.
  message("`pilot` is already in scope, so it was NOT rebuilt. ",
          "Run rm(pilot) first (or restart R) to pick up changes to this file.")
}  # end: build only when `pilot` is not already in scope


# ---- The emotion constants, re-asserted on EVERY source() --------------------
# Not just when the dataset is built. Every section sources this file again, and
# this file sources emotion_appendix.R at the top, which restores pilot 1's five
# topics and four emotion types. Without this the second section to run would be
# looking for `drugsbeleid_hoop` in a dataset that has neither.
#
# `topics` and `emotions` survive from the build, so this is cheap to repeat.
EMOTION_TOPICS    <- topics
EMOTION_TYPES     <- setdiff(emotions, EMOTION_NONE)
POSITIVE_EMOTIONS <- intersect(c("hoop", "blij"), EMOTION_TYPES)
NEGATIVE_EMOTIONS <- intersect(c("boos", "bang_bezorgd"), EMOTION_TYPES)
DRUG_TOPICS       <- intersect(c("softdrugs", "harddrugs"), EMOTION_TOPICS)


if (RUN_STANDALONE) {
  cat("pilot 2:", nrow(pilot), "respondents x", ncol(pilot), "columns\n")
  cat("written to Data/pilot2_analysis.rds and .csv\n\n")
  print(item_meta[c("variable", "category", "direction_used", "reverse_coded")],
        row.names = FALSE)
}
