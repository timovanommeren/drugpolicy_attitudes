# =============================================================================
# pilot_data.R
# -----------------------------------------------------------------------------
# The data layer: Qualtrics export -> `pilot`, the single respondent-level
# analysis dataset every other part of this project reads. One row per analysed
# respondent, every variable typed once and every derived variable computed
# once.
#
# Nothing downstream repeats any of this. `PCA.R`, `network_analysis.R`, each
# file under `sections/`, and the master report all arrive here.
#
# RUNNING IT
#   Rscript R/pilot_data.R    - rebuilds and rewrites Data/pilot_analysis.*
#   source("R/pilot_data.R")  - builds `pilot` if it is not already in scope,
#                               and is free to call again if it is
#
# WHAT IT EXPORTS, and who needs it:
#   pilot, wording, POLICY_COLUMNS, SCALE_MIN/MAX   everything
#   emotions, topics, emotions_binary               descriptives + emotion appendix
#   values_clean, n_pilot, n_genuine, dropped,
#     emotion_scale, likert/slider/invol/subst_cols descriptives only
#   item_meta                                       item & sub-scale analysis
#
# The cleaning DECISIONS live here too (COMPLETE_CASES_ONLY, REQUIRED_COLS,
# OPTIONAL_COLS); the prose explaining them lives in sections/descriptives.Rmd,
# which also prints the counts this file leaves behind.
# =============================================================================

library(here)
source(here("R", "survey_plot_functions.R"))     # build_scale(), select_items()
source(here("R", "descriptives_interactive.R"))  # substance groupings
source(here("R", "emotion_appendix.R"))          # affect + emotion groupings

RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))


## ---- EDITABLE DECISIONS -----------------------------------------------------
COMPLETE_CASES_ONLY <- TRUE   # TRUE  = listwise deletion; keep only respondents
                              #         who answered every question
                              # FALSE = keep every genuine response and handle
                              #         missings per analysis (pairwise)
SCALE_MIN <- 1                # lowest response code on the Likert items
SCALE_MAX <- 7                # highest

# The instrument this pilot was fielded under is NOT in the repository. The
# survey was edited for pilot 2 and the .qsf redownloaded over the top of it
# (commit 97f9ce8) before any of this was versioned, so pilot 1's own
# definition is gone and cannot be recovered from git.
#
# It barely matters, because this layer reads its answer labels from the LABELS
# export rather than from the .qsf - which is the only reason pilot 1 still
# renders correctly at all. The one thing it does take from a .qsf is the
# policy-slider anchors, via read_slider_anchors() in descriptives_cube.R and
# involvement.R, and those are read from the CURRENT instrument below.
#
# So: if the beleid_voorkeur slider anchors are ever changed in Qualtrics,
# pilot 1's slider charts will silently take the new labels, and no test can
# catch it because there is nothing left to compare against. Snapshot the .qsf
# alongside the export for every wave from here on and this cannot recur.
PILOT1_QSF <- "Attitudeonderzoek_2026.qsf"   # repo root: the CURRENT instrument
## -----------------------------------------------------------------------------


# An `if` block at top level does not create a scope, so everything assigned
# below lands in the global environment exactly as it would without the guard.
# The guard only means a second source() costs nothing.
if (!exists("pilot")) {

# ---- Import both Qualtrics exports ------------------------------------------
# A Qualtrics CSV export has THREE header rows before the data: (1) short
# variable names, e.g. "beliefs_1" - kept as column names; (2) the full question
# text; (3) a JSON string of import metadata - both skipped by position below.
# Reading the whole file first (rather than skip = 2) is what lets read_csv()
# parse the multi-line quoted cells in row 2 correctly, since skipping by
# physical line would cut into them. Every column is read as text so numeric
# codes and labels are handled uniformly. The VALUES file stores numeric codes
# (the data we plot); the LABELS file stores the matching text.#
# Read as a TIBBLE by read_csv() and converted to an ordinary data.frame right
# here, at the front door, so every frame downstream is a plain data.frame -
# dplyr keeps whatever class it is given. Nothing in the report depends on
# tibble behaviour: columns are taken with [[ ]] and blocks with [cols], which
# behave the same either way. check.names is left off deliberately, because
# Qualtrics column names are not syntactic ("Duration (in seconds)") and the
# whole codebase addresses them as they come.
# The first pilot's exports live in Data/pilot_convience/, alongside the second
# pilot's in Data/pilot_prolific/ - one folder per sample, so which file feeds
# which report is visible from the directory listing.
PILOT1_DIR <- "pilot_convience"

read_export <- function(file, ...)
  as.data.frame(
    readr::read_csv(here("Data", PILOT1_DIR, file),
                    col_types = readr::cols(.default = readr::col_character()),
                    show_col_types = FALSE, ...))

# Exported for the shared analysis files, which read the slider anchors from
# QSF_PATH rather than naming a file, so they follow whichever pilot is loaded.
QSF_PATH <- here(PILOT1_QSF)

data_values <- read_export("Attitudeonderzoek_2026_values.csv")[-(1:2), ]
data_labels <- read_export("Attitudeonderzoek_2026_labels.csv")[-(1:2), ]

# Belt and braces on the anonymisation done at download: should a participant
# identifier ever survive into an export, it is dropped here too, so nothing
# downstream can read it. `prolific_ID` is the self-report field and belongs in
# the same list as Prolific's own PROLIFIC_PID.
ID_COLUMNS  <- c("PROLIFIC_PID", "STUDY_ID", "SESSION_ID", "prolific_ID")
data_values <- data_values |> dplyr::select(!dplyr::any_of(ID_COLUMNS))
data_labels <- data_labels |> dplyr::select(!dplyr::any_of(ID_COLUMNS))

# The code -> label map for a question, as one call that does not expose WHERE
# the labels come from. Pilot 1 has a labels export; pilot 2 has none and reads
# the .qsf instead, and every caller - the descriptives section, the cube, the
# involvement browser - is written against this function so neither has to know.
question_scale <- function(columns, multi = FALSE)
  build_scale(data_values, data_labels, columns, multi = multi)

# Status is Qualtrics bookkeeping rather than a survey question, so it has a
# scale but no entry in the survey definition.
status_scale <- question_scale("Status")

# The full question wording per column, from row 2 of the labels export
# (n_max = 1 lets the header supply the names, and parses embedded newlines).
wording_row <- read_export("Attitudeonderzoek_2026_labels.csv", n_max = 1)
wording <- as.character(unlist(wording_row[1, ]))
names(wording) <- names(wording_row)


# ---- Which columns are questions --------------------------------------------
# Named positively, as the survey's own question families. The completeness
# test below looks at these and nothing else.
#
# This used to be the other way round: "every column that is not on a list of
# known Qualtrics metadata". That inverted rule is fragile, because ANY new
# column in an export is treated as a question nobody answered, and listwise
# deletion then deletes the entire sample. That is exactly what `prolific_ID`,
# `PROLIFIC_PID`, `Q23_1` and `Q23_4` did: all four blank for all 163
# respondents, so every respondent looked incomplete. A positive list cannot
# fail that way.
REQUIRED_COLS <- c(
  "consent",
  grep("^beliefs_[0-9]+$",       names(data_values), value = TRUE),
  grep("^gedrag_beleid_[0-9]+$", names(data_values), value = TRUE),
  grep("^Q28_[0-9]+$",           names(data_values), value = TRUE),  # emoties
  grep("^betrokkenheid_[0-9]+$", names(data_values), value = TRUE),
  "leeftijd", "stad", "stemgedrag", "geslacht",
  "Q22"                                    # "Hoe heb je deze survey gevonden?"
)

# Questions that may legitimately be left blank, so a blank is an ANSWER rather
# than a missing one. Both are excluded from the completeness test.
#   beleidsvoorkeur - the sliders offer "Geen mening", exported as an empty
#                     cell; with ForceResponse on, a blank from someone who
#                     finished can only mean that.
#   middelengebruik - may be left open in the same way.
OPTIONAL_COLS <- c(
  grep("^beleid_voorkeur_[0-9]+$", names(data_values), value = TRUE),
  grep("^gebruik_ooit_[0-9]+$",    names(data_values), value = TRUE)
)

# Say what the export contained that is neither a question nor known metadata,
# so a genuinely new question is noticed instead of quietly ignored.
QUALTRICS_META_COLS <- c(
  "StartDate", "EndDate", "Status", "IPAddress", "Progress",
  "Duration (in seconds)", "Finished", "RecordedDate", "ResponseId",
  "RecipientLastName", "RecipientFirstName", "RecipientEmail",
  "ExternalReference", "LocationLatitude", "LocationLongitude",
  "DistributionChannel", "UserLanguage", "Q_RecaptchaScore", "Q_Language",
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
# 1. keep only genuine responses (Status == 0 / "IP Address"), dropping the
#    rows Qualtrics created while previewing or testing the survey
# 2. listwise deletion over REQUIRED_COLS
#
# `values_clean` is the last text-only stage: the right respondents, but every
# column still as exported text. `pilot` below is the typed version, and
# nothing after that point uses values_clean.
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

# Kept so the descriptives section can show WHERE the removed respondents were
# losing data, rather than only how many were removed.
dropped <- values_genuine[!(values_genuine$ResponseId %in% values_clean$ResponseId), ]


# ---- Emotions: multi-answer cells -> one binary per emotion x topic ----------
# Qualtrics stores all chosen emotions for a topic in ONE cell ("1,2,4"), which
# cannot be analysed directly. An attitude network needs each emotion as its
# own node.
emotion_cols  <- grep("^Q28_[0-9]+$", names(values_clean), value = TRUE)
emotion_scale <- build_scale(data_values, data_labels, emotion_cols, multi = TRUE)
emotion_scale <- emotion_scale[!grepl("^\\(code", emotion_scale$label), ]

# The survey's own topic text, then the short column stem it is stored under.
# EMOTION_TOPIC_CODES spans both instruments, so an unmatched topic means the
# survey grew one that table has never seen - which must fail here rather than
# produce a column named NA_boos.
topic_text <- gsub("[^a-z0-9]+", "_", tolower(sub(".* - ", "", wording[emotion_cols])))
topics     <- unname(EMOTION_TOPIC_CODES[topic_text])
stopifnot(!anyNA(topics))
emotions <- gsub("[^a-z0-9]+", "_", tolower(emotion_scale$label)) # bang_bezorgd, ...

# The raw multi-select columns are renamed off their Qualtrics tag at the same
# time, so `Q28_1` is `emo_alc` everywhere downstream and the whole emotion
# block - raw columns and binaries alike - shares one `emo_` prefix.
names(values_clean)[match(emotion_cols, names(values_clean))] <- topics
wording[topics] <- wording[emotion_cols]
wording      <- wording[setdiff(names(wording), emotion_cols)]
emotion_cols <- topics

emotions_binary <- data.frame(ResponseId = values_clean$ResponseId)
for (i in seq_along(emotion_cols)) {
  answers <- values_clean[[emotion_cols[i]]]
  for (j in seq_along(emotions)) {
    # anchor on comma or string end, so code "1" does not also match "12"
    ticked <- grepl(paste0("(^|,)", emotion_scale$code[j], "(,|$)"), answers)
    ticked[is.na(answers) | answers == ""] <- NA     # unanswered stays missing
    emotions_binary[[paste0(topics[i], "_", emotions[j])]] <- as.integer(ticked)
  }
}
# the binaries for one topic must add up to the number of codes in its cell
stopifnot(identical(
  as.integer(rowSums(emotions_binary[grep(paste0("^", topics[1], "_"),
                                          names(emotions_binary))])),
  as.integer(lengths(strsplit(values_clean[[emotion_cols[1]]], ",")))))


# ---- The column blocks, resolved once ----------------------------------------
item_meta <- read.csv(here("item_metadata.csv"), fileEncoding = "UTF-8-BOM",
                      stringsAsFactors = FALSE)
rownames(item_meta) <- item_meta$variable

likert_cols <- item_meta$variable                          # beliefs + gedrag_beleid
slider_cols <- select_items("beleid_voorkeur", names(values_clean))
invol_cols  <- select_items("betrokkenheid",   names(values_clean))
subst_cols  <- select_items("gebruik_ooit",    names(values_clean))
demo_cols   <- c("consent", "leeftijd", "stad", "stemgedrag", "geslacht", "Q22")

# The nine policy sliders ask about the same nine substances, in the same order,
# as the nine gebruik_ooit_* items, so they are renamed beleid_voorkeur_<n> ->
# beleid_<substance>, which is what a network plot needs on a node.
# POLICY_COLUMNS is exactly parallel to SUBSTANCE_COLUMNS.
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
    # the emotion cells stay TEXT: each holds several comma-separated codes,
    # which the binaries above and the combination chart both parse
    dplyr::across(dplyr::all_of(emotion_cols), as.character)
  ) |>
  dplyr::rename(dplyr::all_of(setNames(slider_cols, POLICY_COLUMNS)))

# The wording is keyed by the ORIGINAL export names, so alias it onto the new
# ones; every wording[[col]] lookup downstream then works unchanged.
wording[POLICY_COLUMNS] <- wording[slider_cols]
slider_cols <- unname(POLICY_COLUMNS)          # from here on, the pilot names

# Reverse-scored copies, so high = more pro-liberalisation on EVERY item. On a
# 1-7 scale that is (min + max) - x. Kept as extra `_scored` columns so the raw
# answers stay available for the extreme-response check, which has to use what
# respondents actually ticked.
reverse_cols <- item_meta$variable[item_meta$reverse_coded == "yes"]
pilot[paste0(likert_cols, "_scored")]  <- pilot[likert_cols]
pilot[paste0(reverse_cols, "_scored")] <- (SCALE_MIN + SCALE_MAX) - pilot[reverse_cols]

# rowMeans gives NaN for a respondent missing all three sliders; normalise to NA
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

# emotions_binary is built row-by-row off values_clean, so it is already in the
# same order; the assertion makes that guarantee explicit rather than assumed
stopifnot(identical(emotions_binary$ResponseId, pilot$ResponseId))
pilot <- dplyr::bind_cols(
  pilot, emotions_binary[setdiff(names(emotions_binary), "ResponseId")])


# ---- Derived groupings, each computed exactly once ---------------------------
# Stored as factors (readable, and what a network analysis wants as covariates);
# code needing the underlying 1..k index uses as.integer().
age_scale <- build_scale(data_values, data_labels, "leeftijd")

# Derived from the NUMERIC codes, so it is computed before the demographic
# columns are relabelled below. `politics` survives that relabelling because it
# is not a relabelling: it collapses seven parties into three positions and
# leaves non-voters and "Anders" as NA, which is a different variable rather
# than a second spelling of `stemgedrag`.
pol <- rep(NA_integer_, nrow(pilot))            # non-voters / "Anders" stay NA
pol[pilot$stemgedrag == 1]            <- 1L     # PRO / GroenLinks-PvdA of linkser
pol[pilot$stemgedrag == 2]            <- 2L     # D66
pol[pilot$stemgedrag %in% c(3, 4, 5)] <- 3L     # CDA/CU/SGP + VVD + JA21/PVV/FvD

pilot$substance_group   <- factor(substance_use_group(values_clean),
                                  levels = 1:4, labels = SUBSTANCE_GROUP_LABELS)
pilot$politics          <- factor(pol, levels = 1:3,
                                  labels = c("links", "midden", "rechts"))

# ---- The demographic questions carry their own answer options ----------------
# One column per question, holding the answer rather than its code. There used
# to be two columns for each of these - the numeric one and a labelled copy
# under a second name (`gender`, `age_band`) - which meant a standing question
# of which one any given line meant, and two chances for them to disagree.
#
# `gender` was also LOSSY, which is the other reason it is gone: it mapped only
# codes 1 and 2 and left whoever answered "Anders" as NA. `geslacht` keeps them.
#
# All four demographic questions this instrument asked, so the dataset is
# uniform: every one of them reads as the answer somebody gave. `politics` is
# derived above, from `stemgedrag`'s NUMBERS, which is why the order matters.
demographic_scale <- function(v) build_scale(data_values, data_labels, v)
pilot$leeftijd   <- label_from_scale(pilot$leeftijd, age_scale)
pilot$geslacht   <- label_from_scale(pilot$geslacht,   demographic_scale("geslacht"))
pilot$stad       <- label_from_scale(pilot$stad,       demographic_scale("stad"))
pilot$stemgedrag <- label_from_scale(pilot$stemgedrag, demographic_scale("stemgedrag"))


# ---- Guards against two silent failure modes ---------------------------------
# 1. select_items() and the block greps match "^<prefix>_<digits>$". A derived
#    column named that way would be silently swept into an item block.
stopifnot(!any(grepl("^(beliefs|gedrag_beleid|gebruik_ooit|beleid_voorkeur|betrokkenheid)_[0-9]+$",
                     setdiff(names(pilot),
                             c(likert_cols, slider_cols, invol_cols, subst_cols)))))
# 2. The emotion column names are derived from question wording, while
#    emotion_appendix.R hardcodes the topic list. If wording ever drifts, fail
#    loudly here rather than opaquely in Appendix B.
stopifnot(all(paste0(rep(EMOTION_TOPICS, each = length(c(EMOTION_TYPES, EMOTION_NONE))),
                     "_", c(EMOTION_TYPES, EMOTION_NONE)) %in% names(pilot)))


# ---- Matrix views of the two item blocks -------------------------------------
# psych and most of the appendix code want matrices, not tibbles. `scored_items`
# reverses the negatively worded items so high = more pro-liberalisation on
# every item. Derived here rather than in a section, because three sections use
# them and a second copy would drift.
raw_items    <- as.matrix(pilot[item_meta$variable])
scored_items <- as.matrix(pilot[paste0(item_meta$variable, "_scored")])
colnames(scored_items) <- item_meta$variable
n_complete   <- sum(complete.cases(raw_items))


# ---- Export ------------------------------------------------------------------
# Written whenever the dataset is built, so a separate analysis can load it in
# one line instead of re-running anything. The .rds preserves types and factor
# levels exactly; the .csv is for inspection.
# Every respondent answered every question in this dataset, so a complete-case
# analysis may use all of it. The pooled layer (R/joined_data.R) is where this
# is a real restriction; defining it here too means a section never has to ask
# which pilot it is looking at.
ANALYSIS_COLUMNS <- names(pilot)

PILOT_RDS <- "pilot_analysis.rds"   # the file the checks below verify
saveRDS(pilot, here("Data", PILOT_RDS))
readr::write_csv(pilot, here("Data", "pilot_analysis.csv"))

}  else if (!isTRUE(getOption("knitr.in.progress"))) {
  # Skipping the build is the point of the guard - the report's sections source
  # this file over and over and must not rebuild the dataset each time - but
  # the skip is silent, so an interactive session that already holds a `pilot`
  # picks up NO changes to this file and gives no hint of it. Editing the
  # cleaning and re-sourcing then appears to do nothing at all.
  message("`pilot` is already in scope, so it was NOT rebuilt. ",
          "Run rm(pilot) first (or restart R) to pick up changes to this file.")
}  # end: build only when `pilot` is not already in scope


if (RUN_STANDALONE) {
  cat("pilot:", nrow(pilot), "respondents x", ncol(pilot), "columns\n")
  cat("written to Data/pilot_analysis.rds and .csv\n")
}
