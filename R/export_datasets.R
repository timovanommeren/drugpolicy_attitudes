# =============================================================================
# export_datasets.R
# -----------------------------------------------------------------------------
# The three shareable datasets and the codebook that explains them.
#
#   Rscript R/export_datasets.R
#
# Writes to Data/export/:
#   pilot1_clean.csv / .rds     the first pilot
#   pilot2_clean.csv / .rds     the second pilot
#   pilots_joined.csv / .rds    the two stacked, with a leading `pilot` column
#   codebook.xlsx               one row per column of the joined dataset
#
# Data/export/ is ignored as a whole by .gitignore. These files are
# respondent-level and this repository is public: nothing here may be committed.
#
# BOTH DATA LAYERS IN ONE SESSION. Each builds an object called `pilot` and
# skips the build if one is already in scope, so they cannot simply be sourced
# one after the other. Pilot 2 is built FIRST, its objects are snapshotted, and
# the global environment is wiped before pilot 1 is built there as usual - the
# same manoeuvre tests/run_tests.R performs, and for the same reason.
#
# The snapshot cannot be avoided by sourcing into an environment of its own:
# each data layer calls source() on the shared R/ files, and source() evaluates
# in the GLOBAL environment regardless of where its caller lives.
# =============================================================================

library(here)

pilot2 <- local({
  source(here("R", "pilot2_data.R"))
  snapshot <- mget(ls(envir = globalenv()), envir = globalenv())
  rm(list = ls(envir = globalenv()), envir = globalenv())
  list2env(snapshot, parent = globalenv())
})

source(here("R", "pilot_data.R"))     # builds pilot 1 as the global `pilot`
# qsf_scale()/qsf_questions(). Pilot 2's layer sources these, but the snapshot
# above captured only its OBJECTS - the functions in it still close over the
# global environment, which has since been wiped and rebuilt as pilot 1's.
source(here("R", "qualtrics_qsf.R"))
source(here("R", "codebook.R"))       # ITEM_CROSSWALK, join_pilots, the codebook

EXPORT_DIR <- here("Data", "export")
dir.create(EXPORT_DIR, showWarnings = FALSE, recursive = TRUE)


# ---- What leaves the analysis dataset ----------------------------------------
# The raw emotion columns are dropped. They hold Qualtrics' comma-separated
# answer codes ("1,4"), which nobody can analyse without re-deriving exactly the
# binaries that sit beside them already. They stay on `pilot` for the report.
#
# Everything else is kept, including the `_scored` copies: they are the
# reverse-scored items every analysis in the report actually uses, and a
# supervisor reproducing a number needs the same columns it was computed from.
drop_raw_emotions <- function(data)
  data[setdiff(names(data), grep("^emo_[a-z]+$", names(data), value = TRUE))]

pilot1_clean <- drop_raw_emotions(pilot)
pilot2_clean <- drop_raw_emotions(pilot2$pilot)
joined       <- join_pilots(pilot1_clean, pilot2_clean)


# ---- The codebook ------------------------------------------------------------
# Wording and answer scales come from each pilot's own metadata. The demographic
# and substance scales are looked up per column so that the codebook states the
# survey's answer options rather than describing whatever codes happen to appear
# in the data.

# The agreement scale, read from the second pilot's pinned instrument. The two
# instruments offer the same seven options in the same order, so one scale
# describes both.
LIKERT_SCALE <- qsf_scale(pilot2$QSF_TAGS[["beliefs_crim"]],
                          qsf_questions(pilot2$QSF_PATH))
stopifnot(nrow(LIKERT_SCALE) == 7L,
          !any(grepl("^\\(code", LIKERT_SCALE$label)))

scales_for <- function(env, scale_of) {
  out <- list()
  # Every demographic question is stored as its own answer options now, so their
  # scales are read off the factor levels and need no entry here.
  use <- tryCatch(scale_of(unname(env$SUBSTANCE_COLUMNS)), error = function(e) NULL)
  if (!is.null(use)) {
    # the use columns were re-based to 0..3 when they were derived
    use$code <- as.character(as.numeric(use$code) - 1)
    for (column in unname(env$USE_COLUMNS)) out[[column]] <- use
  }

  # Every attitude item shares one 7-point agreement scale. Stated per item so
  # the codebook says what 1 and 7 mean rather than "numeriek, 1 tot 7", which
  # is the one thing a reader cannot guess.
  #
  # READ FROM PILOT 2'S INSTRUMENT FOR BOTH. The scales are identical - the same
  # seven options in the same order - but pilot 1's comes from its LABELS export,
  # which only lists options somebody actually chose, and nobody in pilot 1 chose
  # "Enigszins mee oneens". Its code 3 therefore reads "(code 3 - not in labels
  # file)", which is an artefact of the export rather than anything about the
  # survey. The .qsf lists what was asked.
  items  <- env$item_meta$variable
  likert <- LIKERT_SCALE
  for (column in c(items, paste0(items, "_scored"))) out[[column]] <- likert

  Filter(Negate(is.null), out)
}


# Labels for the emotion binaries, which are derived columns and so have no
# entry in `wording` - the same composition the correlation screen uses.
emotion_labels_for <- function(env)
  stats::setNames(
    env$emotion_item_labels(env$emotion_cols, env$wording,
                            env$EMOTION_TOPICS,
                            c(env$EMOTION_TYPES, env$EMOTION_NONE),
                            # NOT " - ": the codebook strips a Qualtrics matrix
                            # stem up to the first one of those, which would
                            # leave "boos" without its topic.
                            sep = ": "),
    env$emotion_item_columns(env$EMOTION_TOPICS,
                             c(env$EMOTION_TYPES, env$EMOTION_NONE)))

crosswalk <- crosswalk_report(
  v1_items = c(select_items("beliefs", names(pilot)),
               select_items("gedrag_beleid", names(pilot))),
  v2_items = c(select_items("beliefs", names(pilot2$pilot)),
               select_items("gedrag_beleid", names(pilot2$pilot))))

codebook <- build_codebook(
  joined, v1 = pilot1_clean, v2 = pilot2_clean,
  wordings = list(p1 = c(wording, emotion_labels_for(environment())),
                  p2 = c(pilot2$wording, emotion_labels_for(pilot2))),
  scales   = list(p1 = scales_for(environment(), function(v)
                        build_scale(data_values, data_labels, v)),
                  p2 = scales_for(pilot2, function(v) pilot2$question_scale(v))),
  # Pro / Anti per item, resolved through the crosswalk so that each joined
  # column takes the direction of the pilot it actually came from. This is what
  # decides whether a `_scored` copy was really flipped: only the Anti ones are.
  directions = crosswalk_directions(
    crosswalk,
    stats::setNames(item_meta$direction_used, item_meta$variable),
    stats::setNames(pilot2$item_meta$direction_used, pilot2$item_meta$variable)))

# The two wordings side by side, so "the same item" can be checked rather than
# taken on trust. This is the sheet to read first.
crosswalk_sheet <- within(crosswalk[crosswalk$status == "both", ], {
  tekst_pilot_1 <- sub("^.*? - ", "", gsub("[\r\n]+", " ", wording[pilot_1]))
  tekst_pilot_2 <- sub("^.*? - ", "", gsub("[\r\n]+", " ",
                                           pilot2$wording[pilot_2]))
})
crosswalk_sheet <- crosswalk_sheet[c("joined_name", "pilot_1", "tekst_pilot_1",
                                     "pilot_2", "tekst_pilot_2")]


# ---- Write -------------------------------------------------------------------
write_pair <- function(data, stem) {
  saveRDS(data, file.path(EXPORT_DIR, paste0(stem, ".rds")))
  # write.csv rather than readr: a factor column must reach the CSV as its
  # LABEL, which is what write.csv does and what makes the file readable in
  # Excel and SPSS without the codebook open beside it.
  utils::write.csv(data, file.path(EXPORT_DIR, paste0(stem, ".csv")),
                   row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cat(sprintf("  %-22s %4d rows x %3d columns\n", stem, nrow(data), ncol(data)))
}

cat("Data/export/\n")
write_pair(pilot1_clean, "pilot1_clean")
write_pair(pilot2_clean, "pilot2_clean")
write_pair(joined,       "pilots_joined")

# openxlsx only WARNS when the target is locked - which it is whenever the
# workbook is open in Excel - and the script would otherwise report success
# while leaving the old codebook on disk beside freshly written data.
codebook_path <- file.path(EXPORT_DIR, "codebook.xlsx")
stamp <- file.info(codebook_path)$mtime
withCallingHandlers(
  openxlsx::write.xlsx(
    list(Codebook = codebook, Crosswalk = crosswalk_sheet,
         `Alle items` = crosswalk),
    codebook_path, overwrite = TRUE,
    headerStyle = openxlsx::createStyle(textDecoration = "bold"),
    colWidths = "auto", firstRow = TRUE),
  warning = function(w) stop("could not write ", codebook_path, ": ",
                             conditionMessage(w),
                             "\n  Is the workbook open in Excel?", call. = FALSE))
stopifnot(file.exists(codebook_path),
          is.na(stamp) || file.info(codebook_path)$mtime > stamp)
cat(sprintf("  %-22s %4d variables, %d shared items\n", "codebook.xlsx",
            nrow(codebook), sum(crosswalk$status == "both")))
