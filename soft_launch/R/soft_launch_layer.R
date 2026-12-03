# =============================================================================
# soft_launch_layer.R
# -----------------------------------------------------------------------------
# The data layer of soft_launch/descriptive_plots.Rmd: the soft launch of the
# main study, exported under the SAME NAMES as R/pilot2_data.R, so that the
# sections of the pilot report (copied to soft_launch/sections/) run on it
# with their figures, tables and interactive charts unchanged.
#
# Read R/pilot2_data.R first; this file mirrors it and comments only where the
# soft launch differs. It builds nothing from the export itself:
# soft_launch_data() in soft_launch/R/soft_launch_data.R does the recoding, and
# this file renames, labels and attaches the objects the sections expect.
#
# WHERE THE SOFT LAUNCH DIFFERS, AND WHAT THIS FILE DOES ABOUT IT
#   policy        nine rules, stored as 1-9. The QSF slider is 0-100 with its
#                 nine rules at 0, 12.5, ..., 100 (read_slider_anchors()), so
#                 rule k is put at the position the instrument gives it:
#                 (k - 1) * 12.5. "Geen mening" (99) is NA, as in the pilots.
#   own use       four substance GROUPS (alcohol, tabak, soft, hard), not nine.
#   emotions      six topics x boos / bang / blij / geen van deze, as pilot 2.
#                 The agency exports one 0/1 column per box; the raw
#                 multi-select cell the pilots carry is rebuilt from them with
#                 the QSF's own answer codes (1, 2, 4, 5).
#   involvement   five sliders, all of them analysed.
#   demographics  the agency's recodes. Only `age_7_rec` gets labels: it is
#                 exactly age_cont cut at the QSF's seven age bands, checked
#                 below. Every other code is shown as the raw code under its
#                 export name, because the export has no codebook.
#   sample        no listwise deletion: the analysis sample is the completed
#                 interviews; `dropped` is the interviews still InProgress.
#   absent        no UserLanguage, no stemgedrag (vote intention) and so no
#                 `politics`, no consent column.
# =============================================================================

library(here)
source(here("R", "survey_plot_functions.R"))
source(here("R", "descriptives_interactive.R"))
source(here("R", "emotion_appendix.R"))
source(here("R", "qualtrics_qsf.R"))
source(here("soft_launch", "R", "soft_launch_data.R"))

SCALE_MIN <- 1
SCALE_MAX <- 7

QSF_PATH  <- here("qsf", "main_study_10_05_fixed.qsf")

if (!exists("pilot")) {

questions <- qsf_questions(QSF_PATH)
SL <- soft_launch_data()
all_rows <- SL$all


# ---- The sample ---------------------------------------------------------------
# Status in the pilots is Qualtrics' response type; the agency records the
# interview state instead. `data_values` carries only that column, which is all
# the cleaning table reads.
status_scale <- data.frame(code = c("Completed", "InProgress"),
                           label = c("Completed", "InProgress (niet afgerond)"),
                           stringsAsFactors = FALSE)
data_values <- data.frame(Status = all_rows$state, stringsAsFactors = FALSE)
blank_is_na <- function(x) { if (is.character(x)) x[x == ""] <- NA; is.na(x) }

n_genuine  <- nrow(all_rows)
n_excluded <- 0L
EXCLUDED_IDS_FILE <- NA_character_


# ---- Emotions: the multi-select cell, rebuilt --------------------------------
emotion_scale <- qsf_scale("Q28", questions)
EMOTION_TOPICS <- unname(EMOTION_TOPIC_CODES[c("alcohol", "tabak", "softdrugs",
                                                "harddrugs", "war_on_drugs",
                                                "legalisering_van_drugs")])
emotion_answers <- gsub("[^a-z]+", "_", tolower(emotion_scale$label))   # boos, bang_bezorgd, blij, geen_van_deze
stopifnot(identical(emotion_answers, c("boos", "bang_bezorgd", "blij", "geen_van_deze")))
for (topic in EMOTION_TOPICS) {
  ticks <- as.matrix(all_rows[paste0(topic, "_", emotion_answers)])
  all_rows[[topic]] <- apply(ticks, 1, function(r)
    if (all(is.na(r))) NA_character_ else
      paste(emotion_scale$code[which(r == 1)], collapse = ","))
}
emotion_cols <- EMOTION_TOPICS
EMOTION_TYPES     <- setdiff(emotion_answers, EMOTION_NONE)
POSITIVE_EMOTIONS <- intersect(c("hoop", "blij"), EMOTION_TYPES)
NEGATIVE_EMOTIONS <- intersect(c("boos", "bang_bezorgd"), EMOTION_TYPES)
DRUG_TOPICS       <- unname(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")])


# ---- Policy: rule -> its position on the instrument's 0-100 slider -----------
POLICY_COLUMNS <- setNames(paste0("beleid_", names(SUBSTANCES)), names(SUBSTANCES))
policy_anchors <- read_slider_anchors(QSF_PATH, "beleid_voorkeur")
stopifnot(nrow(policy_anchors) == 9)
for (v in POLICY_COLUMNS) all_rows[[v]] <- policy_anchors$pos[all_rows[[v]]]


# ---- Demographics --------------------------------------------------------------
# age_7_rec carries the QSF's own seven bands - verified, not assumed. Against
# age_cont where the delivery has it (the soft launch); the full delivery has
# no age_cont, so there against the value labels in the agency's own .sav.
age_scale <- qsf_scale("leeftijd", questions)
if (!is.null(all_rows$age_cont)) {
  stopifnot(all(all_rows$leeftijd ==
                cut(all_rows$age_cont, c(-Inf, 24, 34, 44, 54, 64, 74, Inf), labels = FALSE)))
} else {
  sav_labels <- sav_value_labels(SL_DELIVERY$sav, "age_7_rec")[[1]]
  stopifnot(identical(unname(sav_labels), as.numeric(age_scale$code)),
            identical(gsub("[^0-9+]", "", names(sav_labels)),
                      gsub("[^0-9+]", "", sub(" jaar of ouder", "+", age_scale$label))))
}
all_rows$leeftijd <- label_from_scale(all_rows$leeftijd, age_scale)

# The other four recodes. Where the delivery comes with the agency's .sav (the
# full main study), its value labels name the codes; otherwise (the soft launch)
# the raw codes are shown. A factor either way, so the charts keep every code
# that occurs, in code order.
DEMOGRAPHICS_LABELLED <- !is.null(SL_DELIVERY$sav)
raw_code <- function(x) factor(x, levels = sort(unique(x[!is.na(x)])))
demo_source <- c(geslacht = "sex_rec", opleiding_3 = "edu_3_rec",
                 stedelijkheid = "urb", stem_herinnering = "vote_recall_rec")
demo_labels <- if (DEMOGRAPHICS_LABELLED) sav_value_labels(SL_DELIVERY$sav, demo_source)
code_or_label <- function(column)
  if (DEMOGRAPHICS_LABELLED) label_codes(all_rows[[column]], demo_labels[[demo_source[[column]]]])
  else raw_code(all_rows[[column]])
all_rows$geslacht        <- code_or_label("geslacht")
all_rows$opleiding       <- code_or_label("opleiding_3")
all_rows$stedelijkheid   <- code_or_label("stedelijkheid")
all_rows$stemherinnering <- code_or_label("stem_herinnering")
demo_cols <- c("leeftijd", "geslacht", "opleiding", "stedelijkheid", "stemherinnering")


# ---- Wording, from the instrument -----------------------------------------------
belief_cols <- SL_BELIEF_META$variable
gedrag_cols <- SL_GEDRAG_META$variable
wording <- c(
  setNames(SL_BELIEF_META$wording, belief_cols),
  setNames(SL_GEDRAG_META$wording, gedrag_cols),
  setNames(qsf_items("beleid_voorkeur", questions), POLICY_COLUMNS),
  setNames(qsf_items("gebruik_ooit", questions), unname(SL_USE_RAW)),
  INVOLVEMENT_WORDING,
  setNames(qsf_items("Q28", questions), EMOTION_TOPICS),
  leeftijd        = "Wat is je leeftijd? (age_7_rec)",
  geslacht        = "Geslacht (sex_rec)",
  opleiding       = "Opleiding (edu_3_rec)",
  stedelijkheid   = "Stedelijkheid (urb)",
  stemherinnering = "Stemherinnering (vote_recall_rec)")
# Said in the label when the codes are shown raw.
if (!DEMOGRAPHICS_LABELLED)
  wording[c("geslacht", "opleiding", "stedelijkheid", "stemherinnering")] <-
    sub("[)]$", ", code van het panelbureau)",
        wording[c("geslacht", "opleiding", "stedelijkheid", "stemherinnering")])
stopifnot(identical(unname(wording[belief_cols]),
                    unname(unlist(lapply(c("beliefs_society", "beliefs_addiction",
                                           "beliefs_regulate", "beliefs_crime"),
                                         qsf_items, questions = questions)))))

question_scale <- function(columns, multi = FALSE) {
  tags <- unique(sub("_[0-9]+[a-z]?$", "", columns))
  # the use items carry their group name, not a number
  tags <- unique(ifelse(grepl("^gebruik_", tags), "gebruik_ooit", tags))
  scales <- lapply(tags, qsf_scale, questions = questions)
  stopifnot(all(vapply(scales, identical, logical(1), scales[[1]])))
  scales[[1]]
}


# ---- Item metadata ----------------------------------------------------------------
meta <- rbind(data.frame(variable = belief_cols, block = "beliefs",
                         category = SL_BELIEF_META$subscale,
                         direction = SL_BELIEF_META$direction),
              data.frame(variable = gedrag_cols, block = "gedrag_beleid",
                         category = "gedrag", direction = SL_GEDRAG_META$direction))
item_meta <- data.frame(variable = meta$variable, block = meta$block,
                        item_text_nl = unname(wording[meta$variable]),
                        category = meta$category,
                        direction_itempool = meta$direction,
                        direction_used = meta$direction,
                        reverse_coded = ifelse(meta$direction == "Anti", "yes", "no"),
                        note = "", stringsAsFactors = FALSE)
rownames(item_meta) <- item_meta$variable


# ---- The column blocks ------------------------------------------------------------
likert_cols  <- item_meta$variable
slider_cols  <- unname(POLICY_COLUMNS)
invol_cols   <- select_items("betrokkenheid", names(all_rows))
stopifnot(identical(invol_cols, SL_INVOLVEMENT_RAW))
USE_COLUMNS  <- setNames(unname(SL_USE_RAW), c("alcohol", "tabak", "soft", "hard"))
subst_cols   <- unname(USE_COLUMNS)
reverse_cols <- item_meta$variable[item_meta$reverse_coded == "yes"]
REQUIRED_COLS <- c(likert_cols, emotion_cols, invol_cols)

substance_scale <- question_scale(subst_cols)
substance_scale$code <- as.character(as.numeric(substance_scale$code) - 1)


# ---- Assemble `pilot` --------------------------------------------------------------
binaries <- as.vector(t(outer(EMOTION_TOPICS, emotion_answers, paste, sep = "_")))
pilot_all <- all_rows[c("ResponseId", "duration_sec", "duration_min", demo_cols,
                        likert_cols, paste0(likert_cols, "_scored"),
                        slider_cols, invol_cols, "betrokkenheid_mean",
                        subst_cols, emotion_cols, binaries,
                        "substance_ladder")]
emotions_binary_all <- all_rows[c("ResponseId", binaries)]

pilot   <- pilot_all[all_rows$complete, ]
dropped <- all_rows[!all_rows$complete, ]
rownames(pilot) <- NULL
emotions_binary <- emotions_binary_all[all_rows$complete, ]
rownames(emotions_binary) <- NULL
n_pilot <- nrow(pilot)


# ---- Matrix views -----------------------------------------------------------------
raw_items    <- as.matrix(pilot[item_meta$variable])
scored_items <- as.matrix(pilot[paste0(item_meta$variable, "_scored")])
colnames(scored_items) <- item_meta$variable
n_complete   <- sum(complete.cases(raw_items))

ANALYSIS_COLUMNS <- names(pilot)

PILOT_RDS <- paste0("softlaunch_analysis_", SL_DATASET, ".rds")
saveRDS(pilot, here("Data", PILOT_RDS))

}


# ---- Re-asserted on EVERY source() -------------------------------------------------
# emotion_appendix.R, sourced at the top, resets these to pilot 1's.
EMOTION_TOPICS    <- unname(EMOTION_TOPIC_CODES[c("alcohol", "tabak", "softdrugs",
                                                  "harddrugs", "war_on_drugs",
                                                  "legalisering_van_drugs")])
EMOTION_TYPES     <- c("boos", "bang_bezorgd", "blij")
POSITIVE_EMOTIONS <- "blij"
NEGATIVE_EMOTIONS <- c("boos", "bang_bezorgd")
DRUG_TOPICS       <- unname(EMOTION_TOPIC_CODES[c("softdrugs", "harddrugs")])


# ---- The splits the charts offer ----------------------------------------------------
# Pilot 2's set (R/descriptives_interactive.R), with each demographic question
# replaced by the soft launch's own: stemherinnering where pilot 2 had its
# politics collapse of vote intention, stedelijkheid where it had `stad`, and
# the raw codes as the groups wherever the export carries no labels.
build_demographics <- function(pilot) {
  grouped <- function(label, column, mode = "grouped")
    list(label = label, mode = mode,
         groups = levels(column), assign = as.integer(column))
  list(
    politics      = grouped("Stemherinnering (vote_recall_rec)", pilot$stemherinnering),
    gender        = grouped("Geslacht (sex_rec)", pilot$geslacht),
    age           = grouped("Leeftijd", pilot$leeftijd, mode = "stacked"),
    substance     = grouped("Middelengebruik", pilot$substance_ladder),
    opleiding     = grouped("Opleiding (edu_3_rec)", pilot$opleiding, mode = "stacked"),
    stad          = grouped("Stedelijkheid (urb)", pilot$stedelijkheid),
    mdma          = grouped("MDMA-regulering",
      factor(ifelse(pilot$beleid_mdma >= MDMA_SUPPORT_MIN, 2L, 1L),
             levels = 1:2, labels = c("tegen", "voor"))))
}
