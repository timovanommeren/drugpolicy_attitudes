# =============================================================================
# soft_launch_data.R
# -----------------------------------------------------------------------------
# The data layer of the three soft-launch reports in soft_launch/. It reads the
# export of the main study's soft launch, fielded by the panel agency on
# 14 October 2026, and returns it under the variable names the pilot reports
# use, so that the analyses read the same way on both.
#
#   soft_launch_data()   list(data, all, BLOCKS, ITEMS, block_of, WORDING, ...)
#
# Sourcing defines; nothing is read until soft_launch_data() is called.
#
# WHERE THE INSTRUMENT DIFFERS FROM THE PILOTS. This is not the pilot
# questionnaire with a new sample; four blocks changed shape, and every report
# built on this file has to respect that:
#
#   policy      NINE rules on a 1-9 scale (verbod ... vrije verkoop), not the
#               pilots' 0-100 slider with seven labelled points. The agency
#               stored whole rules only, so there is no between-rule answer.
#   beliefs     18 statements in four matrices (society, addiction, regulate,
#               crime), worded for the main study; none is a pilot item word
#               for word, so pilot names (beliefs_soci_1, ...) are NOT reused.
#   own use     four substance GROUPS (alcohol, tabak, soft, hard), not nine
#               substances.
#   emotions    six topics x four answers (boos, bang/bezorgd, blij, geen van
#               deze); "hoop" is gone, war on drugs and legalisering are in.
#
# The export does not use Qualtrics' column names. The agency numbered every
# matrix in the order of the main-study QSF (qsf/main_study_10_05_fixed.qsf),
# and the wording below is read from that file in that order:
# beliefs_society_3 is QSF choice 4, beliefs_society_4 choice 20, and so on.
#
# CODE 99 is "geen mening" on the 1-7 matrices, the policy rules and the two
# practice questions. It is not a position on the scale, so it is set to
# missing; it is counted before that happens so the descriptive report can show
# how often it was chosen. On the 0-100 involvement sliders 99 is a real
# position and is left alone.
# =============================================================================

library(here)

SOFT_LAUNCH_CSV <- here("Data", "kieskompas",
                        "NLOZ26-10_Timo_Drugsbeleid_toshare_261014(in).csv")

# ---- Which delivery ---------------------------------------------------------
# Two deliveries of the same questionnaire. The soft launch (14 October) is one
# file with an InterviewState column. The full main study (22 October) comes as
# two files - completed interviews, with survey weights, and interviews still
# in progress - and carries no age_cont and no etn_* recodes. Its interviews
# include the soft launch's.
#
# The reports read SL_DATASET, set with options(soft_launch.dataset = "full")
# before rendering; the soft launch stays the default so an unchanged knit
# reproduces what it did before.
MAIN_STUDY_DIR <- here("NLOZ26-10_Attitudes_Drugsbeleid", "NLOZ26-10_Attitudes_Drugsbeleid")
SL_DELIVERIES <- list(
  soft_launch = list(completed   = SOFT_LAUNCH_CSV, in_progress = NULL, sav = NULL,
                     label       = "soft launch of 14 October 2026"),
  full        = list(completed   = file.path(MAIN_STUDY_DIR, "NLOZ26-10_Drugsbeleid_gedeeld_261022.csv"),
                     in_progress = file.path(MAIN_STUDY_DIR, "NLOZ26-10_Drugsbeleid_in progress_gedeeld_261022.csv"),
                     # the agency's SPSS copy of the completed file, whose
                     # value labels document the demographic recodes
                     sav         = file.path(MAIN_STUDY_DIR, "NLOZ26-10_Drugsbeleid_gedeeld_261022.sav"),
                     label       = "full main study, delivered 22 October 2026"))
SL_DATASET  <- getOption("soft_launch.dataset", "soft_launch")
stopifnot(SL_DATASET %in% names(SL_DELIVERIES))
SL_DELIVERY <- SL_DELIVERIES[[SL_DATASET]]


# ---- The policy rules -------------------------------------------------------
# Export column -> the pilots' substance key, so beleid_<key> lines up with the
# pilot reports. The nine rules in the order of the scale, from the QSF.
SL_POLICY_RAW <- c(beleid_voorkeur_alcohol        = "alcohol",
                   beleid_voorkeur_tabak_en_vapes = "nicotine",
                   beleid_voorkeur_cannabis       = "cannabis",
                   beleid_voorkeur_psychedelica   = "psychedelica",
                   beleid_voorkeur_mdma           = "mdma",
                   beleid_voorkeur_cocaine        = "cocaine",
                   beleid_voorkeur_speed          = "speed",
                   beleid_voorkeur_heroine        = "heroine",
                   beleid_voorkeur_pijnstillers   = "pijnstillers")

SUBSTANCES <- c(alcohol      = "Alcohol",
                nicotine     = "Tobacco / vapes",
                cannabis     = "Cannabis",
                psychedelica = "Psychedelics",
                mdma         = "MDMA",
                cocaine      = "Cocaine / crack",
                speed        = "Speed",
                heroine      = "Heroin",
                pijnstillers = "Strong painkillers")
POLICY <- setNames(paste0("beleid_", names(SUBSTANCES)), names(SUBSTANCES))

RULES <- c("ban", "research only", "treatment only", "prescription only",
           "specialist shop, no profit", "specialist shop, profit",
           "sold anywhere, no ads", "sold anywhere, with ads", "free sale")
RULES_NL <- c("Verbod", "Alleen voor onderzoek", "Alleen als behandeling",
              "Alleen op recept", "Alleen in speciaalzaak, zonder winst",
              "Alleen in speciaalzaak, met winst", "Overal te koop, zonder reclame",
              "Overal te koop, met reclame", "Vrije verkoop")
anchors <- data.frame(pos = seq_along(RULES), label = RULES)


# ---- Beliefs ----------------------------------------------------------------
# `direction` is the item-pool convention of item_metadata.csv: Pro = agreeing
# favours liberalisation, Anti = agreeing favours prohibition. Anti items get a
# reverse-scored copy (8 - x) so that high always means liberal. Where a main-
# study item is a rewording of a pilot item, the pilot's direction is kept
# (beliefs_crime_1/2, beliefs_regulate_3, beliefs_addiction_2/5, society_1/2).
SL_BELIEF_META <- data.frame(
  raw = c(paste0("beliefs_society_", 1:5), paste0("beliefs_addiction_", 1:5),
          paste0("beliefs_regulate_", 1:4), paste0("beliefs_crime_", 1:4)),
  wording = c(
    "Mensen mogen zelf beslissen of ze schadelijke middelen gebruiken.",
    "Drugsgebruik is slecht voor de normen en waarden van onze samenleving.",
    "Nederland moet zich houden aan het internationale verbod op drugs.",
    "Het is verkeerd om geld te verdienen aan middelen waar mensen verslaafd aan kunnen raken.",
    "We streven naar een samenleving waarin niemand verslavende middelen gebruikt.",
    "Als een middel legaal te koop is, raken meer mensen eraan verslaafd.",
    "Verslaafden zoeken eerder hulp als drugs niet verboden zijn.",
    "Mensen die verslaafd zijn hebben dat aan zichzelf te danken.",
    "Het gebruik van softdrugs leidt vaak tot het gebruik van harddrugs.",
    "Verboden harddrugs zijn ongezonder dan alcohol en tabak.",
    "Als een middel verboden is, gebruiken minder mensen het.",
    "Het reguleren van de verkoop van drugs levert Nederland veel geld op.",
    "Drugsgebruik is minder gevaarlijk als de verkoop wordt toegestaan.",
    "Een verbod werkt goed om jongeren te beschermen tegen de gevaren van verslavende middelen.",
    "Er zou in Nederland minder criminaliteit zijn als de verkoop van drugs wordt toegestaan.",
    "We moeten meer politie hebben om problemen met drugs aan te pakken.",
    "Drugs hebben voor eigen gebruik moet niet strafbaar zijn.",
    "Drugsgebruikers zijn medeverantwoordelijk voor drugscriminaliteit."),
  direction = c("Pro", "Anti", "Anti", "Anti", "Anti",
                "Anti", "Pro", "Anti", "Anti", "Anti",
                "Anti", "Pro", "Pro", "Anti",
                "Pro", "Anti", "Pro", "Anti"),
  stringsAsFactors = FALSE)
SL_BELIEF_META$variable <- SL_BELIEF_META$raw
SL_BELIEF_META$subscale <- sub("^beliefs_([a-z]+)_[0-9]+$", "\\1", SL_BELIEF_META$raw)

SL_GEDRAG_META <- data.frame(
  raw = paste0("gedrag_", 1:3),
  variable = paste0("gedrag_beleid_", 1:3),
  wording = c("Ik zou drugsdealers altijd melden bij de politie.",
              "Ik vermijd drugsgebruikers.",
              "Als iemand een drug heeft gebruikt die ik niet ken, zou ik ernaar vragen."),
  direction = c("Anti", "Anti", "Pro"),
  stringsAsFactors = FALSE)

SCALE_MIN <- 1; SCALE_MAX <- 7
LIKERT <- c("Helemaal mee oneens", "Mee oneens", "Enigszins mee oneens", "Neutraal",
            "Enigszins mee eens", "Mee eens", "Helemaal mee eens")


# ---- Own use ----------------------------------------------------------------
# Export 1-4 is shifted to the pilots' 0-3 so a level means the same number in
# every report: 0 nooit, 1 niet in het laatste jaar, 2 wel eens, 3 vaak.
SL_USE_RAW <- c(gebruik_1 = "gebruik_alcohol", gebruik_2 = "gebruik_tabak",
                gebruik_3 = "gebruik_soft",    gebruik_4 = "gebruik_hard")
USE_LEVELS <- c("nooit", "niet (laatste jaar)", "wel eens (laatste jaar)",
                "vaak (laatste jaar)")
USE_WORDING <- c(gebruik_alcohol = "Eigen gebruik: alcohol",
                 gebruik_tabak   = "Eigen gebruik: tabak (en vapes)",
                 gebruik_soft    = "Eigen gebruik: softdrugs",
                 gebruik_hard    = "Eigen gebruik: harddrugs")

# Which use group each policy slider belongs to, for the use-by-policy figures.
# Painkillers have no group: the slider is a scale check.
USE_OF_SUBSTANCE <- c(alcohol = "gebruik_alcohol", nicotine = "gebruik_tabak",
                      cannabis = "gebruik_soft", psychedelica = "gebruik_hard",
                      mdma = "gebruik_hard", cocaine = "gebruik_hard",
                      speed = "gebruik_hard", heroine = "gebruik_hard")


# ---- Emotions ---------------------------------------------------------------
# gevoelens_1_<topic>_<answer>, in the order of QSF question Q28: topics
# alcohol, tabak, softdrugs, harddrugs, war on drugs, legalisering; answers
# boos, bang/bezorgd, blij, geen van deze. Named as in the pilots' emo_*.
EMO_TOPICS  <- c("alc", "tab", "soft", "hard", "wod", "leg")
EMO_ANSWERS <- c("boos", "bang_bezorgd", "blij", "geen_van_deze")
SL_EMOTION_GRID <- expand.grid(answer = seq_along(EMO_ANSWERS),
                               topic = seq_along(EMO_TOPICS))
SL_EMOTION_GRID$raw <- sprintf("gevoelens_1_%d_%d", SL_EMOTION_GRID$topic,
                               SL_EMOTION_GRID$answer)
SL_EMOTION_GRID$variable <- sprintf("emo_%s_%s", EMO_TOPICS[SL_EMOTION_GRID$topic],
                                    EMO_ANSWERS[SL_EMOTION_GRID$answer])
EMO_TOPIC_NL  <- c(alc = "alcohol", tab = "tabak", soft = "softdrugs",
                   hard = "harddrugs", wod = "war on drugs",
                   leg = "legalisering van drugs")
EMO_ANSWER_NL <- c(boos = "boos", bang_bezorgd = "bang / bezorgd", blij = "blij",
                   geen_van_deze = "geen van deze")


# ---- Involvement ------------------------------------------------------------
# Five sliders, all part of the instrument and of every model. 1b and 2b are
# not in the QSF this file reads its wording from, so they are shown under
# their variable name until their wording is added here.
SL_INVOLVEMENT_RAW <- c("betrokkenheid_1", "betrokkenheid_1b", "betrokkenheid_2",
                        "betrokkenheid_2b", "betrokkenheid_3")
INVOLVEMENT_WORDING <- c(
  betrokkenheid_1  = "In mijn omgeving heb ik te maken met drugs of met criminaliteit door drugs.",
  betrokkenheid_1b = "betrokkenheid_1b",
  betrokkenheid_2  = "Over drugs of over drugscriminaliteit weet ik meer dan de meeste mensen.",
  betrokkenheid_2b = "betrokkenheid_2b",
  betrokkenheid_3  = "Hoe een partij omgaat met drugs en drugscriminaliteit, weegt mee bij mijn stemkeuze.")


# ---- Demographics -----------------------------------------------------------
# The agency's recodes, kept as the raw codes it exported. The export carries
# no codebook, so no code is given a label here: a label would be a guess.
SL_DEMOGRAPHICS <- c(age_cont = "age_cont", age_4_rec = "age_4", age_6_rec = "age_6",
                     age_7_rec = "leeftijd", sex_rec = "geslacht",
                     edu_clean = "edu_clean", edu_2_rec = "edu_2",
                     edu_3_rec = "opleiding_3", etn_17_rec = "etn_17",
                     etn_2_rec = "etn_2", etn_3_rec = "etn_3", etn_4_rec = "etn_4",
                     etn_5_rec = "etn_5", geo_prov_rec = "provincie",
                     Corop_regio_rec = "corop", geo_nielsen5_rec = "nielsen5",
                     geo_nielsen6_rec = "nielsen6", urb = "stedelijkheid",
                     vote_recall_rec = "stem_herinnering")


# ---- Labels for the agency's codes ------------------------------------------
# The CSV holds codes only. Where a delivery comes with the agency's .sav, its
# value labels say what each code means, and the codes are labelled from them:
# documented by the agency, not inferred. Only the codes that occur become
# levels, in code order, as the raw codes did; a code the .sav does not label
# stops the build rather than turning into NA.
label_codes <- function(x, labels) {
  present <- sort(unique(x[!is.na(x)]))
  missing <- setdiff(present, unname(labels))
  if (length(missing))
    stop("no label in the .sav for code(s) ", paste(missing, collapse = ", "), call. = FALSE)
  factor(x, levels = present, labels = names(labels)[match(present, unname(labels))])
}

sav_value_labels <- function(sav, variables) {
  first <- haven::read_sav(sav, n_max = 1)
  stats::setNames(lapply(variables, function(v) attr(first[[v]], "labels")), variables)
}


# ---- The dataset ------------------------------------------------------------
soft_launch_data <- function(path = SL_DELIVERY$completed,
                             in_progress = SL_DELIVERY$in_progress) {
  read <- function(f) read.csv(f, na.strings = c("", " ", "NA"), fileEncoding = "UTF-8-BOM",
                               check.names = FALSE, stringsAsFactors = FALSE)
  raw <- read(path)
  # A delivery without an InterviewState column is a file of completed
  # interviews; its unfinished interviews, if any, come in a file of their own.
  if (is.null(raw$InterviewState)) raw$InterviewState <- rep("Completed", nrow(raw))
  if (!is.null(in_progress)) {
    open <- read(in_progress)
    open$InterviewState <- rep("InProgress", nrow(open))
    stopifnot(!any(open$InterviewId %in% raw$InterviewId))
    for (v in setdiff(names(raw), names(open))) open[[v]] <- NA
    raw <- rbind(raw, open[names(raw)])
  }

  d <- data.frame(ResponseId   = raw$InterviewId,
                  state        = raw$InterviewState,
                  complete     = raw$InterviewState == "Completed",
                  duration_sec = raw$InterviewDuration,
                  duration_min = raw$InterviewDuration / 60,
                  stringsAsFactors = FALSE)

  no_answer <- function(x) replace(x, x == 99, NA)
  coded_99 <- c("oefenvraag_adhd_1", "oefenvraag_caffeine_1", names(SL_POLICY_RAW),
                SL_BELIEF_META$raw, SL_GEDRAG_META$raw)
  n99 <- vapply(coded_99, function(v) sum(raw[[v]] == 99, na.rm = TRUE), numeric(1))

  d$oefen_adhd   <- no_answer(raw$oefenvraag_adhd_1)
  d$oefen_koffie <- no_answer(raw$oefenvraag_caffeine_1)

  for (v in names(SL_POLICY_RAW))
    d[[paste0("beleid_", SL_POLICY_RAW[[v]])]] <- no_answer(raw[[v]])

  likert <- rbind(SL_BELIEF_META[c("raw", "variable", "direction")],
                  SL_GEDRAG_META[c("raw", "variable", "direction")])
  for (i in seq_len(nrow(likert))) d[[likert$variable[i]]] <- no_answer(raw[[likert$raw[i]]])
  for (i in seq_len(nrow(likert))) {
    x <- d[[likert$variable[i]]]
    d[[paste0(likert$variable[i], "_scored")]] <-
      if (likert$direction[i] == "Anti") (SCALE_MIN + SCALE_MAX) - x else x
  }

  for (v in names(SL_USE_RAW)) d[[SL_USE_RAW[[v]]]] <- raw[[v]] - 1

  for (i in seq_len(nrow(SL_EMOTION_GRID)))
    d[[SL_EMOTION_GRID$variable[i]]] <- raw[[SL_EMOTION_GRID$raw[i]]]

  for (v in SL_INVOLVEMENT_RAW) d[[v]] <- raw[[v]]
  d$betrokkenheid_mean <- rowMeans(d[SL_INVOLVEMENT_RAW])

  # A recode the delivery does not carry is left out rather than made up.
  for (v in intersect(names(SL_DEMOGRAPHICS), names(raw))) d[[SL_DEMOGRAPHICS[[v]]]] <- raw[[v]]
  # The full delivery's survey weights, carried along; nothing here weights yet.
  if (!is.null(raw$weight)) d$weight <- raw$weight

  # ---- Derived groupings, for the descriptive splits ------------------------
  # The substance ladder of pilot 2 (codebook: substance_ladder): the heaviest
  # group a respondent has EVER used, whatever the frequency. Ever = any level
  # above "nooit".
  ever <- function(v) !is.na(d[[v]]) & d[[v]] >= 1
  ladder <- ifelse(ever("gebruik_hard"), "hard drugs",
            ifelse(ever("gebruik_soft"), "cannabis",
            ifelse(ever("gebruik_alcohol") | ever("gebruik_tabak"), "legaal", "nooit")))
  ladder[rowSums(!is.na(d[unname(SL_USE_RAW)])) == 0] <- NA
  d$substance_ladder <- factor(ladder, levels = c("nooit", "legaal", "cannabis", "hard drugs"))

  # Three broad age groups from the exact age. The agency's own four-band
  # recode (age_4) does not document its cut points.
  d$age_group <- if (is.null(d$age_cont))
    factor(rep(NA, nrow(d)), levels = c("18-34", "35-54", "55+")) else
    cut(d$age_cont, c(-Inf, 34, 54, Inf), labels = c("18-34", "35-54", "55+"))

  # Beliefs and behaviour enter every model as their reverse-scored copies;
  # involvement as all five sliders; emotions as the topic x answer ticks
  # without "geen van deze", which is the absence of the other three rather
  # than a fourth feeling.
  blocks <- list(
    beliefs     = paste0(SL_BELIEF_META$variable, "_scored"),
    behaviour   = paste0(SL_GEDRAG_META$variable, "_scored"),
    `own use`   = unname(SL_USE_RAW),
    involvement = SL_INVOLVEMENT_RAW,
    emotions    = SL_EMOTION_GRID$variable[!grepl("geen_van_deze$", SL_EMOTION_GRID$variable)])
  items <- unlist(blocks, use.names = FALSE)
  block_of <- setNames(rep(names(blocks), lengths(blocks)), items)

  emo_wording <- sprintf("%s: %s", EMO_TOPIC_NL[EMO_TOPICS[SL_EMOTION_GRID$topic]],
                         EMO_ANSWER_NL[EMO_ANSWERS[SL_EMOTION_GRID$answer]])
  wording <- c(
    setNames(SL_BELIEF_META$wording, SL_BELIEF_META$variable),
    setNames(paste0("[omgepoold] ", SL_BELIEF_META$wording),
             paste0(SL_BELIEF_META$variable, "_scored"))[SL_BELIEF_META$direction == "Anti"],
    setNames(SL_BELIEF_META$wording, paste0(SL_BELIEF_META$variable, "_scored"))[SL_BELIEF_META$direction == "Pro"],
    setNames(SL_GEDRAG_META$wording, SL_GEDRAG_META$variable),
    setNames(paste0(ifelse(SL_GEDRAG_META$direction == "Anti", "[omgepoold] ", ""),
                    SL_GEDRAG_META$wording), paste0(SL_GEDRAG_META$variable, "_scored")),
    USE_WORDING, INVOLVEMENT_WORDING,
    setNames(emo_wording, SL_EMOTION_GRID$variable),
    setNames(paste("Beleid:", SUBSTANCES), POLICY))

  list(data = d[d$complete, ], all = d, n99 = n99,
       BLOCKS = blocks, ITEMS = items, block_of = block_of, WORDING = wording)
}


# ---- Shared text helpers ----------------------------------------------------
# Wrap, never clip: two items opening with the same words must stay apart.
wrap <- function(x, width = 46) vapply(as.character(x), function(s)
  paste(strwrap(s, width), collapse = "\n"), character(1), USE.NAMES = FALSE)

# The figure font carries no Dutch diacritics or typographic punctuation.
ascii <- function(x) iconv(enc2utf8(as.character(x)), "UTF-8", "ASCII//TRANSLIT", sub = "")

policy_theme <- ggplot2::theme_minimal(base_size = 9) +
  ggplot2::theme(plot.title       = ggplot2::element_text(face = "bold", size = 11),
                 plot.subtitle    = ggplot2::element_text(colour = "grey40", size = 8.5),
                 plot.caption     = ggplot2::element_text(colour = "grey35", size = 7.5,
                                                          hjust = 0),
                 plot.title.position = "plot",
                 panel.grid.minor = ggplot2::element_blank())
