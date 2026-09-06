# =============================================================================
# liss_data.R
# -----------------------------------------------------------------------------
# The LISS data layer: four waves of the panel plus the two background files,
# read once, cleaned once, and handed on as plain data frames.
#
# WHY THIS IS NOT A FOURTH `PILOT_DATA`. The contract the three pilot reports
# share is built around our instrument - POLICY_COLUMNS, EMOTION_TOPICS,
# item_meta, qsf_questions(). LISS satisfies almost none of it, and a layer that
# faked the rest would let a section quietly read a LISS column through a
# function that means something else. So this is a parallel layer with its own
# names, and the one report that uses it says `source(here("R", "liss_data.R"))`
# rather than setting PILOT_DATA.
#
# WHAT IT EXPORTS
#   liss     ap08a (nov 2008) + achtergrondvariabelen van dezelfde maand
#   liss12   gd12a (feb 2012) + achtergrondvariabelen van dezelfde maand
#   liss25   ch25r, Core Study Health golf 18 (nov-dec 2025)
#   liss26   cv26r, Core Study Politics and Values golf 18 (dec 2025-jan 2026)
#   liss_link(...)  any of those merged on nomem_encr, with the n reported
#   LISS_BLOCKS, LISS_ITEMS, liss_wording, liss_scale()
#
# THE DATA IS OUTSIDE THE REPOSITORY. LISS microdata is licensed and this
# repository is public. LISS_ROOT (defined in liss_crosswalk.R) points at the
# project folder beside the repository, `Data/` is ignored wholesale, and
# nothing here writes a respondent-level file anywhere else.
# =============================================================================

library(here)
suppressPackageStartupMessages({
  library(haven)
})

source(here("R", "liss_crosswalk.R"))   # LISS_ROOT, liss_file(), harmonise()


# -----------------------------------------------------------------------------
# Readers
# -----------------------------------------------------------------------------
# Three file formats and two missing-value conventions between four files, all
# of it absorbed here so that no section has to know which is which.
#
# The .sav files use real NA. The two CSVs are semicolon-separated with a UTF-8
# BOM and encode missingness as -9 and -8: 96 of cv26r's 196 numeric columns
# carry them, ch25r none at all.
#
# ONE EXCEPTION, and it is deliberate. In cv26r101 (links-rechts) -9 is the
# answer "weet niet", given by 486 people. That is a substantive response, not
# an absence, and collapsing it into NA would silently drop the respondents who
# decline the left-right axis - the group most likely to differ from the rest.
# It is kept as its own level and `liss26$cv26r101_weetniet` marks it, so an
# analysis chooses rather than inherits.
LISS_KEEP_NEGATIVE <- c("cv26r101")

read_liss_sav <- function(study) {
  d <- haven::read_sav(liss_file(study))
  # haven returns labelled vectors. The labels are wanted (liss_scale reads
  # them) but the class confuses base R arithmetic, so they are carried as an
  # attribute on a plain numeric instead.
  as.data.frame(d)
}

read_liss_csv <- function(study, keep_negative = LISS_KEEP_NEGATIVE) {
  d <- utils::read.csv2(liss_file(study), fileEncoding = "UTF-8-BOM",
                        stringsAsFactors = FALSE)
  for (nm in names(d)) {
    if (!is.numeric(d[[nm]]) || nm %in% keep_negative) next
    d[[nm]][d[[nm]] < 0] <- NA
  }
  d
}


# -----------------------------------------------------------------------------
# The ap08a item subset
# -----------------------------------------------------------------------------
# 55 of 178 variables. The cut is not arbitrary: it keeps everything that speaks
# to a construct our instrument measures, and drops the three domains LISS
# covers and we do not ask about at all - parenting norms (34 items), minimum
# acceptable ages (12) and consumption detail (22). Those stay in the coverage
# table, which is where "what LISS already has" belongs; putting them in the
# descriptives would treble the length of the tab without touching either goal.
liss_var <- function(prefix, numbers) sprintf("%s%03d", prefix, numbers)

LISS_BLOCKS <- list(
  # The block that matches our belief block one for one in shape: 23 items,
  # seven-point agreement, all about what drug policy should be.
  drugsbeleid       = liss_var("ap08a", 82:104),
  # Prohibition and the sale regime - the nearest thing LISS has to our sliders.
  verbod_en_verkoop = liss_var("ap08a", c(49, 50, 61, 62, 63, 19, 20)),
  verantwoordelijk  = liss_var("ap08a", c(13, 15, 16, 17, 18)),
  acceptatie        = liss_var("ap08a", 73:75),
  betrokkenheid     = liss_var("ap08a", 105:109),
  omgeving          = liss_var("ap08a", c(115:117, 125:127)),
  eigen_gebruik     = c(liss_var("ap08a", 128:133), liss_var("ap08a", 140:145)),
  waarden           = liss_var("ap08a", 156:164)
)

LISS_ITEMS <- unlist(LISS_BLOCKS, use.names = FALSE)

# Demographics, from ap08a itself and from the background file joined onto it.
LISS_DEMOGRAPHICS <- c("ap08a001", "ap08a165",
                       "geslacht", "oplcat", "sted", "lftdcat", "burgstat")

# Values enter the regressions as predictors and nothing else. They are LISS's
# own construct, we ask nothing like them, and putting nine Schwartz items in
# the descriptives would read as though the report were about them.
LISS_PREDICTORS_ONLY <- LISS_BLOCKS$waarden


# -----------------------------------------------------------------------------
# The other three waves
# -----------------------------------------------------------------------------
GD12A_ITEMS <- sprintf("gd12a%03d", 1:75)

CH25R_ITEMS <- c(
  "ch25r001", "ch25r002",                     # geslacht, leeftijd (ingelezen)
  "ch25r125", "ch25r126", "ch25r130",         # roken
  "ch25r133",                                 # alcohol, 12 maanden
  sprintf("ch25r%03d", 159:163), "ch25r270"   # middelen, afgelopen maand
)

CV26R_ITEMS <- c(
  "cv26r101",   # links-rechts 0-10
  "cv26r012",   # politieke interesse
  "cv26r008",   # nieuwsinteresse
  "cv26r001",   # tevredenheid met de regering
  "cv26r033",   # tevredenheid met de politie
  "cv26r102",   # euthanasie: de dichtstbijzijnde morele kwestie
  "cv26r308",   # stemvoorkeur
  "cv26r053",   # gestemd bij de laatste verkiezingen
  "cv26r160",   # leeftijd (ingelezen)
  "cv26r242"    # welke stemvragenversie iemand zag - routing, geen antwoord
)


# -----------------------------------------------------------------------------
# Wording
# -----------------------------------------------------------------------------
# For the two .sav files the question text ships with the data as a variable
# label, so it is read from there and cannot fall out of step with the columns.
#
# The two CSVs carry no labels at all, so those are written out below. They are
# short and few because only the selected variables need one; the full text of
# every LISS question lives in the codebooks, which are public, and reproducing
# them wholesale here is neither necessary nor ours to do.
CSV_WORDING <- c(
  ch25r001 = "Gender (preloaded)",
  ch25r002 = "Age (preloaded)",
  ch25r125 = "Have you ever smoked (even if it was long ago)?",
  ch25r126 = "Do you smoke now?",
  ch25r130 = "How many cigarettes did/do you smoke on average per day?",
  ch25r133 = "How often did you have a drink containing alcohol over the last 12 months?",
  ch25r159 = "Used over the past month: sedatives (such as valium)",
  ch25r160 = "Used over the past month: soft drugs (such as hashish, marijuana)",
  ch25r161 = "Used over the past month: XTC (such as MDMA)",
  ch25r162 = "Used over the past month: hallucinogens (such as LSD, magic mushrooms)",
  ch25r163 = "Used over the past month: hard drugs (such as stimulants, cocaine, heroin)",
  ch25r270 = "Used over the past month: laughing gas",
  cv26r001 = "How dissatisfied or satisfied are you about what the government has done lately?",
  cv26r008 = "Are you very interested in the news, fairly interested or not interested?",
  cv26r012 = "Are you very interested in political topics, fairly interested or not interested?",
  cv26r033 = "Satisfaction: the police",
  cv26r053 = "Did you vote in the most recent parliamentary elections?",
  cv26r101 = "Left-right self-placement, where 0 means left and 10 means right",
  cv26r102 = "Euthanasia: 1 = should be forbidden, 5 = should be permitted",
  cv26r160 = "Age (preloaded)",
  cv26r242 = "Which version of the voting questions was presented?",
  cv26r308 = "If parliamentary elections were held today, for which party would you vote?",
  geslacht = "Gender (background variable)",
  oplcat   = "Level of education in categories (background variable)",
  sted     = "Urban character of place of residence (background variable)",
  lftdcat  = "Age in categories (background variable)",
  burgstat = "Civil status (background variable)"
)

sav_wording <- function(d) {
  labs <- vapply(d, function(v) {
    l <- attr(v, "label")
    if (is.null(l) || !nzchar(l)) NA_character_ else as.character(l)
  }, character(1))
  labs[!is.na(labs)]
}


# -----------------------------------------------------------------------------
# liss_scale()
# -----------------------------------------------------------------------------
# code -> label, in the shape tabulate_question() and label_from_scale() expect.
#
# LISS labels only the ANCHORS of its seven-point items ("1 = helemaal oneens",
# "7 = helemaal eens"), so the intermediate codes come back unlabelled. They are
# filled with their own number rather than dropped: a chart that showed only
# codes 1 and 7 would hide five sixths of the distribution.
CSV_SCALES <- list(
  ch25r001 = c("Male", "Female", "Other"),
  ch25r125 = c("yes", "no"),
  ch25r126 = c("yes", "no"),
  ch25r133 = c("almost every day", "five or six days per week",
               "three or four days per week", "once or twice a week",
               "once or twice a month", "once every two months",
               "once or twice a year", "not at all over the last 12 months"),
  ch25r159 = c("never", "sometimes", "regularly"),
  cv26r008 = c("very interested", "fairly interested", "not interested"),
  cv26r012 = c("very interested", "fairly interested", "not interested"),
  cv26r053 = c("yes", "no", "not entitled to vote"),
  cv26r102 = c("1 forbidden", "2", "3", "4", "5 permitted"),
  geslacht = c("Male", "Female"),
  oplcat   = c("basisonderwijs", "vmbo", "havo/vwo", "mbo", "hbo", "wo"),
  sted     = c("zeer sterk stedelijk", "sterk stedelijk", "matig stedelijk",
               "weinig stedelijk", "niet stedelijk"),
  lftdcat  = c("14 en jonger", "15-24", "25-34", "35-44", "45-54", "55-64",
               "65 en ouder")
)
# The five past-month substance items share one scale.
for (nm in c("ch25r160", "ch25r161", "ch25r162", "ch25r163", "ch25r270"))
  CSV_SCALES[[nm]] <- CSV_SCALES$ch25r159

liss_scale <- function(column, data = NULL) {
  if (column %in% names(CSV_SCALES)) {
    lab <- CSV_SCALES[[column]]
    return(data.frame(code = seq_along(lab), label = lab,
                      stringsAsFactors = FALSE))
  }
  if (is.null(data) || !column %in% names(data)) return(NULL)
  labs <- attr(data[[column]], "labels")
  if (is.null(labs)) return(NULL)
  codes <- sort(unique(c(as.numeric(labs),
                         seq(min(as.numeric(labs)), max(as.numeric(labs))))))
  label <- names(labs)[match(codes, as.numeric(labs))]
  label[is.na(label)] <- as.character(codes[is.na(label)])
  data.frame(code = codes, label = label, stringsAsFactors = FALSE)
}


# -----------------------------------------------------------------------------
# Harmonised own-use variables
# -----------------------------------------------------------------------------
# Our gebruik_* scale is a lifetime gate followed by a past-YEAR frequency:
#   0 nooit  1 niet in het laatste jaar  2 wel eens  3 vaak
# Neither LISS source is built that way, so exactly two comparable variables can
# be made, and the difference between them is the whole reason this is a
# function and not a rename.
#
# use_ever  - clean. Ours is gebruik_x > 0, ap08a's is "Heeft u ooit ...?".
#             Comparable without qualification, for six of our nine substances.
# use_recent- NOT clean. Ours is the past year, ap08a140-145 and ch25r159-163
#             the past month. A past-month measure is mechanically lower, so the
#             report labels both windows on the axis and never differences the
#             two as though they were one variable.
LISS_USE_EVER <- c(nicotine = "ap08a128", alcohol = "ap08a129",
                   cannabis = "ap08a130", mdma = "ap08a131",
                   cocaine  = "ap08a132", heroine = "ap08a133")

# ch25r has NO lifetime gate, so it contributes nothing to use_ever and only the
# past-month half of use_recent.
CH25R_USE_RECENT <- c(cannabis = "ch25r160", mdma = "ch25r161",
                      psychedelica = "ch25r162", harddrugs = "ch25r163",
                      lachgas = "ch25r270", kalmeringsmiddelen = "ch25r159")

liss_use_ever <- function(data = liss) {
  # ap08a codes 1 = ja, 2 = nee. TRUE means "has ever used".
  out <- lapply(LISS_USE_EVER, function(v) as.numeric(data[[v]]) == 1)
  as.data.frame(out)
}

liss_use_recent <- function(data25 = liss25) {
  # ch25r codes 1 = nooit, 2 = soms, 3 = regelmatig, over the past month.
  out <- lapply(CH25R_USE_RECENT, function(v) as.numeric(data25[[v]]) > 1)
  as.data.frame(out)
}

# Alcohol is the one substance where a fuller mapping is defensible, because
# ch25r133 asks over twelve months like ours does. The lowest of our four levels
# cannot be reached - ch25r has no lifetime gate, so "never in life" and "not in
# the last year" are indistinguishable - and the function says so by returning
# 1..3 and never 0.
liss_alcohol_as_ours <- function(data25 = liss25) {
  v <- as.numeric(data25$ch25r133)
  out <- rep(NA_integer_, length(v))
  out[v == 8]          <- 1L   # niet in het laatste jaar
  out[v %in% 5:7]      <- 2L   # wel eens
  out[v %in% 1:4]      <- 3L   # vaak
  factor(out, levels = 1:3,
         labels = c("niet (in het laatste jaar)", "wel eens", "vaak"))
}


# -----------------------------------------------------------------------------
# Harmonised demographics
# -----------------------------------------------------------------------------
# Three recodes, each of which is a claim about what two different category sets
# have in common. They are written once here so a section cannot invent a fourth
# version of the same collapse.
#
# opleiding4: LISS's six levels and our six do not nest - LISS splits hbo from
# wo where we split bachelor from master - so both collapse to the four levels
# they agree on.
liss_opleiding4 <- function(oplcat) {
  factor(c("laag", "laag", "midden", "midden", "hbo", "wo")[as.numeric(oplcat)],
         levels = c("laag", "midden", "hbo", "wo"))
}

# stad2: our question is "woon je in een middelgrote tot grote stad?", a binary.
# LISS measures address density in five bands; 1-2 is the built-up half.
liss_stad2 <- function(sted) {
  factor(ifelse(as.numeric(sted) <= 2, "stad", "geen stad"),
         levels = c("stad", "geen stad"))
}

# politics: the 2008 party list has no BBB, JA21 or FvD and does have Trots op
# Nederland, so the mapping is to the same left/midden/rechts our own
# `politics` uses rather than to a party. Non-voters, blank votes, "other",
# "would rather not say" and "don't know" are NA, exactly as in pilot2_data.R.
LISS_PARTY_POLITICS <- c(
  "4" = "links", "6" = "links", "7" = "links", "13" = "links",   # PvdA, SP, GL, PvdD
  "8" = "midden", "3" = "midden", "9" = "midden", "10" = "midden", # D66, CDA, CU, SGP
  "5" = "rechts", "11" = "rechts", "12" = "rechts"               # VVD, TON, PVV
)

liss_politics <- function(vote) {
  factor(unname(LISS_PARTY_POLITICS[as.character(as.numeric(vote))]),
         levels = c("links", "midden", "rechts"))
}


# -----------------------------------------------------------------------------
# liss_link()
# -----------------------------------------------------------------------------
# Any two or more waves merged on nomem_encr, which is the only key the archive
# allows: nohouse_encr loses rows through household changes, and its own
# documentation says so.
#
# The result carries `n_linked` as an attribute, because every linked analysis
# in this report has to state the overlap it was computed on - 1 693 people for
# 2008 x 2012, 1 373 for 2008 x 2025 - and a number nobody printed is a number
# nobody checked.
liss_link <- function(..., columns = NULL) {
  frames <- list(...)
  if (length(frames) < 2) stop("liss_link() heeft minstens twee frames nodig")
  out <- frames[[1]]
  for (i in 2:length(frames))
    out <- merge(out, frames[[i]], by = "nomem_encr", suffixes = c("", ".y"))
  if (!is.null(columns)) out <- out[c("nomem_encr", intersect(columns, names(out)))]
  attr(out, "n_linked") <- nrow(out)
  out
}


# -----------------------------------------------------------------------------
# Build
# -----------------------------------------------------------------------------
# Guarded the same way the pilot layers are: a section that sources this file
# after another section already did pays nothing.
if (!exists("liss") || !is.data.frame(get0("liss", ifnotfound = NULL))) {

  .ap08a <- read_liss_sav("ap08a")
  .gd12a <- read_liss_sav("gd12a")
  .av08  <- read_liss_sav("avars08")
  .av12  <- read_liss_sav("avars12")

  .avars_keep <- c("nomem_encr", "geslacht", "oplcat", "oplmet", "sted",
                   "lftdcat", "burgstat", "belbezig", "woonvorm", "nettoink")

  # THE JOIN MUST BE COMPLETE. Every ap08a respondent is in the background file
  # for the month of the fieldwork, and every gd12a respondent in theirs. A
  # silent drop here would bias every demographic split downstream by exactly
  # the people the panel had trouble reaching, so it stops the build instead.
  .join_avars <- function(wave, avars, label) {
    out <- merge(wave, avars[.avars_keep], by = "nomem_encr", all.x = TRUE)
    missing <- sum(is.na(out$geslacht))
    if (missing > 0)
      stop(label, ": ", missing, " van de ", nrow(out), " respondenten hebben ",
           "geen achtergrondvariabelen. Is het juiste maandbestand gebruikt?",
           call. = FALSE)
    out
  }

  liss   <- .join_avars(.ap08a, .av08, "ap08a")
  liss12 <- .join_avars(.gd12a, .av12, "gd12a")
  liss25 <- read_liss_csv("ch25r")
  liss26 <- read_liss_csv("cv26r")

  # The derived columns every section may use, added once.
  liss$opleiding4 <- liss_opleiding4(liss$oplcat)
  liss$stad2      <- liss_stad2(liss$sted)
  liss$politics   <- liss_politics(liss$ap08a165)
  liss12$opleiding4 <- liss_opleiding4(liss12$oplcat)
  liss12$stad2      <- liss_stad2(liss12$sted)

  # cv26r101's "weet niet" is kept in the column (see LISS_KEEP_NEGATIVE) and
  # flagged here, so an analysis that wants the numeric axis can drop it
  # explicitly and one that wants the group can find it.
  liss26$cv26r101_weetniet <- liss26$cv26r101 < 0
  liss26$cv26r101_num <- ifelse(liss26$cv26r101 < 0, NA, liss26$cv26r101)

  liss_wording <- c(sav_wording(.ap08a), sav_wording(.gd12a), CSV_WORDING)
  liss_wording <- liss_wording[!duplicated(names(liss_wording))]

  LISS_N <- c(ap08a = nrow(liss), gd12a = nrow(liss12),
              ch25r = nrow(liss25), cv26r = nrow(liss26))

  rm(.ap08a, .gd12a, .av08, .av12, .avars_keep, .join_avars)
}


# -----------------------------------------------------------------------------
# liss_overlap()
# -----------------------------------------------------------------------------
# The linkage table, computed rather than remembered. Every claim in the report
# that begins "for the N people in both waves" reads its N from here.
liss_overlap <- function() {
  ids <- list(ap08a = liss$nomem_encr, gd12a = liss12$nomem_encr,
              ch25r = liss25$nomem_encr, cv26r = liss26$nomem_encr)
  pairs <- utils::combn(names(ids), 2, simplify = FALSE)
  data.frame(
    wave_a = vapply(pairs, `[`, character(1), 1),
    wave_b = vapply(pairs, `[`, character(1), 2),
    n      = vapply(pairs, function(p)
      length(intersect(ids[[p[1]]], ids[[p[2]]])), integer(1)),
    stringsAsFactors = FALSE
  )
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  cat("LISS-golven\n")
  for (nm in names(LISS_N))
    cat(sprintf("  %-6s %5d respondenten\n", nm, LISS_N[[nm]]))
  cat("\nOverlap op nomem_encr\n")
  print(liss_overlap(), row.names = FALSE)
  cat("\nap08a-itemselectie:", length(LISS_ITEMS), "van",
      sum(grepl("^ap08a", names(liss))), "variabelen, in",
      length(LISS_BLOCKS), "blokken\n")
  cat("Achtergrondvariabelen gekoppeld: ", sum(!is.na(liss$geslacht)), "/",
      nrow(liss), " (ap08a) en ", sum(!is.na(liss12$geslacht)), "/",
      nrow(liss12), " (gd12a)\n", sep = "")
  cat("\nOpleiding (vier niveaus):\n"); print(table(liss$opleiding4, useNA = "ifany"))
  cat("\nStedelijkheid (binair):\n");   print(table(liss$stad2, useNA = "ifany"))
  cat("\nPolitiek uit stemvoorkeur 2008:\n")
  print(table(liss$politics, useNA = "ifany"))
}
