# =============================================================================
# liss_crosswalk.R
# -----------------------------------------------------------------------------
# The crosswalk between our instrument and the LISS panel, and the coverage
# tables built from it.
#
# WHY IT IS WRITTEN OUT BY HAND, for the same reason as ITEM_CROSSWALK in
# codebook.R: whether two questions are "the same question" is a judgement about
# meaning, not something a string distance can settle. Here it is harder still,
# because the two instruments do not share a response format - our nine policy
# sliders run 0-100 over seven regulatory regimes, LISS asks five-point
# agreement with three prohibition statements - so a mapping is always a claim
# about what a number means, never a rename.
#
# The judgement lives in two CSVs at the project root, beside item_metadata.csv
# and subscale_labels.csv:
#
#   liss_crosswalk.csv  our item -> LISS item, with a tier and a relation
#   liss_repeats.csv    the seven ap08a items LISS asked again in 2012
#
# Only the judgement is stored. Our own item texts are read back from the built
# dataset, so they cannot drift out of sync with the instrument. The LISS Dutch
# texts ARE stored, because they exist only in PDF codebooks and there is
# nothing to read them back from - the .sav files carry English labels.
#
# TIERS. 1 = near-verbatim, the items that can carry a convergent-validity
# claim. 2 = same construct, different wording or response format. 3 = loosely
# related, usable as context but not as evidence. A tier is a ceiling on what
# may be concluded from a pair, and the report prints it beside every comparison
# for that reason.
# =============================================================================

library(here)


# -----------------------------------------------------------------------------
# Where the LISS data lives
# -----------------------------------------------------------------------------
# OUTSIDE the git root, deliberately. LISS microdata is licensed and this
# repository is public; the one rule that cannot be bent is that none of it ends
# up under version control. `Data/` is ignored wholesale, so anything derived
# may be written there, but the sources stay in the project folder next to the
# repository, not inside it.
LISS_ROOT <- file.path(dirname(here()), "secondary_data", "LISS")

LISS_SOURCES <- data.frame(
  study     = c("ap08a", "gd12a", "ch25r", "cv26r", "avars08", "avars12"),
  titel     = c("Alcohol en Drugs",
                "Perceptions and beliefs about people with a substance use disorder",
                "Health (Core Study, golf 18)",
                "Politics and Values (Core Study, golf 18)",
                "Achtergrondvariabelen november 2008",
                "Achtergrondvariabelen februari 2012"),
  veldwerk  = c("nov 2008", "feb 2012", "nov-dec 2025", "dec 2025-jan 2026",
                "nov 2008", "feb 2012"),
  bestand   = c("ap08a_alcohol_drugs/LISS_data_EN.sav",
                "gd12a_perceptions/gd12a_EN_1.0p.sav",
                "ch25r_health/ch25r_EN_1.0p.csv",
                "cv26r_values/cv26r_EN_1.0p.csv",
                "background_values/avars_200811_EN_2.0p.sav",
                "background_values/avars_201202_EN_2.0p.sav"),
  stringsAsFactors = FALSE
)

liss_file <- function(study) {
  row <- LISS_SOURCES[LISS_SOURCES$study == study, ]
  if (!nrow(row)) stop("Onbekende LISS-bron: ", study)
  file.path(LISS_ROOT, row$bestand[1])
}


# -----------------------------------------------------------------------------
# DERIVED_OUR_VARIABLES
# -----------------------------------------------------------------------------
# Three rows of the crosswalk map a LISS item onto something we compute rather
# than ask. They are listed here so the completeness test can tell a derived
# score apart from a typo in a column name - without this list the test would
# have to choose between rejecting them and accepting anything.
DERIVED_OUR_VARIABLES <- c(
  beleid_illegaal_mean =
    "Gemiddelde van de zes schuiven voor illegale middelen (cannabis, psychedelica, MDMA, cocaine, speed, heroine)",
  subscale_crim = "Subschaal criminaliteit en handhaving (beliefs_crim_*)",
  subscale_heal = "Subschaal gebruik en hulp (beliefs_heal_*)",
  subscale_soci = "Subschaal drugs en de samenleving (beliefs_soci_*)"
)


# -----------------------------------------------------------------------------
# liss_pairs() / liss_repeats()
# -----------------------------------------------------------------------------
# liss_pairs(tier = 1:2) is the working set for the comparison section: the
# pairs strong enough to carry a claim. The default returns everything, so a
# caller that forgets to filter gets the full table rather than a silent subset.
liss_pairs <- function(tier = 1:3, study = NULL) {
  d <- utils::read.csv(here("liss_crosswalk.csv"),
                       stringsAsFactors = FALSE, encoding = "UTF-8")
  d <- d[d$tier %in% tier, ]
  if (!is.null(study)) d <- d[d$liss_study %in% study, ]
  d[order(d$tier, d$our_block, d$our_variable), ]
}

liss_repeats <- function() {
  utils::read.csv(here("liss_repeats.csv"),
                  stringsAsFactors = FALSE, encoding = "UTF-8")
}


# -----------------------------------------------------------------------------
# liss_sets()
# -----------------------------------------------------------------------------
# The crosswalk collapsed to ONE ROW PER (our item x LISS study).
#
# WHY THE COMPARISON IS SET-TO-SET AND NOT ITEM-TO-ITEM. Most of our items do
# not have a LISS twin; they have a LISS *neighbourhood*. Our alcohol slider
# runs from prohibition to free sale in one number, and LISS spends eight items
# on the same ground - price, advertising, happy hours, supermarkets, sports
# canteens, letting young people decide, and an outright ban. Comparing our
# slider against each of those separately would put eight rows on a chart that
# is answering one question, and would let the answer depend on which of the
# eight a reader happened to look at.
#
# So the LISS side of a comparison is the MEAN of its member items, each turned
# to point the same way as ours first. `n_items` and the members are carried
# along, and the comparison prints the set's own alpha, because a set that does
# not hang together makes a weak counterpart and that has to be visible rather
# than hidden inside an average.
#
# The `relation` column is what does the turning, which is what it was always
# for: "same" means high on the LISS item goes with high on ours, "reversed"
# means it goes with low. For the sets whose members are not obviously signed -
# the seven gd12a attribution items behind beliefs_13 above all - the direction
# was read off the set's own first principal component and the loading is in
# `pc1_lading` beside it.
liss_sets <- function(pairs = liss_pairs(), relations = c("same", "reversed")) {
  p <- pairs[pairs$relation %in% relations, ]
  if (!nrow(p)) return(NULL)
  key <- paste(p$our_variable, p$liss_study, sep = "|")
  out <- do.call(rbind, lapply(unique(key), function(k) {
    d <- p[key == k, ]
    data.frame(
      our_variable = d$our_variable[1], our_block = d$our_block[1],
      liss_study   = d$liss_study[1],
      tier         = min(d$tier),
      n_items      = nrow(d),
      liss_items   = paste(d$liss_variable, collapse = ","),
      relations    = paste(d$relation, collapse = ","),
      # A compact name for the set, and one representative statement. A chart
      # row has two lines and no more, so a ten-item set cannot list itself;
      # naming the first member and counting the rest says which set it is,
      # and the sentence underneath says what the set is about. The full list
      # is one column to the left, in `liss_items`.
      liss_kort = if (nrow(d) == 1) d$liss_variable[1] else
        paste0(d$liss_variable[1], " + ", nrow(d) - 1, " andere"),
      liss_text_nl = if (nrow(d) == 1) d$liss_text_nl[1] else
        paste0("bijv. ", d$liss_text_nl[1]),
      stringsAsFactors = FALSE
    )
  }))
  out[order(out$our_block, out$tier, out$our_variable), ]
}

# The members of one set, in the order the CSV lists them.
liss_set_members <- function(our_variable, study, pairs = liss_pairs()) {
  d <- pairs[pairs$our_variable == our_variable & pairs$liss_study == study &
               pairs$relation %in% c("same", "reversed"), ]
  d[c("liss_variable", "relation", "tier", "pc1_lading", "liss_text_nl")]
}


# -----------------------------------------------------------------------------
# Pairings deliberately NOT made
# -----------------------------------------------------------------------------
# Recorded so the decision is not re-litigated every time someone reads the two
# item lists side by side. All three were in the crosswalk once and were taken
# out: each pairs a belief about what regulation would CAUSE with support for a
# particular policy, and those are different questions however similar the
# subject matter looks.
LISS_NOT_PAIRED <- data.frame(
  our_variable = c("beliefs_harm_1", "beliefs_heal_2", "beliefs_heal_3"),
  overwogen    = c("ap08a090, gd12a005", "ap08a098", "ap08a055, ap08a056"),
  reden = c(
    "Onze stap-van-cannabis-naar-harddrugs is een opstaptheorie over individuen; ap08a090 vraagt naar steun voor het wettelijke onderscheid tussen soft- en harddrugs. Een overtuiging tegenover een beleidsvoorkeur.",
    "beliefs_heal_2 gaat over het effect van regulering op stigma en hulpzoekgedrag; ap08a098 is steun voor meer behandelaanbod. Het effect van een maatregel tegenover de wenselijkheid ervan.",
    "beliefs_heal_3 gaat over het effect van regulering op de toegang van jongeren; ap08a055-060 is steun voor specifiek jongerenbeleid rond drugs."
  ),
  stringsAsFactors = FALSE
)


# -----------------------------------------------------------------------------
# harmonise()
# -----------------------------------------------------------------------------
# Every comparison in this report puts a five-point item, a seven-point item and
# a 0-100 slider on one axis, so everything is first mapped to 0-1. This is a
# linear rescale and nothing more: it does NOT make a five-point and a
# seven-point answer interchangeable, it only makes them plottable together.
# Where that distinction matters - the four items LISS re-fielded on a shorter
# scale in 2012 - the report says so rather than relying on the rescale to hide
# it.
harmonise <- function(x, min = 1, max = 7) {
  x <- as.numeric(x)
  if (max <= min) stop("harmonise(): max moet groter zijn dan min")
  (x - min) / (max - min)
}


# -----------------------------------------------------------------------------
# our_items()
# -----------------------------------------------------------------------------
# The item side of the coverage table: every substantive column of the pooled
# dataset, with the block it belongs to.
#
# Blocks come from the column names rather than from the codebook workbook,
# because the workbook is a build artefact under the ignored Data/ directory and
# this function has to work on a fresh checkout the moment joined_data.R has
# run once.
OUR_BLOCK_PATTERNS <- c(
  beleid          = "^beleid_",
  beliefs         = "^beliefs_",
  gedrag          = "^gedrag_beleid",
  betrokkenheid   = "^betrokkenheid_[0-9]+$",
  emotie          = "^emo_",
  middelengebruik = "^gebruik_"
)

OUR_DEMOGRAPHICS <- c("leeftijd", "geslacht", "opleiding", "stad",
                      "stemgedrag", "politics")

our_items <- function(columns = NULL) {
  if (is.null(columns)) {
    rds <- here("Data", "pilots_analysis.rds")
    if (!file.exists(rds))
      stop("Data/pilots_analysis.rds ontbreekt. Draai eerst: Rscript R/joined_data.R")
    columns <- names(readRDS(rds))
  }
  # `_scored` copies are the same question, reverse-keyed; they would double
  # every belief row in the coverage table without adding an item.
  columns <- columns[!grepl("_scored$", columns)]

  # The emotion block needs a rule of its own, because two kinds of column in it
  # are not items. `emo_alc` and its six siblings hold the raw multi-select
  # string ("1,2,4") the binaries are derived FROM, and `_geen_van_deze` is a
  # residual answer option. Counting those thirteen as thirteen items without a
  # LISS counterpart would overstate the gap in the block that already supplies
  # most of it - which is the one number the proposal argues from, so it has to
  # be right.
  emo <- grepl("^emo_", columns)
  columns <- columns[!emo | grepl("_(boos|bang_bezorgd|hoop|blij)$", columns)]

  block <- rep(NA_character_, length(columns))
  for (nm in names(OUR_BLOCK_PATTERNS))
    block[is.na(block) & grepl(OUR_BLOCK_PATTERNS[[nm]], columns)] <- nm
  block[columns %in% OUR_DEMOGRAPHICS] <- "demografie"

  keep <- !is.na(block)
  data.frame(our_variable = columns[keep], our_block = block[keep],
             stringsAsFactors = FALSE)
}


# -----------------------------------------------------------------------------
# coverage_ours_to_liss()
# -----------------------------------------------------------------------------
# One row per item of ours: the best tier available anywhere in LISS, which
# study it comes from, and how many LISS items were judged to match. An item
# with no match is kept in the table with tier NA and "geen equivalent" - the
# absences are the point, so they cannot be a missing row.
coverage_ours_to_liss <- function(items = our_items(), pairs = liss_pairs()) {
  derived <- data.frame(our_variable = names(DERIVED_OUR_VARIABLES),
                        our_block = c("beleid", "beliefs", "beliefs", "beliefs"),
                        stringsAsFactors = FALSE)
  items <- rbind(items, derived[!derived$our_variable %in% items$our_variable, ])

  best <- function(v) {
    p <- pairs[pairs$our_variable == v, ]
    if (!nrow(p)) return(data.frame(tier = NA_integer_, bron = "geen equivalent",
                                    n_liss_items = 0L, liss_variabelen = "",
                                    stringsAsFactors = FALSE))
    top <- p[p$tier == min(p$tier), ]
    data.frame(tier = min(p$tier),
               bron = paste(unique(top$liss_study), collapse = ", "),
               n_liss_items = nrow(p),
               liss_variabelen = paste(p$liss_variable, collapse = ", "),
               stringsAsFactors = FALSE)
  }
  out <- cbind(items, do.call(rbind, lapply(items$our_variable, best)))
  out[order(out$our_block, is.na(out$tier), out$tier, out$our_variable), ]
}


# -----------------------------------------------------------------------------
# coverage_matrix()
# -----------------------------------------------------------------------------
# The headline exhibit: our blocks down the side, LISS sources across the top,
# each cell the best tier found there and the number of our items that reach it.
# Long format, because that is what ggplot wants and what a test can read.
coverage_matrix <- function(items = our_items(), pairs = liss_pairs()) {
  blocks  <- c("beleid", "beliefs", "gedrag", "betrokkenheid", "emotie",
               "middelengebruik", "demografie")
  studies <- c("ap08a", "gd12a", "ch25r", "cv26r", "avars")
  items   <- rbind(items,
                   data.frame(our_variable = names(DERIVED_OUR_VARIABLES),
                              our_block = c("beleid", "beliefs", "beliefs", "beliefs"),
                              stringsAsFactors = FALSE))

  grid <- expand.grid(our_block = blocks, liss_study = studies,
                      stringsAsFactors = FALSE)
  grid$beste_tier <- NA_integer_
  grid$n_items    <- 0L
  grid$n_totaal   <- 0L
  for (i in seq_len(nrow(grid))) {
    in_block <- items$our_variable[items$our_block == grid$our_block[i]]
    grid$n_totaal[i] <- length(in_block)
    p <- pairs[pairs$our_variable %in% in_block &
                 pairs$liss_study == grid$liss_study[i], ]
    if (nrow(p)) {
      grid$beste_tier[i] <- min(p$tier)
      grid$n_items[i]    <- length(unique(p$our_variable))
    }
  }
  grid
}


# -----------------------------------------------------------------------------
# tier_totals()
# -----------------------------------------------------------------------------
# The one-row summary: how many of our items reach tier 1, 2, 3 or nothing.
tier_totals <- function(coverage = coverage_ours_to_liss()) {
  lab <- ifelse(is.na(coverage$tier), "geen equivalent",
                paste("tier", coverage$tier))
  lab <- factor(lab, levels = c("tier 1", "tier 2", "tier 3", "geen equivalent"))
  out <- as.data.frame(table(tier = lab), stringsAsFactors = FALSE)
  names(out) <- c("tier", "n_items")
  out
}


# -----------------------------------------------------------------------------
# LISS_ONLY_BLOCKS
# -----------------------------------------------------------------------------
# The other direction, and the half that makes the novelty case: content LISS
# already holds that our instrument does not ask about. Hand-written, because it
# is a reading of four codebooks and there is no file to derive it from.
#
# `dekking` says what our instrument does with the topic, not what it could do.
LISS_ONLY_BLOCKS <- data.frame(
  study = c(rep("ap08a", 8), rep("gd12a", 4), rep("ch25r", 3), rep("cv26r", 4),
            rep("avars", 2)),
  onderwerp = c(
    "Opvoednormen en jongeren (021-036, 043-048, 053-060)",
    "Vanaf welke leeftijd acceptabel (002-011, 019-020)",
    "Waargenomen beschikbaarheid, prevalentie, acceptatie en blijvendheid (064-081)",
    "Alcoholmarktinstrumenten: prijs, reclame, happy hours, supermarkt (037-042)",
    "Sociale omgeving en eigen kring (110-127)",
    "Eigen consumptie in detail: beginleeftijd, glazen per dag (134-155)",
    "Schwartz-waarden (156-164)",
    "Vertrouwen in het Nederlandse drugsbeleid (109)",
    "Stigma: sociale afstand tot verslaafden (008-014, 045-056)",
    "Attributie van verslaving: verantwoordelijkheid, wilskracht, ziekte (018-025)",
    "Beeldvorming over verslaafden (026-038)",
    "Recht op zorg, werk en huisvesting voor verslaafden (057-068)",
    "Alcoholconsumptie in detail: frequentie en hoeveelheid per drankcategorie (133-158)",
    "Roken en e-sigaretten (125-132, 265-266)",
    "Lachgas en kalmeringsmiddelen (159, 270)",
    "Links-rechtszelfplaatsing en politieke interesse (101, 012)",
    "Vertrouwen in en tevredenheid over instituties (017, 030-046)",
    "Standpunten op andere morele kwesties, waaronder euthanasie (102-105)",
    "Waarden: gezinsrollen, huwelijk, houding tegenover nieuwkomers (109-130)",
    "Inkomen, huishoudsamenstelling, burgerlijke staat, beroep",
    "Stedelijkheid en opleidingsniveau, maandelijks bijgewerkt"
  ),
  n_items = c(34L, 12L, 18L, 6L, 18L, 22L, 9L, 1L,
              16L, 8L, 13L, 12L,
              26L, 10L, 2L,
              2L, 18L, 4L, 22L,
              12L, 2L),
  dekking = c(
    rep("niet gevraagd", 3), "alleen via de alcoholschuif", "alleen via betrokkenheid_1",
    "niet gevraagd", "niet gevraagd", "niet gevraagd",
    "deels via gedrag_beleid_p1_1", "niet gevraagd", "niet gevraagd", "niet gevraagd",
    "alleen gebruik_alcohol", "alleen gebruik_nicotine", "niet gevraagd",
    "deels via politics", "niet gevraagd", "niet gevraagd", "niet gevraagd",
    "niet gevraagd", "leeftijd, opleiding en stad wel, grover"
  ),
  stringsAsFactors = FALSE
)


# -----------------------------------------------------------------------------
# Standalone: print the coverage summary without knitting anything.
# -----------------------------------------------------------------------------
RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  cov <- coverage_ours_to_liss()
  cat("Onze items:", nrow(cov), "\n\n")
  print(tier_totals(cov), row.names = FALSE)
  cat("\nPer blok:\n")
  print(with(cov, table(blok = our_block,
                        tier = ifelse(is.na(tier), "geen", tier))))
  cat("\nLISS-inhoud die wij niet vragen:",
      sum(LISS_ONLY_BLOCKS$n_items), "items in",
      nrow(LISS_ONLY_BLOCKS), "blokken\n")
}
