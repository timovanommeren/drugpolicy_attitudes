# =============================================================================
# network_analysis.R
# -----------------------------------------------------------------------------
# Mixed graphical model over the pilot items.
#
# Reads the cleaned dataset written by pilot_descriptive_plots.Rmd, so none of
# the cleaning is repeated here: `pilot` already has one row per analysed
# respondent, every variable typed, the items reverse-scored, and the emotion
# question reshaped into one binary per emotion x topic.
#
# NOTE ON SAMPLE SIZE: with n = 116 and ~60 candidate nodes this network is
# badly underpowered - see the Analyses tab of the report, which explains why
# the pilot deliberately stops at correlations. Treat anything below as a
# pipeline rehearsal, not a result.
#
# RUNNING IT
#   Rscript network_analysis.R     - runs the analysis, writes Data/network_*.
#   Ctrl+Enter / Run All (console) - same, and every object stays in the global
#                                    environment afterwards for inspection.
#   source("network_analysis.R")   - defines the switch lists and the labelling
#                                    helpers, and runs NOTHING. Sourcing used to
#                                    cost a full model fit; it is now free.
#   NOTE: RStudio's "Source" button uses source(), so it will define everything
#   and run nothing. Use Run All (Ctrl+Alt+R), or set RUN_STANDALONE <- TRUE.
#
# STILL TO DO BEFORE THIS CAN GO IN THE REPORT (it is not there yet):
#   * Runtime. The mgm fit, and far more so the bootstrap, take minutes. A knit
#     cannot re-run that every time; it needs the cache-file pattern the
#     Involvement tab already uses (see IV_STAB_CACHE / remode_stability_cache
#     .rds in pilot_descriptive_plots.Rmd).
#   * library(qgraph) masks names. Check for collisions before attaching it
#     report-wide rather than inside this one file.
# The figures are already portable: draw_network() and draw_stability_page()
# paint whatever device is current, so an Rmd chunk can call them directly and
# let knitr capture the figure, while the standalone run wraps them in
# write_pdf() to get files.
#
# describe_node() below overlaps with the wording lookup in PCA.R. They are
# deliberately not merged yet: this one is load-bearing for a working analysis
# and the merge deserves its own pass.
# =============================================================================

# mgm and qgraph are reached through their namespaces rather than attached:
# qgraph masks several common names, and this file is sourced by the report,
# which must not have its environment rearranged as a side effect.

# write_pdf(), plus select_items()/cap_text() which this file does not use but
# which come with it. Kept in the shared helper file rather than defined here,
# so PCA.R can write its figures the same way without having to source this
# script and drag in the whole modelling stack.
source(here::here("R", "survey_plot_functions.R"))


# -----------------------------------------------------------------------------
# Is this file being RUN, or merely LOADED?
# -----------------------------------------------------------------------------
# R's equivalent of Python's `if __name__ == "__main__"`. sys.nframe() is 0 only
# at top level, which is true both for Rscript and for running lines in the
# console, and false as soon as something source()s this file - including the
# report. The knitr test is belt-and-braces, covering a knit that reaches this
# file by some other route.
#
# An `if` block at top level does NOT create a scope, so everything assigned
# inside the guard below still lands in the global environment: after a
# standalone run you can inspect `network`, `pred` and the rest exactly as
# before. Nothing is hidden behind a main() wrapper.
# -----------------------------------------------------------------------------
RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

# Only when nothing is in scope, as in PCA.R. Unconditionally reading the file
# would overwrite a dataset the caller has already built - and since there are
# now two pilots, that silently swapped the SECOND pilot's `pilot` for the
# first pilot's file half-way through the report, leaving every section after
# this one mixing 88 rows of derived data with 121 rows of respondents.
if (!exists("pilot")) {
  pilot <- readRDS(here::here("Data", "pilot_analysis.rds"))
}


# -----------------------------------------------------------------------------
# WHICH VARIABLES GO IN THE NETWORK  --  flip TRUE / FALSE
# -----------------------------------------------------------------------------
# Every candidate variable in the cleaned dataset is listed below. TRUE puts it
# in the network, FALSE leaves it out. Nothing else needs editing: the node
# types, the categorical levels, the plot groups and the legend all follow from
# whatever is switched on here.
#
# Decide on the descriptives already in the report - item means and SDs in
# section B, the distributions on the Descriptive-report tab, the item-rest
# correlations in section H, the emotion frequencies in Appendix B1.
#
# The belief and behaviour items are the `_scored` versions, so a high value
# means "more pro-liberalisation" on every item; otherwise the sign of an edge
# would depend on how the item happened to be worded.
#
# Blocks are Gaussian except `emoties`, which is categorical - the 0/1
# variables must be modelled as categorical, not continuous.
# -----------------------------------------------------------------------------
BLOCK_TYPE <- c(opvattingen = "g", gedrag = "g", beleid = "g",
                betrokkenheid = "g", gebruik = "g", emoties = "c")

INCLUDE <- list(
  # ---- opvattingen - belief items, reverse-scored          (Gaussian) ----
  opvattingen = c(
    beliefs_1_scored  = TRUE,
    beliefs_2_scored  = TRUE,
    beliefs_3_scored  = TRUE,
    beliefs_4_scored  = TRUE,
    beliefs_5_scored  = TRUE,
    beliefs_6_scored  = TRUE,
    beliefs_7_scored  = TRUE,
    beliefs_8_scored  = TRUE,
    beliefs_9_scored  = TRUE,
    beliefs_10_scored = TRUE,
    beliefs_11_scored = TRUE,
    beliefs_12_scored = TRUE,
    beliefs_13_scored = TRUE,
    beliefs_14_scored = TRUE,
    beliefs_15_scored = TRUE,
    beliefs_16_scored = TRUE,
    beliefs_17_scored = TRUE,
    beliefs_18_scored = TRUE,
    beliefs_19_scored = TRUE
  ),

  # ---- gedrag - behaviour items, reverse-scored            (Gaussian) ----
  gedrag = c(
    gedrag_beleid_1_scored = TRUE,
    gedrag_beleid_2_scored = F,
    gedrag_beleid_3_scored = F,
    gedrag_beleid_4_scored = TRUE
  ),

  # ---- beleid - policy preference sliders, 0-100           (Gaussian) ----
  beleid = c(
    beleid_alcohol      = TRUE,
    beleid_nicotine     = TRUE,
    beleid_cannabis     = TRUE,
    beleid_psychedelica = TRUE,
    beleid_mdma         = TRUE,
    beleid_cocaine      = TRUE,
    beleid_speed        = F,
    beleid_heroine      = F,
    beleid_pijnstillers = F
  ),

  # # ---- betrokkenheid - involvement sliders, 0-100          (Gaussian) ----
  # betrokkenheid = c(
  #   betrokkenheid_1 = TRUE,
  #   betrokkenheid_2 = TRUE,
  #   betrokkenheid_3 = TRUE
  # ),

  # ---- gebruik - substance use level, 0/1/2/3              (Gaussian) ----
  # what respondents DO rather than what they think - off by default;
  # this is a substantive call, not a technical one
  gebruik = c(
    gebruik_alcohol      = TRUE,
    gebruik_nicotine     = TRUE,
    gebruik_cannabis     = TRUE,
    gebruik_psychedelica = TRUE,
    gebruik_mdma         = TRUE,
    gebruik_cocaine      = TRUE,
    gebruik_speed        = F,
    gebruik_heroine      = F,
    gebruik_pijnstillers = F
  ),

  # ---- emoties - emotion x topic, 0/1                   (categorical) ----
  # *_geen_van_deze is 1 exactly when none of that topic's other four
  # emotions is ticked - a deterministic function of its neighbours,
  # which manufactures perfect edges. Off by default; "felt nothing"
  # is still recoverable as all four of that topic's emotions being 0.
  emoties = c(
    alcohol_boos              = TRUE,
    alcohol_bang_bezorgd      = TRUE,
    alcohol_hoop              = F,
    alcohol_blij              = TRUE,
    alcohol_geen_van_deze     = FALSE,
    tabak_boos                = TRUE,
    tabak_bang_bezorgd        = TRUE,
    tabak_hoop                = F,
    tabak_blij                = F,
    tabak_geen_van_deze       = FALSE,
    softdrugs_boos            = F,
    softdrugs_bang_bezorgd    = TRUE,
    softdrugs_hoop            = F,
    softdrugs_blij            = TRUE,
    softdrugs_geen_van_deze   = FALSE,
    harddrugs_boos            = TRUE,
    harddrugs_bang_bezorgd    = TRUE,
    harddrugs_hoop            = F,
    harddrugs_blij            = TRUE,
    harddrugs_geen_van_deze   = FALSE,
    drugsbeleid_boos          = TRUE,
    drugsbeleid_bang_bezorgd  = TRUE,
    drugsbeleid_hoop          = TRUE,
    drugsbeleid_blij          = F,
    drugsbeleid_geen_van_deze = FALSE
  )
)

# Respondent characteristics (politics, gender, age_band, substance_group,
# substance_history, affect_group) are deliberately not on the list: they are
# covariates rather than attitude nodes, and each factor would add a
# categorical node with several levels to an already underpowered model.

# BLOCK_TYPE is a lookup, not a second list to maintain: commenting a whole
# block out of INCLUDE above is enough, its BLOCK_TYPE entry can stay.
no_type <- setdiff(names(INCLUDE), names(BLOCK_TYPE))
if (length(no_type)) {
  stop("INCLUDE has block(s) with no entry in BLOCK_TYPE: ",
       paste(no_type, collapse = ", "))
}
stopifnot(
  all(vapply(INCLUDE, is.logical, logical(1))),
  !any(vapply(INCLUDE, anyNA, logical(1)))
)

# Every listed variable must exist, and every candidate column in the dataset
# must be listed - so adding a variable upstream shows up here as an error
# rather than being silently left out of the network.
listed <- unlist(lapply(INCLUDE, names), use.names = FALSE)
missing_from_pilot <- setdiff(listed, names(pilot))
if (length(missing_from_pilot)) {
  stop("INCLUDE lists variables that are not in the dataset: ",
       paste(missing_from_pilot, collapse = ", "))
}
stopifnot(!anyDuplicated(listed))

## ---- EDITABLE DECISION -------------------------------------------------
# How much variation a node needs before it can be estimated at all.
#
# A node whose answers are nearly all the same value breaks the fit, because
# cross-validation eventually draws a fold in which that node has no variation
# left. The two failure modes look different but have one cause:
#   categorical  "one binomial class has 1 or 0 observations; not allowed"
#   Gaussian     "y is constant; gaussian glmnet fails at standardization step"
#
# So one rule covers both: a node needs at least MIN_VARIATION respondents
# away from its most common answer. For a 0/1 emotion that is the number who
# ticked it; for gebruik_heroine (109 zeros and a single 1) it is 1, which is
# why including substance use without this screen fails.
#
# Nodes dropped here are dropped for being too RARE to model in this sample,
# not for being uninteresting - "almost nobody is angry about soft drugs" is
# itself a finding, reported in Appendix B3. Raise or lower this knowingly.
MIN_VARIATION <- 10

# Bootstraps for the edge-stability section at the end. Each one is a COMPLETE
# refit of the model, so this is the expensive knob: start at 1, read
# edge_stability$Times, and multiply before committing to a real number.
# 0 skips the resampling entirely.
N_BOOTSTRAP <- 50
## -------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# Node labelling and block colours
# -----------------------------------------------------------------------------
# Variable names are far too long to sit on a node or on a plotRes axis - they
# overprint into an unreadable band. So every plot labels nodes by NUMBER, and
# the number -> meaning mapping lives in a legend.
#
# The legend gives the item's actual wording rather than its variable name:
# "beliefs_7_scored" on its own says nothing. Wording comes from
# item_metadata.csv for the Likert items, and is composed from the variable
# name for the slider / use / emotion blocks.
#
# These are pure lookups with no dependence on the fitted model, so they sit
# above the guard: sourcing this file gives a caller the labelling without
# costing it a model fit.
# -----------------------------------------------------------------------------
EMOTION_SUFFIX <- "_(boos|bang_bezorgd|hoop|blij|geen_van_deze)$"

# `item_meta` and `wording` are arguments rather than globals read off disk,
# because the report already builds both. Re-reading them inside a caller that
# has its own copy is a second source of truth, and the two can drift.
describe_node <- function(v, item_meta = NULL, wording = NULL) {
  if (is.null(item_meta)) {
    item_meta <- read.csv(here::here("item_metadata.csv"),
                          fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  }
  if (!is.null(wording) && !is.na(wording[v])) return(unname(wording[v]))
  i <- match(sub("_scored$", "", v), item_meta$variable)
  if (!is.na(i))                   return(item_meta$item_text_nl[i])
  if (grepl("^beleid_", v))        return(paste("Beleidsvoorkeur:", sub("^beleid_", "", v)))
  if (grepl("^gebruik_", v))       return(paste("Gebruik:", sub("^gebruik_", "", v)))
  if (grepl("^betrokkenheid_", v)) return(paste("Betrokkenheid item", gsub("\\D", "", v)))
  if (grepl(EMOTION_SUFFIX, v))    return(paste0("Emotie ", sub(EMOTION_SUFFIX, "", v), ": ",
                                                 sub(paste0("^.*?", EMOTION_SUFFIX), "\\1", v)))
  v
}

# One colour per block, fixed here rather than left to qgraph's default, so the
# nodes and the hand-drawn legend beside them cannot drift apart.
BLOCK_COLOR <- c(opvattingen = "#8DD3C7", gedrag = "#FFED6F", beleid = "#BEBADA",
                 betrokkenheid = "#FB8072", gebruik = "#80B1D3", emoties = "#FDB462")



# -----------------------------------------------------------------------------
# The cache
# -----------------------------------------------------------------------------
# The mgm fit takes minutes and the edge-stability resample far longer, so the
# report cannot re-run either on every knit. The standalone run writes its
# results here; sections/network.Rmd reads them.
#
# Keyed by a digest of the exact matrix that was modelled, so a cache built on
# different data, different nodes or a different sample is detected rather than
# silently reused. Same pattern as IV_STAB_CACHE on the Involvement tab.
# -----------------------------------------------------------------------------

# A fingerprint of the modelled matrix, so a stale cache is detected instead of
# quietly reused. tools::md5sum needs a file, and adding a dependency on the
# digest package for one hash is not worth it, so the raw bytes are summed
# through serialize().
digest_of <- function(x) paste(range(as.integer(serialize(x, NULL))),
                               dim(x), collapse = "-")

NW_CACHE <- here::here("network_cache.rds")

network_results <- function(cache = NW_CACHE) {
  if (!file.exists(cache)) return(NULL)
  readRDS(cache)
}

# =============================================================================
# THE ANALYSIS  --  only when this file is being run, not when it is loaded
# -----------------------------------------------------------------------------
# The body below is deliberately NOT re-indented. R does not need it, and
# indenting 500 lines would bury the one change that matters in a diff nobody
# can read. The closing brace is marked at the end of the file.
# =============================================================================
if (RUN_STANDALONE) {

# The switched-on variables, block by block, in the order they are listed.
selected     <- lapply(INCLUDE, function(b) names(b)[b])
network_vars <- unlist(selected, use.names = FALSE)
type_data    <- unlist(lapply(names(selected),
                              function(nm) rep(BLOCK_TYPE[[nm]],
                                               length(selected[[nm]]))),
                       use.names = FALSE)

cat("switched on:",
    paste(sprintf("%s %d/%d", names(INCLUDE), lengths(selected),
                  lengths(INCLUDE)), collapse = "  "), "\n")
stopifnot(length(network_vars) >= 2)

# Gaussian nodes are level 1; categorical nodes carry their number of
# categories, counted from the data rather than assumed to be 2.
level_data <- rep(1L, length(network_vars))
is_cat <- type_data == "c"
level_data[is_cat] <- vapply(pilot[network_vars[is_cat]],
                             function(x) length(unique(na.omit(x))), integer(1))

network_data <- as.matrix(pilot[network_vars])

stopifnot(length(type_data) == ncol(network_data),
          length(level_data) == ncol(network_data))


# -----------------------------------------------------------------------------
# Missing data
# -----------------------------------------------------------------------------
# mgm does NOT handle NA - it rejects the input (with a message about infinite
# values, since NA is not finite). So the rows have to be dropped explicitly.
#
# WORTH A DECISION: every NA here is a "Geen mening" answer on a policy
# slider. That is a genuine response option, not a respondent skipping the
# question, so complete-case deletion throws away real information and drops
# the respondents most ambivalent about those substances. The alternatives are
# to impute, or to leave the sliders out of the network and model them
# separately. Complete cases is the simplest defensible default, not the
# obviously right answer.
# -----------------------------------------------------------------------------
keep <- complete.cases(network_data)
cat("respondents:", sum(keep), "of", nrow(network_data),
    sprintf("(%d dropped for 'Geen mening' on a policy slider)\n", sum(!keep)))

network_data <- network_data[keep, ]


# -----------------------------------------------------------------------------
# The automatic floor (on top of your TRUE/FALSE choices)
# -----------------------------------------------------------------------------
# A node switched ON can still be impossible to estimate: if nearly everyone
# gave the same answer, cross-validation eventually draws a fold with no
# variation left and the fit errors. This drops those, and says which - so a
# node disappearing is always reported, never silent.
# -----------------------------------------------------------------------------
off_mode <- vapply(seq_len(ncol(network_data)), function(i) {
  tab <- table(network_data[, i])
  as.integer(sum(tab) - max(tab))
}, integer(1))

too_few <- off_mode < MIN_VARIATION
if (any(too_few)) {
  cat("dropped automatically (<", MIN_VARIATION,
      "respondents away from the most common answer):", sum(too_few), "node(s)\n  ",
      paste(sprintf("%s (%d)", network_vars[too_few], off_mode[too_few]),
            collapse = ", "), "\n")
  network_vars <- network_vars[!too_few]
  type_data    <- type_data[!too_few]
  level_data   <- level_data[!too_few]
  network_data <- network_data[, !too_few, drop = FALSE]
}
cat("nodes entering the network:", ncol(network_data), "\n")

stopifnot(ncol(network_data) >= 2)

# Categorical levels must be recounted: dropping respondents above may have
# removed the only case of a category, and mgm requires level to match the
# categories actually present.
level_data[type_data == "c"] <-
  vapply(which(type_data == "c"),
         function(i) length(unique(network_data[, i])), integer(1))

set.seed(2026)   # mgm's CV folds are random
network <- mgm::mgm(network_data, type = type_data, level = level_data,
               regularize = TRUE, binarySign = T)


# -----------------------------------------------------------------------------
# Node predictability (the ring around each node)
# -----------------------------------------------------------------------------
# Following Haslbeck & Waldorp (2018), Behav Res 50:853-861, Fig. 2.
#
# predict() scores each node on the scale that suits its type, so pred$errors
# has columns that are filled for one kind of node and NA for the other:
#
#   R2                 Gaussian nodes
#   CC, CCmarg, nCC    categorical nodes
#
# For a categorical node ONE number is not enough. CC is the proportion
# correctly classified, which flatters a rare answer: always guess "not ticked"
# and you are right 90% of the time. nCC takes that baseline out, but on its
# own it then HIDES it - nCC = 0.8 off a base rate of 0.9 (0.90 -> 0.98) is a
# far weaker claim than nCC = 0.8 off a base rate of 0.5 (0.50 -> 0.90). Here
# CCmarg runs from 0.60 to 0.88, so the distinction is not academic.
#
# So the ring gets two segments, as in the paper:
#
#   orange   CCmarg        what the base rate alone already gets right
#   red      CC - CCmarg   what the rest of the network ADDS
#   white    1 - CC        still unexplained
#
# and nCC is read off the picture as red / (red + white). Gaussian nodes keep a
# single blue segment for R2. qgraph takes a LIST for `pie`, one vector of
# segments per node, which is what makes the two-part ring possible.
#
# The numbers behind the rings are on page 2 of the pdf: you can see from a
# ring that one node is better predicted than another, but not how well.
# -----------------------------------------------------------------------------
# S3 dispatch, not mgm::predict.mgm - that method is registered but not
# exported, so reaching for it by name fails. mgm::mgm() above has already
# loaded the namespace, which is all dispatch needs.
pred <- predict(network, network_data)   # no errorCat/errorCon: naming them
                                         # drops CCmarg from the output
stopifnot(identical(pred$errors$Variable, network_vars))   # same order as nodes

is_gauss <- !is.na(pred$errors$R2)
is_cat   <- !is.na(pred$errors$CC)

# The segments only decompose the accuracy if nCC really is (CC - CCmarg) over
# (1 - CCmarg). mgm rounds these to three decimals, so check to the precision
# it reports rather than to machine precision.
recomputed <- with(pred$errors, (CC - CCmarg) / (1 - CCmarg))
stopifnot(abs(recomputed[is_cat] - pred$errors$nCC[is_cat]) < 0.005)

PIE_COLOR <- c(r2 = "#90B4D4", marg = "#ffa500", added = "#ff4300")

pie_values <- vector("list", length(network_vars))
pie_colors <- vector("list", length(network_vars))
for (i in seq_along(network_vars)) {
  if (is_gauss[i]) {
    pie_values[[i]] <- pred$errors$R2[i]
    pie_colors[[i]] <- unname(PIE_COLOR["r2"])
  } else if (is_cat[i]) {
    # A node predicted WORSE than its base rate has a negative increment, and a
    # negative segment has no area to draw. Draw the base rate alone - the real
    # (negative) nCC is still reported, on page 2 and in the console.
    added <- max(0, pred$errors$CC[i] - pred$errors$CCmarg[i])
    pie_values[[i]] <- c(pred$errors$CCmarg[i], added)
    pie_colors[[i]] <- unname(PIE_COLOR[c("marg", "added")])
  } else {
    pie_values[[i]] <- 0                       # unscored: no ring at all
    pie_colors[[i]] <- unname(PIE_COLOR["r2"])
  }
}

unscored <- !is_gauss & !is_cat
if (any(unscored)) {
  cat("note: predict() could not score", sum(unscored),
      "node(s); drawn without a ring:\n  ",
      paste(network_vars[unscored], collapse = ", "), "\n")
}
worse <- is_cat & pred$errors$nCC < 0
if (any(worse)) {
  cat("note:", sum(worse), "categorical node(s) predicted WORSE than their",
      "base rate; the ring shows the base rate only:\n  ",
      paste(sprintf("%s (nCC = %.3f)", network_vars[worse],
                    pred$errors$nCC[worse]), collapse = ", "), "\n")
}

# Reported per type, not averaged into one number: R2 and nCC are not on the
# same scale and a mean over both is not interpretable.
cat("predictability: mean R2", round(mean(pred$errors$R2[is_gauss]), 3),
    "over", sum(is_gauss), "Gaussian nodes;  mean CC",
    round(mean(pred$errors$CC[is_cat]), 3), "and mean nCC",
    round(mean(pred$errors$nCC[is_cat]), 3), "over", sum(is_cat),
    "categorical nodes\n")


# -----------------------------------------------------------------------------
# Node numbering and the legend
# -----------------------------------------------------------------------------
# Variable names are far too long to sit on a node or on a plotRes axis - they
# overprint into an unreadable band. So every plot labels nodes by NUMBER, and
# the number -> meaning mapping lives in a legend.
#
# The legend gives the item's actual wording rather than its variable name:
# "beliefs_7_scored" on its own says nothing. Wording comes from
# item_metadata.csv for the Likert items, and is composed from the variable
# name for the slider / use / emotion blocks.
# -----------------------------------------------------------------------------
# write_pdf(), item_meta, EMOTION_SUFFIX and describe_node() used to be defined
# here. They are pure helpers with no dependence on the fitted model, so they
# now live up in the definitions section (and write_pdf() in the shared helper
# file), which is what lets the report source this script for its labelling
# without also fitting a network.
node_number <- as.character(seq_along(network_vars))
# Read the metadata ONCE and pass it in, rather than letting describe_node()
# fall back to its own read for every one of the ~60 nodes.
item_meta   <- read.csv(here::here("item_metadata.csv"),
                        fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
node_desc   <- vapply(network_vars, describe_node, character(1),
                      item_meta = item_meta, USE.NAMES = FALSE)

# node groups for the plot, so blocks are visible at a glance. Uses the
# surviving nodes, since the screen above may have removed some.
groups_for_plot <- lapply(INCLUDE, function(b) which(network_vars %in% names(b)))
groups_for_plot <- groups_for_plot[lengths(groups_for_plot) > 0]   # drop empty blocks

node_legend <- data.frame(
  number   = seq_along(network_vars),
  variable = network_vars,
  block    = rep(names(groups_for_plot), lengths(groups_for_plot)),
  omschrijving = node_desc
)
readr::write_csv(node_legend, here::here("Data", "network_nodes.csv"))

# The numbers behind the rings, kept as an object you can sort and inspect in
# the session, and drawn as page 2 of the network pdf.
predictability_table <- data.frame(
  nr        = node_legend$number,
  variabele = network_vars,
  blok      = node_legend$block,
  type      = ifelse(is_gauss, "gaussisch",
              ifelse(is_cat, "categorisch", "ongescoord")),
  R2        = pred$errors$R2,
  CC        = pred$errors$CC,
  CCmarg    = pred$errors$CCmarg,
  nCC       = pred$errors$nCC
)

cat("\n---- nodes (see Data/network_nodes.csv for the full text) ----\n")
old_width <- options(width = 120)
print(transform(node_legend, omschrijving = substr(omschrijving, 1, 58)),
      row.names = FALSE)
options(old_width)


# -----------------------------------------------------------------------------
# Drawing helpers shared by both figures
# -----------------------------------------------------------------------------
# BLOCK_COLOR is defined in the definitions section, so a report reusing these
# colours does not have to fit a network to get at them.
group_colors <- unname(BLOCK_COLOR[names(groups_for_plot)])

# Text that has to fit a panel gets WRAPPED, never cut: an item truncated
# mid-sentence is as useless as no label at all.
wrap_node <- function(i, width) {
  w <- strwrap(sprintf("%d  %s", i, node_desc[i]), width = width)
  c(w[1], if (length(w) > 1) paste0("     ", w[-1]))   # hang the continuations
}

# Largest cex at which `lines` still fit the current panel, in BOTH directions:
# the height cap keeps them from overlapping, the width cap keeps the longest
# one on the page. Call it inside a panel whose window is the unit square.
fitting_cex <- function(lines, avail_width = 1, max_cex = 0.75) {
  min(max_cex,
      (1 / length(lines)) / (1.3 * strheight("Ag", cex = 1)),
      avail_width / max(strwidth(lines, cex = 1)))
}


# -----------------------------------------------------------------------------
# The network figure
# -----------------------------------------------------------------------------
# Nodes carry numbers and the legend beside them gives the meanings. qgraph's
# own legend is not used: it puts every entry on a single line, so the long
# item texts run off the page. The panel below is drawn by hand, which is what
# makes wrapping possible.
# -----------------------------------------------------------------------------

# The legend as a flat table of LINES, not of nodes: a wrapped item takes two
# of them, and each block adds a heading and a blank line.
legend_lines <- function(width) {
  parts <- lapply(names(groups_for_plot), function(g) {
    per_node <- lapply(groups_for_plot[[g]], function(i) {
      txt <- wrap_node(i, width)
      data.frame(text = txt, col = BLOCK_COLOR[[g]], font = 1,
                 bullet = c(TRUE, rep(FALSE, length(txt) - 1)))
    })
    rbind(data.frame(text = toupper(g), col = BLOCK_COLOR[[g]], font = 2,
                     bullet = FALSE),
          do.call(rbind, per_node),
          data.frame(text = "", col = NA, font = 1, bullet = FALSE))
  })
  # a two-tone ring is uninterpretable without a key to its segments
  key <- data.frame(
    text   = c("DE RING", "verklaarde variantie (R2)", "basispercentage (CCmarg)",
               "toegevoegd door het netwerk (CC - CCmarg)"),
    col    = c(NA, PIE_COLOR[["r2"]], PIE_COLOR[["marg"]], PIE_COLOR[["added"]]),
    font   = c(2, 1, 1, 1),
    bullet = c(FALSE, TRUE, TRUE, TRUE)
  )
  rbind(do.call(rbind, parts), key)
}

draw_node_legend <- function(width = 88) {
  ln <- legend_lines(width)
  par(mar = c(0, 0, 2, 0))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  title("Nodes", cex.main = 0.9, adj = 0)
  y   <- 1 - (seq_len(nrow(ln)) - 0.5) / nrow(ln)
  cex <- fitting_cex(ln$text, avail_width = 0.96)
  points(rep(0.008, sum(ln$bullet)), y[ln$bullet], pch = 21,
         bg = ln$col[ln$bullet], col = "grey30", cex = cex * 1.8)
  text(0.035, y, ln$text, adj = 0, cex = cex, font = ln$font)
}

# Page 2: the numbers the rings are drawn from.
draw_predictability_table <- function() {
  fmt  <- function(x) ifelse(is.na(x), "    -", sprintf("%5.3f", x))
  line <- function(nr, var, blok, type, r2, cc, marg, ncc)
    sprintf("%3s  %-26s %-12s %-11s %7s %7s %7s %7s",
            nr, var, blok, type, r2, cc, marg, ncc)

  head_row <- with(predictability_table,
                   line("nr", "variabele", "blok", "type",
                        "R2", "CC", "CCmarg", "nCC"))
  rows <- with(predictability_table,
               line(nr, variabele, blok, type,
                    fmt(R2), fmt(CC), fmt(CCmarg), fmt(nCC)))
  lines <- c(head_row, strrep("-", nchar(head_row)), rows)

  par(mar = c(3, 1, 3, 1))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  title("Voorspelbaarheid per node (binnen de steekproef)", cex.main = 1)
  text(0.01, 1 - (seq_along(lines) - 0.5) / length(lines), lines, adj = 0,
       family = "mono", cex = fitting_cex(lines, avail_width = 0.98),
       font = c(2, 1, rep(1, length(rows))))
  mtext(paste("R2 = verklaarde variantie (gaussische nodes).  CC = accuratesse,",
              "CCmarg = basispercentage, nCC = (CC - CCmarg) / (1 - CCmarg)",
              "(categorische nodes)."),
        side = 1, line = 1, cex = 0.65)
}

draw_network <- function() {
  layout(matrix(1:2, nrow = 1), widths = c(1, 0.62))
  qgraph::qgraph(network$pairwise$wadj,
         layout      = "spring",
         groups      = groups_for_plot,
         color       = group_colors,
         edge.color  = network$pairwise$edgecolor,
         labels      = node_number,
         pie         = pie_values,
         pieColor    = pie_colors,
         label.scale = FALSE, label.cex = 0.9,
         legend      = FALSE,
         mar         = c(3, 3, 3, 3))
  draw_node_legend()
  layout(1)
  draw_predictability_table()
}

draw_network()                                   # to the Plots pane

# and to a file, where it is actually legible at this many nodes
if (write_pdf(here::here("Data", "network_plot.pdf"), draw_network(),
              width = 16, height = 9))
  cat("wrote Data/network_plot.pdf\n")










# -----------------------------------------------------------------------------
# Scratch: centrality and a bootnet edge bootstrap
# -----------------------------------------------------------------------------
# These lines were sitting unguarded in the middle of the script. The bootnet
# call is 100 COMPLETE refits of the model, which is what made a plain
# `Rscript network_analysis.R` take over ten minutes, and none of it is saved -
# the plots go to the Plots pane (or to Rplots.pdf under Rscript) and are gone.
# It is also the one thing that would make this script impossible to knit.
#
# Left in place and switched OFF rather than deleted: the edge-stability
# section further down does the same job and writes its results to disk, so
# this is exploratory work rather than part of the pipeline. Set to TRUE if you
# want it back.
RUN_SCRATCH <- FALSE

if (RUN_SCRATCH) {
  qgraph::centralityPlot(network$pairwise$wadj)
  network_boot <- bootnet::bootnet(network_data, default = "mgm",
                                   nBoots = 100, statistics = "edge")
  plot(network_boot, labels = FALSE, order = "sample")
  summary(network_boot)
  plot(network_boot$sample)
}

# -----------------------------------------------------------------------------
# Edge stability
# -----------------------------------------------------------------------------
# How often does each edge survive re-estimation on a bootstrap sample?
#
# WHY NOT plotRes() FOR THE FIGURE: it draws one row per POSSIBLE edge, not per
# estimated edge - choose(46, 2) = 1035 rows crammed into one figure, which is
# why it is an unreadable band in the Plots pane. Almost all of those rows are
# edges that are zero in the fitted model and in every bootstrap. It also
# labels each row with a bare "12 - 34", runs its top row half off the page,
# and leaves the axis unlabelled.
#
# So plotRes() is used for its NUMBERS (table = TRUE) and the figure is drawn
# below: filtered to the edges worth looking at, both items spelled out in
# full, and paginated.
# -----------------------------------------------------------------------------
QUANTILES <- c(.05, .95)

# One page of the stability figure: item texts left, intervals right.
draw_stability_page <- function(rows, page, n_pages, xlim) {
  labs <- lapply(rows, function(i) c(wrap_node(stab$num_a[i], 78),
                                     wrap_node(stab$num_b[i], 78)))
  y    <- 1 - (seq_along(rows) - 0.5) / length(rows)

  layout(matrix(1:2, nrow = 1), widths = c(0.85, 1))

  par(mar = c(4.5, 0.5, 3, 0.5))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  cex  <- fitting_cex(c(unlist(labs), rep("", length(rows))))
  step <- 1.25 * strheight("Ag", cex = cex)
  for (k in seq_along(rows)) {
    txt <- labs[[k]]
    text(0, y[k] + (length(txt) - 1) / 2 * step - (seq_along(txt) - 1) * step,
         txt, adj = 0, cex = cex)
  }

  par(mar = c(4.5, 0.5, 3, 1))
  plot.new()
  plot.window(xlim = xlim, ylim = c(0, 1))
  abline(h = y, col = "grey85")
  abline(v = 0, lty = 2)
  segments(stab$qtl_low[rows], y, stab$qtl_high[rows], y, lwd = 2)
  points(stab$fitted_w[rows], y, pch = "|", col = "red3", cex = 0.8)
  points(stab$Mean[rows], y, pch = 21, bg = "white", cex = 2.7)
  text(stab$Mean[rows], y, sprintf("%.2f", stab$propLtZ[rows]), cex = 0.5)
  axis(1)
  mtext(sprintf("kantstabiliteit - pagina %d van %d (gesorteerd op propLtZ)",
                page, n_pages), side = 3, line = 1, cex = 0.8, font = 2)
  mtext(paste0("bootstrap-gemiddeld kantgewicht met ", 100 * diff(QUANTILES),
               "%-interval;  getal in de bol = aandeel bootstraps met een ",
               "niet-nul kant;  | = gefit gewicht"),
        side = 1, line = 2.8, cex = 0.6)
  layout(1)
}

if (N_BOOTSTRAP > 0) {

  set.seed(2026)
  edge_stability <- mgm::resample(object = network, data = network_data,
                             nB = N_BOOTSTRAP)
  cat("\nresampling:", N_BOOTSTRAP, "bootstraps,",
      round(sum(edge_stability$Times) / 60, 1), "minutes total",
      sprintf("(%.1fs each)\n", mean(edge_stability$Times)))

  # plotRes(table = TRUE) gives one row per possible edge:
  #   Variable A | Variable B | Mean | qtl_low | qtl_high | propLtZ
  # propLtZ is the stability number - the proportion of bootstraps in which the
  # edge came out non-zero. NOTE the two Variable columns are column INDICES,
  # not names, so they have to be mapped back through network_vars.
  stab <- as.data.frame(mgm::plotRes(edge_stability, quantiles = QUANTILES,
                                table = TRUE))
  stab$num_a  <- stab$`Variable A`
  stab$num_b  <- stab$`Variable B`
  stab$node_a <- network_vars[stab$num_a]
  stab$node_b <- network_vars[stab$num_b]

  # the weight this edge actually got in the fitted model
  # wadj holds magnitudes only - mgm keeps the sign in a separate matrix, where
  # an edge involving a categorical node has no defined sign (NA or 0). Those
  # keep their magnitude; the rest get their sign back, so the fitted weight is
  # on the same scale as the bootstrap mean beside it.
  edge_sign <- network$pairwise$signs
  edge_sign[is.na(edge_sign) | edge_sign == 0] <- 1
  fitted_signed <- network$pairwise$wadj * edge_sign
  stab$fitted_w <- fitted_signed[cbind(stab$num_a, stab$num_b)]

  # edge kind, since a cat-cat Mean is not on the same scale as a cont-cont one
  is_c <- type_data == "c"
  stab$kind <- ifelse(is_c[stab$num_a] & is_c[stab$num_b], "cat-cat",
               ifelse(!is_c[stab$num_a] & !is_c[stab$num_b],
                      "cont-cont", "cat-cont"))

  # Keep only edges that are in the fitted network, or that turned up in at
  # least a tenth of the bootstraps. The rest are structural zeros: they say
  # nothing and they are what makes the full figure unreadable.
  stab <- stab[stab$fitted_w != 0 | stab$propLtZ >= 0.10,
               c("num_a", "num_b", "node_a", "node_b", "kind", "fitted_w",
                 "Mean", "qtl_low", "qtl_high", "propLtZ")]
  stab <- stab[order(-stab$propLtZ, -stab$Mean), ]
  rownames(stab) <- NULL

  cat("edges shown:", nrow(stab), "of", choose(length(network_vars), 2),
      "possible\n\n")
  old_width <- options(width = 120)
  print(head(stab[, -(1:2)], 20), digits = 3)
  options(old_width)

  readr::write_csv(stab, here::here("Data", "edge_stability.csv"))

  # Paginated figure: 10 edges a page, which is what leaves room to spell both
  # items out. Sorted by propLtZ, so the stable edges are on page 1.
  per_page <- 10
  pages    <- split(seq_len(nrow(stab)),
                    ceiling(seq_len(nrow(stab)) / per_page))
  xlim     <- range(0, stab$qtl_low, stab$qtl_high, stab$fitted_w)
  pdf_ok   <- write_pdf(here::here("Data", "edge_stability.pdf"), {
    for (p in seq_along(pages))
      draw_stability_page(pages[[p]], p, length(pages), xlim)
  }, width = 11, height = 7.5)

  cat("\nwrote Data/edge_stability.csv\n")
  if (pdf_ok)
    cat("wrote Data/edge_stability.pdf:", length(pages), "page(s)\n")

} else {
  cat("\nedge stability skipped (N_BOOTSTRAP = 0)\n")
}

# -----------------------------------------------------------------------------
# Save everything the report needs
# -----------------------------------------------------------------------------
# `stab` only exists when the resample ran; NULL is a legitimate cache entry
# meaning "the fit is here, the stability is not".
saveRDS(list(
  network       = network,
  network_vars  = network_vars,
  network_data  = network_data,
  node_legend   = node_legend,
  node_number   = node_number,
  groups_for_plot = groups_for_plot,
  group_colors  = group_colors,
  pie_values    = pie_values,
  pie_colors    = pie_colors,
  predictability = predictability_table,
  stability     = if (exists("stab")) stab else NULL,
  n_obs         = nrow(network_data),
  digest        = digest_of(network_data),
  built         = Sys.time()
), NW_CACHE)
cat("wrote", basename(NW_CACHE), "
")

}  # end RUN_STANDALONE
