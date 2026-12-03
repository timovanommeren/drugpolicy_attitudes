# =============================================================================
# paper/R/setup.R
# -----------------------------------------------------------------------------
# What paper.Rmd and its children share: the packages, the knitr options, the
# cleaned dataset and everything derived from it. paper.Rmd sources this once;
# a child sources it only when it is knitted on its own.
#
# pilot_report/R/pilot_report.R already defines the instrument (SUBSTANCES,
# POLICY, ANCHORS, anchors), the look (policy_theme, LINE_COLOURS,
# ASKED_COLOURS), the text helpers (wrap, labeller, cap, ascii, fmt, png_wrap,
# details, show_table) and pilot_report_data(). Only what it does not define is
# added below, so that nothing in this paper is defined twice.
# =============================================================================

library(ggplot2)
library(here)
library(ggridges)

knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE,
                      fig.width = 8, dpi = 110)

source(here("pilot_report", "R", "pilot_report.R"))

# One data object and one codebook for the whole paper. pilot_report_data()
# reads Data/export/pilots_joined.csv and codebook.xlsx through here(), adds the
# pilot dummy and the dichotomized nicotine indicator, and returns the blocks,
# the item wording and the codebook with it. Nothing else in the paper reads
# either file.
REPORT <- pilot_report_data()
list2env(REPORT, environment())

# Each pilot on its own and both pooled: the three panels of every figure.
waves <- list(`pilot 1`     = pilot[pilot$pilot == 1, ],
              `pilot 2`     = pilot[pilot$pilot == 2, ],
              `both pilots` = pilot)

# How close an answer has to be to a labelled anchor to count as sitting on it.
# One point, because that is the window that separates anchoring from chance:
# across the eight substances other than painkillers 67% of answers fall within
# a point of an anchor where an even spread over the scale would give 15%. At
# five points it is 89% against 62%, which says almost nothing. Table R2 gives
# the share per substance, painkillers included.
ANCHOR_WINDOW <- 1

near_anchor <- function(v) {
  v <- v[!is.na(v)]
  mean(vapply(v, function(x) min(abs(x - anchors$pos)) <= ANCHOR_WINDOW,
              logical(1)))
}

# The four demographic questions, in the order of the questionnaire.
DEMOGRAPHICS <- c(leeftijd = "age", geslacht = "gender", opleiding = "education",
                  stemgedrag = "vote intention")

n_block <- lengths(BLOCKS[ITEM_BLOCKS])
n_pilot <- table(pilot$pilot)
n_asked <- table(ASKED)

# The answer labels of a categorical question in the order the codebook numbers
# them, "1 = ...; 2 = ...", rather than alphabetically.
codebook_levels <- function(v) {
  values <- CODEBOOK$values[CODEBOOK$variable == v]
  sub("^[0-9]+ = ", "", strsplit(values, "; ")[[1]])
}

# The packages the paper loads beyond base R: named in the software paragraph of
# the methods, and the full set is in appendix B.
PACKAGES <- c("ggplot2", "ggridges", "here", "knitr", "rmarkdown", "readxl",
              "callr", "jsonlite", "viridisLite", "scales")

# A child with its standalone YAML header stripped, so the same file can be
# knitted on its own and pasted into paper.Rmd. knitr's `child` option leaves
# the header in place, and pandoc reads a YAML block anywhere in a document as
# metadata, so the last child's title would win.
section <- function(file) {
  lines <- readLines(here("paper", file), warn = FALSE)
  if (lines[1] == "---") lines <- lines[-seq_len(grep("^---\\s*$", lines)[2])]
  knitr::knit_child(text = lines, quiet = TRUE)
}
