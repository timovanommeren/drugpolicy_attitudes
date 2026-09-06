# =============================================================================
# liss_coverage_export.R
# -----------------------------------------------------------------------------
# Writes the two coverage exhibits and the workbook behind them.
#
#   Data/export/liss_coverage.xlsx          four sheets, for reading and sorting
#   Data/export/figures/liss_dekking.svg    the coverage matrix
#   Data/export/figures/liss_tiers.svg      the one-row tier summary
#
# WHY THE FIGURES ARE WRITTEN HERE AND NOT ONLY IN THE REPORT. The proposal is a
# Word document. It cannot pull a figure out of a knitted HTML file, and these
# two are the ones it will want, so they are produced as standalone SVGs by a
# script that can be run on its own. That is the same reason export_datasets.R
# exists: a deliverable that leaves this repository needs a command, not a
# knit.
#
# Run it with:  Rscript R/liss_coverage_export.R
# =============================================================================

library(here)
suppressPackageStartupMessages({
  library(ggplot2)
  library(openxlsx)
})

source(here("R", "liss_crosswalk.R"))
# The figures themselves. They are shared with the report, so they live in R/
# beside the other plot builders rather than in this script.
source(here("R", "liss_plots.R"))


# -----------------------------------------------------------------------------
# write_liss_coverage()
# -----------------------------------------------------------------------------
# openxlsx only WARNS when it cannot write - a locked workbook leaves the old
# file in place and the script reports success. export_datasets.R was bitten by
# exactly that, so here too a warning is promoted to an error.
write_liss_coverage <- function(dir = here("Data", "export")) {
  fig <- file.path(dir, "figures")
  dir.create(fig, recursive = TRUE, showWarnings = FALSE)

  items  <- our_items()
  pairs  <- liss_pairs()
  cov    <- coverage_ours_to_liss(items, pairs)
  totals <- tier_totals(cov)

  wb <- createWorkbook()
  sheets <- list(
    "Dekking"          = cov,
    "Crosswalk"        = pairs,
    "LISS-inhoud"      = LISS_ONLY_BLOCKS,
    "Herhaalde items"  = liss_repeats(),
    "Bronnen"          = LISS_SOURCES
  )
  for (nm in names(sheets)) {
    addWorksheet(wb, nm)
    writeData(wb, nm, sheets[[nm]], headerStyle = createStyle(textDecoration = "bold"))
    freezePane(wb, nm, firstRow = TRUE)
    setColWidths(wb, nm, cols = seq_along(sheets[[nm]]), widths = "auto")
  }
  xlsx <- file.path(dir, "liss_coverage.xlsx")
  withCallingHandlers(
    saveWorkbook(wb, xlsx, overwrite = TRUE),
    warning = function(w)
      stop("Kon ", basename(xlsx), " niet schrijven: ", conditionMessage(w),
           "\nStaat het bestand open in Excel?", call. = FALSE)
  )

  ggsave(file.path(fig, "liss_dekking.svg"), plot_coverage_matrix(),
         width = 8.2, height = 5.2, device = svglite::svglite)
  ggsave(file.path(fig, "liss_tiers.svg"), plot_tier_totals(),
         width = 8.2, height = 2.1, device = svglite::svglite)

  invisible(list(xlsx = xlsx, coverage = cov, totals = totals))
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  res <- write_liss_coverage()
  cat("Geschreven:\n  ", res$xlsx, "\n  Data/export/figures/liss_dekking.svg",
      "\n  Data/export/figures/liss_tiers.svg\n\n", sep = "")
  print(res$totals, row.names = FALSE)
}
