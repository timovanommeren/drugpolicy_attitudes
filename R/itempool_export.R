# =============================================================================
# itempool_export.R
# -----------------------------------------------------------------------------
# Every per-item statistic this project produces, collected into one table and
# written onto the item pool as a colour-coded spreadsheet:
# drugsbeleid_itempool_results.xlsx. The source pool (drugsbeleid_itempool.xlsx)
# is READ ONLY; the results file is generated from scratch on each run, so a new
# export refreshes every number and every colour.
#
# WHY THIS IS A SCRIPT AND NOT A REPORT SECTION. It used to be the last chunk of
# sections/item_scale.Rmd - the "Item & sub-scale analysis (APQ pilot approach)"
# section - which was removed from the three pilot reports. The workbook is a
# deliverable of its own and is versioned, so the export moved here rather than
# going away with the section that happened to host it. This follows
# R/export_datasets.R and R/liss_coverage_export.R, which are shaped the same
# way: sourcing defines, running writes.
#
#   Rscript R/itempool_export.R
#
# WHICH PILOT. Set PILOT_DATA before sourcing to choose ("pilot_data.R",
# "pilot2_data.R", "joined_data.R"). It defaults to the POOLED dataset, which is
# what the committed workbook holds: as a report section this export ran in all
# three reports and wrote the same path, so the file described whichever report
# was knitted last, and that was the pooled one.
#
# Which dataset is worth exporting is a real choice, not a formality. Pool rows
# carry the reworded B1 items, and a row is filled only if its wording matches:
# pilot 2 fills 17 of the 46, the pooled dataset 13, pilot 1 only 8. Run it for
# one dataset at a time, and know which - the output path is fixed.
#
# Needs `pilot`, `item_meta`, `raw_items` and `scored_items` from the data
# layer, the component solution from R/subscales.R, and `iv_data` from
# R/involvement.R for the involvement x bimodality columns.
# =============================================================================

library(here)

if (!exists("pilot")) {
  if (!exists("PILOT_DATA")) PILOT_DATA <- "joined_data.R"
  source(here("R", PILOT_DATA))
}
source(here("R", "subscales.R"))          # the component solution and thresholds
source(here("R", "itempool_results.R"))   # write_itempool_results()

# AFTER the data layer: it sets RUN_STANDALONE too, and from inside source() its
# answer is always FALSE, so a guard set up first would be quietly overwritten.
RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))


# ---- The per-item diagnostics ------------------------------------------------
# Sampling adequacy per item. KMO() wants the correlation matrix, not the data.
item_msa <- function(items = scored_items)
  psych::KMO(cor(items, use = "pairwise.complete.obs"))$MSAi

# Item-rest correlation and alpha-if-dropped WITHIN each sub-scale, which is the
# scale an item is actually part of. `item_rest_all` in R/subscales.R is against
# the whole pool and answers a different question.
subscale_item_stats <- function(items = scored_items, components = comp_items) {
  do.call(rbind, lapply(seq_along(components), function(k) {
    columns <- components[[k]]
    a <- suppressWarnings(psych::alpha(items[, columns], warnings = FALSE))
    data.frame(component = paste0("C", k), variable = columns,
               item_rest = round(a$item.stats$r.drop, 2),
               alpha_if_dropped = round(a$alpha.drop$raw_alpha, 3),
               change = round(a$alpha.drop$raw_alpha - a$total$raw_alpha, 3),
               stringsAsFactors = FALSE, row.names = NULL)
  }))
}

# One recommendation per item, from the criteria in R/subscales.R. The reasons
# accumulate: an item can fail more than one, and the workbook says which.
item_verdict <- function(msa, items = scored_items, raw = raw_items) {
  verdict <- data.frame(
    variable  = colnames(items),
    component = ifelse(assigned_ok, paste0("C", assign_final), "general"),
    forced    = ifelse(is_forced, "forced", ""),
    loading   = round(prim_load, 2),
    MSA       = round(msa[colnames(items)], 2),
    item_rest = round(item_rest_all, 2),
    mean_raw  = round(colMeans(raw, na.rm = TRUE), 2),
    reason    = "",
    stringsAsFactors = FALSE, row.names = NULL)
  add <- function(hit, text)
    verdict$reason[hit] <<- paste0(verdict$reason[hit], text, "; ")
  extreme <- verdict$mean_raw < EXTREME_LO | verdict$mean_raw > EXTREME_HI
  add(verdict$MSA < MSA_MIN,            "MSA below .50")
  add(verdict$item_rest < ITEMREST_MIN, "item-rest below .30")
  add(verdict$loading < LOAD_MIN,       "no clear component loading")
  add(extreme,                          "extreme mean")
  verdict$recommendation <- ifelse(
    verdict$item_rest < ITEMREST_MIN, "DROP or rewrite",
    ifelse(extreme, "REWORD (skewed)",
    ifelse(!assigned_ok, "KEEP for total score only", "KEEP in sub-scale")))
  verdict$reason <- trimws(verdict$reason)
  verdict
}


# ---- The table the workbook is written from ----------------------------------
# `iv` is the involvement x bimodality cube from R/involvement.R. It is passed
# in rather than read out of the global environment, so that a caller which has
# not run that analysis gets the rest of the table with those columns left NA
# instead of an error.
itempool_table <- function(iv = NULL, iv_definition = "combined",
                           items = scored_items, raw = raw_items) {
  variables <- colnames(raw)
  msa       <- item_msa(items)
  stats     <- subscale_item_stats(items)
  verdict   <- item_verdict(msa, items, raw)

  results <- data.frame(
    variable = variables,
    n        = colSums(!is.na(raw)),
    mean_raw = round(colMeans(raw, na.rm = TRUE), 2),
    sd_raw   = round(apply(raw, 2, sd, na.rm = TRUE), 2),
    stringsAsFactors = FALSE, row.names = NULL)
  results$extreme <- ifelse(results$mean_raw < EXTREME_LO |
                            results$mean_raw > EXTREME_HI, "EXTREME", "")

  # The loading reported is the one ON THE COMPONENT THE ITEM IS ASSIGNED TO,
  # not the largest loading in the row. These coincide for every item except a
  # manually forced one, where quoting the largest loading next to the forced
  # component label would misrepresent how well the item fits that sub-scale.
  # The numeric copy exists so the cell can carry a colour gradient, which a
  # text cell cannot.
  assigned_loading <- vapply(variables, function(v) {
    k <- assign_final[[v]]
    if (is.na(k)) NA_real_ else loadings_mat[v, k]
  }, numeric(1))
  results$PCA <- ifelse(assigned_ok[variables],
                        sprintf("C%d (%.2f)", assign_final[variables],
                                assigned_loading), "-")
  results$PCA_loading <- round(assigned_loading, 2)

  results$reversed <- ifelse(item_meta[variables, "reverse_coded"] == "yes",
                             "yes", "")
  results$mean_recoded     <- round(colMeans(items, na.rm = TRUE), 2)
  results$MSA              <- round(msa[variables], 2)
  results$item_rest_r      <- round(item_rest_all[variables], 2)
  results$alpha_if_dropped <- stats$alpha_if_dropped[match(variables, stats$variable)]
  results$alpha_change     <- stats$change[match(variables, stats$variable)]

  # Redundancy screen: per item, the largest absolute correlation with another
  # item in the same block, and which item that is.
  results$strongest_r    <- NA_real_
  results$strongest_with <- NA_character_
  for (block in unique(item_meta[variables, "block"])) {
    columns <- variables[item_meta[variables, "block"] == block]
    if (length(columns) < 2) next
    R <- cor(items[, columns], use = "pairwise.complete.obs", method = "spearman")
    diag(R) <- NA
    for (v in columns) {
      j <- which.max(abs(R[v, ]))
      results$strongest_r[results$variable == v]    <- round(R[v, j], 2)
      results$strongest_with[results$variable == v] <-
        item_meta[colnames(R)[j], "item_text_nl"]
    }
  }

  results$pol_low <- results$pol_high <- results$pol_change <- NA
  results$modes_low <- results$modes_high <- NA
  results$stability_low <- results$stability_high <- NA
  results$stability_flag <- NA_character_

  # iv_data holds one entry per belief item, in survey order; behaviour items
  # were not part of that analysis and stay NA.
  if (!is.null(iv)) {
    belief_vars <- grep("^beliefs_[0-9]+$", variables, value = TRUE)
    belief_vars <- belief_vars[order(as.numeric(sub("^beliefs_", "", belief_vars)))]
    labels <- iv$polNames
    for (i in seq_along(belief_vars)) {
      if (i > length(iv$beliefs)) break
      crit   <- iv$beliefs[[i]]$crit[[iv_definition]]
      states <- iv$beliefs[[i]]$states[[iv_definition]]
      if (is.null(crit) || is.null(crit$polLow) || is.na(crit$polLow)) next
      k <- results$variable == belief_vars[i]
      results$pol_low[k]        <- labels[crit$polLow + 1]
      results$pol_high[k]       <- labels[crit$polHigh + 1]
      results$pol_change[k]     <- crit$polHigh - crit$polLow
      results$modes_low[k]      <- states[[crit$loGrp]]$modes
      results$modes_high[k]     <- states[[crit$hiGrp]]$modes
      results$stability_low[k]  <- crit$stabLow
      results$stability_high[k] <- crit$stabHigh
      results$stability_flag[k] <-
        if (isTRUE(crit$unstable == 1)) "unstable" else "stable"
    }
  }

  results$recommendation <- verdict$recommendation[match(variables, verdict$variable)]
  results$reason         <- verdict$reason[match(variables, verdict$variable)]
  results
}


if (RUN_STANDALONE) {

# The involvement cube is cached on the data, so this is a second or two on a
# re-run and a few minutes the first time.
source(here("R", "involvement.R"))

invisible(write_itempool_results(
  results       = itempool_table(iv_data),
  item_meta     = item_meta,
  itempool_path = here("drugsbeleid_itempool.xlsx"),
  output_path   = here("drugsbeleid_itempool_results.xlsx"),
  scale_min     = SCALE_MIN,
  scale_max     = SCALE_MAX))

cat("wrote drugsbeleid_itempool_results.xlsx from", PILOT_DATA, "-",
    nrow(pilot), "respondents\n")

}  # end RUN_STANDALONE
