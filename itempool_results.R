# =============================================================================
# itempool_results.R
# -----------------------------------------------------------------------------
# Writes every pilot result back onto the item pool as extra columns, so all the
# evidence about an item sits on one row and can be read (and re-sorted) in
# Excel.
#
# REPRODUCIBILITY
#   Nothing here is typed by hand. The source workbook
#   (drugsbeleid_itempool.xlsx) is READ ONLY and never modified; a second file
#   (drugsbeleid_itempool_results.xlsx) is generated from scratch on every knit.
#   Re-running the report with new data therefore refreshes every number and
#   every colour automatically.
#
# COLOURS
#   Written as native Excel *conditional formatting* rules, not baked-in fills,
#   so the gradient recalculates if you sort, filter or edit a value. Three rule
#   directions are used, because "good" is not the same for every column:
#
#     higher_better : red  -> yellow -> green   (e.g. SD: spread is wanted)
#     lower_better  : green -> yellow -> red    (e.g. correlation with another
#                                                item: high = redundant)
#     middle_better : red  -> green  -> red     (e.g. item mean: a mean near
#                                                either end of the scale is a
#                                                floor/ceiling item)
#
# DEPENDENCIES
#   openxlsx (reading, writing, conditional formatting). Sourced by
#   pilot_descriptive_plots.Rmd after all analyses have run.
# =============================================================================

library(openxlsx)


# -----------------------------------------------------------------------------
# normalise_text() / match_pool_rows()
# -----------------------------------------------------------------------------
# The wording in the item pool and the wording exported by Qualtrics are not
# always byte-identical (e.g. "Echte vrije keuzes..." in the pool vs "Echt vrije
# keuzes..." in the survey), so rows are matched on a normalised bag of words
# rather than on exact text or on row position. Position matching would silently
# break the moment a row is inserted or re-sorted in the pool.
# -----------------------------------------------------------------------------
normalise_text <- function(x) {
  nms <- names(x)                                # as.character() drops names
  x <- tolower(as.character(x))
  x <- iconv(x, to = "ASCII//TRANSLIT")          # strip accents
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", trimws(x))
  names(x) <- nms
  x
}

match_pool_rows <- function(pool_text, survey_text, min_similarity = 0.45) {
  pool_norm   <- normalise_text(pool_text)
  survey_norm <- normalise_text(survey_text)

  stopifnot(!is.null(names(survey_norm)))

  vapply(seq_along(pool_norm), function(i) {
    if (is.na(pool_norm[i]) || pool_norm[i] == "") return(NA_character_)
    words_pool <- strsplit(pool_norm[i], " ")[[1]]
    if (!length(words_pool)) return(NA_character_)

    sims <- vapply(seq_along(survey_norm), function(j) {
      words_surv <- strsplit(survey_norm[j], " ")[[1]]
      jaccard <- length(intersect(words_pool, words_surv)) /
                 length(union(words_pool, words_surv))
      # a shared opening phrase is strong evidence, so reward it
      bonus <- if (substr(pool_norm[i], 1, 25) == substr(survey_norm[j], 1, 25)) 0.5 else 0
      jaccard + bonus
    }, numeric(1))

    if (max(sims) < min_similarity) NA_character_ else names(survey_norm)[which.max(sims)]
  }, character(1))
}


# -----------------------------------------------------------------------------
# build_item_results()
# -----------------------------------------------------------------------------
# Collects every per-item statistic the report produced into one tidy data
# frame, one row per survey variable. Everything is taken from objects the
# report has already computed, so the spreadsheet cannot drift from the HTML.
#
# Arguments (all produced earlier in the Rmd):
#   item_meta      : item metadata (wording, direction, reverse-coded flag)
#   raw_items      : matrix of raw answer codes
#   scored_items   : matrix after reverse-coding
#   loadings_mat   : PCA pattern matrix
#   assign_final   : component per item (incl. manual overrides)
#   prim_load      : primary loading per item
#   assigned_ok    : whether the item belongs to a sub-scale
#   msa            : KMO measure of sampling adequacy per item
#   item_rest_all  : item-rest correlation against the whole pool
#   item_stats     : per-component alpha-if-dropped table
#   verdict        : recommendation + reason per item
#   iv_data        : involvement x bimodality cube
#   iv_definition  : which involvement definition to report
#   extreme_lo/hi  : the extreme-mean thresholds used in the report
# -----------------------------------------------------------------------------
build_item_results <- function(item_meta, raw_items, scored_items,
                               loadings_mat, assign_final, prim_load, assigned_ok,
                               msa, item_rest_all, item_stats, verdict,
                               iv_data, iv_definition = "combined",
                               extreme_lo = 2.5, extreme_hi = 5.5) {

  vars <- colnames(raw_items)

  # ---- descriptives -------------------------------------------------------
  res <- data.frame(
    variable      = vars,
    n             = colSums(!is.na(raw_items)),
    mean_raw      = round(colMeans(raw_items, na.rm = TRUE), 2),
    sd_raw        = round(apply(raw_items, 2, sd, na.rm = TRUE), 2),
    stringsAsFactors = FALSE
  )
  res$extreme <- ifelse(res$mean_raw < extreme_lo | res$mean_raw > extreme_hi,
                        "EXTREME", "")

  # ---- PCA: component + loading in one cell (plus a numeric copy so that the
  # loading can carry a colour gradient, which a text cell cannot) -----------
  # The loading reported is the one ON THE COMPONENT THE ITEM IS ASSIGNED TO,
  # not the largest loading in the row. These coincide for every item except a
  # manually forced one, where quoting the largest loading next to the forced
  # component label would misrepresent how well the item fits that sub-scale.
  assigned_loading <- vapply(vars, function(v) {
    k <- assign_final[[v]]
    if (is.na(k)) NA_real_ else loadings_mat[v, k]
  }, numeric(1))

  res$PCA <- ifelse(assigned_ok[vars],
                    sprintf("C%d (%.2f)", assign_final[vars], assigned_loading),
                    "-")
  res$PCA_loading <- round(assigned_loading, 2)

  # ---- scale diagnostics ---------------------------------------------------
  res$reversed      <- ifelse(item_meta[vars, "reverse_coded"] == "yes", "yes", "")
  res$mean_recoded  <- round(colMeans(scored_items, na.rm = TRUE), 2)
  res$MSA           <- round(msa[vars], 2)
  res$item_rest_r   <- round(item_rest_all[vars], 2)
  res$alpha_if_dropped <- item_stats$alpha_if_dropped[match(vars, item_stats$variable)]
  res$alpha_change     <- item_stats$change[match(vars, item_stats$variable)]

  # ---- strongest within-block correlation ---------------------------------
  # Redundancy screen: for each item, the largest absolute correlation with
  # another item in the same block, and which item that is.
  res$strongest_r    <- NA_real_
  res$strongest_with <- NA_character_
  for (blk in unique(item_meta[vars, "block"])) {
    cols <- vars[item_meta[vars, "block"] == blk]
    if (length(cols) < 2) next
    R <- cor(scored_items[, cols], use = "pairwise.complete.obs", method = "spearman")
    diag(R) <- NA
    for (v in cols) {
      j <- which.max(abs(R[v, ]))
      res$strongest_r[res$variable == v]    <- round(R[v, j], 2)
      res$strongest_with[res$variable == v] <- item_meta[colnames(R)[j], "item_text_nl"]
    }
  }

  # ---- involvement x bimodality -------------------------------------------
  # iv_data holds one entry per belief item, in survey order; behaviour items
  # were not part of that analysis and stay NA.
  iv_vars <- grep("^beliefs_[0-9]+$", vars, value = TRUE)
  iv_vars <- iv_vars[order(as.numeric(sub("^beliefs_", "", iv_vars)))]
  pol_lab <- iv_data$polNames

  res$pol_low <- res$pol_high <- res$pol_change <- NA
  res$modes_low <- res$modes_high <- NA
  res$stability_low <- res$stability_high <- NA
  res$stability_flag <- NA_character_

  for (i in seq_along(iv_vars)) {
    if (i > length(iv_data$beliefs)) break
    b <- iv_data$beliefs[[i]]
    cr <- b$crit[[iv_definition]]
    st <- b$states[[iv_definition]]
    if (is.null(cr) || is.null(cr$polLow) || is.na(cr$polLow)) next
    k <- res$variable == iv_vars[i]
    res$pol_low[k]        <- pol_lab[cr$polLow + 1]
    res$pol_high[k]       <- pol_lab[cr$polHigh + 1]
    res$pol_change[k]     <- cr$polHigh - cr$polLow
    res$modes_low[k]      <- st[[cr$loGrp]]$modes
    res$modes_high[k]     <- st[[cr$hiGrp]]$modes
    res$stability_low[k]  <- cr$stabLow
    res$stability_high[k] <- cr$stabHigh
    res$stability_flag[k] <- if (isTRUE(cr$unstable == 1)) "unstable" else "stable"
  }

  # ---- overall recommendation ---------------------------------------------
  res$recommendation <- verdict$recommendation[match(vars, verdict$variable)]
  res$reason         <- trimws(verdict$reason[match(vars, verdict$variable)])

  rownames(res) <- NULL
  res
}


# -----------------------------------------------------------------------------
# strip_dangling_drawing_rels()
# -----------------------------------------------------------------------------
# openxlsx always writes a relationship to ../drawings/drawing1.xml (and a VML
# drawing) into each worksheet's .rels file, even when the sheet contains no
# image or comment - so those targets are missing from the archive. Excel can
# respond with a "we found a problem with some content" repair prompt, and
# strict readers refuse the file outright.
#
# This removes those two dangling relationships and rezips the workbook, which
# leaves a clean, standards-valid .xlsx. Nothing else in the file is touched.
# -----------------------------------------------------------------------------
strip_dangling_drawing_rels <- function(path) {
  tmp <- file.path(tempdir(), paste0("xlsxfix_", as.integer(runif(1, 1, 1e9))))
  dir.create(tmp, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  files <- utils::unzip(path, exdir = tmp)
  rels  <- list.files(file.path(tmp, "xl", "worksheets", "_rels"),
                      full.names = TRUE, pattern = "\\.rels$")
  changed <- FALSE
  for (f in rels) {
    txt <- readLines(f, warn = FALSE)
    new <- gsub("<Relationship[^>]*Target=\"\\.\\./drawings/[^\"]*\"[^>]*/>", "", txt)
    if (!identical(new, txt)) { writeLines(new, f); changed <- TRUE }
  }
  if (!changed) return(invisible(FALSE))

  # `root` makes zip() resolve a RELATIVE zipfile path inside that root, which
  # would silently write the rebuilt archive into the temp folder, so the
  # destination must be absolute.
  out <- normalizePath(path, winslash = "/", mustWork = TRUE)
  all_files <- list.files(tmp, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  # mode = "mirror" keeps the folder structure (xl/worksheets/...); the
  # "cherry-pick" mode would flatten every entry to its basename and produce an
  # unreadable .xlsx.
  zip::zip(zipfile = out, files = all_files, root = tmp, mode = "mirror")
  invisible(TRUE)
}


# -----------------------------------------------------------------------------
# write_itempool_results()
# -----------------------------------------------------------------------------
# Reads the hand-maintained item pool, appends the result columns for the rows
# that correspond to a fielded item, applies the colour rules, and writes a new
# workbook. The source file is never modified.
#
# Colour direction per column is declared once in `colour_spec` below, so
# changing how a column is shaded is a one-line edit.
# -----------------------------------------------------------------------------
write_itempool_results <- function(results, item_meta,
                                   itempool_path = "drugsbeleid_itempool.xlsx",
                                   output_path   = "drugsbeleid_itempool_results.xlsx",
                                   sheet = "Items", scale_min = 1, scale_max = 7) {

  if (!file.exists(itempool_path)) {
    warning("Item pool not found at '", itempool_path, "' - spreadsheet not written.")
    return(invisible(NULL))
  }
  pool <- openxlsx::read.xlsx(itempool_path, sheet = sheet)

  # ---- match pool rows to survey variables --------------------------------
  survey_text <- setNames(item_meta[results$variable, "item_text_nl"], results$variable)
  pool$variable <- match_pool_rows(pool[[1]], survey_text)

  # columns we are about to (re)generate; drop any stale copies from the pool
  # so that re-running never leaves duplicated result columns behind
  result_cols <- setdiff(names(results), "variable")
  pretty <- c(
    n = "n", mean_raw = "Mean (1-7)", sd_raw = "SD", extreme = "Extreme?",
    PCA = "PCA", PCA_loading = "PCA loading", reversed = "Reverse-coded",
    mean_recoded = "Mean (recoded)", MSA = "MSA", item_rest_r = "Item-rest r",
    alpha_if_dropped = "Alpha if dropped", alpha_change = "Alpha change",
    strongest_r = "Strongest r (block)", strongest_with = "Strongest r with",
    pol_low = "Polarisation low inv.", pol_high = "Polarisation high inv.",
    pol_change = "Polarisation change", modes_low = "Modes low inv.",
    modes_high = "Modes high inv.", stability_low = "Stability low (%)",
    stability_high = "Stability high (%)", stability_flag = "Stability flag",
    recommendation = "Recommendation", reason = "Reason"
  )
  pool <- pool[, !(names(pool) %in% c(unname(pretty), "PCA",
                                      "bivariate.cor.>.0.5")), drop = FALSE]

  pool_cols <- setdiff(names(pool), "variable")
  merged <- merge(pool, results, by = "variable", all.x = TRUE, sort = FALSE)
  merged <- merged[order(match(merged[[2]], pool[[2]])), ]   # keep pool row order

  # rename result columns to readable headers, then restore a sensible column
  # order: the pool's own columns first, then the results in the order declared
  # in `pretty` (merge() otherwise returns them alphabetically, which would put
  # "high involvement" before "low involvement").
  present <- names(pretty)[names(pretty) %in% names(merged)]
  names(merged)[match(present, names(merged))] <- unname(pretty[present])
  merged <- merged[, c(pool_cols, unname(pretty[present])), drop = FALSE]

  # ---- build the workbook --------------------------------------------------
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, merged, headerStyle = openxlsx::createStyle(
    textDecoration = "bold", fgFill = "#EEF2F6", border = "TopBottom", wrapText = TRUE))
  openxlsx::freezePane(wb, sheet, firstActiveRow = 2, firstActiveCol = 2)
  openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(merged)), widths = "auto")
  openxlsx::setColWidths(wb, sheet, cols = 1, widths = 60)          # item text
  n_rows <- nrow(merged)

  # ---- colour rules --------------------------------------------------------
  RED <- "#F8696B"; YEL <- "#FFEB84"; GRN <- "#63BE7B"
  # An optional third element gives explicit break points; without it Excel
  # scales the gradient to the observed min/mid/max of the column.
  colour_spec <- list(
    # column                     direction        explicit rule
    list("SD",                   "higher_better"), # spread = discriminates
    list("Mean (1-7)",           "middle_better",  # near an end = floor/ceiling
         c(scale_min, (scale_min + scale_max) / 2, scale_max)),
    list("Mean (recoded)",       "middle_better",
         c(scale_min, (scale_min + scale_max) / 2, scale_max)),
    list("PCA loading",          "higher_better"), # defines a sub-scale
    list("MSA",                  "higher_better"),
    list("Item-rest r",          "higher_better"), # belongs with the others
    list("Alpha if dropped",     "lower_better"),  # high = scale better without it
    list("Alpha change",         "lower_better"),
    # Strongest within-block correlation: HIGH = the item hangs together with
    # its block, LOW = it relates to nothing and is a candidate to drop. Fixed
    # break points 0 / .35 / .70 keep the colours comparable between knits and
    # make any negative correlation (an item running opposite to its own block)
    # clamp to the red end, where it belongs.
    # If you would rather treat this as a redundancy screen -- where a very high
    # correlation is also undesirable -- change "higher_better" to
    # "middle_better" and the rule to c(0, 0.4, 0.8).
    list("Strongest r (block)",  "higher_better", c(0, 0.35, 0.70)),
    list("Stability low (%)",    "higher_better"),
    list("Stability high (%)",   "higher_better"),
    list("Polarisation change",  "magnitude")      # bigger = more polarising
  )
  for (spec in colour_spec) {
    col <- match(spec[[1]], names(merged))
    if (is.na(col)) next
    vals <- suppressWarnings(as.numeric(merged[[col]]))
    if (all(is.na(vals))) next
    style <- switch(spec[[2]],
      higher_better = c(RED, YEL, GRN),
      lower_better  = c(GRN, YEL, RED),
      middle_better = c(RED, GRN, RED),
      magnitude     = c("#FFFFFF", YEL, RED))
    rule <- if (length(spec) >= 3) spec[[3]] else NULL
    openxlsx::conditionalFormatting(wb, sheet, cols = col, rows = 2:(n_rows + 1),
                                    type = "colourScale", style = style, rule = rule)
  }

  # ---- categorical (text) colouring ---------------------------------------
  # NOTE on rule type: "stable" is a substring of "unstable", so a `contains`
  # rule for "stable" would also fire on unstable cells and (having the higher
  # priority) colour them green - the opposite of the truth. Those two use
  # `beginsWith` instead, which cannot collide. The Recommendation labels are
  # not substrings of one another, so `contains` is safe there.
  text_rules <- list(
    list("Recommendation", "KEEP in sub-scale",         "#C6EFCE", "#006100", "contains"),
    list("Recommendation", "KEEP for total score only", "#DDEBF7", "#1F4E79", "contains"),
    list("Recommendation", "REWORD",                    "#FFEB9C", "#9C5700", "contains"),
    list("Recommendation", "DROP",                      "#FFC7CE", "#9C0006", "contains"),
    list("Stability flag", "unstable",                  "#FFC7CE", "#9C0006", "beginsWith"),
    list("Stability flag", "stable",                    "#C6EFCE", "#006100", "beginsWith"),
    list("Extreme?",       "EXTREME",                   "#FFC7CE", "#9C0006", "contains")
  )
  for (tr in text_rules) {
    col <- match(tr[[1]], names(merged))
    if (is.na(col)) next
    openxlsx::conditionalFormatting(
      wb, sheet, cols = col, rows = 2:(n_rows + 1), type = tr[[5]],
      rule = tr[[2]],
      style = openxlsx::createStyle(bgFill = tr[[3]], fontColour = tr[[4]]))
  }

  # ---- a second sheet documenting how to read the colours ------------------
  # per-column wording, falling back to a generic description of the rule type
  legend_notes <- c(
    "SD"                  = "green = wide spread (item discriminates), red = everyone answers alike",
    "Mean (1-7)"          = "green = mid-scale, red = near either end (floor / ceiling item)",
    "Mean (recoded)"      = "green = mid-scale, red = near either end (floor / ceiling item)",
    "PCA loading"         = "green = loads strongly on its sub-scale, red = weak",
    "MSA"                 = "green = suitable for factor analysis, red = below .50",
    "Item-rest r"         = "green = correlates with the rest of the pool, red = stands apart",
    "Alpha if dropped"    = "green = reliability falls without it (item earns its place), red = reliability RISES without it",
    "Alpha change"        = "green = removing the item hurts, red = removing it helps",
    "Strongest r (block)" = "green = hangs together with its block, red = relates to nothing (fixed scale 0 - .70)",
    "Stability low (%)"   = "green = mode count survives heavy jackknifing, red = fragile",
    "Stability high (%)"  = "green = mode count survives heavy jackknifing, red = fragile",
    "Polarisation change" = "white = no change with involvement, red = large change"
  )
  cols_in_spec <- vapply(colour_spec, `[[`, character(1), 1)
  legend <- data.frame(
    Column = cols_in_spec,
    Rule   = vapply(colour_spec, `[[`, character(1), 2),
    `How to read it` = ifelse(
      cols_in_spec %in% names(legend_notes),
      legend_notes[cols_in_spec],
      vapply(colour_spec, function(s) switch(s[[2]],
        higher_better = "green = high (desirable), red = low",
        lower_better  = "green = low (desirable), red = high",
        middle_better = "green = mid-scale, red = near either end",
        magnitude     = "white = no change, red = large change"), character(1))),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  openxlsx::addWorksheet(wb, "Colour legend")
  openxlsx::writeData(wb, "Colour legend", legend,
                      headerStyle = openxlsx::createStyle(textDecoration = "bold"))
  openxlsx::setColWidths(wb, "Colour legend", cols = 1:3, widths = c(24, 16, 62))

  ok <- tryCatch({
    openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
    strip_dangling_drawing_rels(output_path)
    TRUE
  }, error = function(e) {
    warning("Could not write '", output_path, "': ", conditionMessage(e),
            ". Is the file open in Excel?")
    FALSE
  })
  if (ok) message(sprintf("Wrote %s (%d pool rows, %d matched to a fielded item).",
                          output_path, nrow(merged), sum(!is.na(pool$variable))))
  invisible(merged)
}
