# =============================================================================
# PCA.R  (soft-launch copy of old/PCA.R; only the Substance use and Policy
#         preference blocks are taken from the data layer)
# -----------------------------------------------------------------------------
# A principal component analysis PER BLOCK of the survey, as a complement to
# the within-block correlation matrices on the Analyses tab of
# pilot_descriptive_plots.Rmd (chunk `analysis-correlations`).
#
# The correlation screen answers "which PAIRS of items are near-duplicates?".
# It cannot answer "does this block have a STRUCTURE?" - a block can contain no
# pair above |r| = 0.5 and still be two clean dimensions, or be one dimension
# with a tail of weakly related items. This file decomposes exactly the same
# Spearman matrix the screen plots, so the two figures read as one argument
# rather than two analyses.
#
# NOT THE SAME ANALYSIS AS R/subscales.R. That file POOLS the 19 belief and 4
# behaviour items into a single 23-item, 2-component oblimin solution, and names
# those two components in subscale_labels.csv; the appendices score groups on
# it, and R/itempool_export.R reports it per item. The components below are
# estimated WITHIN one block at a time; C1 here is not the C1 there, and the two
# numberings must never be read as interchangeable. This is a check on the
# report's blocks, not a replacement for the pooled sub-scales.
#
# SAMPLE SIZE. The Beliefs block is 19 items at about 6 respondents per item,
# which is thin for a stable multi-component solution; blocks under
# MIN_ITEMS_PCA items are too short for a component structure to be meaningful
# at all and get a reduced report. Both caveats are printed, not implied.
#
# TWO FRONT-ENDS, ONE ANALYSIS
#   pca_block() computes one block and returns the numbers. Neither prints.
#   - Rscript PCA.R      runs every block and cat()s the console report,
#                        then writes Data/pca_loadings.csv and pca_blocks.pdf.
#   - the report         sources this file (the guard below keeps the analysis
#                        from running on import) and renders the same results
#                        with knitr::kable() on its Analyses tab.
#   - source("PCA.R")    defines everything, runs nothing.
#   NOTE: RStudio's "Source" button uses source(), so it will define everything
#   and run nothing. Use Run All (Ctrl+Alt+R), or set RUN_STANDALONE <- TRUE.
#
# Tested in tests/testthat/test-pca.R.
#
# The item wording lookup below overlaps with describe_node() in
# network_analysis.R. They are deliberately not merged yet: describe_node() is
# load-bearing for a working analysis and that merge deserves its own pass.
# =============================================================================


# -----------------------------------------------------------------------------
# Is this file being RUN, or merely LOADED?
# -----------------------------------------------------------------------------
# R's equivalent of Python's `if __name__ == "__main__"`. sys.nframe() is 0 only
# at top level, which is true both for Rscript and for running lines in the
# console, and false as soon as something source()s this file - including the
# report. The knitr test is belt-and-braces, covering a knit that reaches this
# file by some other route.
# -----------------------------------------------------------------------------
RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))


# =============================================================================
# DEFINITIONS  --  cheap, and always run, so the report can source this file
# =============================================================================

# select_items(), cap_text(), write_pdf(), and ggplot2
source(here::here("R", "survey_plot_functions.R"))
# SUBSTANCE_LABELS: readable substance names in survey order
source(here::here("R", "substance_appendix.R"))

# psych is called through its namespace rather than attached: it masks several
# common names, and the report deliberately delays library(psych) until its
# scale-setup chunk. Prefixing here means this file can be sourced from the
# report's setup chunk without disturbing that ordering.

# The cleaned dataset written by pilot_descriptive_plots.Rmd, so none of the
# cleaning is repeated here: one row per analysed respondent, every variable
# typed, and the Likert items already reverse-scored.
if (!exists("pilot")) {
  pilot <- readRDS(here::here("Data", "pilot_analysis.rds"))
}


# -----------------------------------------------------------------------------
# EDITABLE DECISIONS
# -----------------------------------------------------------------------------
METHOD        <- "spearman"  # the matrix the correlation screen plots
ROTATION      <- "oblimin"   # oblique: sub-scales are expected to correlate
LOAD_MIN      <- 0.40        # minimum |loading| to call an item a member
MIN_ITEMS_PCA <- 5           # below this: reduced report, no rotation
MODAL_MAX     <- 0.95        # flag an item if one answer holds this share
N_ITER_PA     <- 100         # parallel-analysis iterations
TEXT_CAP      <- 46          # characters of wording on an axis
SEED          <- 2026        # parallel analysis simulates data; fix its seed

# Override the retention rule for a named block, e.g. c(Beliefs = 3). The
# empirical rule (parallel analysis) applies to every block not named here.
# Mirrors FORCE_COMPONENT in R/subscales.R.
FORCE_K <- c()
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# Item wording
# -----------------------------------------------------------------------------
# Read from row 2 of the LABELS export, the same way the report's `import`
# chunk does it. item_metadata.csv is not enough on its own: it covers only the
# 23 Likert items, so the involvement sliders would have no wording at all.
#
# Guarded by exists(): when the report sources this file its own `wording`
# vector is already in scope and must win, rather than a second copy being read
# off disk that can drift from it.
# -----------------------------------------------------------------------------
if (!exists("wording")) {
  wording_row <- readr::read_csv(
    here::here("Data", "pilot_convience", "Attitudeonderzoek_2026_labels.csv"), n_max = 1,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
  wording <- as.character(unlist(wording_row[1, ]))
  names(wording) <- names(wording_row)

  # The policy sliders were renamed beleid_voorkeur_<n> -> beleid_<substance>
  # when `pilot` was built, so alias the wording onto the new names exactly as
  # the report does; and the substance-use items get the readable substance
  # name, since their raw wording is one shared stem for all nine.
  slider_export <- select_items("beleid_voorkeur", names(wording))
  if (length(slider_export) == length(SUBSTANCE_LABELS)) {
    wording[paste0("beleid_", names(SUBSTANCE_LABELS))] <- wording[slider_export]
  }
  wording[paste0("beleid_", names(SUBSTANCE_LABELS))] <-
    paste("Beleidsvoorkeur:", SUBSTANCE_LABELS)
  wording[paste0("gebruik_", names(SUBSTANCE_LABELS))] <-
    paste("Gebruik:", SUBSTANCE_LABELS)
}


# -----------------------------------------------------------------------------
# The blocks
# -----------------------------------------------------------------------------
# The five blocks, in survey order. BLOCK_NAMES is the single source of the
# labels: the report's `analysis-correlations` chunk builds its own list
# against this vector, so a section here and a matrix there cannot drift apart.
#
# Their COLUMNS deliberately differ from the correlation screen's. Beliefs and
# Behaviour use the _scored copies (negatively worded items reversed, so high =
# more pro-liberalisation on every item): without that, the SIGN of a loading
# would record how an item happened to be worded rather than what respondents
# think, and the first component would split into a wording artefact instead of
# a dimension. Substance use takes the gebruik_* columns rather than the raw
# items. Those columns used to merge "nooit" with "niet in het laatste jaar";
# they keep all four levels now, so they differ from the raw items only by
# their 0 base and the never-to-past step counts like every other step.
# -----------------------------------------------------------------------------
BLOCK_NAMES <- c("Beliefs", "Behaviour", "Substance use",
                 "Policy preference", "Involvement")

# scored_copies() rather than paste0(): an empty block must stay empty. See its
# definition in R/survey_plot_functions.R - the pooled dataset has no behaviour
# items, and paste0 would turn that into a column called "_scored".
BLOCKS <- setNames(
  list(
    scored_copies(select_items("beliefs", names(pilot))),
    scored_copies(select_items("gedrag_beleid", names(pilot))),
    # the soft launch asks own use per substance GROUP (four items), so the
    # block is the data layer's own columns rather than one per substance
    subst_cols,
    unname(POLICY_COLUMNS),
    select_items("betrokkenheid", names(pilot))
  ),
  BLOCK_NAMES
)

# ONLY THE COLUMNS EVERY RESPONDENT ANSWERED. psych::principal() and
# fa.parallel() both refuse a correlation matrix containing NA - "missing values
# (NAs) in the correlation matrix do not allow me to continue" - and in the
# pooled dataset a pilot-1-only item crossed with a pilot-2-only item has ZERO
# overlapping observations, so its cell is exactly that. The correlation screen
# on the same blocks does include them, because it can draw an NA cell.
#
# ANALYSIS_COLUMNS is names(pilot) in both single-pilot layers, so nothing
# changes for them.
BLOCKS <- lapply(BLOCKS, intersect, ANALYSIS_COLUMNS)
stopifnot(all(unlist(BLOCKS) %in% names(pilot)))

# WHICH BLOCKS A COMPONENT SOLUTION CAN BE FITTED TO. The pooled dataset
# (R/joined_data.R) carries only the questions both pilots asked, and the
# behaviour block survived none of them - all four of pilot 1's items were
# replaced by three new ones - so `Behaviour` is empty there. A one-item block
# is excluded for the same reason: a component needs at least a pair.
#
# BLOCKS and BLOCK_NAMES themselves are left whole. sections/correlations.Rmd
# builds its own list of blocks and names it with BLOCK_NAMES, so shortening
# that vector here silently misnames the correlation matrices instead - which
# is what it did, one section away.
BLOCKS_FITTED <- Filter(function(cols) length(cols) >= 2L, BLOCKS)
stopifnot(length(BLOCKS_FITTED) > 0)


# -----------------------------------------------------------------------------
# pca_block()
# -----------------------------------------------------------------------------
# One block: decide how many components it supports, fit them, and return the
# numbers. It prints nothing and writes nothing, so the console script and the
# report can render the same result in their own ways.
#
# set.seed() lives here rather than around the loop: parallel analysis
# simulates data, so a block's retention count must not depend on how many
# blocks happened to be fitted before it.
# -----------------------------------------------------------------------------
pca_block <- function(cols, block_name, pilot) {
  set.seed(SEED)
  x <- as.matrix(pilot[cols])

  # An item with NO variance at all has no correlations either: its row and
  # column of R come back NA, and eigen() then refuses the entire matrix rather
  # than just that item. Such an item cannot load on any component, so it is
  # dropped here instead of taking the whole block down with it. In the second
  # pilot `gebruik_heroine` is exactly this - no one in the Prolific sample
  # reported it.
  #
  # This is the extreme end of the near-constant problem handled further down:
  # items that do vary, however slightly, are kept and reported via modal_share.
  constant <- vapply(seq_len(ncol(x)), function(j) {
    v <- x[, j][!is.na(x[, j])]
    length(v) == 0L || stats::var(v) == 0
  }, logical(1))
  if (any(constant)) {
    message(sprintf("%s: dropped %d item(s) with no variance in this sample: %s",
                    block_name, sum(constant), paste(cols[constant], collapse = ", ")))
    x    <- x[, !constant, drop = FALSE]
    cols <- cols[!constant]
  }

  k_items <- ncol(x)

  # The correlation matrix, from the SAME call the correlation screen makes -
  # not a re-derivation. Everything downstream (principal, KMO, Bartlett) reads
  # a correlation matrix, so this is the only place the data enter the model.
  R <- cor(x, use = "pairwise.complete.obs", method = METHOD)

  # Parallel analysis is the exception: it needs raw data, not a matrix, and
  # psych::fa.parallel() has no method = "spearman". Spearman IS Pearson on the
  # ranks, so ranking first gives it the same matrix rather than silently
  # switching the whole retention decision to Pearson. na.last = "keep"
  # matters: rank()'s default would hand the "Geen mening" cells a real rank.
  # The equivalence is asserted in tests/testthat/test-pca.R.
  complete <- complete.cases(x)
  ranked   <- apply(x[complete, , drop = FALSE], 2, rank, na.last = "keep")

  n_obs  <- sum(complete)
  eig    <- eigen(R, only.values = TRUE)$values
  var_pc <- eig / k_items * 100          # % of total variance per component

  # Near-constant items. The report's Analyses tab lists near-zero variance as
  # one of the things that biases a network, and it breaks a PCA for the same
  # reason: an item almost everyone answers identically has nothing left to
  # covary with, so it cannot load anywhere and it drags the block's KMO down.
  # It is also what makes fa.parallel's resampling warn about a zero standard
  # deviation - a resample can easily draw only the modal answer - which is why
  # that call is wrapped below rather than left to emit dozens of warnings.
  modal_share <- apply(x, 2, function(v) {
    v <- v[!is.na(v)]
    max(table(v)) / length(v)
  })

  # ---- how many components? --------------------------------------------------
  # Thin blocks are not asked the question at all: with 3 or 4 items there is
  # not enough covariance structure for a second component to mean anything,
  # and rotation is undefined for a single component.
  thin <- k_items < MIN_ITEMS_PCA
  if (thin) {
    k_pa <- NA_integer_
    k    <- 1L
  } else {
    # fa.parallel() cat()s its own one-line verdict even with plot = FALSE;
    # swallowed here so the caller is the single reporter of it.
    invisible(capture.output(suppressWarnings(
      pa <- psych::fa.parallel(ranked, fa = "pc", n.iter = N_ITER_PA,
                               plot = FALSE)
    )))
    k_pa <- pa$ncomp
    # never extract more components than the block can support
    k <- max(1L, min(as.integer(k_pa), k_items - 1L))
  }
  if (block_name %in% names(FORCE_K)) k <- as.integer(FORCE_K[[block_name]])

  # ---- fit -------------------------------------------------------------------
  rotation <- if (k == 1) "none" else ROTATION
  fit <- psych::principal(R, nfactors = k, rotate = rotation, n.obs = n_obs)

  loads <- unclass(fit$loadings)
  colnames(loads) <- paste0("C", seq_len(ncol(loads)))
  primary   <- apply(abs(loads), 1, which.max)
  prim_load <- apply(abs(loads), 1, max)
  assigned  <- prim_load >= LOAD_MIN

  # `wording` is keyed by the RAW variable name, so the _scored suffix has to
  # come off before the lookup - reverse-scoring does not change the question.
  text_full <- sub("^.*? - ", "",
                   gsub("[\r\n]+", " ", wording[sub("_scored$", "", cols)]))
  text_full[is.na(text_full)] <- cols[is.na(text_full)]

  # Two shapes of the same result. The WIDE table is what reads well in a
  # console and in a knitr::kable(), one row per item; but its columns depend
  # on how many components that block retained, so blocks cannot be stacked in
  # that shape. The csv is therefore built LONG, which stacks cleanly and is
  # what any downstream filtering or joining wants anyway.
  wide <- data.frame(
    block     = block_name,
    number    = seq_along(cols),
    variable  = cols,
    wording   = text_full,
    round(as.data.frame(loads), 3),
    primary   = ifelse(assigned, paste0("C", primary), "-"),
    prim_load = round(prim_load, 3),
    row.names = NULL, stringsAsFactors = FALSE, check.names = FALSE
  )

  long <- data.frame(
    block     = block_name,
    number    = rep(seq_along(cols), times = ncol(loads)),
    variable  = rep(cols, times = ncol(loads)),
    wording   = rep(text_full, times = ncol(loads)),
    component = rep(colnames(loads), each = length(cols)),
    loading   = round(as.vector(loads), 3),
    primary   = rep(ifelse(assigned, paste0("C", primary), "-"),
                    times = ncol(loads)),
    prim_load = rep(round(prim_load, 3), times = ncol(loads)),
    row.names = NULL, stringsAsFactors = FALSE
  )

  # Reliability of each retained component, on the items assigned to it. Alpha
  # only: omega on a handful of items at this n is not stable enough to report.
  # suppressMessages as well as suppressWarnings - on the 0-100 sliders alpha()
  # advises increasing the number of categories, which is about its frequency
  # table, not about the coefficient being reported.
  alphas <- vapply(seq_len(k), function(ci) {
    members <- cols[assigned & primary == ci]
    if (thin || length(members) < 3) return(NA_real_)
    a <- suppressMessages(suppressWarnings(
      psych::alpha(pilot[complete, members], warnings = FALSE)))
    a$total$raw_alpha
  }, numeric(1))
  n_members <- vapply(seq_len(k),
                      function(ci) sum(assigned & primary == ci), integer(1))

  # ---- figures ---------------------------------------------------------------
  # Scree: observed eigenvalues against the flat "one component per item" line.
  scree_df <- data.frame(component = seq_along(eig), eigenvalue = eig)
  scree <- ggplot(scree_df, aes(x = component, y = eigenvalue)) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
    geom_line(colour = "grey30") +
    geom_point(size = 1.8,
               colour = ifelse(scree_df$component <= k, "#B2182B", "grey45")) +
    scale_x_continuous(breaks = seq_along(eig)) +
    labs(title = paste0(block_name, ": scree"), x = "component",
         y = "eigenvalue") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank())

  # Loading heatmap, in the same visual grammar as the correlation matrices:
  # item wording down the rows, the same blue-white-red diverging scale on a
  # fixed [-1, 1], and a black outline on the cells that clear the membership
  # threshold. Read side by side, a strongly correlated pair in the matrix
  # should be a pair of cells in the same column here.
  tiles <- expand.grid(variable = cols, component = colnames(loads),
                       stringsAsFactors = FALSE)
  tiles$loading <- as.vector(loads)
  tiles$flag    <- abs(tiles$loading) >= LOAD_MIN
  # Wrapped on the axis below rather than truncated here: several items share
  # an opening clause, and a cut-off label makes them indistinguishable.
  row_labels    <- paste0(seq_along(cols), ". ", text_full)
  tiles$row_lab <- factor(row_labels[match(tiles$variable, cols)],
                          levels = row_labels)

  loadings_plot <- ggplot(tiles, aes(x = component, y = row_lab,
                                     fill = loading)) +
    geom_tile(colour = "white") +
    geom_tile(data = tiles[tiles$flag, ], colour = "black", fill = NA) +
    geom_text(aes(label = sub("^0", "", sprintf("%.2f", loading))),
              size = if (k_items > 12) 2.1 else 2.8, colour = "grey15") +
    scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                         midpoint = 0, limits = c(-1, 1), name = "loading") +
    scale_y_discrete(limits = rev(row_labels),
                     labels = scales::label_wrap(TEXT_CAP)) +
    labs(title = paste0(block_name, ": ", rotation, " loadings"),
         subtitle = paste0(k_items, " items, ", k, " component",
                           if (k != 1) "s", "; outlined = |loading| >= ",
                           LOAD_MIN),
         x = NULL, y = NULL) +
    theme_minimal(base_size = 9) +
    theme(axis.text.x = element_text(size = 8, colour = "grey15"),
          axis.text.y = element_text(size = 7.5, colour = "grey15", hjust = 1),
          panel.grid = element_blank())

  list(
    block     = block_name,
    thin      = thin,
    rotation  = rotation,
    n_obs     = n_obs,
    eig       = eig,
    var_pc    = var_pc,
    loadings  = loads,
    table     = wide,
    long      = long,
    alphas    = alphas,
    n_members = n_members,
    kmo       = psych::KMO(R),
    bartlett  = psych::cortest.bartlett(R, n = n_obs),
    near_constant = modal_share >= MODAL_MAX,
    modal_share   = modal_share,
    r_scores  = if (k > 1) fit$r.scores else NULL,
    scree     = scree,
    loadings_plot = loadings_plot,
    retention = data.frame(
      Block      = block_name,
      Items      = k_items,
      n          = n_obs,
      `n/item`   = round(n_obs / k_items, 1),
      `Parallel` = if (thin) "-" else as.character(k_pa),
      `Kaiser`   = sum(eig > 1),
      `PC1 var%` = round(var_pc[1], 1),
      Retained   = k,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  )
}


# =============================================================================
# STANDALONE RUN  --  only when this file is being run, not when it is loaded
# =============================================================================
if (RUN_STANDALONE) {

# BLOCKS_FITTED rather than BLOCKS: a block with fewer than two items has no
# component solution, and in the pooled dataset `Behaviour` has none at all.
pca_results <- lapply(names(BLOCKS_FITTED),
                      function(b) pca_block(BLOCKS_FITTED[[b]], b, pilot))
names(pca_results) <- names(BLOCKS_FITTED)

cat("\n================ PER-BLOCK PCA ================\n")
cat("n =", nrow(pilot), "respondents;", METHOD, "correlations;",
    "loadings >=", LOAD_MIN, "count as membership\n")

for (result in pca_results) {
  cols    <- result$table$variable
  k_items <- nrow(result$table)
  k       <- result$retention$Retained

  cat("\n\n---- ", result$block, " (", k_items, " items, ", result$n_obs,
      " complete cases) ----\n", sep = "")
  if (result$thin) {
    cat("REDUCED REPORT: fewer than ", MIN_ITEMS_PCA, " items. One component,",
        " no rotation, no per-component reliability - a block this short\n",
        "cannot support a component structure, and its KMO is near meaningless.",
        "\n", sep = "")
  }
  if (result$n_obs / k_items < 10) {
    cat("CAUTION: ", round(result$n_obs / k_items, 1), " respondents per item.",
        " Treat the solution as provisional.\n", sep = "")
  }
  if (result$n_obs < nrow(pilot)) {
    cat("NOTE: the correlation matrix is pairwise (all ", nrow(pilot),
        " respondents); parallel analysis and reliability use the ",
        result$n_obs, " complete cases.\n", sep = "")
  }
  if (any(result$near_constant)) {
    cat("NEAR-CONSTANT: ",
        paste0(cols[result$near_constant], " (",
               round(100 * result$modal_share[result$near_constant]),
               "% give one answer)", collapse = ", "),
        ".\n  Too little variance to load on anything; consider dropping ",
        "before reading the solution.\n", sep = "")
  }

  cat("KMO = ", round(result$kmo$MSA, 2),
      " (lowest item: ", names(which.min(result$kmo$MSAi)), " = ",
      round(min(result$kmo$MSAi), 2), ")",
      if (result$kmo$MSA < 0.50) "  <- below 0.50, barely factorable" else "",
      ";  Bartlett p = ", format.pval(result$bartlett$p.value, eps = .001),
      "\n", sep = "")
  cat("retained ", k, " component", if (k != 1) "s", " (", result$rotation,
      " rotation), ", round(sum(result$var_pc[seq_len(k)]), 1),
      "% of variance\n", sep = "")

  tbl <- result$table[order(result$table$primary, -result$table$prim_load), ]
  tbl$wording <- cap_text(tbl$wording, 52)
  old_width <- options(width = 140)   # or the wording column wraps onto itself
  print(tbl[, setdiff(names(tbl), c("block", "prim_load"))], row.names = FALSE)
  options(old_width)

  if (!result$thin) {
    for (ci in seq_len(k)) {
      if (is.na(result$alphas[ci])) {
        cat("C", ci, ": ", result$n_members[ci],
            " item(s) - too few for alpha\n", sep = "")
      } else {
        cat("C", ci, ": ", result$n_members[ci], " items, alpha = ",
            round(result$alphas[ci], 2), "\n", sep = "")
      }
    }
    if (k > 1) {
      cat("component intercorrelations:\n")
      print(round(result$r_scores, 2))
    }
  }
}

retention <- do.call(rbind, lapply(pca_results, `[[`, "retention"))
rownames(retention) <- NULL
cat("\n\n================ RETENTION SUMMARY ================\n")
print(retention, row.names = FALSE)
cat("\n'Parallel' = components suggested by parallel analysis (Horn, 1965);",
    "\n'Kaiser' = eigenvalues > 1, which is known to over-extract;",
    "\n'Retained' = what was actually fitted (see FORCE_K to override).\n")

loadings_all <- do.call(rbind, lapply(pca_results, `[[`, "long"))
rownames(loadings_all) <- NULL
readr::write_csv(loadings_all, here::here("Data", "pca_loadings.csv"))
cat("\nwrote Data/pca_loadings.csv\n")

pdf_ok <- write_pdf(here::here("Data", "pca_blocks.pdf"), {
  for (result in pca_results) {
    print(result$scree)
    print(result$loadings_plot)
  }
}, width = 9.5, height = 6.2)
if (pdf_ok) cat("wrote Data/pca_blocks.pdf:", 2 * length(pca_results), "pages\n")

}  # end RUN_STANDALONE
