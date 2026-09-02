# =============================================================================
# subscales.R
# -----------------------------------------------------------------------------
# The sub-scale solution: which of the 23 Likert items belongs to which
# component, and the scores that follow from it.
#
# It lives here rather than in sections/item_scale.Rmd because three sections
# read its result - the item & sub-scale analysis itself, and both appendices,
# which compare groups on the sub-scales. A second copy of the assignment would
# drift from this one.
#
# The DECISIONS stay at the top: N_COMPONENTS and FORCE_COMPONENT are what a
# reader is most likely to want to change, and everything downstream follows
# them automatically.
#
# Needs `pilot`, `item_meta` and `scored_items` from R/pilot_data.R, plus the
# PCA fitted in the item & sub-scale section.
# =============================================================================

## ---- EDITABLE DECISIONS -----------------------------------------------------
## SCALE_MIN / SCALE_MAX are set in R/pilot_data.R, where they are first needed
## to reverse-score the items.
N_COMPONENTS <- 2            # components retained (justified in section D)
ROTATION     <- "oblimin"    # oblique: sub-scales are expected to correlate
LOAD_MIN     <- 0.40         # minimum primary loading to assign an item
ITEMREST_MIN <- 0.30         # minimum corrected item-total correlation
MSA_MIN      <- 0.50         # minimum KMO sampling adequacy per item
ALPHA_GAIN   <- 0.05         # APQ rule: flag if alpha rises by >= this on drop

## Extreme-response check. The APQ used a 1-5 scale and flagged item means
## < 2.0 or > 4.0 - the outer quarters. Translated proportionally to 1-7:
EXTREME_LO <- SCALE_MIN + 0.25 * (SCALE_MAX - SCALE_MIN)   # 2.5
EXTREME_HI <- SCALE_MIN + 0.75 * (SCALE_MAX - SCALE_MIN)   # 5.5
## -----------------------------------------------------------------------------

# ---- The component solution --------------------------------------------------
# psych is reached through its namespace: the report attaches it late and
# deliberately, and this file is sourced by sections that never want it.
pca_fit      <- psych::principal(scored_items, nfactors = N_COMPONENTS,
                                 rotate = ROTATION)
loadings_mat <- unclass(pca_fit$loadings)

assign_comp <- apply(abs(loadings_mat), 1, which.max)
prim_load   <- apply(abs(loadings_mat), 1, max)

sub_lab <- read.csv(here("subscale_labels.csv"), stringsAsFactors = FALSE)

## ---- MANUAL COMPONENT OVERRIDES (edit here) ---------------------------------
## By default an item is assigned to the component it loads highest on. Use this
## vector to override that on SUBSTANTIVE grounds - the APQ authors likewise
## kept "items that clearly belonged to sub-scales by their meaning".
##
##   "variable" = 1 or 2   -> force the item into that component
##   "variable" = NA       -> force the item out of both (total score only)
##
## Set to  FORCE_COMPONENT <- c()  to use the purely empirical assignment.
## Everything downstream (sub-scale composition, reliability, robustness checks
## and the item verdicts) automatically follows this vector.
FORCE_COMPONENT <- c(
  beliefs_1 = 2   # "Regulering van nu verboden middelen zal de criminaliteit
                  # verminderen" is a prediction about what legalisation would
                  # cause, so it belongs with the consequences sub-scale (C2)
                  # even though it loads highest on C1.
)
## -----------------------------------------------------------------------------

# Start from the empirical assignment, then apply the overrides.
assign_final <- assign_comp
assigned_ok  <- prim_load >= LOAD_MIN          # loading-based membership
is_forced    <- rep(FALSE, length(assign_final))
names(is_forced) <- names(assign_final)

if (length(FORCE_COMPONENT) > 0) {
  fv <- intersect(names(FORCE_COMPONENT), names(assign_final))
  if (length(fv) < length(FORCE_COMPONENT)) {
    warning("FORCE_COMPONENT names not found in the item set: ",
            paste(setdiff(names(FORCE_COMPONENT), names(assign_final)), collapse = ", "))
  }
  for (v in fv) {
    target <- FORCE_COMPONENT[[v]]
    is_forced[v] <- TRUE
    if (is.na(target)) {                 # force out of every sub-scale
      assigned_ok[v] <- FALSE
    } else {                             # force into the named component
      assign_final[v] <- target
      assigned_ok[v]  <- TRUE            # forced items are assigned regardless
    }                                    # of their loading
  }
}

# Items assigned to each component (loading-based, plus any manual overrides)
comp_items <- lapply(1:N_COMPONENTS, function(k)
  names(assign_final)[assign_final == k & assigned_ok])

if (any(is_forced)) {
  knitr::kable(
    data.frame(variable = names(is_forced)[is_forced],
               empirical = paste0("C", assign_comp[is_forced]),
               loading   = round(prim_load[is_forced], 2),
               forced_to = ifelse(is.na(FORCE_COMPONENT[names(is_forced)[is_forced]]),
                                  "general (total only)",
                                  paste0("C", FORCE_COMPONENT[names(is_forced)[is_forced]])),
               item = substr(item_meta[names(is_forced)[is_forced], "item_text_nl"], 1, 58)),
    row.names = FALSE,
    caption = "Manual overrides applied (see FORCE_COMPONENT in the code above)")
}

# Items without a clear primary loading fall into two very different groups, so
# we separate them rather than lumping them together:
#   * "general" items still correlate acceptably with the rest of the pool
#     (item-rest >= ITEMREST_MIN). They measure the general attitude but do not
#     define a sub-scale, and they RAISE total reliability -> keep for the total.
#   * "poor" items barely relate to anything -> candidates to drop or rewrite.
item_rest_all <- sapply(colnames(scored_items), function(v) {
  others <- setdiff(colnames(scored_items), v)
  cor(scored_items[, v], rowMeans(scored_items[, others], na.rm = TRUE),
      use = "pairwise.complete.obs")
})
unassigned   <- names(assign_final)[!assigned_ok]
general_items <- unassigned[item_rest_all[unassigned] >= ITEMREST_MIN]
poor_items    <- unassigned[item_rest_all[unassigned] <  ITEMREST_MIN]
