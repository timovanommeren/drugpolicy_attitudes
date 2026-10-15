# =============================================================================
# item_rest_and_composites.R
# -----------------------------------------------------------------------------
# Two lists over the 66 survey items of the pooled pilots (n = 241):
#   1. item-rest correlation of every non-emotion item against all the others
#   2. each item regressed against two slider composites:
#        illicit = mean of cannabis, psychedelica, MDMA, cocaine, speed, heroine
#        legal   = mean of alcohol, nicotine
#      (painkillers left out of both, as in the methods section)
#
# Item-rest: Spearman correlation between the item and the mean of ALL OTHER
# standardised predictors (beliefs, behaviour, involvement, own use), emotion
# items left out. A respondent's rest score averages only the items they were
# asked, so the other pilot's items (NA) drop out automatically.
#
# Regressions are one model per item: composite ~ item (+ pilot dummy when the
# item was asked in both pilots), on the UNSCORED item so b's sign follows the
# wording. All 66 items cannot go in one model: no
# respondent answered both questionnaires, so pilot-1-only and pilot-2-only
# items never co-occur and complete cases would be zero.
# =============================================================================

library(here)

d  <- readRDS(here("Data", "pilots_analysis.rds"))
cb <- read.csv(here("methods_results_pilots", "data", "codebook.csv"))

blocks <- list(
  beliefs     = grep("^beliefs_.*_scored$", names(d), value = TRUE),
  behaviour   = grep("^gedrag_.*_scored$", names(d), value = TRUE),
  emotions    = grep("^emo_.*_(boos|bang_bezorgd|hoop|blij)$", names(d), value = TRUE),
  involvement = paste0("betrokkenheid_", 1:3),
  own_use     = grep("^gebruik_", names(d), value = TRUE)
)
items <- stack(blocks) |> setNames(c("item", "block"))
items$wording <- cb$label[match(sub("_scored$", "", items$item), cb$variable)]
items$asked   <- with(d, sapply(items$item, \(v) paste(sort(unique(pilot[!is.na(d[[v]])])), collapse = "+")))

# ---- 1. Item-rest ------------------------------------------------------------
pool <- setdiff(items$item, blocks$emotions)
z    <- scale(d[pool])
item_rest <- data.frame(item = pool, r_rest = sapply(pool, \(v)
  cor(z[, v], rowMeans(z[, setdiff(pool, v)], na.rm = TRUE),
      method = "spearman", use = "complete.obs")))
list1 <- merge(items, item_rest)[, c("block", "item", "asked", "r_rest", "wording")]
list1 <- list1[order(-list1$r_rest), ]

# ---- 2. Regressions on the composites ----------------------------------------
d$illicit <- rowMeans(d[paste0("beleid_", c("cannabis", "psychedelica", "mdma", "cocaine", "speed", "heroine"))], na.rm = TRUE)
d$legal   <- rowMeans(d[paste0("beleid_", c("alcohol", "nicotine"))], na.rm = TRUE)

# Fitted on the UNSCORED item, so the sign of b follows the wording as asked
# (item-rest above stays on the scored items). p is unaffected by the flip.
fit_item <- \(y, v) {
  x <- sub("_scored$", "", v)
  f <- if (grepl("\\+", items$asked[items$item == v])) reformulate(c(x, "factor(pilot)"), y) else reformulate(x, y)
  m <- lm(f, d)
  data.frame(item = v, outcome = y, n = nobs(m), b = coef(m)[[x]],
             p = summary(m)$coefficients[x, "Pr(>|t|)"])
}
reg <- do.call(rbind, lapply(c("illicit", "legal"), \(y) do.call(rbind, lapply(items$item, \(v) fit_item(y, v)))))
reg$p_bh <- ave(reg$p, reg$outcome, FUN = \(p) p.adjust(p, "BH"))

wide  <- reshape(reg, idvar = "item", timevar = "outcome", direction = "wide")
list2 <- merge(items, wide)[, c("block", "item", "asked",
                                "b.illicit", "p.illicit", "p_bh.illicit",
                                "b.legal", "p.legal", "p_bh.legal", "n.illicit", "wording")]
list2 <- list2[order(list2$block, list2$p.illicit), ]

# ---- Output ------------------------------------------------------------------
dir.create(here("out"), showWarnings = FALSE)
write.csv(list1, here("out", "item_rest.csv"), row.names = FALSE)
write.csv(list2, here("out", "item_composite_regressions.csv"), row.names = FALSE)
