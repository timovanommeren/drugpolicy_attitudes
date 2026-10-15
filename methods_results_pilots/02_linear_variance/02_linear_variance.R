# =============================================================================
# 02_linear_variance -- how much of the slider the blocks explain.
#
#   Figure 2.1  fig_2_1_r2_by_block.png       adjusted and cross-validated R2
#   Figure 2.2  fig_2_2_observed_fitted.png   observed against fitted values
#   Figure 2.3  fig_2_3_use_linearity.png     is the own-use ladder linear in y
#   Table  2.1  tab_2_1_ols_coefficients.csv  every coefficient, ordered by |t|
# =============================================================================
SECTION <- "02_linear_variance"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

# =============================================================================
# Figure 2.1. Adjusted and cross-validated R2
# =============================================================================
r2 <- do.call(rbind, lapply(SUBS, function(s) do.call(rbind, lapply(BLOCK_LEVELS,
  function(b) do.call(rbind, lapply(model_units(s, b), function(u) {
    fit <- lm(unit_formula(u), u$frame)
    # Leave-one-out cross-validation, which for a linear model is exact and
    # costs nothing: the deleted residual is e_i / (1 - h_i).
    h <- lm.influence(fit)$hat
    tss <- sum((u$frame$y - mean(u$frame$y))^2)
    data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
               block = factor(u$label, levels = UNIT_LEVELS),
               adjusted = summary(fit)$adj.r.squared,
               cross_validated = 1 - sum((residuals(fit) / (1 - h))^2) / tss,
               k = length(u$items), n = nrow(u$frame))
  }))))))
r2_long <- rbind(data.frame(r2[c("substance", "block", "k", "n")], what = "adjusted",
                            value = r2$adjusted),
                 data.frame(r2[c("substance", "block", "k", "n")],
                            what = "cross-validated", value = r2$cross_validated))
r2_long$what <- factor(r2_long$what, levels = c("adjusted", "cross-validated"))

f21 <- ggplot(r2_long, aes(value, block, colour = block, shape = what)) +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_line(aes(group = interaction(substance, block)), colour = "grey78",
            linewidth = 0.4) +
  geom_point(size = 1.9) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = UNIT_COLOURS, guide = "none") +
  scale_shape_manual(values = c(adjusted = 16, `cross-validated` = 1), name = NULL) +
  scale_y_discrete(limits = rev(UNIT_LEVELS)) +
  labs(x = "share of the variance of the slider explained", y = NULL,
       title = "Figure 2.1. Explained variance per block, in sample and out of sample",
       caption = paste(
         "Filled marks: the adjusted R-squared of the least-squares model y ~ pilot2 +",
         "items of the block, fitted on the respondents with complete data on that block.",
         "Open marks: the R-squared of the same model under leave-one-out",
         "cross-validation, computed as 1 - RSS/TSS over the deleted residuals, which for",
         "a linear model are exact; it can and does fall below zero when the model",
         "predicts worse than the mean. The grey segment joins the two values of one model",
         "and its length is the optimism of the in-sample figure. The all-together model",
         "carries all 66 items on about 240 respondents, which is where the two diverge",
         "most. The behaviour block appears as two rows because no behaviour item was",
         "asked in both pilots: a pooled model would represent the block by two disjoint",
         "item sets, each zero outside its own pilot, joined by the pilot dummy, and the",
         "item coefficients would then absorb the between-pilot difference in the slider.",
         "That pooled fit reaches an adjusted R-squared of 0.42 for MDMA against 0.25 and",
         "0.11 in the two pilots taken separately, so the block is fitted within pilot,",
         "on that pilot's own items and without the dummy, throughout this report.")) +
  policy_theme + theme(legend.position = "top")
png_wrap("fig_2_1_r2_by_block.png", f21, 10, 7.5)

cat("\n=== Figure 2.1, all-together model ===\n")
print(subset(r2, block == "all together")[c("substance", "adjusted", "cross_validated",
                                            "k", "n")], row.names = FALSE, digits = 2)

# =============================================================================
# Figure 2.2. Observed against fitted values
# =============================================================================
of <- do.call(rbind, lapply(SUBS, function(s) {
  m <- MODELS[[s]][["all together"]]
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
             y = m$frame$y, fit = fitted(m$full))
}))

f22 <- ggplot(of, aes(fit, y)) +
  geom_abline(slope = 1, colour = "grey70", linewidth = 0.35) +
  geom_hline(yintercept = c(0, 100), colour = "grey88", linewidth = 0.3) +
  geom_vline(xintercept = c(0, 100), colour = "grey88", linewidth = 0.3) +
  geom_point(colour = DARK, size = 0.7, alpha = 0.45) +
  facet_wrap(~ substance, nrow = 3) +
  scale_x_continuous(breaks = seq(0, 100, 50)) +
  scale_y_continuous(breaks = seq(0, 100, 50)) +
  labs(x = "fitted value, in points of the slider", y = "answer, in points of the slider",
       title = "Figure 2.2. Observed against fitted values, all 66 items",
       caption = paste(
         "One point per respondent per slider; the diagonal is a perfect fit. In-sample",
         "fitted values of the model y ~ pilot2 + all 66 items. The axes are not cut at 0",
         "or at 100, so fitted values outside the range the slider can take are visible",
         "rather than clipped. Horizontal rows of points on the lines at 0 and at 100 are",
         "the floor and ceiling masses of the answers; vertical spread at a given fitted",
         "value is what the model does not explain.")) +
  policy_theme
png_wrap("fig_2_2_observed_fitted.png", f22, 9.5, 8)

# =============================================================================
# Figure 2.3. Is the own-use ladder linear in the slider?
# =============================================================================
# The own-use items enter the models as a numeric 1-4 frequency ladder, which
# assumes equal steps between adjacent levels. This is the check: the saturated
# group means against the straight line the numeric coding imposes.
use_lin <- do.call(rbind, lapply(SUBS, function(s) {
  j <- grep(paste0("^gebruik_", s), BLOCKS[["own use"]], value = TRUE)[1]
  if (is.na(j)) return(NULL)
  d <- data.frame(x = pilot[[j]], y = pilot[[POLICY[[s]]]])
  d <- d[complete.cases(d), ]
  fit <- lm(y ~ x, d)
  ag <- aggregate(y ~ x, d, function(v) c(m = mean(v), se = sd(v) / sqrt(length(v)),
                                          n = length(v)))
  out <- data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER), item = j,
                    x = ag$x, m = ag$y[, "m"], se = ag$y[, "se"], n = ag$y[, "n"],
                    line = predict(fit, data.frame(x = ag$x)))
  out$p_curvature <- anova(fit, lm(y ~ factor(x), d))$`Pr(>F)`[2]
  out
}))
use_lin$note <- sprintf("p = %.3f", use_lin$p_curvature)

f23 <- ggplot(use_lin, aes(x, m)) +
  geom_line(aes(y = line), colour = WARM, linewidth = 0.6) +
  geom_errorbar(aes(ymin = m - 1.96 * se, ymax = m + 1.96 * se), width = 0,
                colour = "grey65", linewidth = 0.45) +
  geom_point(colour = DARK, size = 1.8) +
  geom_text(aes(label = n), vjust = -1.6, size = 2, colour = "grey55") +
  geom_text(data = unique(use_lin[c("substance", "note")]), inherit.aes = FALSE,
            aes(x = Inf, y = -Inf, label = note), hjust = 1.15, vjust = -0.8,
            size = 2.4, colour = "grey40") +
  facet_wrap(~ substance, nrow = 3) +
  scale_x_continuous(breaks = 1:4, labels = c("never", "once", "sometimes", "often")) +
  labs(x = "own use of that substance", y = "mean position on that substance's slider",
       title = "Figure 2.3. Does the own-use ladder enter the model linearly?",
       caption = paste(
         "Points: the mean policy slider position of the respondents at each level of the",
         "own-use item for the same substance, with 95% intervals from the standard error",
         "of the mean and the number of respondents printed above each point. Brown line:",
         "the fit of the model that treats the ladder as a numeric 1-4 predictor, which is",
         "how the own-use items enter every model in this report and which assumes equal",
         "steps between adjacent levels. The printed p is the F test of that model against",
         "the saturated model that gives each level its own mean, so a small value is",
         "evidence that the equal-step coding does not hold. Nicotine has two levels and",
         "cannot depart from a line; heroin has 96% of respondents at 'never' and four per",
         "cent at 'once', so its test rests on nine respondents.")) +
  policy_theme
png_wrap("fig_2_3_use_linearity.png", f23, 10, 7.5)

cat("\n=== Figure 2.3, curvature test per substance ===\n")
print(unique(use_lin[c("substance", "item", "p_curvature")]), row.names = FALSE, digits = 3)

# =============================================================================
# Table 2.1. Every coefficient, ordered by |t| within block and slider
# =============================================================================
t21 <- do.call(rbind, lapply(BLOCK_LEVELS, function(b) do.call(rbind, lapply(SUBS,
  function(s) do.call(rbind, lapply(model_units(s, b), function(u) {
    co <- summary(lm(unit_formula(u), u$frame))$coefficients
    d <- data.frame(block = u$label, substance = unname(SUBSTANCES[s]),
                    n = nrow(u$frame), term = rownames(co),
                    estimate = round(co[, 1], 3), se = round(co[, 2], 3),
                    t = round(co[, 3], 2), p = signif(co[, 4], 3), row.names = NULL)
    d$wording <- ifelse(d$term %in% ITEMS, ITEM_WORDING[d$term], d$term)
    d[order(-abs(d$t)), ]
  }))))))
write_tab("tab_2_1_ols_coefficients.csv", t21)
cat("\nTable 2.1 rows:", nrow(t21), "\n")
cat("section 02 written\n")
