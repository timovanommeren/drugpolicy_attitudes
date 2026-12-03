# =============================================================================
# 03_quantile_coverage -- where on the slider the blocks explain it.
#
#   Figure 3.1  fig_3_1_identification.png     which quantiles are identified
#   Figure 3.2  fig_3_2_quantile_process.png   the process for selected items
#   Figure 3.3  fig_3_3_composite_process.png  the process for block composites
#   Figure 3.4  fig_3_4_sum_vs_pc.png          unit-weighted mean vs first PC
#   Table  3.1  tab_3_1_qr_coefficients.csv    every coefficient, by |t|
#   Table  3.2  tab_3_2_tau_constancy.csv      the item selection for figure 3.2
# =============================================================================
SECTION <- "03_quantile_coverage"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

# SHOWN is a stated choice, not a prototype shortcut: figure 3.2 draws two items
# per model against these three sliders, which is already 36 panels, and the item
# selection in table 3.2 is computed over the same three. The report keeps three;
# the appendix of this section carries the remaining six.
SHOWN <- c("alcohol", "cannabis", "heroine")
SHOWN_LAB <- unname(SUBSTANCES[SHOWN])

# =============================================================================
# Figure 3.1. Which quantiles of which slider are identified
# =============================================================================
atoms <- do.call(rbind, lapply(SUBS, function(s) {
  v <- pilot[[POLICY[[s]]]]; v <- v[!is.na(v)]
  tab <- table(v) / length(v)
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
             value = as.numeric(names(tab)), mass = as.numeric(tab))
}))
quant_map <- do.call(rbind, lapply(SUBS, function(s) {
  v <- pilot[[POLICY[[s]]]]; v <- v[!is.na(v)]
  q <- quantile(v, TAU19, type = 1)
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER), tau = TAU19,
             q = as.numeric(q), mass = vapply(q, function(x) mean(v == x), numeric(1)))
}))
quant_map$pinned <- quant_map$mass >= 0.05
ecdf_long <- do.call(rbind, lapply(SUBS, function(s) {
  v <- pilot[[POLICY[[s]]]]; v <- v[!is.na(v)]
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER), y = 0:100,
             F = ecdf(v)(0:100))
}))

f31 <- ggplot(ecdf_long, aes(y, F)) +
  geom_hline(yintercept = TAU19, colour = "grey94", linewidth = 0.25) +
  geom_segment(data = subset(atoms, mass >= 0.03), inherit.aes = FALSE,
               aes(x = value, xend = value, y = 0, yend = mass), colour = "grey70",
               linewidth = 1.2) +
  geom_step(colour = DARK, linewidth = 0.5) +
  geom_point(data = quant_map, aes(q, tau, colour = pinned), size = 1.2) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = c(`FALSE` = DARK, `TRUE` = WARM), name = NULL,
                      labels = c(`FALSE` = "identified",
                                 `TRUE` = "pinned inside a point mass")) +
  scale_x_continuous(breaks = anchors$pos, labels = c("0", "", "33", "", "67", "", "100"),
                     limits = c(-2, 102)) +
  labs(x = "position on the slider", y = "empirical distribution function",
       title = "Figure 3.1. Which quantiles of which slider are identified",
       caption = paste(
         "Step line: the empirical distribution function of the slider. Grey bars at the",
         "foot: every value carrying at least 3% of the answers, drawn at the height of the",
         "jump it makes in the distribution function. Points: the nineteen quantiles at",
         "which the quantile regressions are fitted, placed at the value the empirical",
         "quantile returns. A point is marked when at least 5% of respondents chose exactly",
         "that value, in which case the sample quantile is determined by the width of the",
         "point mass rather than by where the distribution is rising, and the conditional",
         "quantile the regression estimates is flat in the predictors over a range. The",
         "point masses sit on the labelled anchors of the slider and on the values",
         "adjacent to them, so the quantiles that are not identified are the policy",
         "positions respondents actually name.")) +
  policy_theme +
  theme(legend.position = "top", axis.text.x = element_text(size = 7))
png_wrap("fig_3_1_identification.png", f31, 10, 7.5)

cat("\n=== identified quantiles per slider (19-point grid, 5% rule) ===\n")
print(tapply(!quant_map$pinned, quant_map$substance, sum))

# =============================================================================
# Item selection for figure 3.2
# =============================================================================
# The figure exists to compare least squares with quantile regression, so the
# items worth drawing are those whose coefficient is least constant in tau.
# anova.rq with joint = FALSE gives, per coefficient, a Wald test of
# H0: beta_j(tau_lo) = beta_j(tau_hi) using the nid covariance (Koenker and
# Bassett 1982; Koenker 2005 sec. 3.3). The pair of quantiles is the lowest and
# highest identified quantile of that slider, so the test never rests on an
# estimate pinned inside a point mass.
constancy <- do.call(rbind, lapply(SHOWN, function(s) {
  ok <- identified(s); lo <- min(ok); hi <- max(ok)
  do.call(rbind, lapply(ITEM_BLOCKS, function(b)
    do.call(rbind, lapply(model_units(s, b), function(u) {
      fm <- unit_formula(u)
      a <- tryCatch(suppressWarnings(anova(rq(fm, lo, u$frame, method = "fn"),
                                           rq(fm, hi, u$frame, method = "fn"),
                                           joint = FALSE)),
                    error = function(e) NULL)
      if (is.null(a)) return(NULL)
      tb <- as.data.frame(a$table); tb$term <- rownames(tb)
      tb <- tb[tb$term %in% ITEMS, ]
      if (!nrow(tb)) return(NULL)
      data.frame(substance = unname(SUBSTANCES[s]), block = u$label, item = tb$term,
                 tau_lo = lo, tau_hi = hi, Tn = tb$Tn, p = tb$pvalue, row.names = NULL)
    }))))
}))
write_tab("tab_3_2_tau_constancy.csv",
          constancy[order(constancy$block, -constancy$Tn), ])

best_Tn <- tapply(constancy$Tn, constancy$item, max)
# Two items per block, and for the behaviour block two per pilot, since its two
# item sets are separate models.
sel <- unlist(lapply(UNIT_LEVELS[UNIT_LEVELS != "all together"], function(lab) {
  js <- intersect(unique(constancy$item[constancy$block == lab]), names(best_Tn))
  head(js[order(-best_Tn[js])], 2)
}))
cat("\n=== items selected for figure 3.2 ===\n")
print(data.frame(block = block_of[sel], item = sel, Tn = round(best_Tn[sel], 1)),
      row.names = FALSE)
UNIT_OF <- setNames(constancy$block[match(sel, constancy$item)], sel)

# =============================================================================
# Figure 3.2. The quantile process for the selected items
# =============================================================================
# Estimates are drawn only where the quantile is identified, joined by straight
# segments. Where the identified quantiles do not reach tau = 0.1 or tau = 0.9
# the line is carried to that end by a dashed segment ending on the least-squares
# coefficient, which is the estimate the model reverts to when the data carry no
# quantile-specific information.
ENDS <- c(0.1, 0.9)
qp <- do.call(rbind, lapply(SHOWN, function(s) {
  ok <- identified(s)
  do.call(rbind, lapply(ITEM_BLOCKS, function(b)
    do.call(rbind, lapply(model_units(s, b), function(u) {
      js <- intersect(sel, u$items)
      if (!length(js)) return(NULL)
      f <- rq(unit_formula(u), ok, u$frame, method = "fn")
      sm <- rq_summary(f, ok)$s
      ols <- summary(lm(unit_formula(u), u$frame))$coefficients
      sdx <- vapply(u$frame[js], sd, numeric(1))
      do.call(rbind, lapply(seq_along(ok), function(k) {
        co <- sm[[k]]$coefficients
        data.frame(substance = factor(unname(SUBSTANCES[s]), levels = SHOWN_LAB),
                   item = js, tau = ok[k], est = co[js, 1] * sdx,
                   lo = (co[js, 1] - 1.645 * co[js, 2]) * sdx,
                   hi = (co[js, 1] + 1.645 * co[js, 2]) * sdx,
                   ols = ols[js, 1] * sdx,
                   ols_lo = (ols[js, 1] - 1.645 * ols[js, 2]) * sdx,
                   ols_hi = (ols[js, 1] + 1.645 * ols[js, 2]) * sdx)
      }))
    }))))
}))
qp$label <- labeller(qp$item, 30, sel)

# The dashed ends: one row per panel per side where the identified quantiles
# stop short of 0.1 or 0.9.
tails <- do.call(rbind, lapply(split(qp, list(qp$substance, qp$item), drop = TRUE),
  function(d) {
    d <- d[order(d$tau), ]
    out <- NULL
    if (min(d$tau) > ENDS[1] + 1e-9)
      out <- rbind(out, data.frame(d[1, c("substance", "item", "label", "ols")],
        tau = c(ENDS[1], d$tau[1]), est = c(d$ols[1], d$est[1]), side = "low"))
    if (max(d$tau) < ENDS[2] - 1e-9)
      out <- rbind(out, data.frame(d[nrow(d), c("substance", "item", "label", "ols")],
        tau = c(d$tau[nrow(d)], ENDS[2]),
        est = c(d$est[nrow(d)], d$ols[1]), side = "high"))
    out
  }))
tail_pts <- subset(tails, (side == "low" & tau == ENDS[1]) |
                          (side == "high" & tau == ENDS[2]))

f32 <- ggplot(qp, aes(tau, est)) +
  geom_hline(yintercept = 0, colour = "grey85", linewidth = 0.3) +
  geom_ribbon(aes(ymin = ols_lo, ymax = ols_hi), fill = WARM, alpha = 0.12) +
  geom_line(aes(y = ols), colour = WARM, linewidth = 0.5) +
  geom_linerange(aes(ymin = lo, ymax = hi), colour = DARK, alpha = 0.35,
                 linewidth = 0.55) +
  geom_line(data = tails, aes(group = interaction(substance, item, side)),
            colour = DARK, linewidth = 0.45, linetype = "22") +
  geom_line(colour = DARK, linewidth = 0.65) +
  geom_point(colour = DARK, size = 1.3) +
  geom_point(data = tail_pts, shape = 4, colour = WARM, size = 1.6, stroke = 0.8) +
  facet_grid(label ~ substance, scales = "free_y", switch = "y") +
  scale_x_continuous(breaks = seq(0.1, 0.9, 0.2), limits = c(0.08, 0.92)) +
  labs(x = "quantile tau of the policy slider",
       y = "change in the tau-th quantile per one sd of the item, in slider points",
       title = "Figure 3.2. The quantile process of the least constant items",
       caption = paste(
         "Dark points: the coefficient of the item in the quantile regression of its own",
         "block plus the pilot dummy, multiplied by the item's standard deviation, so the",
         "vertical axis is points of the slider per one standard deviation of the item.",
         "Points are drawn only at the quantiles figure 3.1 shows to be identified, and",
         "the solid line joins consecutive estimates by a straight segment. Vertical bars",
         "are 90% pointwise intervals from the nid sandwich estimator. Brown line and",
         "band: the least-squares coefficient of the same model with its 90% interval,",
         "constant in tau by construction. Where the identified quantiles stop short of",
         "tau = 0.1 or tau = 0.9 the process is carried to that end by a dashed segment",
         "ending on a cross placed at the least-squares coefficient: the cross is not an",
         "estimate but the value the model reverts to where the slider carries no",
         "quantile-specific information. Two items are shown per model: the two for which",
         "the hypothesis that the coefficient is the same at the lowest and the highest",
         "identified quantile is most strongly rejected, by the Wald test of anova.rq with",
         "joint = FALSE, over the three sliders drawn. The behaviour block contributes four",
         "because it is fitted within pilot and is therefore two models. Table 3.2 gives the",
         "test statistic for every item, so the selection is auditable.")) +
  policy_theme +
  theme(strip.text.y.left = element_text(angle = 0, hjust = 1, size = 5.6,
                                         lineheight = 0.9),
        strip.placement = "outside", axis.text.y = element_text(size = 6))
png_wrap("fig_3_2_quantile_process.png", f32, 10.5, 14)

# =============================================================================
# Figures 3.3 and 3.4. Composite predictors
# =============================================================================
BOTH <- names(ASKED)[ASKED == "both pilots"]
COMP_BLOCKS <- Filter(function(b) length(intersect(BLOCKS[[b]], BOTH)) >= 3, ITEM_BLOCKS)
composite_scores <- function(js) {
  m <- scale(as.matrix(pilot[js])); keep <- complete.cases(m)
  s <- rep(NA_real_, nrow(m)); s[keep] <- rowMeans(m[keep, , drop = FALSE])
  p <- prcomp(m[keep, , drop = FALSE])
  pc <- rep(NA_real_, nrow(m)); pc[keep] <- p$x[, 1] * sign(cor(p$x[, 1], s[keep]))
  list(sum = as.numeric(scale(s)), pc1 = as.numeric(scale(pc)),
       var1 = summary(p)$importance[2, 1], k = length(js))
}
COMP <- lapply(setNames(COMP_BLOCKS, COMP_BLOCKS),
               function(b) composite_scores(intersect(BLOCKS[[b]], BOTH)))
cat("\n=== composites ===\n")
for (b in COMP_BLOCKS)
  cat(sprintf("  %-12s %2d items, first component holds %.0f%% of the variance\n",
              b, COMP[[b]]$k, 100 * COMP[[b]]$var1))

cname <- function(b, kind) paste0(make.names(b), "_", kind)
cframe <- data.frame(pilot2 = as.integer(pilot$pilot == 2))
for (b in COMP_BLOCKS) {
  cframe[[cname(b, "sum")]] <- COMP[[b]]$sum
  cframe[[cname(b, "pc1")]] <- COMP[[b]]$pc1
}
SUM_VARS <- vapply(COMP_BLOCKS, cname, "", kind = "sum")
PC_VARS  <- vapply(COMP_BLOCKS, cname, "", kind = "pc1")

qc <- do.call(rbind, lapply(SUBS, function(s) do.call(rbind, lapply(
  c(sum = "sum", pc1 = "pc1"), function(kind) {
    vars <- if (kind == "sum") SUM_VARS else PC_VARS
    d <- cbind(y = pilot[[POLICY[[s]]]], cframe)
    d <- d[complete.cases(d[c("y", "pilot2", vars)]), ]
    ok <- identified(s)
    f <- rq(reformulate(c("pilot2", vars), "y"), ok, d, method = "fn")
    sm <- rq_summary(f, ok)$s
    o <- summary(lm(reformulate(c("pilot2", vars), "y"), d))$coefficients
    do.call(rbind, lapply(seq_along(ok), function(k) {
      co <- sm[[k]]$coefficients
      data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER), kind = kind,
                 block = COMP_BLOCKS, tau = ok[k], est = co[vars, 1],
                 lo = co[vars, 1] - 1.645 * co[vars, 2],
                 hi = co[vars, 1] + 1.645 * co[vars, 2], ols = o[vars, 1])
    }))
  }))))
qc$block <- factor(qc$block, levels = ITEM_BLOCKS)

f33 <- ggplot(subset(qc, kind == "sum"), aes(tau, est, colour = block, fill = block)) +
  geom_hline(yintercept = 0, colour = "grey85", linewidth = 0.3) +
  geom_ribbon(aes(ymin = lo, ymax = hi), colour = NA, alpha = 0.13) +
  geom_line(aes(y = ols), linewidth = 0.4, linetype = "22") +
  geom_line(linewidth = 0.65) + geom_point(size = 0.8) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = LINE_COLOURS, name = NULL, aesthetics = c("colour", "fill")) +
  scale_x_continuous(breaks = seq(0.1, 0.9, 0.2), limits = c(0.03, 0.97)) +
  labs(x = "quantile tau of the policy slider",
       y = "change in the tau-th quantile per one sd of the composite, in slider points",
       title = "Figure 3.3. The quantile process of one composite per block, all nine sliders",
       caption = paste(
         "Each block is reduced to the unit-weighted mean of its standardised items and",
         "that single score is entered alongside the pilot dummy: four predictors rather",
         "than sixty-six, which is what makes a coefficient estimable at every identified",
         "quantile of every slider. Only items both pilots asked enter a composite, so",
         "that one score means the same thing in both samples; the behaviour block has no",
         "such item, is fitted within pilot throughout this report, and therefore has no",
         "composite. Solid line and band: the quantile",
         "coefficient with a 90% nid interval, drawn only at identified quantiles and",
         "joined by straight segments. Dashed line: the least-squares coefficient of the",
         "same four predictors. Both composites are standardised, so the axis is points",
         "of the slider per standard deviation of the composite. Section 06 reports how",
         "many dimensions each block holds, which is the condition a unit-weighted mean",
         "assumes.")) +
  policy_theme + theme(legend.position = "top")
png_wrap("fig_3_3_composite_process.png", f33, 10.5, 8)

f34 <- ggplot(qc, aes(tau, est, colour = block, linetype = kind)) +
  geom_hline(yintercept = 0, colour = "grey85", linewidth = 0.3) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = LINE_COLOURS, name = NULL) +
  scale_linetype_manual(values = c(sum = "solid", pc1 = "22"), name = NULL,
                        labels = c(sum = "unit-weighted mean of the block",
                                   pc1 = "first principal component of the block")) +
  scale_x_continuous(breaks = seq(0.1, 0.9, 0.2), limits = c(0.03, 0.97)) +
  labs(x = "quantile tau of the policy slider",
       y = "change in the tau-th quantile per one sd of the composite, in slider points",
       title = "Figure 3.4. Unit-weighted mean against first principal component",
       caption = paste(
         "The same models as figure 3.3 with the two ways of reducing a block drawn",
         "together and the confidence bands suppressed so that the lines can be compared.",
         "Both scores are standardised, so the two coefficients of a block share an axis",
         "and a gap between the lines is a difference in what the composite measures, not",
         "a difference in scale. The first component is the quantile principal component",
         "regression of Davino, Romano and Vistocco (2022); the unit-weighted mean is the",
         "equal-weight composite whose out-of-sample behaviour Wainer (1976) and Dana and",
         "Dawes (2004) describe.")) +
  policy_theme +
  theme(legend.position = "top", legend.box = "vertical",
        legend.spacing.y = unit(0.1, "lines"))
png_wrap("fig_3_4_sum_vs_pc.png", f34, 10.5, 8)

# =============================================================================
# Table 3.1. Every quantile coefficient, ordered by |t| within block and tau
# =============================================================================
t31 <- do.call(rbind, lapply(ITEM_BLOCKS, function(b) do.call(rbind, lapply(SUBS,
  function(s) do.call(rbind, lapply(model_units(s, b), function(u) {
    f <- rq(unit_formula(u), TAU5, u$frame, method = "fn")
    rs <- rq_summary(f, TAU5)
    ok <- TAU5 %in% round(identified(s, TAU5), 10)
    do.call(rbind, lapply(seq_along(TAU5), function(k) {
      co <- rs$s[[k]]$coefficients
      d <- data.frame(block = u$label, substance = unname(SUBSTANCES[s]), tau = TAU5[k],
                      n = nrow(u$frame), term = rownames(co),
                      estimate = round(co[, 1], 3), se = round(co[, 2], 3),
                      t = round(co[, 3], 2), p = signif(co[, 4], 3),
                      identified = ok[k], se_method = rs$se, row.names = NULL)
      d$wording <- ifelse(d$term %in% ITEMS, ITEM_WORDING[d$term], d$term)
      d[order(-abs(d$t)), ]
    }))
  }))))))
write_tab("tab_3_1_qr_coefficients.csv", t31)
cat("\nTable 3.1 rows:", nrow(t31), "\n")
cat("section 03 written\n")
