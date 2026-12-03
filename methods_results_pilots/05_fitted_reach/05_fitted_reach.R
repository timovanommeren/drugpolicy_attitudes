# =============================================================================
# 05_fitted_reach -- how wide the fitted values are, and why they are not wider.
#
#   Figure 5.1  fig_5_1_reach_by_block.png   interval the fitted values occupy
#   Figure 5.2  fig_5_2_scale_location.png   residual spread against the fit
#   Figure 5.3  fig_5_3_bounded_models.png   four models for a bounded outcome
#   Table  5.1  tab_5_1_clamped_rss.csv      what confining the fit to 0-100 buys
# =============================================================================
SECTION <- "05_fitted_reach"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))
library(MASS)

# =============================================================================
# Figure 5.1. The interval the fitted values occupy
# =============================================================================
# The central display of this section. A model can only place respondents where
# its fitted values go: if they occupy a third of the slider, then two thirds of
# the policy scale carry no predicted respondent whatever the model's R-squared.
reach <- do.call(rbind, lapply(SUBS, function(s) {
  y <- MODELS[[s]][["all together"]]$frame$y
  rbind(data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
                   block = "the answers", lo = quantile(y, 0.05), hi = quantile(y, 0.95)),
        do.call(rbind, lapply(BLOCK_LEVELS, function(b)
          do.call(rbind, lapply(model_units(s, b), function(u) {
            f <- fitted(lm(unit_formula(u), u$frame))
            data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
                       block = u$label, lo = quantile(f, 0.05), hi = quantile(f, 0.95))
          })))))
}))
reach$block <- factor(reach$block, levels = c("the answers", UNIT_LEVELS))
reach$width <- reach$hi - reach$lo
REACH_COLOURS <- c(`the answers` = "grey78", UNIT_COLOURS)

f51 <- ggplot(reach, aes(y = block, colour = block)) +
  geom_vline(xintercept = anchors$pos, colour = "grey94", linewidth = 0.3) +
  geom_segment(aes(x = lo, xend = hi, yend = block),
               linewidth = 2.6, lineend = "round") +
  geom_text(aes(x = hi, label = sprintf("%.0f", width)), hjust = -0.35, size = 2,
            colour = "grey45") +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = REACH_COLOURS, guide = "none") +
  scale_y_discrete(limits = rev(levels(reach$block))) +
  scale_x_continuous(breaks = anchors$pos,
                     labels = c("ban", "", "medical\nuse only", "", "sale,\nno ads", "",
                                "free\nsale"),
                     limits = c(-12, 118)) +
  labs(x = "position on the policy slider", y = NULL,
       title = "Figure 5.1. The interval the fitted values occupy, per block",
       caption = paste(
         "Each bar runs from the 5th to the 95th percentile of the in-sample fitted values",
         "of one model, y-hat = b0 + g * pilot2 + sum_j b_j x_j, over the respondents that",
         "model was fitted on; its width in points of the slider is printed at its right",
         "end. The grey bar is the 5th to 95th percentile of the answers themselves for",
         "the same slider, which is the interval a model would have to cover to place",
         "respondents everywhere they placed themselves. A model whose bar is much shorter",
         "than the grey one predicts a narrow band of policy positions however high its",
         "R-squared, because the coefficients and the spread of the items together cannot",
         "move the prediction further. Both pilots are pooled and the pilot dummy is inside",
         "y-hat, so each interval includes the difference between the two samples. The bars",
         "are not confined to 0-100: where a bar extends past an end of the scale, the",
         "model predicts positions the slider cannot take. The behaviour block appears as",
         "two bars because it is fitted within pilot; section 02 gives the reason.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 6), axis.text.x = element_text(size = 5.5))
png_wrap("fig_5_1_reach_by_block.png", f51, 10, 8)

cat("\n=== Figure 5.1, width of the fitted interval in slider points ===\n")
print(round(tapply(reach$width, list(reach$substance, reach$block), identity)))

# =============================================================================
# Figure 5.2. Residual spread against the fit
# =============================================================================
sl <- do.call(rbind, lapply(SUBS, function(s) {
  m <- MODELS[[s]][["all together"]]
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
             fit = fitted(m$full), r = sqrt(abs(rstandard(m$full))),
             off = fitted(m$full) < 0 | fitted(m$full) > 100)
}))
bp <- do.call(rbind, lapply(SUBS, function(s) {
  m <- MODELS[[s]][["all together"]]$full
  e <- residuals(m)^2 / mean(residuals(m)^2)
  aux <- lm(e ~ fitted(m))
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
             note = sprintf("BP p = %.3f, %d fits off scale",
                            anova(aux)$`Pr(>F)`[1],
                            sum(fitted(m) < 0 | fitted(m) > 100)))
}))

f52 <- ggplot(sl, aes(fit, r)) +
  geom_vline(xintercept = c(0, 100), colour = "grey85", linewidth = 0.3) +
  geom_point(aes(colour = off), size = 0.7, alpha = 0.5) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = WARM,
              linewidth = 0.6, span = 1) +
  geom_text(data = bp, inherit.aes = FALSE, aes(x = -Inf, y = Inf, label = note),
            hjust = -0.05, vjust = 1.4, size = 2.2, colour = "grey40") +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = c(`FALSE` = DARK, `TRUE` = WARM), guide = "none") +
  labs(x = "fitted value, in points of the slider",
       y = "square root of the absolute standardised residual",
       title = "Figure 5.2. Residual spread against the fitted value",
       caption = paste(
         "One point per respondent; the brown curve is a loess smoother with span 1. A",
         "flat curve is constant residual variance, which is what the least-squares",
         "standard errors assume; a rising or falling curve is heteroscedasticity. Points",
         "in brown are respondents whose fitted value lies outside 0-100, and the",
         "horizontal axis is deliberately not cut at those bounds so that they remain",
         "visible. The printed p is the Breusch-Pagan test in its studentised (Koenker)",
         "form, which does not assume normal errors. Where the curve is not flat the",
         "report uses HC3 standard errors, given in the appendix of this section beside",
         "the nominal ones.")) +
  policy_theme
png_wrap("fig_5_2_scale_location.png", f52, 10, 8)

# =============================================================================
# Figure 5.3. Four models for a bounded outcome
# =============================================================================
tobit_mean <- function(mu, sigma) {
  a <- (0 - mu) / sigma; b <- (100 - mu) / sigma
  mu * (pnorm(b) - pnorm(a)) + sigma * (dnorm(a) - dnorm(b)) + 100 * (1 - pnorm(b))
}
snap <- function(v) anchors$pos[max.col(-abs(outer(v, anchors$pos, "-")), "first")]

# One block, across all nine sliders. This is a stated choice: the figure asks
# whether respecting the 0-100 bound changes the fitted values, which is a
# property of the outcome and the fit rather than of the block, and beliefs is
# the block that explains the most variance. The appendix of this section carries
# the same comparison for the other four blocks.
BLOCK <- "beliefs"

fits <- do.call(rbind, lapply(SUBS, function(s) {
  m <- MODELS[[s]][[BLOCK]]; frame <- m$frame
  rhs <- paste(c("pilot2", BLOCKS[[BLOCK]]), collapse = " + ")
  ols  <- fitted(m$full)
  frac <- 100 * fitted(glm(as.formula(paste("I(y / 100) ~", rhs)), quasibinomial, frame))
  tob  <- AER::tobit(as.formula(paste("y ~", rhs)), left = 0, right = 100, data = frame)
  tob_ey <- tobit_mean(predict(tob, type = "lp"), tob$scale)
  frame$ord <- factor(snap(frame$y), levels = anchors$pos, ordered = TRUE)
  po <- polr(as.formula(paste("ord ~", rhs)), frame, Hess = FALSE)
  ord_ey <- as.numeric(predict(po, type = "probs") %*% anchors$pos)
  data.frame(substance = factor(unname(SUBSTANCES[s]), levels = ORDER), y = frame$y,
             `linear (OLS)` = ols, `fractional logit` = frac,
             `censored normal (tobit)` = tob_ey, `ordinal (7 anchors)` = ord_ey,
             check.names = FALSE)
}))
MODEL_NAMES <- names(fits)[-(1:2)]
fit_long <- do.call(rbind, lapply(MODEL_NAMES, function(k) data.frame(
  substance = fits$substance, model = factor(k, levels = MODEL_NAMES), y = fits$y,
  fit = fits[[k]])))

# Densities are drawn with a reflecting boundary at 0 and at 100: an unbounded
# Gaussian kernel on a fitted value of 2 puts visible mass at -3, which would
# make a model whose fitted values respect the bound appear not to.
bounded_density <- function(v, bw = 5, grid = seq(0, 100, 0.5)) {
  d <- vapply(grid, function(g)
    mean(dnorm(g, v, bw) + dnorm(-g, v, bw) + dnorm(200 - g, v, bw)), numeric(1))
  data.frame(x = grid, d = d / max(d))
}
dens <- do.call(rbind, lapply(SUBS, function(s) {
  sub <- unname(SUBSTANCES[s])
  rbind(data.frame(substance = factor(sub, levels = ORDER), model = "the answers",
                   bounded_density(fits$y[fits$substance == sub])),
        do.call(rbind, lapply(MODEL_NAMES, function(k) data.frame(
          substance = factor(sub, levels = ORDER), model = k,
          bounded_density(fit_long$fit[fit_long$substance == sub & fit_long$model == k])))))
}))
dens$model <- factor(dens$model, levels = c("the answers", MODEL_NAMES))
MODEL_COLOURS <- setNames(c("grey70", "#111111",
                            viridisLite::mako(3, begin = 0.25, end = 0.72)),
                          levels(dens$model))

ranges <- do.call(rbind, lapply(split(fit_long, list(fit_long$substance, fit_long$model)),
  function(d) if (!nrow(d)) NULL else data.frame(
    substance = as.character(d$substance[1]), model = as.character(d$model[1]),
    width = round(diff(quantile(d$fit, c(0.05, 0.95))), 1),
    off_scale = sum(d$fit < 0 | d$fit > 100),
    mae = round(mean(abs(d$y - d$fit)), 1), row.names = NULL)))
cat("\n=== width of the 5th-95th percentile of the fitted values ===\n")
print(tapply(ranges$width, list(ranges$substance, ranges$model), identity))
cat("\n=== fitted values off the 0-100 scale ===\n")
print(tapply(ranges$off_scale, list(ranges$substance, ranges$model), identity))

f53 <- ggplot(dens, aes(x, d, colour = model)) +
  geom_area(data = subset(dens, model == "the answers"), fill = "grey88", colour = NA) +
  geom_line(data = subset(dens, model != "the answers"), linewidth = 0.55) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = MODEL_COLOURS, name = NULL, breaks = MODEL_NAMES) +
  scale_x_continuous(breaks = seq(0, 100, 50)) +
  labs(x = "position on the policy slider", y = "density, scaled to a maximum of one",
       title = "Figure 5.3. Fitted values under four models for a bounded outcome",
       caption = paste(
         "Grey area: the answers. Curves: the in-sample fitted values of four models of",
         "the same beliefs block plus the pilot dummy - ordinary least squares; a",
         "fractional logit, that is a quasi-binomial GLM on y/100 with a logit link (Papke",
         "and Wooldridge 1996); a normal latent variable censored at 0 and at 100, plotted",
         "as E[y | x] for the observed variable rather than as the latent mean, so it is",
         "confined to the scale by construction; and a proportional-odds model on the",
         "answers snapped to the seven labelled anchors, plotted as the probability-weighted",
         "mean of those anchors. Densities use a Gaussian kernel of bandwidth 5 reflected",
         "at 0 and at 100, so a curve leaves the scale only if its fitted values do, which",
         "here is only ordinary least squares. Each curve is scaled to a maximum of one so",
         "that the four can be compared in shape.")) +
  policy_theme + theme(legend.position = "top", axis.text.y = element_blank())
png_wrap("fig_5_3_bounded_models.png", f53, 10, 8)

# ---- Table 5.1. clamped residual sum of squares -------------------------------
t51 <- do.call(rbind, lapply(SUBS, function(s) {
  m <- MODELS[[s]][["all together"]]
  f <- fitted(m$full); y <- m$frame$y
  rss <- sum((y - f)^2); rssc <- sum((y - pmin(pmax(f, 0), 100))^2)
  data.frame(substance = unname(SUBSTANCES[s]), n = length(y),
             fits_below_0 = sum(f < 0), fits_above_100 = sum(f > 100),
             rss = round(rss), rss_clamped = round(rssc),
             gain_pct = round(100 * (rss - rssc) / rss, 2))
}))
write_tab("tab_5_1_clamped_rss.csv", t51)
cat("\n=== Table 5.1 ===\n"); print(t51, row.names = FALSE)
cat("\nsection 05 written\n")
