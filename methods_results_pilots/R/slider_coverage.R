# =============================================================================
# slider_coverage.R
# -----------------------------------------------------------------------------
# Nine prototypes for two questions the adjusted R-squared of figures 2 and 3
# cannot answer:
#
#   1-5  WHERE on the 0-100 policy slider a block of items explains differences.
#   6-9  WHICH ITEMS carry which part of the slider.
#
# Everything is built on the models of figure 2c in data_analysis_both_pilots.Rmd:
# the pooled panel, one linear model per substance per block, the pilot dummy in
# the full model and in the null, each model on its own complete cases. The
# prototypes read fitted values and coefficients off those models, leave items
# out of them as figure 3 does, and add a ten-fold cross-validated fit per model.
#
#   Rscript prototypes/slider_coverage.R     # run from Qualtrics/, writes out/
#
# CV switches prototypes 3, 5, 8 between the in-sample fit and the
# cross-validated one. 1 and 2 always draw both; 4, 6, 7 and 9 are estimated on
# the whole sample either way.
# =============================================================================

library(ggplot2)
library(quantreg)
set.seed(1)

CV   <- FALSE
DATA <- "Data/export/pilots_joined.csv"   # as in the Rmd: relative to Qualtrics/
OUT  <- "out"

FITTED      <- if (CV) "cv" else "fit"
NULLFIT     <- if (CV) "null_cv" else "null"
SAMPLE_NOTE <- if (CV) "Ten-fold cross-validated fitted values." else
                       "In-sample fitted values."

pilot <- read.csv(DATA)

SUBSTANCES <- c(alcohol      = "Alcohol",
                nicotine     = "Nicotine",
                cannabis     = "Cannabis",
                psychedelica = "Psychedelics",
                mdma         = "MDMA",
                cocaine      = "Cocaine / crack",
                speed        = "Speed",
                heroine      = "Heroin",
                pijnstillers = "Painkillers / sleeping pills")

POLICY <- setNames(paste0("beleid_",  names(SUBSTANCES)), names(SUBSTANCES))
USE    <- setNames(paste0("gebruik_", names(SUBSTANCES)), names(SUBSTANCES))
pilot$gebruik_nicotine_dichotomized <- as.integer(pilot$gebruik_nicotine >= 2)
USE[["nicotine"]] <- "gebruik_nicotine_dichotomized"

# All nine sliders, painkillers included.
SUBS <- names(SUBSTANCES)

ANCHORS <- c("ban", "no sale", "medical use only", "sale, no profit",
             "sale, no ads", "sale with ads", "free sale")
anchors <- data.frame(pos   = seq(0, 100, length.out = length(ANCHORS)),
                      label = ANCHORS)

BLOCK_LEVELS  <- c("beliefs", "behaviour", "own use", "involvement", "emotions",
                   "all together")
ITEM_BLOCKS   <- setdiff(BLOCK_LEVELS, "all together")

asked <- function(data)
  names(data)[vapply(data, function(x) any(!is.na(x)), logical(1))]

policy_blocks <- function(data) {
  items  <- asked(data)
  scored <- function(prefix) {
    it <- grep(prefix, items, value = TRUE)
    if (!length(it)) return(character(0))
    copy <- paste0(it, "_scored")
    unique(ifelse(copy %in% items, copy, it))
  }
  blocks <- list(
    beliefs     = scored("^beliefs"),
    behaviour   = scored("^gedrag_beleid"),
    `own use`   = intersect(unname(USE), items),
    involvement = grep("^betrokkenheid_[0-9]+$", items, value = TRUE),
    emotions    = grep("^emo_.*_(boos|bang_bezorgd|hoop|blij)$", items, value = TRUE))
  blocks <- blocks[lengths(blocks) > 0]
  c(blocks, list(`all together` = unique(unlist(blocks, use.names = FALSE))))
}

# The pooled panel, with the cells a pilot never asked filled in as in figure 2c.
data <- pilot
data$pilot2 <- as.integer(data$pilot == 2)
BLOCKS <- policy_blocks(data)
for (v in unique(unlist(BLOCKS)))
  for (p in unique(data$pilot))
    if (all(is.na(data[[v]][data$pilot == p]))) data[[v]][data$pilot == p] <- 0

# ---- one model per substance per block, plus a cross-validated fit -----------
K <- 10

fit_one <- function(substance, block) {
  predictors <- BLOCKS[[block]]
  frame <- data[c(POLICY[[substance]], predictors, "pilot2")]
  names(frame)[1] <- "y"
  frame <- frame[complete.cases(frame), ]

  full <- lm(reformulate(c("pilot2", predictors), "y"), frame)
  base <- lm(y ~ pilot2, frame)

  fold <- sample(rep_len(seq_len(K), nrow(frame)))
  cv <- cv_base <- numeric(nrow(frame))
  for (k in seq_len(K)) {
    train <- frame[fold != k, ]; test <- frame[fold == k, ]
    cv[fold == k] <- suppressWarnings(predict(
      lm(reformulate(c("pilot2", predictors), "y"), train), test))
    cv_base[fold == k] <- predict(lm(y ~ pilot2, train), test)
  }
  list(full = full, base = base, frame = frame, cv = cv, cv_base = cv_base,
       substance = unname(SUBSTANCES[substance]), block = block)
}

MODELS <- lapply(SUBS, function(s) setNames(lapply(names(BLOCKS), fit_one,
                                                   substance = s), names(BLOCKS)))
names(MODELS) <- SUBS

PRED <- do.call(rbind, lapply(unlist(MODELS, FALSE), function(m)
  data.frame(substance = m$substance, block = m$block, y = m$frame$y,
             fit = fitted(m$full), cv = m$cv,
             null = fitted(m$base), null_cv = m$cv_base)))
PRED$block <- factor(PRED$block, levels = BLOCK_LEVELS)
rownames(PRED) <- NULL

# The substance order of figure 2c: by the adjusted R-squared of all items
# together, highest first.
block_r2 <- function(full, base)
  1 - (deviance(full) / df.residual(full)) / (deviance(base) / df.residual(base))

ORDER <- unname(SUBSTANCES[names(sort(vapply(MODELS, function(m)
  block_r2(m[["all together"]]$full, m[["all together"]]$base), numeric(1)),
  decreasing = TRUE))])
PRED$substance <- factor(PRED$substance, levels = ORDER)

# ---- the look ---------------------------------------------------------------
policy_theme <- theme_minimal(base_size = 9) +
  theme(plot.title       = element_text(face = "bold", size = 11),
        plot.subtitle    = element_text(colour = "grey40", size = 8.5),
        plot.caption     = element_text(colour = "grey40", size = 7.5, hjust = 0),
        panel.grid.minor = element_blank(),
        strip.text       = element_text(face = "bold"))

TEAL <- "#3486A5"; DARK <- "#1D4E62"; WARM <- "#A6572F"

# The block colours of figure 2, pulled in off the pale end: as thin lines rather
# than bar fills the lightest mako step disappears against white.
LINE_COLOURS <- setNames(rev(viridisLite::mako(length(BLOCK_LEVELS),
                                               begin = 0.08, end = 0.80)), BLOCK_LEVELS)
LINE_COLOURS[["all together"]] <- "#111111"

anchor_x <- scale_x_continuous(breaks = anchors$pos,
                               labels = gsub(", ", ",\n", anchors$label),
                               limits = c(-3, 103), expand = expansion(0))

png_it <- function(name, plot, w = 9.5, h = 7)
  ggsave(file.path(OUT, name), plot, width = w, height = h, dpi = 160, bg = "white")
dir.create(OUT, showWarnings = FALSE)

# Ordering a facetted y axis within each panel: the level carries the substance,
# the label drops it again.
within_panel <- function(item, substance) paste(item, substance, sep = "___")
drop_panel   <- function(x) sub("___.*", "", x)

# ---------------------------------------------------------------- prototype 1
# The answer against the fitted value, per substance.
p1_data <- subset(PRED, block == "all together")
p1_long <- rbind(transform(p1_data[c("substance", "y")], yhat = p1_data$fit,
                           kind = "in sample"),
                 transform(p1_data[c("substance", "y")], yhat = p1_data$cv,
                           kind = "cross-validated (10-fold)"))
p1_long$kind <- factor(p1_long$kind, levels = c("in sample", "cross-validated (10-fold)"))

p1 <- ggplot(p1_long, aes(yhat, y, colour = kind, fill = kind)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey55", linewidth = 0.4) +
  geom_point(size = 0.6, alpha = 0.35) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.7, span = 1) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = c("in sample" = DARK, "cross-validated (10-fold)" = WARM),
                      name = NULL, aesthetics = c("colour", "fill")) +
  coord_cartesian(xlim = c(-5, 105), ylim = c(-5, 105)) +
  scale_x_continuous(breaks = seq(0, 100, 25)) +
  scale_y_continuous(breaks = anchors$pos, labels = anchors$label) +
  labs(x = "fitted value  yhat_i  (points of the slider)",
       y = "answer given  y_i",
       title = "Prototype 1. Answer against fitted value, all items together",
       subtitle = paste("One point per respondent. Grey line: y = yhat.",
                        "Curves: loess of y on yhat, span 1, one per fit type.",
                        "\nIn sample: yhat from the model fitted on all respondents.",
                        "Cross-validated: yhat from the model fitted on the other nine folds."),
       caption = paste("Model: y = b0 + gD + sum_j b_j x_j + e, all 66 items,",
                       "D = pilot 2 dummy, OLS on the model's complete cases.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 6), legend.position = "top")
png_it("p1_observed_vs_fitted.png", p1, 10, 8)

# ---------------------------------------------------------------- prototype 2
# The distribution of the answers and of the fitted values, on one axis.
p2_long <- rbind(data.frame(substance = p1_data$substance, v = p1_data$y,
                            kind = "answers  y_i"),
                 data.frame(substance = p1_data$substance, v = p1_data$fit,
                            kind = "fitted values  yhat_i (in sample)"),
                 data.frame(substance = p1_data$substance, v = p1_data$cv,
                            kind = "fitted values  yhat_i (cross-validated)"))
p2_long$kind <- factor(p2_long$kind, levels = unique(p2_long$kind))
P2_COL <- setNames(c("grey60", DARK, WARM), levels(p2_long$kind))

p2 <- ggplot(p2_long, aes(v, colour = kind, fill = kind)) +
  geom_vline(xintercept = anchors$pos, colour = "grey90", linewidth = 0.3) +
  geom_density(bw = 5, linewidth = 0.6, alpha = 0.12) +
  facet_wrap(~ substance, nrow = 3, scales = "free_y") +
  scale_colour_manual(values = P2_COL, name = NULL, aesthetics = c("colour", "fill")) +
  scale_x_continuous(breaks = seq(0, 100, 50), limits = c(-10, 110)) +
  labs(x = "position on the slider (0 = ban, 100 = free sale)", y = "density",
       title = "Prototype 2. Distribution of the answers and of the fitted values",
       subtitle = paste("Gaussian kernel densities, bandwidth 5, each integrating to 1",
                        "over the same axis.",
                        "\nThe fitted values are those of the all-items model of",
                        "prototype 1; y axis free per panel."),
       caption = paste("Vertical lines: the seven labelled points of the slider.",
                       "The spread of yhat is R  *  sd(y) by construction of OLS,",
                       "where R^2 is the model's unadjusted fit.")) +
  policy_theme +
  theme(axis.text.y = element_blank(), legend.position = "top")
png_it("p2_reach.png", p2, 10, 7.5)

# ---------------------------------------------------------------- prototype 3
# Rank agreement between the fitted value and the answer, at each labelled point.
CUTS <- (anchors$pos[-1] + anchors$pos[-nrow(anchors)]) / 2
CUT_LABELS <- paste(anchors$label[-nrow(anchors)], "|", anchors$label[-1])

# The Mann-Whitney statistic: the probability that a randomly drawn respondent
# from above the cut has a higher fitted value than one from below it.
auc <- function(score, positive, min_n = 10) {
  n1 <- sum(positive); n0 <- sum(!positive)
  if (n1 < min_n || n0 < min_n) return(NA_real_)
  (sum(rank(score)[positive]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

p3_data <- do.call(rbind, lapply(split(PRED, list(PRED$substance, PRED$block)), function(d) {
  if (!nrow(d)) return(NULL)
  do.call(rbind, lapply(seq_along(CUTS), function(k) data.frame(
    substance = d$substance[1], block = d$block[1],
    cut = factor(CUT_LABELS[k], levels = CUT_LABELS),
    share = mean(d$y > CUTS[k]), auc = auc(d[[FITTED]], d$y > CUTS[k]))))
}))

p3 <- ggplot(subset(p3_data, block != "all together"),
             aes(cut, auc, colour = block, group = block)) +
  geom_hline(yintercept = 0.5, colour = "grey60", linewidth = 0.4) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.1) +
  geom_line(data = subset(p3_data, block == "all together"),
            colour = LINE_COLOURS[["all together"]], linewidth = 0.9) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = LINE_COLOURS, name = NULL, drop = FALSE) +
  scale_y_continuous(limits = c(0.4, 1), breaks = seq(0.4, 1, 0.2)) +
  labs(x = NULL, y = "P(yhat higher | y above the cut  vs  y below the cut)",
       title = "Prototype 3. Rank agreement at each labelled point of the slider",
       subtitle = paste("At cut c the answers are split into y > c and y <= c and the",
                        "AUC of yhat against that split is plotted: the probability that a",
                        "\nrandom respondent from above the cut has the higher fitted value.",
                        "0.5 = the two groups' yhat are indistinguishable, 1 = no overlap."),
       caption = paste(SAMPLE_NOTE, "Cuts sit midway between two labelled points.",
                       "A cut with fewer than ten answers on either side is not drawn.")) +
  policy_theme +
  theme(axis.text.x = element_text(size = 4.6, angle = 35, hjust = 1),
        legend.position = "top")
png_it("p3_auc_by_cut.png", p3, 11, 8)

# ---------------------------------------------------------------- prototype 4
# The same fit statistic, asked of the quantiles of the answer instead.
rho  <- function(u, tau) sum(u * (tau - (u < 0)))
TAUS <- seq(0.1, 0.9, 0.1)

# Coefficients come back too: prototype 6 reads them off these same fits.
quantile_fits <- function(substance, block) {
  m <- MODELS[[substance]][[block]]
  items <- BLOCKS[[block]]
  base_taus <- lapply(TAUS, function(tau) rq(y ~ pilot2, tau, m$frame))
  full_taus <- lapply(TAUS, function(tau)
    try(rq(reformulate(c("pilot2", items), "y"), tau, m$frame, method = "fn"), silent = TRUE))
  ok <- !vapply(full_taus, inherits, logical(1), "try-error")
  list(r1 = ifelse(ok, mapply(function(f, b, tau)
         if (inherits(f, "try-error")) NA_real_ else
           1 - rho(residuals(f), tau) / rho(residuals(b), tau),
         full_taus, base_taus, TAUS), NA_real_),
       beta = do.call(rbind, lapply(which(ok), function(k) data.frame(
         tau = TAUS[k], item = items,
         beta = coef(full_taus[[k]])[items] * vapply(m$frame[items], sd, numeric(1))))))
}

QFITS <- lapply(SUBS, function(s) setNames(lapply(ITEM_BLOCKS, quantile_fits,
                                                  substance = s), ITEM_BLOCKS))
names(QFITS) <- SUBS

p4_data <- do.call(rbind, lapply(SUBS, function(s) do.call(rbind, lapply(ITEM_BLOCKS,
  function(b) data.frame(substance = unname(SUBSTANCES[s]), block = b,
                         tau = TAUS, r1 = QFITS[[s]][[b]]$r1)))))
p4_data$substance <- factor(p4_data$substance, levels = ORDER)
p4_data$block     <- factor(p4_data$block, levels = BLOCK_LEVELS)

p4 <- ggplot(p4_data, aes(tau, r1, colour = block)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.4) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ substance, nrow = 3) +
  scale_colour_manual(values = LINE_COLOURS, name = NULL, drop = TRUE) +
  scale_x_continuous(breaks = seq(0.1, 0.9, 0.2)) +
  labs(x = "quantile tau of the policy slider  (0.1 = least permissive, 0.9 = most)",
       y = "R^1(tau) = 1 - V_full(tau) / V_null(tau)",
       title = "Prototype 4. Goodness of fit of each block at nine quantiles of the slider",
       subtitle = paste("Quantile regression of y on the block plus the pilot dummy at",
                        "tau = 0.1 ... 0.9. V(tau) = sum_i rho_tau(y_i - yhat_i(tau)) is the check-function",
                        "\nloss the fit leaves; the null model is y = b0(tau) + g(tau)D.",
                        "R^1(tau) is the Koenker-Machado analogue of R^2 at that quantile."),
       caption = paste("Fitted on the whole sample. Per block: at 66 items the",
                       "all-together fit is not identified at every tau and is left out.")) +
  policy_theme +
  theme(legend.position = "top")
png_it("p4_quantile_r1.png", p4, 10, 8)

# ---------------------------------------------------------------- prototype 5
# The stretch of the slider the fitted values of each block occupy.
span <- function(v) as.list(setNames(quantile(v, c(0.05, 0.5, 0.95)), c("lo", "mid", "hi")))
p5_data <- do.call(rbind, lapply(split(PRED, list(PRED$substance, PRED$block)), function(d)
  if (!nrow(d)) NULL else
    data.frame(substance = d$substance[1], block = d$block[1], span(d[[FITTED]]))))
p5_obs <- do.call(rbind, lapply(split(p1_data, droplevels(p1_data$substance)), function(d)
  data.frame(substance = d$substance[1], span(d$y))))

p5 <- ggplot(p5_data, aes(y = substance, colour = block)) +
  geom_segment(data = p5_obs, inherit.aes = FALSE,
               aes(y = substance, yend = substance, x = lo, xend = hi),
               colour = "grey85", linewidth = 6, lineend = "round") +
  geom_linerange(aes(xmin = lo, xmax = hi),
                 position = position_dodge(width = 0.8), linewidth = 1.4) +
  scale_colour_manual(values = LINE_COLOURS, name = NULL, drop = FALSE) +
  scale_y_discrete(limits = rev) +
  anchor_x +
  labs(x = NULL, y = NULL,
       title = "Prototype 5. Interval the fitted values occupy, per block",
       subtitle = paste("Coloured bar: the 5th to 95th percentile of yhat_i = b0 + gD_i +",
                        "sum_j b_j x_ij over the respondents in that model.",
                        "\nGrey bar: the 5th to 95th percentile of the answers y_i for the",
                        "same substance. Both in points of the slider."),
       caption = paste(SAMPLE_NOTE, "Both pilots pooled; the pilot dummy is inside yhat,",
                       "so the interval includes the difference between the two samples.")) +
  policy_theme +
  theme(axis.text.x = element_text(size = 6, colour = "grey25"),
        legend.position = "top", panel.grid.major.y = element_blank())
png_it("p5_reach_by_block.png", p5, 9.5, 6.5)

# =============================================================================
# Item level. Every item is handled inside its own block model, as in figure 3:
# it is dropped, the block is refitted on the same respondents against the same
# null model, and the change is read off. Here the change is read off twice, once
# as adjusted R-squared (figure 3's quantity, used to pick the items to draw) and
# once as the rank agreement of prototype 3 at each cut.
# =============================================================================
N_ITEMS <- 6   # items drawn per substance

leave_one_out <- function(m) {
  items <- BLOCKS[[m$block]]
  full  <- block_r2(m$full, m$base)
  auc_full <- vapply(CUTS, function(c) auc(fitted(m$full), m$frame$y > c), numeric(1))
  do.call(rbind, lapply(items, function(j) {
    red <- lm(reformulate(c("pilot2", setdiff(items, j)), "y"), m$frame)
    data.frame(substance = m$substance, block = m$block, item = j,
               delta_r2 = block_r2(red, m$base) - full,
               cut = factor(CUT_LABELS, levels = CUT_LABELS),
               delta_auc = auc_full -
                 vapply(CUTS, function(c) auc(fitted(red), m$frame$y > c), numeric(1)))
  }))
}

LOO <- do.call(rbind, lapply(SUBS, function(s)
  do.call(rbind, lapply(ITEM_BLOCKS, function(b) leave_one_out(MODELS[[s]][[b]])))))
LOO$substance <- factor(LOO$substance, levels = ORDER)
LOO$block     <- factor(LOO$block, levels = BLOCK_LEVELS)

# The items drawn in prototypes 6 to 9: per substance the N_ITEMS with the most
# negative change in adjusted R-squared when left out of their own block - the
# per-substance column of figure 3.
item_r2 <- unique(LOO[c("substance", "block", "item", "delta_r2")])
SELECTED <- do.call(rbind, lapply(split(item_r2, item_r2$substance), function(d)
  head(d[order(d$delta_r2), ], N_ITEMS)))
SELECTED$key <- within_panel(SELECTED$item, SELECTED$substance)
selected_keys <- function(d)
  merge(d, SELECTED[c("substance", "item", "delta_r2")], by = c("substance", "item"))

# ---------------------------------------------------------------- prototype 6
# The item's coefficient at each quantile of the slider.
p6_data <- do.call(rbind, lapply(SUBS, function(s) do.call(rbind, lapply(ITEM_BLOCKS,
  function(b) data.frame(substance = unname(SUBSTANCES[s]), block = b,
                         QFITS[[s]][[b]]$beta)))))
p6_data$substance <- factor(p6_data$substance, levels = ORDER)
p6_data <- selected_keys(p6_data)
p6_data$key <- factor(within_panel(p6_data$item, p6_data$substance),
                      levels = rev(SELECTED$key[order(SELECTED$substance, SELECTED$delta_r2)]))

p6 <- ggplot(p6_data, aes(factor(tau), key, fill = pmax(pmin(beta, 12), -12))) +
  geom_tile(colour = "white", linewidth = 0.8) +
  facet_wrap(~ substance, nrow = 3, scales = "free_y") +
  scale_fill_gradient2(low = WARM, mid = "grey95", high = DARK, midpoint = 0,
                       limits = c(-12, 12),
                       name = "b_j(tau)  *  sd(x_j)\npoints of\nthe slider") +
  scale_y_discrete(labels = drop_panel) +
  labs(x = "quantile tau of the policy slider", y = NULL,
       title = "Prototype 6. Item coefficients across the quantiles of the slider",
       subtitle = paste("Cell = the coefficient of item j in the quantile regression of",
                        "prototype 4, multiplied by that item's standard deviation:",
                        "\nthe shift in the tau-th quantile of y, in points of the slider,",
                        "that goes with a one-sd higher score on the item,",
                        "\nholding the other items of its block and the pilot dummy fixed."),
       caption = paste("Six items per substance: those with the most negative change in",
                       "adjusted R^2 when left out of their own block (figure 3's",
                       "per-substance column). Fill clipped at +/-12 points.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 5.5), axis.text.x = element_text(size = 6),
        panel.grid = element_blank(), legend.title = element_text(size = 7),
        legend.key.width = unit(0.4, "lines"))
png_it("p6_item_quantile_beta.png", p6, 11, 8)

# ---------------------------------------------------------------- prototype 7
# What the item adds to the fitted value, along the fitted scale.
# c_ij = beta_j * (x_ij - mean(x_j)), which sums over j to y_hat_i - mean(y_hat).
contributions <- function(s) {
  m <- MODELS[[s]][["all together"]]
  items <- BLOCKS[["all together"]]
  x <- as.matrix(m$frame[items])
  b <- coef(m$full)[items]; b[is.na(b)] <- 0
  contrib <- sweep(x, 2, colMeans(x)) * rep(b, each = nrow(x))
  bin <- cut(fitted(m$full), quantile(fitted(m$full), seq(0, 1, 0.2)),
             labels = paste0("Q", 1:5), include.lowest = TRUE)
  do.call(rbind, lapply(items, function(j) data.frame(
    substance = unname(SUBSTANCES[s]), item = j, bin = levels(bin),
    mean_contrib = tapply(contrib[, j], bin, mean))))
}

p7_data <- do.call(rbind, lapply(SUBS, contributions))
p7_data$substance <- factor(p7_data$substance, levels = ORDER)
p7_data <- selected_keys(p7_data)
p7_data$key <- factor(within_panel(p7_data$item, p7_data$substance),
                      levels = rev(SELECTED$key[order(SELECTED$substance, SELECTED$delta_r2)]))

p7 <- ggplot(p7_data, aes(mean_contrib, key)) +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.4) +
  geom_line(aes(group = key), colour = "grey70", linewidth = 0.4) +
  geom_point(aes(colour = bin), size = 1.7) +
  facet_wrap(~ substance, nrow = 3, scales = "free_y") +
  scale_colour_manual(values = viridisLite::mako(5, begin = 0.15, end = 0.8,
                                                 direction = -1),
                      name = "fifth of yhat", drop = FALSE) +
  scale_y_discrete(labels = drop_panel) +
  labs(x = "mean of b_j (x_ij - mean(x_j)) within the fifth, points of the slider", y = NULL,
       title = "Prototype 7. What each item adds to the fitted value, along the fitted scale",
       subtitle = paste("Respondents are ranked by yhat from the all-items model and split",
                        "into fifths. A point is the mean of that item's",
                        "\ncontribution b_j (x_ij - mean(x_j)) within the fifth. Summed over all",
                        "66 items the contributions equal yhat_i - mean(yhat) exactly,",
                        "\nso the spread of an item's five points is the part of the",
                        "fitted spread that runs through that item."),
       caption = paste("In-sample fit of the all-items model.",
                       "Six items per substance, selected as in prototype 6.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 5.5), legend.position = "top")
png_it("p7_item_contributions.png", p7, 11, 8)

# ---------------------------------------------------------------- prototype 8
# What the rank agreement of prototype 3 loses when the item is dropped.
p8_data <- selected_keys(LOO)
p8_data$key <- factor(within_panel(p8_data$item, p8_data$substance),
                      levels = rev(SELECTED$key[order(SELECTED$substance, SELECTED$delta_r2)]))

p8 <- ggplot(subset(p8_data, !is.na(delta_auc)), aes(cut, key)) +
  geom_point(aes(size = abs(delta_auc), colour = delta_auc > 0)) +
  facet_wrap(~ substance, nrow = 3, scales = "free_y") +
  scale_size_area(max_size = 5, name = "|delta  AUC|",
                  breaks = c(0.01, 0.03, 0.06)) +
  scale_colour_manual(values = c(`TRUE` = DARK, `FALSE` = WARM), name = NULL,
                      labels = c(`TRUE` = "AUC falls without the item",
                                 `FALSE` = "AUC rises without the item")) +
  scale_y_discrete(labels = drop_panel) +
  labs(x = NULL, y = NULL,
       title = "Prototype 8. Rank agreement lost at each cut when the item is dropped",
       subtitle = paste("delta  AUC = AUC(cut) of the block model minus AUC(cut) of the same",
                        "block refitted without the item, on the same respondents.",
                        "\nThe AUC is the one of prototype 3. Area is proportional to",
                        "|delta  AUC|; blue means the item's presence raises it."),
       caption = paste("In-sample fitted values.",
                       "Cuts with fewer than ten answers on a side are absent.",
                       "Six items per substance, selected as in prototype 6.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 5.5),
        axis.text.x = element_text(size = 4.4, angle = 35, hjust = 1),
        legend.position = "top", legend.box = "vertical", legend.spacing.y = unit(0, "pt"))
png_it("p8_item_auc_drop.png", p8, 11, 8.5)

# ---------------------------------------------------------------- prototype 9
# Where on the slider the item's own two halves pull apart, with no model at all.
GRID <- 0:100

ecdf_gap <- function(s, item) {
  m <- MODELS[[s]][["all together"]]
  x <- m$frame[[item]]; y <- m$frame$y
  high <- x > median(x)
  if (sum(high) < 20 || sum(!high) < 20) return(NULL)
  gap <- ecdf(y[!high])(GRID) - ecdf(y[high])(GRID)
  data.frame(substance = unname(SUBSTANCES[s]), item = item,
             at = GRID[which.max(abs(gap))], d = max(abs(gap)),
             lo = min(GRID[abs(gap) >= 0.9 * max(abs(gap))]),
             hi = max(GRID[abs(gap) >= 0.9 * max(abs(gap))]),
             sign = if (gap[which.max(abs(gap))] > 0) "high score = more permissive"
                    else "high score = less permissive")
}

p9_data <- do.call(rbind, Map(function(s, item) ecdf_gap(s, item),
                              names(SUBSTANCES)[match(as.character(SELECTED$substance),
                                                      SUBSTANCES)],
                              SELECTED$item))
p9_data$substance <- factor(p9_data$substance, levels = ORDER)
p9_data <- selected_keys(p9_data)
p9_data$key <- factor(within_panel(p9_data$item, p9_data$substance),
                      levels = rev(SELECTED$key[order(SELECTED$substance, SELECTED$delta_r2)]))

p9 <- ggplot(p9_data, aes(y = key)) +
  geom_vline(xintercept = anchors$pos, colour = "grey92", linewidth = 0.3) +
  geom_segment(aes(x = lo, xend = hi, yend = key, colour = sign), linewidth = 1.2,
               alpha = 0.5) +
  geom_point(aes(x = at, size = d, colour = sign)) +
  facet_wrap(~ substance, nrow = 3, scales = "free_y") +
  scale_colour_manual(values = c("high score = more permissive" = DARK,
                                 "high score = less permissive" = WARM), name = NULL) +
  scale_size_area(max_size = 4, name = "D", breaks = c(0.1, 0.2, 0.3)) +
  scale_x_continuous(breaks = anchors$pos,
                     labels = ifelse(seq_len(nrow(anchors)) %% 2 == 1,
                                     gsub(", ", ",\n", anchors$label), ""),
                     limits = c(-3, 103)) +
  scale_y_discrete(labels = drop_panel) +
  labs(x = NULL, y = NULL,
       title = "Prototype 9. Where on the slider the item's own halves separate",
       subtitle = paste("Respondents are split at the item's median into two groups and",
                        "the two empirical distribution functions of y are subtracted:",
                        "\nG(y) = F_low(y) - F_high(y). The dot sits at the y where |G| is",
                        "largest (D, the Kolmogorov-Smirnov statistic); the bar spans",
                        "\nthe y where |G| is at least 0.9 D. No model, no other items."),
       caption = paste("D is also the largest difference between the two groups' share",
                       "of answers above a cut. Six items per substance, selected as in",
                       "prototype 6.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 5.5),
        axis.text.x = element_text(size = 4.6, colour = "grey25"),
        legend.position = "top", panel.grid.major.x = element_blank())
png_it("p9_item_ecdf_gap.png", p9, 11, 8.5)

# ---------------------------------------------------------------------- tables
write.csv(p3_data, file.path(OUT, "auc_by_cut.csv"), row.names = FALSE)
write.csv(p5_data, file.path(OUT, "reach.csv"), row.names = FALSE)
write.csv(LOO,     file.path(OUT, "item_leave_one_out.csv"), row.names = FALSE)
write.csv(p7_data, file.path(OUT, "item_contributions.csv"), row.names = FALSE)
cat("done\n")
