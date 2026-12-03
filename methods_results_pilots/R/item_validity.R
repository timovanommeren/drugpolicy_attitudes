# =============================================================================
# item_validity.R
# -----------------------------------------------------------------------------
# Item screening for the main study. Six independent sources of evidence per
# item, each CALIBRATED AGAINST PERMUTED ITEMS, so that "this item does nothing"
# is a statement about a noise floor rather than about an arbitrary cut-off.
#
#   t_max   regression   max |t| over the nine sliders in its own block model
#   q_max   quantile     max |b(tau)| * sd(x) / sd(y) over five quantiles and nine sliders
#   d_max   rank         max |2*AUC - 1| of the item as a score for "slider above
#                          the cut", over the six cuts and the nine sliders
#   span    reach        widest 5-95 range of the item's contribution to y_hat in
#                          its own block model, in points of the slider
#   max_r   network      largest |Spearman r| with any other item
#   rest_r  scale        |corrected item-rest correlation| inside its own block
#
# WHY THE CALIBRATION. Three things inflate or deflate these numbers in ways
# that have nothing to do with the item:
#   - the maximum over nine sliders is a maximum over nine tries, so |t| = 2.2
#     is what a random item reaches;
#   - an item only one pilot asked is estimated on half the respondents, so its
#     |t| is smaller for the same effect;
#   - a binary emotion box that 4% of people tick cannot separate anyone.
# Each criterion is therefore divided by the 95th percentile of the same
# criterion computed on permuted items with the same sample size and the same
# marginal distribution. A ratio of 1 is the noise floor; above 1 is evidence.
#
#   Rscript prototypes/item_validity.R      # run from Qualtrics/
# =============================================================================

source("slider_coverage.R")

set.seed(2)
N_NULL <- 30          # permuted items per asked-group
TAU5   <- c(0.1, 0.3, 0.5, 0.7, 0.9)
HOST   <- "beliefs"   # the block a permuted item is added to

ITEMS <- BLOCKS[["all together"]]
block_of <- setNames(rep(ITEM_BLOCKS, vapply(BLOCKS[ITEM_BLOCKS], length, integer(1))),
                     unlist(BLOCKS[ITEM_BLOCKS]))
asked_by <- function(j) {
  a <- tapply(!is.na(pilot[[j]]), pilot$pilot, any)
  if (all(a)) "both pilots" else paste("pilot", names(a)[a], "only")
}
ASKED <- vapply(ITEMS, asked_by, character(1))

# ---- the six criteria, for one column ---------------------------------------
# `raw` keeps the missing cells (correlations); `filled` has the not-asked pilot
# set to 0, as every model in figure 2c does.

# Rank evidence, with no model: the item itself is the score that has to sort
# the respondents above a cut of the slider from those below it. |2*AUC - 1|
# runs from 0 (the item ranks the two sides identically) to 1 (no overlap).
# Defined for any item that is not constant, however skewed - unlike a median
# split, which a box 4% of people tick cannot supply.
rank_gap <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  if (length(unique(x)) < 2) return(NA_real_)
  suppressWarnings(max(vapply(CUTS, function(c) abs(2 * auc(x, y > c) - 1), numeric(1)),
                       na.rm = TRUE))
}

# Regression and quantile evidence: the column is added to the host block, or,
# for a real item, read off the block model it already belongs to.
host_frame <- function(substance, column, block) {
  items <- BLOCKS[[block]]
  frame <- data.frame(y = data[[POLICY[[substance]]]], pilot2 = data$pilot2,
                      data[setdiff(items, names(column))], column)
  frame[complete.cases(frame), ]
}

evidence_added <- function(column, name, blockname = HOST) {
  items <- setdiff(BLOCKS[[blockname]], name)
  t_s <- q_s <- numeric(0)
  for (s in SUBS) {
    frame <- host_frame(s, setNames(list(column), name), blockname)
    fit <- lm(reformulate(c("pilot2", items, name), "y"), frame)
    co  <- summary(fit)$coefficients
    if (name %in% rownames(co)) t_s <- c(t_s, abs(co[name, "t value"]))
    sx <- sd(frame[[name]]); sy <- sd(frame$y)
    q_s <- c(q_s, vapply(TAU5, function(tau) {
      f <- try(rq(reformulate(c("pilot2", items, name), "y"), tau, frame, method = "fn"),
               silent = TRUE)
      if (inherits(f, "try-error")) NA_real_ else abs(coef(f)[[name]]) * sx / sy
    }, numeric(1)))
  }
  c(t_max = max(t_s, -Inf), q_max = max(q_s, na.rm = TRUE))
}

# Reach evidence: the item's own term in its block model.
span_of <- function(column, name, blockname = HOST) {
  out <- vapply(SUBS, function(s) {
    items <- unique(c(setdiff(BLOCKS[[blockname]], name), name))
    frame <- host_frame(s, setNames(list(column), name), blockname)
    fit <- lm(reformulate(c("pilot2", items), "y"), frame)
    b <- coef(fit)[[name]]
    if (is.na(b)) return(0)
    abs(b) * diff(quantile(frame[[name]], c(0.05, 0.95)))
  }, numeric(1))
  max(out)
}

rank_of <- function(column)
  suppressWarnings(max(vapply(SUBS, function(s) rank_gap(column, pilot[[POLICY[[s]]]]),
                              numeric(1)), na.rm = TRUE))

# ---- the items ---------------------------------------------------------------
# Regression and quantile evidence come off the fits already in memory.
t_max <- q_max <- setNames(numeric(length(ITEMS)), ITEMS)
for (b in ITEM_BLOCKS) for (s in SUBS) {
  co <- summary(MODELS[[s]][[b]]$full)$coefficients
  js <- intersect(BLOCKS[[b]], rownames(co))
  t_max[js] <- pmax(t_max[js], abs(co[js, "t value"]))
  z <- QFITS[[s]][[b]]$beta
  z <- z[round(z$tau, 1) %in% TAU5, ]
  z$v <- abs(z$beta) / sd(MODELS[[s]][[b]]$frame$y)
  agg <- tapply(z$v, z$item, max)
  t_max[js] <- t_max[js]                      # unchanged; kept for symmetry
  q_max[names(agg)] <- pmax(q_max[names(agg)], agg)
}

d_max <- vapply(ITEMS, function(j) rank_of(pilot[[j]]), numeric(1))
span  <- vapply(ITEMS, function(j) {
  out <- vapply(SUBS, function(s) {
    m <- MODELS[[s]][[block_of[[j]]]]
    b <- coef(m$full)[[j]]
    if (is.na(b)) return(0)
    abs(b) * diff(quantile(m$frame[[j]], c(0.05, 0.95)))
  }, numeric(1))
  max(out)
}, numeric(1))

raw    <- pilot[ITEMS]
shared <- crossprod(!is.na(as.matrix(raw)))
R <- cor(raw, use = "pairwise.complete.obs", method = "spearman")
R[shared < 60] <- NA; diag(R) <- NA
max_r <- apply(abs(R), 1, max, na.rm = TRUE)

rest_correlation <- function(column, block) {
  others <- setdiff(BLOCKS[[block]], character(0))
  rest <- rowMeans(raw[intersect(others, names(raw))], na.rm = TRUE)
  ok <- !is.na(column) & !is.na(rest)
  if (sum(ok) < 60) return(NA_real_)
  abs(cor(column[ok], rest[ok], method = "spearman"))
}
rest_r <- vapply(ITEMS, function(j) {
  others <- setdiff(BLOCKS[[block_of[[j]]]], j)
  rest <- rowMeans(raw[others], na.rm = TRUE)
  ok <- !is.na(raw[[j]]) & !is.na(rest)
  if (sum(ok) < 60) return(NA_real_) else abs(cor(raw[[j]][ok], rest[ok], method = "spearman"))
}, numeric(1))

spread <- vapply(ITEMS, function(j) {
  v <- pilot[[j]][!is.na(pilot[[j]])]
  1 - max(table(v)) / length(v)
}, numeric(1))

# ---- the noise floor ---------------------------------------------------------
# A permuted item: the same answers, in a different order, within each pilot
# that was asked them - so the sample size, the marginal distribution and the
# pilot means are the item's own, and only the link to the sliders is broken.
permute_item <- function(j) {
  v <- pilot[[j]]
  for (p in unique(pilot$pilot)) {
    i <- which(pilot$pilot == p & !is.na(v))
    if (length(i)) v[i] <- sample(v[i])
  }
  v
}
fill_pilots <- function(v) {
  for (p in unique(pilot$pilot))
    if (all(is.na(v[pilot$pilot == p]))) v[pilot$pilot == p] <- 0
  v
}

cat("calibrating", N_NULL, "permuted items per group ...\n")
null_rows <- do.call(rbind, lapply(unique(ASKED), function(group) {
  pool <- names(ASKED)[ASKED == group]
  do.call(rbind, lapply(seq_len(N_NULL), function(k) {
    src <- pool[(k - 1) %% length(pool) + 1]
    v   <- permute_item(src)
    filled <- fill_pilots(v)
    e <- evidence_added(filled, "null_item")
    data.frame(group = group, source = src,
               t_max = e[["t_max"]], q_max = e[["q_max"]],
               d_max = rank_of(v), span = span_of(filled, "null_item"),
               max_r = {
                 r <- suppressWarnings(cor(v, raw, use = "pairwise.complete.obs",
                                           method = "spearman"))
                 n <- colSums(!is.na(v) & !is.na(raw))
                 max(abs(r[n >= 60]), na.rm = TRUE)
               },
               rest_r = rest_correlation(v, HOST))
  }))
}))

# ---- the six statistics, named by what they are ------------------------------
# The first four relate the item to a policy slider; the last two relate it to
# the rest of the survey and never touch a slider.
CRITERIA <- c(t_max  = "max |t|",
              q_max  = "max |beta(tau)| std",
              d_max  = "max |Somers' D|",
              span   = "max 90% range of b x",
              max_r  = "max |Spearman rho|",
              rest_r = "|item-rest rho|")
SLIDER <- c("t_max", "q_max", "d_max", "span")
SURVEY <- c("max_r", "rest_r")

items <- data.frame(item = ITEMS, block = factor(block_of[ITEMS], levels = BLOCK_LEVELS),
                    asked = ASKED[ITEMS], t_max = t_max[ITEMS], q_max = q_max[ITEMS],
                    d_max = d_max[ITEMS], span = span[ITEMS], max_r = max_r[ITEMS],
                    rest_r = rest_r[ITEMS], off_mode = spread[ITEMS], row.names = NULL)
items[!is.finite(items$d_max), "d_max"] <- NA   # an item that never varies

# z: how many standard deviations of the permuted items' own distribution the
# statistic sits above their average. Standardising rather than dividing, because
# the six nulls are on six different scales - a permuted item averages 0.14 on
# |item-rest rho| and 1.8 on max |t|.
null_mean <- sapply(names(CRITERIA), function(k)
  tapply(null_rows[[k]], null_rows$group, mean, na.rm = TRUE))
null_sd <- sapply(names(CRITERIA), function(k)
  tapply(null_rows[[k]], null_rows$group, sd, na.rm = TRUE))

zcol <- function(ks) paste0("z_", ks)
for (k in names(CRITERIA))
  items[[zcol(k)]] <- (items[[k]] - null_mean[items$asked, k]) / null_sd[items$asked, k]

items$slider_z <- apply(items[zcol(SLIDER)], 1, max, na.rm = TRUE)
items$survey_z <- apply(items[zcol(SURVEY)], 1, max, na.rm = TRUE)
items$best     <- pmax(items$slider_z, items$survey_z)
# Which of the six is the item's strongest piece of evidence: the shape in both
# figures, and the statistic the grey bar of figure B reaches.
items$carried_by <- factor(
  unname(CRITERIA[apply(items[zcol(names(CRITERIA))], 1,
                        function(v) which.max(replace(v, is.na(v), -Inf)))]),
  levels = unname(CRITERIA))
items <- items[order(items$best), ]

# The permuted items put through the same two maxima, so the figures can show
# the range those maxima covered rather than a percentile of them.
null_z <- null_rows
for (k in names(CRITERIA))
  null_z[[zcol(k)]] <- (null_rows[[k]] - null_mean[null_rows$group, k]) /
    null_sd[null_rows$group, k]
null_z$slider_z <- apply(null_z[zcol(SLIDER)], 1, max, na.rm = TRUE)
null_z$survey_z <- apply(null_z[zcol(SURVEY)], 1, max, na.rm = TRUE)

BAND <- list(slider = range(null_z$slider_z),
             survey = range(null_z$survey_z),
             single = range(unlist(null_z[zcol(names(CRITERIA))]), na.rm = TRUE))
items$inside <- items$slider_z <= BAND$slider[2] & items$survey_z <= BAND$survey[2]

write.csv(items, file.path(OUT, "item_validity.csv"), row.names = FALSE)

BENCH <- "beliefs_soci_4_scored"
cat("\n=== permuted items: mean (sd) per statistic and group ===\n")
print(round(null_mean, 2)); print(round(null_sd, 2))
cat("\n=== range the permuted items covered ===\n")
print(round(rbind(`four slider statistics, max` = BAND$slider,
                  `two item-item statistics, max` = BAND$survey,
                  `a single statistic` = BAND$single), 2))
cat("\n=== inside both bands:", sum(items$inside), "items ===\n")
print(as.character(items$item[items$inside]))
cat("\n=== benchmark ===\n")
print(cbind(items[items$item == BENCH, c("item", "asked", "carried_by")],
            round(items[items$item == BENCH, c(zcol(names(CRITERIA)), "slider_z",
                                               "survey_z")], 1)))
cat("\n=== the five strongest ===\n")
print(cbind(tail(items[c("item", "asked", "carried_by")], 5),
            round(tail(items[c("slider_z", "survey_z")], 5), 1)))

# =============================================================================
# The figures. Both axes are in z: standard deviations of the permuted items'
# own distribution, with 0 at their average. The grey bands are the range the
# permuted items themselves covered, so nothing on either figure is a threshold.
# =============================================================================
long <- do.call(rbind, lapply(names(CRITERIA), function(k) data.frame(
  item = items$item, block = items$block,
  statistic = factor(CRITERIA[[k]], levels = unname(CRITERIA)),
  z = items[[zcol(k)]], best = items$best)))
long$item <- factor(long$item, levels = items$item)

# One shape per statistic, carried by both figures.
SHAPES <- setNames(c(16, 17, 15, 18, 8, 13), unname(CRITERIA))
STAT_COLOURS <- setNames(c(viridisLite::mako(4, begin = 0.12, end = 0.74),
                           "#A6572F", "#D2996B"), unname(CRITERIA))
INSIDE <- items$item[items$inside]

HOW <- paste(
  "Permutation: each item's answers were dealt out again at random among the",
  "respondents of the pilots that were asked them, which keeps the item's",
  "marginal distribution,\nits sample size and its pilot means and breaks only",
  "its relation to the sliders and to the other items. The permuted column was",
  "then put through\nthe same six computations. Thirty permutations were drawn",
  "for each of the three asked-groups (both pilots; pilot 1 only; pilot 2 only)",
  "and\nz = (value - mean of that group's permuted items) / (sd of the same).")

# ---- figure A ----------------------------------------------------------------
fA <- ggplot(items, aes(survey_z, slider_z)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = BAND$slider[1], ymax = BAND$slider[2],
           fill = "grey85", alpha = 0.6) +
  annotate("rect", ymin = -Inf, ymax = Inf, xmin = BAND$survey[1], xmax = BAND$survey[2],
           fill = "grey85", alpha = 0.6) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_point(aes(colour = block, shape = carried_by), size = 2) +
  geom_point(data = subset(items, item == BENCH), shape = 21, size = 4.6,
             colour = WARM, stroke = 0.7) +
  geom_text(data = subset(items, inside | item == BENCH), aes(label = item),
            size = 1.8, hjust = -0.13, colour = "grey30", check_overlap = TRUE) +
  annotate("text", x = -1.95, y = BAND$slider[2], vjust = -0.6, hjust = 0, size = 2.5,
           colour = "grey45", label = "range covered by the permuted items") +
  scale_colour_manual(values = LINE_COLOURS, name = "block", drop = TRUE) +
  scale_shape_manual(values = SHAPES, name = "strongest statistic", drop = FALSE) +
  guides(colour = guide_legend(order = 1, override.aes = list(shape = 16, size = 2.2)),
         shape  = guide_legend(order = 2, override.aes = list(colour = "black", size = 2.2))) +
  scale_x_continuous(breaks = -2:9) +
  scale_y_continuous(breaks = -2:9) +
  coord_cartesian(xlim = c(-2, 8.8), ylim = c(-2, 8.5)) +
  labs(x = "largest z over the two item-item statistics",
       y = "largest z over the four slider statistics",
       title = "Figure A. Item evidence against the slider and against the rest of the survey",
       caption = paste(
         "Slider statistics: max |t|, max |beta(tau)| standardised, max |Somers' D|,",
         "max 90% range of b x. Item-item statistics: max |Spearman rho|,",
         "|item-rest rho|.\nEach is computed for each of the nine sliders and kept at",
         "its largest value. Grey bands: the range the permuted items covered on the",
         "same two maxima.\nEvery item inside both bands is named; the circled item is",
         "beliefs_soci_4_scored.\n\n", HOW)) +
  policy_theme +
  theme(legend.position = "right", legend.title = element_text(size = 8),
        legend.text = element_text(size = 7.5), legend.key.height = unit(0.75, "lines"),
        plot.caption = element_text(size = 6.6, lineheight = 1.15))
png_it("v_a_triage_plane.png", fA, 10.5, 7.5)

# ---- figure B ----------------------------------------------------------------
fB <- ggplot(long, aes(z, item)) +
  annotate("rect", xmin = BAND$single[1], xmax = BAND$single[2], ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_segment(data = items, inherit.aes = FALSE,
               aes(y = item, yend = item, x = pmin(0, best), xend = best),
               colour = "grey78", linewidth = 0.35) +
  geom_point(aes(colour = statistic, shape = statistic), size = 1.5, na.rm = TRUE) +
  scale_colour_manual(values = STAT_COLOURS, name = NULL) +
  scale_shape_manual(values = SHAPES, name = NULL) +
  scale_x_continuous(limits = c(-3, 12), breaks = seq(-2, 12, 2), oob = scales::squish) +
  labs(x = "z against the permuted items", y = NULL,
       title = "Figure B. The six statistics of every item",
       caption = paste(
         "One mark per statistic per item; the grey bar runs from zero to the item's",
         "largest z, and items are ordered by it. Grey band: the range the permuted",
         "items\ncovered on a single statistic. A missing mark is a statistic the item",
         "cannot be scored on, which happens only for an item whose answers never vary.",
         "\nBrown labels: items inside both bands of figure A. Values beyond 12 are drawn",
         "at the edge.\n\n", HOW)) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.6, colour = ifelse(
          levels(long$item) %in% INSIDE, WARM, "grey25")),
        legend.position = "top", legend.text = element_text(size = 7.5),
        panel.grid.major.y = element_line(linewidth = 0.15),
        plot.caption = element_text(size = 6.6, lineheight = 1.15))
png_it("v_b_evidence_profile.png", fB, 9.5, 13)

cat("\nbenchmark inside both bands:", items$inside[items$item == BENCH], "\n")
