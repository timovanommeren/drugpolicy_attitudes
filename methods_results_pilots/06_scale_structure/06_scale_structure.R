# =============================================================================
# 06_scale_structure -- whether each block behaves as one scale.
#
#   Figure 6.1  fig_6_1_item_rest.png      corrected item-rest correlations
#   Figure 6.2  fig_6_2_parallel.png       parallel analysis of each block
#   Figure 6.3  fig_6_3_loadings.png       first-component loadings
#   Table  6.1  tab_6_1_dimensions.csv     one row per candidate composite
#   Table  6.2  tab_6_2_pairwise_n.csv     item pairs sharing no respondent
# =============================================================================
SECTION <- "06_scale_structure"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

# The behaviour block is analysed within pilot, for the reason section 02 gives:
# no behaviour item was asked in both pilots, so its two item sets never share a
# respondent and a pooled "block" is two scales, not one.
MULTI <- c("beliefs", "behaviour (pilot 1)", "behaviour (pilot 2)", "own use", "emotions")
UNIT_ITEMS <- c(setNames(BLOCKS[c("beliefs", "own use", "emotions")],
                         c("beliefs", "own use", "emotions")),
                setNames(lapply(1:2, function(k) intersect(
                  BLOCKS$behaviour, names(ASKED)[ASKED == paste("pilot", k, "only")])),
                  c("behaviour (pilot 1)", "behaviour (pilot 2)")))
UNIT_ROWS <- setNames(lapply(MULTI, function(b)
  if (grepl("^behaviour", b)) pilot$pilot == as.integer(sub(".*(\\d)\\)$", "\\1", b))
  else rep(TRUE, nrow(pilot))), MULTI)
block_matrix <- function(b) item_matrix(UNIT_ITEMS[[b]])[UNIT_ROWS[[b]], , drop = FALSE]
item_matrix <- function(js) {
  m <- as.matrix(pilot[js]); colnames(m) <- js
  m[, apply(m, 2, function(x) sd(x, na.rm = TRUE) > 0 & sum(!is.na(x)) > 20), drop = FALSE]
}

# Items asked in only one pilot have no respondent in common with items asked
# only in the other, so the correlation matrix is pairwise-complete and its
# negative eigenvalues are floored before any decomposition.
pair_cor <- function(m) {
  r <- suppressWarnings(cor(m, use = "pairwise.complete.obs", method = "spearman"))
  r[!is.finite(r)] <- 0; diag(r) <- 1
  n <- crossprod(!is.na(m)); off <- n[upper.tri(n)]
  e <- eigen(r, symmetric = TRUE); psd_before <- min(e$values)
  if (psd_before < 1e-8) {
    e$values <- pmax(e$values, 1e-8)
    r <- cov2cor(e$vectors %*% diag(e$values) %*% t(e$vectors))
  }
  list(r = r, n = max(20, median(off[off > 0])), n_min = min(off),
       n_zero = sum(off == 0), n_pairs = length(off), psd_before = psd_before)
}

# =============================================================================
# Figure 6.1. Corrected item-rest correlation
# =============================================================================
# The corrected item-rest correlation is the Spearman rank correlation between
# the item and the mean of the standardised OTHER items of its block, the item
# itself left out of that mean. Leaving it out is what "corrected" means: an item
# correlated with a total that contains it is correlated with itself, which
# inflates the statistic by roughly 1/k. The rank form is used because the items
# are three-, four- and seven-level ordinal and one block is binary, where a
# Pearson correlation is bounded away from one by the marginals alone.
rest_tbl <- do.call(rbind, lapply(MULTI, function(b) {
  m <- block_matrix(b)
  r <- vapply(colnames(m), function(j) {
    rest <- rowMeans(scale(m[, setdiff(colnames(m), j), drop = FALSE]), na.rm = TRUE)
    suppressWarnings(cor(m[, j], rest, use = "pairwise.complete.obs", method = "spearman"))
  }, numeric(1))
  data.frame(block = b, item = colnames(m), rest_r = r)
}))
rest_tbl$block <- factor(rest_tbl$block, levels = MULTI)
rest_tbl$label <- labeller(rest_tbl$item, 58,
                           rest_tbl$item[order(rest_tbl$block, rest_tbl$rest_r)])

f61 <- ggplot(rest_tbl, aes(rest_r, label)) +
  annotate("rect", xmin = -Inf, xmax = 0.30, ymin = -Inf, ymax = Inf, fill = "grey94") +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_vline(xintercept = 0.30, colour = "grey55", linewidth = 0.4, linetype = "dashed") +
  geom_segment(aes(x = 0, xend = rest_r, yend = label), colour = "grey75",
               linewidth = 0.35) +
  geom_point(aes(colour = block), size = 1.6) +
  facet_grid(block ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = LINE_COLOURS, guide = "none") +
  scale_x_continuous(breaks = seq(-0.4, 0.8, 0.2)) +
  labs(x = "corrected item-rest correlation (Spearman)", y = NULL,
       title = "Figure 6.1. How each item relates to the rest of its own block",
       caption = paste(
         "The Spearman rank correlation between the item and the mean of the standardised",
         "remaining items of the same block, with the item itself excluded from that rest",
         "score; excluding it is what makes the statistic corrected, since an item",
         "correlated with a total containing it is in part correlated with itself. The",
         "dashed line at 0.30 is the conventional floor for retaining an item in a scale",
         "(Nunnally and Bernstein 1994; Clark and Watson 1995) and the shaded region is",
         "everything below it. A value near zero means the item shares no rank order with",
         "the block it was written for; a negative value means it runs against that block",
         "after reverse scoring. Correlations are pairwise-complete, so an item only one",
         "pilot asked is computed on that pilot's respondents.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.6, lineheight = 0.85),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5))
png_wrap("fig_6_1_item_rest.png", f61, 8.5, 13)

# =============================================================================
# Figure 6.2. Parallel analysis
# =============================================================================
set.seed(20260916)
par_analysis <- function(m, reps = 200) {
  if (ncol(m) < 3) return(NULL)
  pc <- pair_cor(m)
  obs <- eigen(pc$r, only.values = TRUE)$values
  sim <- replicate(reps, eigen(cor(matrix(rnorm(pc$n * ncol(m)), pc$n),
                                   method = "spearman"), only.values = TRUE)$values)
  data.frame(component = seq_along(obs), observed = obs,
             random95 = apply(sim, 1, quantile, 0.95), n = pc$n, k = ncol(m),
             n_zero = pc$n_zero, n_pairs = pc$n_pairs)
}
pa <- do.call(rbind, lapply(MULTI, function(b) {
  d <- par_analysis(block_matrix(b)); if (is.null(d)) return(NULL)
  d$block <- factor(b, levels = MULTI)
  d$note <- sprintf("%d items, median n = %d per pair, %d components retained; %d of %d pairs share no respondent",
                    d$k[1], d$n[1], sum(d$observed > d$random95), d$n_zero[1], d$n_pairs[1])
  d
}))
pa_long <- rbind(data.frame(pa[c("block", "component", "note")], what = "observed",
                            value = pa$observed),
                 data.frame(pa[c("block", "component", "note")],
                            what = "95th percentile of random data", value = pa$random95))
pa_long$what <- factor(pa_long$what, levels = c("observed",
                                                "95th percentile of random data"))

f62 <- ggplot(subset(pa_long, component <= 12), aes(component, value, colour = what)) +
  geom_hline(yintercept = 1, colour = "grey92", linewidth = 0.3) +
  geom_line(linewidth = 0.55) + geom_point(size = 1.2) +
  geom_text(data = unique(pa[c("block", "note")]), inherit.aes = FALSE,
            aes(x = 12, y = Inf, label = wrap(note, 40)), hjust = 1, vjust = 1.2,
            size = 2.2, colour = "grey40", lineheight = 0.95) +
  facet_wrap(~ block, nrow = 2, scales = "free_y") +
  scale_colour_manual(values = c(observed = DARK,
                                 `95th percentile of random data` = WARM), name = NULL) +
  scale_x_continuous(breaks = seq(2, 12, 2)) +
  labs(x = "component", y = "eigenvalue",
       title = "Figure 6.2. Parallel analysis of each multi-item block",
       caption = paste(
         "Eigenvalues of the Spearman correlation matrix of the block against the 95th",
         "percentile of the eigenvalues of 200 correlation matrices of independent normal",
         "data with the same number of items and the block's median number of respondents",
         "per pair (Horn 1965). A component is retained while the observed value exceeds",
         "the random one. One retained component is the condition under which a",
         "unit-weighted mean of the block represents a single dimension; more than one",
         "means such a mean adds distinct dimensions together. Because some items were",
         "asked in only one pilot, no respondent answered every item of the beliefs,",
         "behaviour or emotions block: the matrix is pairwise-complete and its negative",
         "eigenvalues are floored at zero before the decomposition, which is reported",
         "in table 6.2. The behaviour block is analysed within pilot because its two item",
         "sets share no respondent at all.")) +
  policy_theme + theme(legend.position = "top")
png_wrap("fig_6_2_parallel.png", f62, 9.5, 7)

# =============================================================================
# Figure 6.3. First-component loadings
# =============================================================================
load_tbl <- do.call(rbind, lapply(MULTI, function(b) {
  m <- block_matrix(b); pc <- pair_cor(m)
  e <- eigen(pc$r, symmetric = TRUE)
  l <- e$vectors[, 1] * sqrt(e$values[1]); names(l) <- colnames(m)
  if (mean(l) < 0) l <- -l
  data.frame(block = factor(b, levels = MULTI), item = names(l), loading = l,
             ratio = max(abs(l)) / min(abs(l)))
}))
load_tbl$label <- labeller(load_tbl$item, 58,
                           load_tbl$item[order(load_tbl$block, load_tbl$loading)])

f63 <- ggplot(load_tbl, aes(loading, label)) +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_segment(aes(x = 0, xend = loading, yend = label), colour = "grey75",
               linewidth = 0.35) +
  geom_point(aes(colour = block), size = 1.6) +
  geom_text(data = unique(load_tbl[c("block", "ratio")]), inherit.aes = FALSE,
            aes(x = Inf, y = Inf, label = sprintf("largest / smallest |loading| = %.1f",
                                                  ratio)),
            hjust = 1.05, vjust = 1.6, size = 2.3, colour = "grey40") +
  facet_grid(block ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = LINE_COLOURS, guide = "none") +
  labs(x = "loading on the first principal component of the block", y = NULL,
       title = "Figure 6.3. How equally the items load on their block",
       caption = paste(
         "The loading of each item on the first principal component of its own block, read",
         "off the pairwise-complete Spearman correlation matrix, with the sign of the",
         "component set so that the mean loading is positive. A unit-weighted mean gives",
         "every item the same weight, which reproduces the component exactly when the",
         "loadings are equal and approximately when they are close; McNeish and Wolf (2020)",
         "show that such a mean distorts the construct when they are not. The ratio of the",
         "largest to the smallest absolute loading is printed for each block, and section",
         "03 reports it beside every composite it builds.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.6, lineheight = 0.85),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5))
png_wrap("fig_6_3_loadings.png", f63, 8.5, 13)

# =============================================================================
# Table 6.1. Candidate composites
# =============================================================================
# The emotion items cross seven targets with four emotions, so "the emotions
# block" is one of three possible groupings. Each candidate is put through the
# same three tests, and the table is what section 03 points to when it says which
# composites the data support.
emo <- grep("^emo_", ITEMS, value = TRUE)
emo_target  <- sub("^emo_([a-z]+)_.*$", "\\1", emo)
emo_feeling <- sub("^emo_[a-z]+_", "", emo)
CANDIDATES <- c(
  lapply(setNames(MULTI, MULTI), function(b) UNIT_ITEMS[[b]]),
  setNames(split(emo, emo_target),  paste("emotions by target:", sort(unique(emo_target)))[
    match(sort(unique(emo_target)), sort(unique(emo_target)))]),
  setNames(split(emo, emo_feeling), paste("emotions by feeling:", sort(unique(emo_feeling)))[
    match(sort(unique(emo_feeling)), sort(unique(emo_feeling)))]))
names(CANDIDATES) <- c(MULTI, paste("emotions by target:", names(split(emo, emo_target))),
                       paste("emotions by feeling:", names(split(emo, emo_feeling))))

# Within one target the four emotions split by valence - angry and afraid
# against hopeful and happy - so a composite over a target is only coherent once
# the two negative emotions are reverse-scored. Both versions are tabulated.
NEGATIVE <- c("boos", "bang_bezorgd")
flip <- function(m) {
  neg <- sub("^emo_[a-z]+_", "", colnames(m)) %in% NEGATIVE
  for (k in which(neg)) m[, k] <- max(m[, k], na.rm = TRUE) - m[, k]
  m
}
CANDIDATES <- c(CANDIDATES, setNames(split(emo, emo_target),
  paste("emotions by target, valence aligned:", names(split(emo, emo_target)))))
ALIGNED <- grepl("valence aligned", names(CANDIDATES))

t61 <- do.call(rbind, lapply(seq_along(CANDIDATES), function(i) {
  nm <- names(CANDIDATES)[i]
  m <- item_matrix(CANDIDATES[[i]])
  if (nm %in% MULTI) m <- m[UNIT_ROWS[[nm]], , drop = FALSE]
  if (ALIGNED[i]) m <- flip(m)
  if (ncol(m) < 3) return(NULL)
  pc <- pair_cor(m); pa1 <- par_analysis(m, reps = 100)
  e <- eigen(pc$r, symmetric = TRUE)
  l <- e$vectors[, 1] * sqrt(e$values[1])
  rr <- vapply(colnames(m), function(j) {
    rest <- rowMeans(scale(m[, setdiff(colnames(m), j), drop = FALSE]), na.rm = TRUE)
    suppressWarnings(cor(m[, j], rest, use = "pairwise.complete.obs", method = "spearman"))
  }, numeric(1))
  data.frame(candidate = nm, k = ncol(m),
             components = sum(pa1$observed > pa1$random95),
             var_first = round(e$values[1] / ncol(m), 2),
             loading_ratio = round(max(abs(l)) / min(abs(l)), 1),
             rest_r_median = round(median(rr), 2), rest_r_min = round(min(rr), 2),
             below_030 = sum(rr < 0.30),
             pairs_no_overlap = pc$n_zero, pairs = pc$n_pairs)
}))
write_tab("tab_6_1_dimensions.csv", t61)
cat("\n=== Table 6.1. candidate composites ===\n"); print(t61, row.names = FALSE)

# ---- Table 6.2. the pairwise structure ---------------------------------------
t62 <- do.call(rbind, lapply(MULTI, function(b) {
  pc <- pair_cor(block_matrix(b))
  data.frame(block = b, items = length(UNIT_ITEMS[[b]]), pairs = pc$n_pairs,
             pairs_no_overlap = pc$n_zero, median_n = pc$n,
             smallest_eigenvalue = round(pc$psd_before, 4))
}))
write_tab("tab_6_2_pairwise_n.csv", t62)
cat("\n=== Table 6.2 ===\n"); print(t62, row.names = FALSE)
cat("\nsection 06 written\n")
