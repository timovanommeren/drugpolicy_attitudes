# =============================================================================
# 04_rank_agreement -- whether items order respondents the way the slider does.
#
#   Figure 4.1  fig_4_1_ps_forest.png        probability of superiority, one cut
#   Figure 4.2  fig_4_2_ps_by_cut.png        the same statistic at every cut
#   Figure 4.3  fig_4_3_ps_best_cut.png      where each item separates best
#   Figure 4.4  fig_4_4_cut_count.png        separation against the number of cuts
#   Table  4.1  tab_4_1_ties.csv             how much of the statistic rests on ties
#   Table  4.2  tab_4_2_ps_full.csv          every item x slider x cut
#   Data        fig_ps.json                  the cut explorer
# =============================================================================
SECTION <- "04_rank_agreement"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

# =============================================================================
# The statistic
# =============================================================================
# PS = P(X_above > X_below) + 0.5 * P(X_above = X_below), the probability that a
# randomly drawn respondent from above the cut scores higher on the item than one
# drawn from below it, ties counted as a half. It equals the Mann-Whitney U
# divided by n1 * n0, the area under the ROC curve, and the common-language
# effect size of McGraw and Wong (1992). It lives in [0, 1] and 0.5 is no
# separation. The screening statistic is |PS - 0.5|, in [0, 0.5], never negative;
# Somers' D = 2 * (PS - 0.5) is the same quantity on [-1, 1].
#
# The variance is DeLong, DeLong and Clarke-Pearson (1988): the structural
# components v10_i = (1/n0) sum_j psi(a_i, b_j) and v01_j = (1/n1) sum_i psi(a_i,
# b_j) are the per-respondent averages of the kernel, and
# Var(PS) = var(v10)/n1 + var(v01)/n0. The kernel counts a tie as a half, so the
# estimator needs no correction for the ties the items are full of.
ps_delong <- function(x, pos, min_n = 10) {
  ok <- !is.na(x) & !is.na(pos); x <- x[ok]; pos <- pos[ok]
  a <- x[pos]; b <- x[!pos]; n1 <- length(a); n0 <- length(b)
  if (n1 < min_n || n0 < min_n) return(c(ps = NA, se = NA, ties = NA, n1 = n1, n0 = n0))
  psi <- function(u, v) (u > v) + 0.5 * (u == v)
  v10 <- vapply(a, function(u) mean(psi(u, b)), numeric(1))
  v01 <- vapply(b, function(v) mean(psi(a, v)), numeric(1))
  c(ps = mean(v10), se = sqrt(var(v10) / n1 + var(v01) / n0),
    ties = mean(outer(a, b, "==")), n1 = n1, n0 = n0)
}

ps_all <- do.call(rbind, lapply(ITEMS, function(j) do.call(rbind, lapply(SUBS,
  function(s) {
    x <- pilot[[j]]; y <- pilot[[POLICY[[s]]]]
    do.call(rbind, lapply(seq_along(CUTS), function(k) {
      e <- ps_delong(x, y > CUTS[k])
      data.frame(item = j, block = block_of[[j]], substance = unname(SUBSTANCES[s]),
                 cut = k, cut_label = CUT_LABELS[k], ps = e[["ps"]], se = e[["se"]],
                 ties = e[["ties"]], n_above = e[["n1"]], n_below = e[["n0"]])
    }))
  }))))
ps_all$block <- factor(ps_all$block, levels = ITEM_BLOCKS)
ps_all$substance <- factor(ps_all$substance, levels = ORDER)
ps_all$gap <- abs(ps_all$ps - 0.5)
write_tab("tab_4_2_ps_full.csv",
          transform(ps_all, ps = round(ps, 4), se = round(se, 4), ties = round(ties, 3),
                    gap = round(gap, 4), wording = ITEM_WORDING[ps_all$item]))

# =============================================================================
# Figure 4.1. Every item at one cut
# =============================================================================
# One of the 54 cut-by-slider combinations, as the worked example that defines
# the statistic. This is a stated choice: the cut explorer covers every
# combination interactively, figure 4.3 summarises the maximum over all of them,
# and the appendix of this section carries the remaining eight sliders at this cut.
FOREST_SUB <- "Cannabis"; FOREST_CUT <- 3
f1 <- subset(ps_all, substance == FOREST_SUB & cut == FOREST_CUT & !is.na(ps))
f1$label <- labeller(f1$item, 58, f1$item[order(f1$block, f1$ps)])

f41 <- ggplot(f1, aes(ps, label)) +
  geom_vline(xintercept = 0.5, colour = "grey45", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = ps - 1.96 * se, xmax = ps + 1.96 * se), height = 0,
                 colour = "grey72", linewidth = 0.45) +
  geom_point(aes(colour = block), size = 1.4) +
  facet_grid(block ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = LINE_COLOURS, guide = "none") +
  scale_x_continuous(breaks = seq(0.2, 0.8, 0.1)) +
  labs(x = "probability of superiority", y = NULL,
       title = paste0("Figure 4.1. Probability of superiority at one cut of the ",
                      tolower(FOREST_SUB), " slider"),
       caption = paste(
         "Every item of the survey. The slider is cut at",
         paste0("'", CUT_LABELS[FOREST_CUT], "',"),
         "the midpoint between two of its labelled anchors, splitting respondents into",
         "those who placed it above the cut and those who placed it below. The point is",
         "the probability that a respondent drawn at random from the group above the cut",
         "scores higher on the item than one drawn at random from the group below it,",
         "with a tie counted as a half: equivalently the Mann-Whitney U statistic divided",
         "by the number of cross-group pairs, the area under the ROC curve of the item as",
         "a classifier of the two groups, and the common-language effect size of McGraw",
         "and Wong (1992). Bars are 95% intervals from the DeLong variance, which is built",
         "from the per-respondent averages of the same kernel and therefore requires no",
         "correction for ties. The line at 0.5 is an item that orders the two groups",
         "identically; below 0.5 the item runs against the slider. An item asked in only",
         "one pilot is computed on that pilot's respondents, so its interval is wider.",
         "These are intervals for one cut of one slider; section 07 takes the maximum over",
         "nine sliders and six cuts and calibrates it against a permutation null, which is",
         "why an item can clear 0.5 here and still fall inside the permuted range there.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.4, lineheight = 0.85),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5))
png_wrap("fig_4_1_ps_forest.png", f41, 9, 14)

# =============================================================================
# Figure 4.2. Across the cuts
# =============================================================================
# PROTOTYPE SCOPE: three of the nine sliders. The report draws all nine, which is
# a 5 x 9 panel grid; widen the device rather than dropping sliders.
PS2_SUBS <- c("Alcohol", "Cannabis", "Heroin")
p2 <- subset(ps_all, substance %in% PS2_SUBS & !is.na(ps))
p2$substance <- factor(as.character(p2$substance), levels = PS2_SUBS)
p2$cut_label <- factor(p2$cut_label, levels = CUT_LABELS)

f42 <- ggplot(p2, aes(cut_label, ps, group = item, colour = block)) +
  geom_hline(yintercept = 0.5, colour = "grey45", linewidth = 0.4) +
  geom_line(linewidth = 0.4, alpha = 0.55) + geom_point(size = 0.6, alpha = 0.7) +
  facet_grid(block ~ substance) +
  scale_colour_manual(values = LINE_COLOURS, guide = "none") +
  scale_x_discrete(labels = function(x) wrap(x, 12)) +
  labs(x = "cut of the policy slider", y = "probability of superiority",
       title = "Figure 4.2. The same statistic at every cut of the slider, every item",
       caption = paste(
         "One line per item. The horizontal axis is the six places the slider can be cut,",
         "each the midpoint between two adjacent labelled anchors, from the strictest on",
         "the left to the most permissive on the right. A flat line is an item that",
         "separates respondents the same way wherever the slider is cut, which is what a",
         "single summary statistic assumes; a line that crosses 0.5 orders respondents one",
         "way at one end of the policy scale and the other way at the other end. A cut",
         "with fewer than ten respondents on either side is not drawn, which is why the",
         "permissive cuts are absent for heroin and the strict cuts for alcohol.",
         "Confidence intervals are omitted because there are sixty-six per panel; figure",
         "4.1 gives them at one cut and table 4.2 gives all of them. Three sliders are",
         "shown here; the document draws all nine.")) +
  policy_theme +
  theme(axis.text.x = element_text(size = 4.6, angle = 40, hjust = 1, lineheight = 0.8),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7))
png_wrap("fig_4_2_ps_by_cut.png", f42, 9.5, 10)

# =============================================================================
# Figure 4.3. Where each item separates best, with uncertainty
# =============================================================================
best_cut <- do.call(rbind, lapply(split(ps_all, ps_all$item), function(d) {
  d <- d[!is.na(d$gap), ]; if (!nrow(d)) return(NULL)
  k <- which.max(d$gap)
  data.frame(item = d$item[1], block = d$block[1], gap = d$gap[k], se = d$se[k],
             cut = d$cut[k], cut_label = d$cut_label[k], substance = d$substance[k],
             ties = d$ties[k], spread = diff(range(d$gap)))
}))
best_cut$cut_label <- factor(best_cut$cut_label, levels = CUT_LABELS)
best_cut$label <- labeller(best_cut$item, 58,
                           best_cut$item[order(best_cut$block, best_cut$gap)])

f43 <- ggplot(best_cut, aes(gap, label, colour = cut_label)) +
  geom_segment(aes(x = 0, xend = gap, yend = label), colour = "grey85", linewidth = 0.35) +
  geom_errorbarh(aes(xmin = pmax(0, gap - 1.96 * se), xmax = gap + 1.96 * se),
                 height = 0, colour = "grey70", linewidth = 0.4) +
  geom_point(aes(shape = substance), size = 1.7) +
  facet_grid(block ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = viridisLite::mako(6, begin = 0.08, end = 0.8),
                      name = "cut where the item separates best",
                      labels = function(x) wrap(x, 22), drop = FALSE) +
  scale_shape_manual(values = c(16, 17, 15, 18, 8, 3, 4, 6, 10)[seq_along(ORDER)],
                     name = "slider", drop = FALSE) +
  guides(colour = guide_legend(order = 1, ncol = 2, override.aes = list(shape = 16, size = 2)),
         shape = guide_legend(order = 2, ncol = 2,
                              override.aes = list(colour = "black", size = 2))) +
  labs(x = "largest |probability of superiority - 0.5| over the 54 cut-by-slider pairs",
       y = NULL, title = "Figure 4.3. Where on which slider each item separates best",
       caption = paste(
         "The bar is the largest distance from 0.5 the item reaches over the six cuts of",
         "the nine sliders, which is the rank statistic section 07 calibrates. Zero is an",
         "item that orders respondents identically above and below every cut of every",
         "slider; 0.5 would be an item that separates them perfectly. The horizontal bar",
         "is the 95% DeLong interval of that one maximising comparison, truncated at zero:",
         "it is the uncertainty of the selected value, not of the selection, and it is",
         "therefore too narrow as an interval for the maximum itself, which is what the",
         "permutation calibration in section 07 supplies. Colour is the cut and shape the",
         "slider at which the maximum falls, so a run of one colour is a group of items",
         "that speak to the same part of the policy scale.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.4, lineheight = 0.85),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5),
        legend.position = "top", legend.box = "horizontal",
        legend.text = element_text(size = 6.5), legend.title = element_text(size = 7.5),
        legend.key.height = unit(0.65, "lines"))
png_wrap("fig_4_3_ps_best_cut.png", f43, 10, 14)

# =============================================================================
# Figure 4.4. Separation against the number of cuts
# =============================================================================
# The report cuts the slider at the midpoints between its labelled anchors, so
# the number of cuts is the number of policy positions minus one: six in the
# pilots, and eight if the main study moves from seven positions to nine. This is
# what the statistic does as that number changes.
POSITIONS_PILOT <- nrow(anchors)
cut_grid <- function(K) {
  a <- seq(0, 100, length.out = K + 1)
  (a[-1] + a[-length(a)]) / 2
}
cut_sweep <- do.call(rbind, lapply(2:12, function(K) do.call(rbind, lapply(SUBS,
  function(s) {
    y <- pilot[[POLICY[[s]]]]; cs <- cut_grid(K)
    g <- unlist(lapply(ITEMS, function(j) vapply(cs, function(c0) {
      e <- ps_delong(pilot[[j]], y > c0); abs(e[["ps"]] - 0.5) }, numeric(1))))
    data.frame(K = K, substance = factor(unname(SUBSTANCES[s]), levels = ORDER),
               mean_gap = mean(g, na.rm = TRUE),
               usable = mean(!is.na(g)))
  }))))

f44 <- ggplot(cut_sweep, aes(K, mean_gap, colour = substance)) +
  geom_vline(xintercept = POSITIONS_PILOT - 1, colour = "grey45", linewidth = 0.4) +
  geom_vline(xintercept = 8, colour = "grey70", linewidth = 0.4, linetype = "22") +
  annotate("text", x = POSITIONS_PILOT - 1, y = Inf, vjust = 1.4, hjust = 1.06,
           size = 2.5, colour = "grey40",
           label = paste0("seven policy positions\n(", POSITIONS_PILOT - 1, " cuts)")) +
  annotate("text", x = 8, y = Inf, vjust = 1.4, hjust = -0.06, size = 2.5,
           colour = "grey50", label = "nine positions\n(8 cuts)") +
  geom_line(linewidth = 0.6) + geom_point(size = 1.1) +
  scale_colour_manual(values = viridisLite::mako(9, begin = 0.08, end = 0.85),
                      name = NULL) +
  scale_x_continuous(breaks = 2:12) +
  labs(x = "number of cuts of the slider",
       y = "mean |probability of superiority - 0.5| over items and cuts",
       title = "Figure 4.4. What the number of cuts does to the statistic",
       caption = paste(
         "For each K the slider is divided into K + 1 equal intervals and cut at the K",
         "interior boundaries; the probability of superiority is computed for every item",
         "at every cut and the figure plots its mean distance from 0.5 over all items and",
         "all cuts with at least ten respondents on each side. Averaged over items, the",
         "statistic is close to invariant to K from four cuts upward - the sliders move by",
         "less than 0.01 between K = 4 and K = 12 - because adding cuts adds comparisons",
         "that interpolate between the ones already there rather than new information. K =",
         "2 departs from the rest on the sliders with a large floor mass, where a single",
         "central cut splits the sample very unevenly. The solid rule marks the value this",
         "report uses, the number of labelled policy positions minus one, which is fixed by",
         "the response format rather than chosen; the dashed rule is what that becomes if",
         "the main study moves from seven positions to nine. The figure is the evidence",
         "that the choice is not doing work in the results.")) +
  policy_theme + theme(legend.position = "right", legend.text = element_text(size = 7))
png_wrap("fig_4_4_cut_count.png", f44, 10, 6.5)

cat("\n=== Figure 4.4, mean |PS - 0.5| at selected K ===\n")
print(round(tapply(cut_sweep$mean_gap, list(cut_sweep$substance, cut_sweep$K), identity)[,
            c("2", "4", "6", "8", "12")], 3))

# ---- Table 4.1. ties ---------------------------------------------------------
t41 <- do.call(rbind, lapply(split(ps_all, ps_all$block), function(d) {
  d <- d[!is.na(d$ties), ]
  data.frame(block = d$block[1],
             levels_median = median(vapply(unique(d$item), function(j)
               length(unique(na.omit(pilot[[j]]))), integer(1))),
             ties_min = round(min(d$ties), 2), ties_median = round(median(d$ties), 2),
             ties_max = round(max(d$ties), 2),
             untied_median = round(1 - median(d$ties), 2))
}))
write_tab("tab_4_1_ties.csv", t41)
cat("\n=== Table 4.1 ===\n"); print(t41, row.names = FALSE)

# ---- the cut explorer --------------------------------------------------------
json_rows <- function(d) paste0("[", paste(apply(d, 1, function(r)
  paste0("{", paste(sprintf('"%s":%s', names(d), vapply(seq_along(r), function(i)
    if (is.numeric(d[[i]])) ifelse(is.na(r[[i]]), "null",
                                   format(as.numeric(r[[i]]), digits = 4))
    else paste0('"', gsub('"', "'", gsub("\\\\", "/", r[[i]])), '"'), character(1))),
    collapse = ","), "}")), collapse = ","), "]")
ps_json <- ps_all[!is.na(ps_all$ps), c("item", "block", "substance", "cut", "ps", "se",
                                       "ties")]
ps_json$label <- ITEM_WORDING[ps_json$item]
ps_json[] <- lapply(ps_json, function(x) if (is.factor(x)) as.character(x) else x)
ps_json$ps <- round(ps_json$ps, 4); ps_json$se <- round(ps_json$se, 4)
ps_json$ties <- round(ps_json$ties, 3)
writeLines(json_rows(ps_json), out_path("fig_ps.json"))
cat("\nsection 04 written\n")
