# =============================================================================
# 07_item_screening -- one calibrated table of evidence per item.
#
#   Figure 7.1  fig_7_1_triage.png       item evidence, slider against survey
#   Figure 7.2  fig_7_2_statistics.png   the six statistics of every item
#   Figure 7.3  fig_7_3_nulls.png        the permutation nulls
#   Table  7.1  tab_7_1_evidence.csv     the evidence table
#   Data        fig_a.json               the interactive version of figure 7.1
#
# Two permutation schemes, because the six statistics are of two kinds.
#
#   Slider statistics (max |t|, max |beta(tau)| std, max |PS - 0.5|,
#   max 90% range of b x) measure association between an item and a slider.
#   Their null permutes the SLIDER, once per draw, which breaks every item's
#   relation to it at a stroke and leaves the item-item structure and the
#   collinearity of the block untouched. One draw therefore yields a value for
#   all 66 items, so each item gets its own null rather than sharing a pooled one.
#
#   Item-item statistics (max |Spearman rho|, |item-rest rho|) do not involve
#   the slider at all and are invariant to permuting it. Their null permutes the
#   ITEM within the respondents who were asked it, which keeps its marginal
#   distribution, its sample size and its pilot means and breaks only its
#   relation to the other items.
# =============================================================================
SECTION <- "07_item_screening"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

B <- 200
set.seed(20260916)

CRIT <- c(t_max  = "max |t|",
          q_max  = "max |beta(tau)| std",
          d_max  = "max |prob. of superiority - 0.5|",
          span   = "max 90% range of b x",
          max_r  = "max |Spearman rho|",
          rest_r = "|item-rest rho|")
SLIDER_STATS <- c("t_max", "q_max", "d_max", "span")
SURVEY_STATS <- c("max_r", "rest_r")
SHAPES <- setNames(c(16, 17, 15, 18, 8, 13), unname(CRIT))

# The quantile statistic is taken over the identified quantiles only, in the
# observed data and in every permutation alike.
TAU_OK <- lapply(setNames(SUBS, SUBS), function(s)
  TAU5[TAU5 %in% round(identified(s, TAU5), 10)])
cat("identified quantiles used per slider:\n")
for (s in SUBS) cat(sprintf("  %-30s %s\n", SUBSTANCES[[s]],
                            paste(TAU_OK[[s]], collapse = " ")))

# ---- the four slider statistics of one vector of outcomes ---------------------
# midranks of every item, computed once: the probability of superiority of an
# item against any split of the respondents is a function of the item's midranks
# within that split, so a permuted slider needs no re-ranking.
MIDRANK <- sapply(ITEMS, function(j) {
  v <- pilot[[j]]; r <- rep(NA_real_, length(v)); r[!is.na(v)] <- rank(v[!is.na(v)])
  r })
XRANGE <- vapply(ITEMS, function(j)
  diff(quantile(pilot[[j]], c(0.05, 0.95), na.rm = TRUE)), numeric(1))

# Every block model to fit, once: for the behaviour block this is two models,
# one per pilot, because its two item sets share no respondent (section 02).
UNITS <- lapply(setNames(SUBS, SUBS), function(s)
  unlist(lapply(ITEM_BLOCKS, function(b) model_units(s, b)), recursive = FALSE))

slider_stats <- function(yperm) {
  t_max <- q_max <- span <- setNames(rep(-Inf, length(ITEMS)), ITEMS)
  for (s in SUBS) {
    taus <- TAU_OK[[s]]
    for (i in seq_along(UNITS[[s]])) {
      u <- UNITS[[s]][[i]]; fr <- u$frame; fr$y <- yperm[[s]][[i]]
      js <- u$items
      co <- summary(lm(unit_formula(u), fr))$coefficients
      k <- intersect(js, rownames(co))
      t_max[k] <- pmax(t_max[k], abs(co[k, "t value"]))
      span[k]  <- pmax(span[k], abs(co[k, "Estimate"]) * XRANGE[k])
      if (length(taus)) {
        f <- rq(unit_formula(u), taus, fr, method = "fn")
        cf <- as.matrix(coef(f))[js, , drop = FALSE]
        sdx <- vapply(fr[js], sd, numeric(1))
        q_max[js] <- pmax(q_max[js], apply(abs(cf) * sdx / sd(fr$y), 1, max))
      }
    }
  }
  list(t_max = t_max, q_max = q_max, span = span)
}

# The probability-of-superiority statistic works on the full sample rather than
# on a block model frame, so it is computed separately.
ps_stats <- function(yfull) {
  out <- setNames(rep(-Inf, length(ITEMS)), ITEMS)
  for (s in SUBS) {
    y <- yfull[[s]]
    for (k in seq_along(CUTS)) {
      above <- y > CUTS[k]
      v <- vapply(ITEMS, function(j) {
        ok <- !is.na(pilot[[j]]) & !is.na(above)
        n1 <- sum(above[ok]); n0 <- sum(!above[ok])
        if (n1 < 10 || n0 < 10) return(NA_real_)
        rr <- rank(pilot[[j]][ok])
        abs((sum(rr[above[ok]]) - n1 * (n1 + 1) / 2) / (n1 * n0) - 0.5)
      }, numeric(1))
      out <- pmax(out, ifelse(is.na(v), -Inf, v))
    }
  }
  out[!is.finite(out)] <- NA
  out
}

# ---- observed ----------------------------------------------------------------
obs_y <- lapply(setNames(SUBS, SUBS), function(s)
  lapply(UNITS[[s]], function(u) u$frame$y))
obs_yfull  <- lapply(setNames(SUBS, SUBS), function(s) pilot[[POLICY[[s]]]])
o <- slider_stats(obs_y)
o$d_max <- ps_stats(obs_yfull)

item_mat <- as.matrix(pilot[ITEMS])
survey_stats <- function(M) {
  R <- suppressWarnings(cor(M, use = "pairwise.complete.obs", method = "spearman"))
  R[!is.finite(R)] <- NA; diag(R) <- NA
  max_r <- apply(abs(R), 2, max, na.rm = TRUE)
  rest_r <- vapply(ITEMS, function(j) {
    js <- setdiff(BLOCKS[[block_of[[j]]]], j)
    js <- intersect(js, colnames(M))
    if (length(js) < 2) return(NA_real_)
    rest <- rowMeans(scale(M[, js, drop = FALSE]), na.rm = TRUE)
    abs(suppressWarnings(cor(M[, j], rest, use = "pairwise.complete.obs",
                             method = "spearman")))
  }, numeric(1))
  list(max_r = max_r, rest_r = rest_r)
}
os <- survey_stats(item_mat)

observed <- data.frame(item = ITEMS, block = factor(block_of[ITEMS], levels = ITEM_BLOCKS),
                       asked = ASKED[ITEMS], t_max = o$t_max[ITEMS], q_max = o$q_max[ITEMS],
                       d_max = o$d_max[ITEMS], span = o$span[ITEMS],
                       max_r = os$max_r[ITEMS], rest_r = os$rest_r[ITEMS],
                       row.names = NULL)

# ---- the null ----------------------------------------------------------------
cat("\ndrawing", B, "slider permutations ...\n")
null_slider <- vector("list", B)
for (i in seq_len(B)) {
  yp <- lapply(setNames(SUBS, SUBS), function(s)
    lapply(UNITS[[s]], function(u) sample(u$frame$y)))
  yf <- lapply(setNames(SUBS, SUBS), function(s) sample(pilot[[POLICY[[s]]]]))
  st <- slider_stats(yp); st$d_max <- ps_stats(yf)
  null_slider[[i]] <- vapply(SLIDER_STATS, function(k) st[[k]][ITEMS], numeric(length(ITEMS)))
  if (i %% 50 == 0) cat("  ", i, "\n")
}
cat("drawing", B, "item permutations ...\n")
null_survey <- vector("list", B)
for (i in seq_len(B)) {
  M <- item_mat
  for (j in ITEMS) {
    v <- M[, j]; ok <- !is.na(v); M[ok, j] <- sample(v[ok])
  }
  ss <- survey_stats(M)
  null_survey[[i]] <- cbind(max_r = ss$max_r[ITEMS], rest_r = ss$rest_r[ITEMS])
  if (i %% 50 == 0) cat("  ", i, "\n")
}

z_of <- function(obs, draws, k) {
  m <- vapply(draws, function(d) d[, k], numeric(length(ITEMS)))
  mu <- rowMeans(m, na.rm = TRUE); sdv <- apply(m, 1, sd, na.rm = TRUE)
  list(z = (obs - mu) / sdv, null_z = (m - mu) / sdv)
}
zz <- c(lapply(setNames(SLIDER_STATS, SLIDER_STATS),
               function(k) z_of(observed[[k]], null_slider, k)),
        lapply(setNames(SURVEY_STATS, SURVEY_STATS),
               function(k) z_of(observed[[k]], null_survey, k)))
for (k in names(CRIT)) observed[[paste0("z_", k)]] <- zz[[k]]$z

observed$slider_z <- apply(observed[paste0("z_", SLIDER_STATS)], 1, max, na.rm = TRUE)
observed$survey_z <- apply(observed[paste0("z_", SURVEY_STATS)], 1, max, na.rm = TRUE)
observed$best <- pmax(observed$slider_z, observed$survey_z)
observed$carried_by <- factor(unname(CRIT[apply(observed[paste0("z_", names(CRIT))], 1,
                                                function(r) names(CRIT)[which.max(r)])]),
                              levels = unname(CRIT))

# The band is the 95% range of the same maximum computed on the permuted draws,
# so it is the range an item with no relation to the slider (or to the rest of
# the survey) reaches by chance on the best of its four (or two) statistics.
null_max <- function(zl, keys) {
  m <- lapply(seq_len(B), function(i)
    do.call(pmax, lapply(keys, function(k) zl[[k]]$null_z[, i])))
  unlist(m)
}
BAND <- list(slider = quantile(null_max(zz, SLIDER_STATS), c(0.025, 0.975), na.rm = TRUE),
             survey = quantile(null_max(zz, SURVEY_STATS), c(0.025, 0.975), na.rm = TRUE),
             single = quantile(unlist(lapply(names(CRIT), function(k) zz[[k]]$null_z)),
                               c(0.025, 0.975), na.rm = TRUE))
observed$inside <- observed$slider_z <= BAND$slider[2] & observed$survey_z <= BAND$survey[2]
cat("\nbands (95% of the permuted draws):\n"); print(lapply(BAND, round, 2))
cat("items inside both bands:", sum(observed$inside), "\n")

HOW <- paste(
  "Permutation. The four slider statistics are calibrated by permuting the",
  "slider: in each of", B, "draws the answers on every slider are dealt out again at",
  "random among the respondents, which breaks every item's relation to it at once",
  "while leaving the items, their collinearity and the pilot structure untouched,",
  "so one draw yields a value for all 66 items and each item has its own null.",
  "The two item-item statistics are invariant to that permutation and are",
  "calibrated by permuting the item instead: in each of", B, "draws the item's answers",
  "are dealt out again among the respondents who were asked it, keeping its",
  "marginal distribution, its sample size and its pilot means. In both cases",
  "z = (observed - mean of that item's draws) / (sd of the same).")

# =============================================================================
# Figure 7.1. The triage plane
# =============================================================================
observed$label <- ITEM_WORDING[observed$item]
BAND_FILL <- "grey93"

f71 <- ggplot(observed, aes(survey_z, slider_z)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = BAND$slider[2],
           fill = BAND_FILL) +
  annotate("rect", ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = BAND$survey[2],
           fill = BAND_FILL) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_point(aes(colour = block, shape = carried_by), size = 2) +
  geom_text(data = subset(observed, inside), aes(label = wrap(label, 38)), size = 1.5,
            hjust = -0.06, lineheight = 0.95, colour = "grey30", check_overlap = TRUE) +
  annotate("text", x = -Inf, y = BAND$slider[2], vjust = -0.6, hjust = -0.05, size = 2.5,
           colour = "grey45", label = "range the permuted draws reach") +
  scale_colour_manual(values = LINE_COLOURS, name = "block", drop = TRUE) +
  scale_shape_manual(values = SHAPES, name = "strongest statistic", drop = FALSE) +
  guides(colour = guide_legend(order = 1, override.aes = list(shape = 16, size = 2.2)),
         shape = guide_legend(order = 2, override.aes = list(colour = "black", size = 2.2))) +
  labs(x = "largest z over the two item-item statistics",
       y = "largest z over the four slider statistics",
       title = "Figure 7.1. Item evidence against the slider and against the rest of the survey",
       caption = paste(
         "One point per item. The vertical axis is the largest z the item reaches over max",
         "|t|, max |beta(tau)| standardised over the identified quantiles, max |probability",
         "of superiority - 0.5| and max 90% range of b x; the horizontal axis the larger of",
         "max |Spearman rho| and |item-rest rho|. Colour is the block the item was written",
         "for and shape the statistic that carries it. The grey bands are the central 95%",
         "of the same two maxima computed on the permuted draws, so an item inside a band",
         "reaches a value a wholly unrelated item reaches by chance. Every item inside both",
         "bands is named by its wording.\n\n", HOW)) +
  policy_theme +
  theme(legend.position = "right", legend.title = element_text(size = 8),
        legend.text = element_text(size = 7.5), legend.key.height = unit(0.75, "lines"),
        plot.caption = element_text(size = 6.6, lineheight = 1.15))
png_wrap("fig_7_1_triage.png", f71, 11, 8, cpi = 13)

# =============================================================================
# Figure 7.2. The six statistics of every item
# =============================================================================
long <- do.call(rbind, lapply(names(CRIT), function(k) data.frame(
  item = observed$item, statistic = factor(CRIT[[k]], levels = unname(CRIT)),
  z = observed[[paste0("z_", k)]])))
ord <- observed$item[order(observed$best)]
long$label <- labeller(long$item, 62, ord)
observed$blabel <- labeller(observed$item, 62, ord)
STAT_COLOURS <- setNames(viridisLite::rocket(6, begin = 0.12, end = 0.78), unname(CRIT))
INSIDE <- observed$item[observed$inside]

f72 <- ggplot(long, aes(z, label)) +
  annotate("rect", xmin = BAND$single[1], xmax = BAND$single[2], ymin = -Inf, ymax = Inf,
           fill = BAND_FILL) +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_segment(data = observed, inherit.aes = FALSE,
               aes(y = blabel, yend = blabel, x = pmin(0, best), xend = best),
               colour = "grey80", linewidth = 0.35) +
  geom_point(aes(colour = statistic), size = 1.5, na.rm = TRUE) +
  scale_colour_manual(values = STAT_COLOURS, name = NULL) +
  scale_x_continuous(limits = c(-3, 12), breaks = seq(-2, 12, 2), oob = scales::squish) +
  guides(colour = guide_legend(nrow = 1, override.aes = list(size = 2.4))) +
  labs(x = "z against the permuted draws", y = NULL,
       title = "Figure 7.2. The six statistics of every item",
       caption = paste(
         "One mark per statistic per item, coloured by statistic on a palette of its own:",
         "the colours here are the six statistics, not the five blocks of figure 7.1. The",
         "grey bar runs from zero to the item's largest z and items are ordered by it. The",
         "grey band is the central 95% of the permuted draws on a single statistic. Items",
         "inside both bands of figure 7.1 are labelled in brown. Values beyond 12 are drawn",
         "at the edge.\n\n", HOW)) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.4, lineheight = 0.85,
                                   colour = ifelse(ord %in% INSIDE, WARM, "grey25")),
        legend.position = "top", legend.text = element_text(size = 7),
        panel.grid.major.y = element_line(linewidth = 0.15),
        plot.caption = element_text(size = 6.6, lineheight = 1.15))
png_wrap("fig_7_2_statistics.png", f72, 11, 14, cpi = 13)

# =============================================================================
# Figure 7.3. The nulls
# =============================================================================
nulls <- do.call(rbind, lapply(names(CRIT), function(k) {
  m <- if (k %in% SLIDER_STATS)
    vapply(null_slider, function(d) d[, k], numeric(length(ITEMS)))
  else vapply(null_survey, function(d) d[, k], numeric(length(ITEMS)))
  data.frame(statistic = factor(CRIT[[k]], levels = unname(CRIT)), value = as.numeric(m),
             what = "permuted draws")
}))
obs_long <- do.call(rbind, lapply(names(CRIT), function(k) data.frame(
  statistic = factor(CRIT[[k]], levels = unname(CRIT)), value = observed[[k]],
  what = "the items")))

f73 <- ggplot(nulls, aes(value)) +
  geom_histogram(bins = 60, fill = "grey78", colour = NA) +
  geom_rug(data = obs_long, aes(value), colour = WARM, linewidth = 0.3, alpha = 0.6,
           length = unit(0.08, "npc")) +
  facet_wrap(~ statistic, scales = "free", nrow = 2) +
  labs(x = "value of the statistic", y = "permuted draws",
       title = "Figure 7.3. What each statistic reaches when the relation is broken",
       caption = paste(
         "Grey histogram: the values of the statistic over all permuted draws and all",
         "items, on the statistic's own scale rather than as a z. Brown ticks at the foot:",
         "the observed items. A statistic whose brown ticks lie inside the grey mass",
         "separates nothing; the distance between the two is what the z in figures 7.1 and",
         "7.2 measures. The four slider statistics and the two item-item statistics are",
         "calibrated by different permutations, which is why their histograms are not on",
         "comparable scales.\n\n", HOW)) +
  policy_theme + theme(plot.caption = element_text(size = 6.6, lineheight = 1.15))
png_wrap("fig_7_3_nulls.png", f73, 11, 6.5, cpi = 13)

# ---- Table 7.1 and the interactive data --------------------------------------
t71 <- observed[c("item", "label", "block", "asked", names(CRIT),
                  paste0("z_", names(CRIT)), "slider_z", "survey_z", "carried_by",
                  "inside")]
t71[names(CRIT)] <- lapply(t71[names(CRIT)], round, 3)
t71[paste0("z_", names(CRIT))] <- lapply(t71[paste0("z_", names(CRIT))], round, 2)
t71$slider_z <- round(t71$slider_z, 2); t71$survey_z <- round(t71$survey_z, 2)
t71 <- t71[order(-t71$slider_z), ]
write_tab("tab_7_1_evidence.csv", t71)

json_rows <- function(d) paste0("[", paste(apply(d, 1, function(r)
  paste0("{", paste(sprintf('"%s":%s', names(d), vapply(seq_along(r), function(i)
    if (is.numeric(d[[i]])) ifelse(is.na(r[[i]]), "null",
                                   format(as.numeric(r[[i]]), digits = 4))
    else paste0('"', gsub('"', "'", gsub("\\\\", "/", r[[i]])), '"'), character(1))),
    collapse = ","), "}")), collapse = ","), "]")
aj <- t71
aj[] <- lapply(aj, function(x) if (is.factor(x) || is.logical(x)) as.character(x) else x)
writeLines(json_rows(aj), out_path("fig_a.json"))
writeLines(sprintf('{"slider":[%.3f,%.3f],"survey":[%.3f,%.3f],"single":[%.3f,%.3f]}',
                   BAND$slider[1], BAND$slider[2], BAND$survey[1], BAND$survey[2],
                   BAND$single[1], BAND$single[2]), out_path("bands.json"))

cat("\n=== the ten weakest items on the slider ===\n")
print(tail(t71[c("item", "block", "slider_z", "survey_z", "carried_by", "inside")], 10),
      row.names = FALSE)

# ---- a diagnostic the next draft needs ---------------------------------------
observed$levels <- vapply(observed$item, function(j)
  length(unique(na.omit(pilot[[j]]))), integer(1))
observed$binary <- observed$levels == 2
cat("\n=== slider_z by number of response levels ===\n")
lv <- split(observed$slider_z, observed$levels)
print(data.frame(levels = names(lv), items = lengths(lv),
                 median_slider_z = round(vapply(lv, median, numeric(1)), 2),
                 max_slider_z = round(vapply(lv, max, numeric(1)), 2)), row.names = FALSE)
cat("\nSpearman correlation of slider_z with the number of levels:",
    round(cor(observed$slider_z, observed$levels, method = "spearman"), 3), "\n")
cat("Spearman correlation of slider_z with the sd of the item on its own range:",
    round(cor(observed$slider_z, vapply(observed$item, function(j) {
      v <- na.omit(pilot[[j]]); sd(v) / max(diff(range(v)), 1) }, numeric(1)),
      method = "spearman"), 3), "\n")
cat("\nmedian slider_z, binary items:", round(median(observed$slider_z[observed$binary]), 2),
    " other items:", round(median(observed$slider_z[!observed$binary]), 2), "\n")
cat("median slider_z, emotion items:",
    round(median(observed$slider_z[observed$block == "emotions"]), 2),
    " binary non-emotion items:",
    round(median(observed$slider_z[observed$binary & observed$block != "emotions"]), 2), "\n")
write_tab("tab_7_2_levels_diagnostic.csv",
          observed[c("item", "block", "levels", "binary", "slider_z", "survey_z")])
cat("\nsection 07 written\n")
