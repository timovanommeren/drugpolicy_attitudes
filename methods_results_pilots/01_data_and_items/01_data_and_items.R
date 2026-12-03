# =============================================================================
# 01_data_and_items -- what respondents answered.
#
#   Figure 1.1  fig_1_1_item_responses.png     response distribution of every item
#   Figure 1.2  fig_1_2_slider_by_group.png    the slider by respondent group
#   Table  1.1  tab_1_1_item_moments.csv       first four moments of every item
#   Table  1.2  tab_1_2_asked_groups.csv       items by asked-group and block
#   Table  1.3  tab_1_3_sample.csv             sample characteristics (appendix)
# =============================================================================
SECTION <- "01_data_and_items"
source(file.path(if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else ".",
                 "R", "00_common.R"))

# =============================================================================
# Figure 1.1. Response distribution of every item
# =============================================================================
# Each item is shown as the share of answers in each of its own ordered
# categories. The three involvement items are 0-100 sliders: they keep their own
# resolution (rounded to two points) and are drawn without a rule between
# segments, so their bar is a gradient rather than a set of bins.
response_table <- do.call(rbind, lapply(ITEMS, function(j) {
  v <- pilot[[sub("_scored$", "", j)]]; v <- v[!is.na(v)]
  if (grepl("^betrokkenheid", j)) v <- 2 * round(v / 2)
  tab <- table(v); lvl <- as.numeric(names(tab))
  data.frame(item = j, block = block_of[[j]], level = lvl,
             share = as.numeric(tab) / length(v), n = length(v),
             slider = grepl("^betrokkenheid", j),
             pos = if (length(lvl) > 1) (lvl - min(lvl)) / diff(range(lvl)) else 1)
}))
response_table$block <- factor(response_table$block, levels = ITEM_BLOCKS)
mean_pos <- tapply(response_table$share * response_table$pos, response_table$item, sum)
response_table$label <- labeller(response_table$item, 62,
                                 ITEMS[order(block_of[ITEMS], mean_pos[ITEMS])])

f11 <- ggplot(response_table, aes(share, label, fill = pos, group = level)) +
  geom_col(data = subset(response_table, !slider), width = 0.72, colour = "white",
           linewidth = 0.25, position = position_stack(reverse = TRUE)) +
  geom_col(data = subset(response_table, slider), width = 0.72, colour = NA,
           position = position_stack(reverse = TRUE)) +
  facet_grid(block ~ ., scales = "free_y", space = "free_y") +
  scale_fill_gradientn(colours = viridisLite::mako(9, begin = 0.12, end = 0.92),
                       name = "position in the item's own scale",
                       breaks = c(0, 0.5, 1), labels = c("lowest", "middle", "highest"),
                       guide = guide_colourbar(title.position = "top", title.hjust = 0)) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1), expand = expansion(0)) +
  labs(x = "share of the respondents who were asked the item", y = NULL,
       title = "Figure 1.1. Response distribution of every predictor",
       caption = paste(
         "Each bar is one item and its segments are that item's own ordered answer",
         "categories, shaded from the lowest to the highest. Belief and behaviour items",
         "are shown after reverse scoring, so the highest category always favours",
         "liberalisation. Own-use items are the four-level frequency ladder and emotion",
         "items the two states of a tick box, so their bars carry four and two segments.",
         "The three involvement items are 0-100 sliders drawn at two-point resolution with",
         "no rule between segments, so the bar is a gradient running from the lowest",
         "answer given to the highest. Shares are computed over the respondents who were",
         "asked the item, which is 241 for an item both pilots carried and about 120",
         "otherwise. Items are ordered within a block by the mean position of their",
         "answers on their own scale.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 4.4, lineheight = 0.85), legend.position = "top",
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5),
        panel.grid = element_blank(), legend.key.height = unit(0.4, "lines"),
        legend.title = element_text(size = 7.5))
png_wrap("fig_1_1_item_responses.png", f11, 10, 15, dpi = 220)

# =============================================================================
# Table 1.1. The first four moments of every item
# =============================================================================
# Replaces the variation panel of the earlier draft. Every item is standardised
# to [0, 1] on its own range first, so that a four-level ladder, a tick box and a
# 0-100 slider can be read in one column; the moments are then comparable in
# shape even though the scales are not comparable in units.
moment <- function(v, k) mean((v - mean(v))^k) / sd(v)^k
item_moments <- do.call(rbind, lapply(ITEMS, function(j) {
  v <- pilot[[sub("_scored$", "", j)]]; v <- v[!is.na(v)]
  u <- if (diff(range(v)) > 0) (v - min(v)) / diff(range(v)) else v * 0
  data.frame(item = j, wording = ITEM_WORDING[[j]], block = block_of[[j]],
             asked = ASKED[[j]], n = length(v), levels_used = length(unique(v)),
             mean = round(mean(u), 3), sd = round(sd(u), 3),
             skewness = round(moment(u, 3), 2), kurtosis = round(moment(u, 4), 2),
             off_mode = round(1 - max(table(v)) / length(v), 3))
}))

# Ordering. The question the table answers is "which items can separate anyone",
# so the informative order is by the standard deviation on the common [0, 1]
# scale, ascending, within block: an item at the top of a block is the one whose
# answers are most concentrated and therefore the one that can least distinguish
# respondents whatever its content. Excess kurtosis and |skewness| both rise as
# that happens, so the three columns agree at the extremes and disagree in the
# middle, which is where the table is worth reading.
item_moments$block <- factor(item_moments$block, levels = ITEM_BLOCKS)
item_moments <- item_moments[order(item_moments$block, item_moments$sd), ]
write_tab("tab_1_1_item_moments.csv", item_moments)
cat("\n=== Table 1.1, the five most concentrated items per block ===\n")
print(do.call(rbind, lapply(split(item_moments, item_moments$block), head, 3))[
      c("item", "block", "sd", "skewness", "kurtosis", "off_mode")], row.names = FALSE)

# ---- Table 1.2. asked-groups -------------------------------------------------
t12 <- as.data.frame(table(asked = item_moments$asked, block = item_moments$block))
t12 <- reshape(t12, idvar = "asked", timevar = "block", direction = "wide")
names(t12) <- sub("^Freq\\.", "", names(t12))
t12$respondents <- c("both pilots" = 241, "pilot 1 only" = 121,
                     "pilot 2 only" = 120)[as.character(t12$asked)]
write_tab("tab_1_2_asked_groups.csv", t12)
cat("\n=== Table 1.2 ===\n"); print(t12, row.names = FALSE)

# =============================================================================
# Figure 1.2. The slider by respondent group
# =============================================================================
DEMO <- c(leeftijd = "age", geslacht = "gender", opleiding = "education",
          stemgedrag = "vote intention")
demo <- pilot[names(DEMO)]
demo[] <- lapply(demo, function(x) {
  x <- ascii(x); x[x == "" | is.na(x)] <- "not asked"; x })

# PROTOTYPE SCOPE: four of the nine sliders, to keep the prototype readable.
# The report draws all nine. Figure height scales with the number of panels.
SHOW_SUBS <- c("alcohol", "cannabis", "mdma", "heroine")
dm <- do.call(rbind, lapply(names(DEMO), function(v) do.call(rbind, lapply(SHOW_SUBS,
  function(s) {
    y <- pilot[[POLICY[[s]]]]; g <- demo[[v]]
    ok <- !is.na(y) & g != "not asked"
    tb <- split(y[ok], g[ok]); tb <- tb[lengths(tb) >= 8]
    if (!length(tb)) return(NULL)
    data.frame(variable = factor(DEMO[[v]], levels = unname(DEMO)), level = names(tb),
               substance = factor(unname(SUBSTANCES[s]), levels = unname(SUBSTANCES[SHOW_SUBS])),
               m = vapply(tb, mean, numeric(1)),
               se = vapply(tb, function(x) sd(x) / sqrt(length(x)), numeric(1)),
               n = lengths(tb))
  }))))

# Groups are ordered by where they put the slider, not by the answer options'
# own ladder: within each demographic variable the levels are sorted by the mean
# over the substances shown, most restrictive at the top. "Anders" is a level of
# both gender and vote intention, so the row key carries the variable as well.
rank_by <- tapply(dm$m, list(paste0(dm$variable, "|", dm$level)), mean)
dm$key <- paste0(dm$variable, "|", dm$level)
key_levels <- unlist(lapply(unname(DEMO), function(v) {
  k <- grep(paste0("^", v, "\\|"), names(rank_by), value = TRUE)
  k[order(rank_by[k])] }))
dm$key <- factor(dm$key, levels = rev(key_levels))

f12 <- ggplot(dm, aes(m, key, colour = substance)) +
  geom_vline(xintercept = anchors$pos, colour = "grey93", linewidth = 0.3) +
  geom_errorbarh(aes(xmin = m - 1.96 * se, xmax = m + 1.96 * se), height = 0,
                 linewidth = 0.4, alpha = 0.6) +
  geom_point(size = 1.5) +
  facet_grid(variable ~ substance, scales = "free_y", space = "free_y") +
  scale_colour_manual(values = viridisLite::mako(4, begin = 0.12, end = 0.72),
                      guide = "none") +
  scale_x_continuous(breaks = anchors$pos,
                     labels = c("ban", "", "", "sale,\nno profit", "", "", "free\nsale"),
                     limits = c(0, 100)) +
  scale_y_discrete(labels = function(x) wrap(sub("^[^|]*\\|", "", x), 26)) +
  labs(x = "position on the policy slider", y = NULL,
       title = "Figure 1.2. Where each group of respondents put the slider",
       caption = paste(
         "Group means of the policy slider with 95% intervals from the standard error of",
         "the mean, pooled over the two pilots. Within each demographic variable the",
         "groups are ordered by their mean position over the four sliders shown, most",
         "restrictive at the bottom, rather than by the answer options' own ladder: the",
         "ordering is a property of the outcome, so a monotone ladder that does not",
         "translate into a monotone policy position is visible as a reordering. Groups",
         "with fewer than eight respondents and the 'not asked' category are omitted;",
         "education was asked only in pilot 2. Vertical rules mark the seven labelled",
         "anchors of the slider. No adjustment is made for the other demographic",
         "variables or for the pilot, so these are unadjusted group means.")) +
  policy_theme +
  theme(axis.text.y = element_text(size = 5.6, lineheight = 0.85),
        axis.text.x = element_text(size = 5.5),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 7.5),
        panel.grid.major.y = element_blank())
png_wrap("fig_1_2_slider_by_group.png", f12, 11, 9)

# ---- Table 1.3. sample characteristics (appendix) ----------------------------
pil <- factor(paste("pilot", pilot$pilot))
t13 <- do.call(rbind, lapply(names(DEMO), function(v) {
  tb <- table(demo[[v]], pil)
  data.frame(variable = DEMO[[v]], level = rownames(tb),
             `pilot 1` = sprintf("%d (%.0f%%)", tb[, 1], 100 * tb[, 1] / sum(tb[, 1])),
             `pilot 2` = sprintf("%d (%.0f%%)", tb[, 2], 100 * tb[, 2] / sum(tb[, 2])),
             total = sprintf("%d (%.0f%%)", rowSums(tb), 100 * rowSums(tb) / sum(tb)),
             check.names = FALSE)[rowSums(tb) > 0, ]
}))
write_tab("tab_1_3_sample.csv", t13)
cat("\nsection 01 written\n")
