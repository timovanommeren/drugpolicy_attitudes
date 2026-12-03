# =============================================================================
# policy_item_correlations.R
# -----------------------------------------------------------------------------
# One scatterplot per policy slider per attitude item, written to
# figures/policy_by_item.pdf (slider on item) and figures/item_by_policy.pdf
# (item on slider): one page per item, the nine sliders in a 3x3 grid.
#
# WHICH ITEMS. Every belief and behaviour item of either pilot, entered as its
# reverse-scored copy where one exists, so that a higher value always favours
# liberalisation and a positive correlation always points the same way.
#
# POOLED, COLOURED BY PILOT. Both pilots offer the same 7-point agreement scale
# and the same slider, so they share one panel. An item only one pilot asked
# rests on that pilot's respondents alone; the panel's n says how many.
#
# SPEARMAN, NOT PEARSON. The items are ordinal and the sliders pile up on the
# labelled anchors, so the rank correlation is the one that does not assume
# equal spacing. Points are jittered because a 7-point item against a slider
# that clusters on anchors would otherwise overplot into a handful of dots. The
# linear fit and the LOESS curve are drawn together so a non-linear relation
# shows up as the two parting ways.
#
# Standalone: Rscript R/policy_item_correlations.R
# =============================================================================

library(here)
library(ggplot2)

RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (!exists("pilots")) pilots <- read.csv(here("Data", "export", "pilots_joined.csv"),
                                          encoding = "UTF-8")

SLIDER_LABELS <- c(alcohol      = "Alcohol",
                   nicotine     = "Nicotine",
                   cannabis     = "Cannabis",
                   psychedelica = "Psychedelics",
                   mdma         = "MDMA",
                   cocaine      = "Cocaine / crack",
                   speed        = "Speed",
                   heroine      = "Heroin",
                   pijnstillers = "Painkillers / sleeping pills")
SLIDERS <- setNames(paste0("beleid_", names(SLIDER_LABELS)), SLIDER_LABELS)

# The seven labelled points of the slider, evenly spaced over 0-100.
ANCHORS <- c("ban", "no sale", "medical only", "sale, no profit",
             "sale, no ads", "sale with ads", "free sale")


# ---- Items ------------------------------------------------------------------
attitude_items <- function(columns) {
  it   <- grep("^(beliefs|gedrag_beleid)_[a-z0-9_]*[0-9]$", columns, value = TRUE)
  copy <- paste0(it, "_scored")
  ifelse(copy %in% columns, copy, it)
}

item_wording <- function(items) {
  cb <- as.data.frame(readxl::read_excel(here("Data", "export", "codebook.xlsx")))
  label <- setNames(cb$label, cb$variable)
  unname(label[sub("_scored$", "", items)])
}


# ---- One page ----------------------------------------------------------------
# Long frame: one row per respondent per slider, for respondents who answered
# both the item and that slider.
#
# WHICH WAY ROUND. item_on = "x" regresses the slider on the item; item_on = "y"
# regresses the item on the slider, the direction a quantile regression of the
# item given the slider would take. Spearman rho is symmetric, so the panel
# statistics are the same either way; only the fitted lines differ.
item_page <- function(data, item, wording, item_on = c("x", "y")) {
  item_on <- match.arg(item_on)
  long <- do.call(rbind, lapply(names(SLIDERS), function(s) {
    d <- data.frame(pilot = factor(data$pilot), item = data[[item]],
                    slider = data[[SLIDERS[[s]]]], panel = s)
    d[complete.cases(d), ]
  }))

  stats <- sapply(split(long, long$panel), function(d) {
    ct <- suppressWarnings(cor.test(d$item, d$slider, method = "spearman", exact = FALSE))
    p  <- if (ct$p.value < 0.001) "p < .001" else sprintf("p = %.3f", ct$p.value)
    sprintf("rho = %.2f, %s, n = %d", ct$estimate, p, nrow(d))
  })
  long$panel <- factor(long$panel, levels = names(SLIDERS),
                       labels = paste0(names(SLIDERS), "\n", stats[names(SLIDERS)]))

  # Jitter each axis on its own scale: a fifth of a scale point for the item,
  # 1.5 slider points for the slider.
  jitter_item <- 0.2; jitter_slider <- 1.5
  item_scale   <- list(breaks = 1:7, limits = c(0.5, 7.5))
  slider_scale <- list(breaks = seq(0, 100, length.out = 7), labels = ANCHORS)
  item_lab   <- "Item (1 = helemaal mee oneens, 7 = helemaal mee eens; scored)"
  slider_lab <- "Policy slider"

  if (item_on == "x") {
    long$x <- long$item;   long$y <- long$slider
    jit    <- position_jitter(width = jitter_item, height = jitter_slider)
    scales <- list(do.call(scale_x_continuous, item_scale),
                   do.call(scale_y_continuous, slider_scale),
                   coord_cartesian(ylim = c(0, 100)))
    axis_labs <- labs(x = item_lab, y = slider_lab)
  } else {
    long$x <- long$slider; long$y <- long$item
    jit    <- position_jitter(width = jitter_slider, height = jitter_item)
    scales <- list(do.call(scale_x_continuous, slider_scale),
                   do.call(scale_y_continuous, item_scale),
                   coord_cartesian(xlim = c(0, 100)))
    axis_labs <- labs(x = slider_lab, y = item_lab)
  }

  ggplot(long, aes(x, y)) +
    geom_point(aes(colour = pilot), position = jit, alpha = 0.5, size = 1) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                colour = "black", linewidth = 0.6) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                colour = "firebrick", linewidth = 0.6, linetype = "dashed") +
    facet_wrap(~ panel, ncol = 3) +
    scales +
    scale_colour_manual(values = c(`1` = "#1f77b4", `2` = "#ff7f0e")) +
    axis_labs +
    labs(title = item,
         subtitle = paste(strwrap(wording, 110), collapse = "\n"),
         colour = "Pilot",
         caption = "Black: linear fit. Red dashed: LOESS. Spearman rho per panel.") +
    theme_bw(base_size = 9) +
    theme(legend.position = "bottom", strip.text = element_text(size = 8),
          axis.text.x = if (item_on == "y") element_text(angle = 30, hjust = 1)
                        else element_text())
}


if (RUN_STANDALONE) {
  items   <- attitude_items(names(pilots))
  wording <- item_wording(items)
  dir.create(here("figures"), showWarnings = FALSE)
  for (side in c("x", "y")) {
    out <- here("figures", if (side == "x") "policy_by_item.pdf" else "item_by_policy.pdf")
    pdf(out, width = 8.27, height = 11.69)   # A4 portrait
    for (i in seq_along(items)) print(item_page(pilots, items[i], wording[i], side))
    dev.off()
    message(length(items), " items x ", length(SLIDERS), " sliders -> ", out)
  }
}
