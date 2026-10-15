# Figures for curve_hypotheses.R (reads its csv output)
# Run from Qualtrics/ after curve_hypotheses.R.
library(dplyr); library(ggplot2); library(readr)

est  <- read_csv("out/drug_curve/curve_item_estimates.csv", show_col_types = FALSE) |>
  mutate(group = factor(group, c("illegal", "legal"), c("Illegale middelen (6)", "Legale middelen (2)")))
btau <- read_csv("out/drug_curve/curve_btau.csv", show_col_types = FALSE) |>
  mutate(group = factor(group, c("illegal", "legal"), c("Illegale middelen (6)", "Legale middelen (2)")))
col <- c("Illegale middelen (6)" = "#2a78d6", "Legale middelen (2)" = "#eb6834")
anchors <- scale_x_continuous(breaks = 1:9, limits = c(0.8, 9.2))
theme_set(theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "none",
        plot.title.position = "plot", strip.text = element_text(face = "bold", hjust = 0)))
pos_est <- filter(est, !is.na(pos))

# H1: coefficient size against slide position; H1 predicts a V around anchor 5
p1 <- ggplot(pos_est, aes(pos, b_ols, colour = group)) +
  geom_vline(xintercept = 5, linetype = 2, colour = "grey60") +
  geom_hline(yintercept = 0, colour = "grey75") +
  geom_pointrange(aes(ymin = b_ols - 1.96 * se_ols, ymax = b_ols + 1.96 * se_ols), size = 0.3) +
  geom_text(aes(label = slide), nudge_x = 0.22, colour = "grey20", size = 3.4) +
  facet_wrap(~group) + anchors + scale_colour_manual(values = col) +
  labs(title = "H1: ligt een item verder van het midden als zijn coëfficiënt groter is?",
       subtitle = "Gestapeld OLS-model per item (drug-dummy's + pilot), 95%-CI met clustering op respondent",
       x = "Positie op de slide (anker 1 = verbod, 9 = vrije verkoop)", y = "Sliderpunten per SD van het item")

# H2: where the item's b(tau) sits on the slider against slide position; H2 predicts the diagonal
p2 <- ggplot(pos_est, aes(pos, centre_at, colour = group)) +
  geom_abline(linetype = 2, colour = "grey60") +
  geom_pointrange(aes(ymin = centre_lo, ymax = centre_hi), size = 0.3) +
  geom_point(aes(y = peak_at), shape = 1, size = 2) +
  geom_text(aes(label = slide), nudge_x = 0.22, colour = "grey20", size = 3.4) +
  facet_wrap(~group) + anchors + scale_y_continuous(breaks = 1:9, limits = c(0.8, 9.2)) +
  scale_colour_manual(values = col) +
  labs(title = "H2: ligt een item waar zijn coëfficiënt het steilst is?",
       subtitle = "Gevuld: zwaartepunt van b(τ) met 80%-bootstrapinterval. Open: τ met de grootste b (argmax). Stippellijn = H2 klopt",
       x = "Positie op de slide", y = "Waar op de slider b(τ) zijn werk doet (anker)")

# b(tau) curves per item, x = average fitted slider position of that quantile; tick = slide position
labs_df <- est |> distinct(slide, var, pos) |> arrange(pos, slide) |>
  mutate(lab = paste0(slide, ". ", sub("_scored", "", var), ifelse(is.na(pos), "  (band)", sprintf("  (slide %.1f)", pos))))
p3 <- btau |> left_join(select(labs_df, slide, lab), by = "slide") |>
  mutate(lab = factor(lab, labs_df$lab)) |>
  ggplot(aes(at, b, colour = group)) +
  geom_hline(yintercept = 0, colour = "grey75") +
  geom_vline(data = \(d) distinct(d, lab, pos) |> filter(!is.na(pos)), aes(xintercept = pos),
             colour = "grey35", linetype = 2) +
  geom_line(linewidth = 0.7) + geom_point(size = 0.9) +
  facet_wrap(~lab, ncol = 4) + anchors +
  scale_colour_manual(values = col) + theme(legend.position = "top", legend.title = element_blank()) +
  labs(title = "Quantielcoëfficiënt b(τ), τ = 0,05 … 0,95, geplaatst waar dat quantiel op de slider ligt",
       subtitle = "x = gemiddelde voorspelde sliderwaarde bij τ, omgerekend naar ankers (slider/12,5 + 1). Stippellijn = positie op de slide",
       x = "Anker", y = "Sliderpunten per SD van het item")

ggsave("out/drug_curve/curve_H1.png", p1, width = 10, height = 4.6, dpi = 150, bg = "white", device = ragg::agg_png)
ggsave("out/drug_curve/curve_H2.png", p2, width = 10, height = 4.6, dpi = 150, bg = "white", device = ragg::agg_png)
ggsave("out/drug_curve/curve_btau.png", p3, width = 12, height = 10, dpi = 150, bg = "white", device = ragg::agg_png)
