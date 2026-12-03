# Test two readings of the x-axis of drug_curve_v5.pptx
# Run from Qualtrics/ (like the other prototypes); writes out/drug_curve/. Takes ~5 min (bootstrap).
#   H1: position = size of the item's coefficient (further from the middle = larger)
#   H2: position = where on the slider the item's coefficient peaks (quantile regression)
# Two DV groups, stacked per respondent x drug: legal (alcohol, nicotine) and
# illegal (cannabis, psychedelica, mdma, cocaine, speed, heroine). Painkillers out.

dir.create("out/drug_curve", showWarnings = FALSE, recursive = TRUE)
library(dplyr); library(tidyr); library(purrr); library(quantreg); library(readr)

set.seed(2026)
d <- read_csv("Data/export/pilots_joined.csv", show_col_types = FALSE)

# slide letter -> data column; pos = box centre in anchor units (1 = Verbod, 9 = Vrije verkoop)
# box centre = shape left + 1.29 in; anchors sit at 1.30 + 1.7125 * (k - 1) in
items <- tribble(
  ~slide, ~var,                        ~left, ~match,
  "a",   "beliefs_soci_3_scored",      0.46,  "exact",
  "c",   "beliefs_crim_2_scored",      2.45,  "exact",
  "e",   "beliefs_heal_2_scored",      4.45,  "close",
  "f",   "beliefs_heal_4_scored",      5.44,  "loose",
  "g",   "beliefs_soci_2_scored",      6.44,  "close",
  "i",   "beliefs_harm_3_scored",      8.43,  "close",
  "j",   "beliefs_heal_1_scored",      9.43,  "close",
  "k",   "beliefs_crim_1_scored",     10.42,  "exact",
  "l",   "beliefs_harm_2_scored",     11.42,  "exact",
  "m",   "beliefs_19_scored",         12.42,  "loose",
  "n",   "beliefs_soci_1_scored",     13.41,  "exact",
  "o",   "gedrag_beleid_p1_1_scored",  2.45,  "exact",
  "p",   "gedrag_beleid_p1_3_scored",  5.44,  "close",
  "q",   "gedrag_beleid_p2_3_scored",  8.43,  "exact",
  "t",   "betrokkenheid_2",             NA,   "exact",
  "u",   "betrokkenheid_3",             NA,   "close"
) |> mutate(pos = 1 + (left + 1.29 - 1.30) / 1.7125)

groups <- list(legal   = c("alcohol", "nicotine"),
               illegal = c("cannabis", "psychedelica", "mdma", "cocaine", "speed", "heroine"))
taus <- seq(0.05, 0.95, 0.05)
to_anchor <- \(y) 1 + y / 12.5          # slider 0-100 onto anchors 1-9, linear

long <- d |>
  mutate(id = row_number(), pilot = factor(pilot)) |>
  pivot_longer(starts_with("beleid_"), names_to = "drug", names_prefix = "beleid_", values_to = "y") |>
  filter(drug != "pijnstillers", !is.na(y)) |>
  mutate(group = if_else(drug %in% groups$legal, "legal", "illegal"))

# one data set per item x group: z-scored item, drug fixed effects, pilot dummy if both pilots answered
prep <- \(var, grp) long |>
  filter(group == grp, !is.na(.data[[var]])) |>
  mutate(x = as.numeric(scale(.data[[var]])))
rhs <- \(dat) if (n_distinct(dat$pilot) > 1) y ~ x + drug + pilot else y ~ x + drug

# H2 ingredient: b(tau) and the mean fitted slider value at each tau (where that quantile sits)
qr_curve <- function(dat) {
  f <- rq(rhs(dat), tau = taus, data = dat)
  tibble(tau = taus, b = coef(f)["x", ], at = to_anchor(colMeans(fitted(f))))
}
# peak = slider location of the largest coefficient in the item's expected direction;
# centre = the same curve's centre of mass (weights = positive part of the signed b), less noisy than argmax
peak   <- \(cv, s = 1) cv$at[which.max(s * cv$b)]
centre <- \(cv, s = 1) weighted.mean(cv$at, pmax(s * cv$b, 0) + 1e-9)

fits <- expand_grid(items, group = names(groups)) |>
  mutate(dat = map2(var, group, prep),
         n_resp = map_int(dat, \(x) n_distinct(x$id)),
         ols    = map(dat, \(x) lm(rhs(x), data = x)),
         b_ols  = map_dbl(ols, \(m) coef(m)[["x"]]),
         # respondent-clustered SE for the stacked OLS slope
         se_ols = map2_dbl(ols, dat, \(m, x) sqrt(sandwich::vcovCL(m, cluster = x$id)["x", "x"])),
         curve  = map(dat, qr_curve),
         sgn     = sign(b_ols),
         peak_at = map2_dbl(curve, sgn, peak),
         centre_at = map2_dbl(curve, sgn, centre),
         at_lo = map_dbl(curve, \(cv) min(cv$at)), at_hi = map_dbl(curve, \(cv) max(cv$at)),
         b_max   = map2_dbl(curve, sgn, \(cv, s) s * max(s * cv$b)))

# bootstrap respondents to get an interval for the peak location
boot_peak <- function(dat, s, B = 300) {
  ids <- unique(dat$id)
  replicate(B, {
    cv <- qr_curve(inner_join(tibble(id = sample(ids, replace = TRUE)), dat, by = "id", relationship = "many-to-many"))
    c(peak = peak(cv, s), centre = centre(cv, s))
  })
}
fits <- fits |> mutate(boot = map2(dat, sgn, boot_peak),
                       peak_lo = map_dbl(boot, \(m) quantile(m["peak", ], 0.1)),
                       peak_hi = map_dbl(boot, \(m) quantile(m["peak", ], 0.9)),
                       centre_lo = map_dbl(boot, \(m) quantile(m["centre", ], 0.1)),
                       centre_hi = map_dbl(boot, \(m) quantile(m["centre", ], 0.9)))

# sanity check: multivariate lm (cbind of the drugs) gives per-drug slopes; their mean ~ stacked slope
mlm_check <- fits |> filter(group == "illegal", slide %in% c("a", "k")) |>
  mutate(mlm_mean = map_dbl(dat, \(x) x |> select(id, pilot, x, drug, y) |>
                              pivot_wider(names_from = drug, values_from = y) |> drop_na() |>
                              (\(w) mean(coef(lm(as.matrix(w[groups$illegal]) ~ x + pilot, data = w))["x", ]))()))
print(select(mlm_check, slide, group, b_ols, mlm_mean))

# tests: Spearman across the positioned items
test <- function(df) tibble(
  n = nrow(df),
  H1_distance = cor(abs(df$pos - 5), df$b_ols, method = "spearman"),   # further from middle = larger b
  H1_order    = cor(df$pos, df$b_ols, method = "spearman"),            # left-to-right = increasing b
  H2_peak     = cor(df$pos, df$peak_at, method = "spearman"),          # position = where b(tau) peaks
  H2_centre   = cor(df$pos, df$centre_at, method = "spearman"),
  H1_vs_H2    = cor(df$b_ols, df$centre_at, method = "spearman"))      # are the two metrics themselves related?
positioned <- fits |> filter(!is.na(pos))
tests <- bind_rows(
  positioned |> group_by(group) |> group_modify(\(df, k) test(df)) |> mutate(set = "all 14"),
  positioned |> filter(match != "loose") |> group_by(group) |> group_modify(\(df, k) test(df)) |> mutate(set = "without f, m"))

# permutation p-values (exact enough with 10k shuffles)
perm_p <- \(x, y) mean(abs(replicate(1e4, cor(x, sample(y), method = "spearman"))) >= abs(cor(x, y, method = "spearman")))
perm_all <- \(df) summarise(df, p_H1_distance = perm_p(abs(pos - 5), b_ols), p_H1_order = perm_p(pos, b_ols),
                              p_H2_peak = perm_p(pos, peak_at), p_H2_centre = perm_p(pos, centre_at))
tests_p <- bind_rows(positioned |> group_by(group) |> perm_all() |> mutate(set = "all 14"),
                     positioned |> filter(match != "loose") |> group_by(group) |> perm_all() |> mutate(set = "without f, m"))

out <- fits |> select(slide, var, match, group, pos, n_resp, b_ols, se_ols, b_max, peak_at, peak_lo, peak_hi,
                      centre_at, centre_lo, centre_hi, at_lo, at_hi) |> mutate(across(where(is.double), \(v) round(v, 2)))
print(as.data.frame(out)); print(tests); print(tests_p)
write_csv(out, "out/drug_curve/curve_item_estimates.csv")
write_csv(left_join(tests, tests_p, by = c("group", "set")), "out/drug_curve/curve_tests.csv")
write_csv(fits |> select(slide, var, group, pos, curve) |> unnest(curve), "out/drug_curve/curve_btau.csv")
saveRDS(list(fits = select(fits, -dat, -ols), tests = tests, tests_p = tests_p), "out/drug_curve/curve_results.rds")
