library(lavaan)

pilot <- read.csv(here::here("..", "Data", "export", "pilots_joined.csv"))

# Do slider positions between two anchors carry information (H_meaningful) or
# are they noise around the nearest anchor (H_noise)?
# slider = anchor + dev. Under H_noise dev predicts nothing (dev = 0);
# under H_meaningful dev counts as much as a step between anchors (dev = anchor).

sliders <- paste0("beleid_", c("alcohol", "nicotine", "cannabis", "psychedelica", "mdma",
                               "cocaine", "speed", "heroine", "pijnstillers"))
step <- 100 / 6                                    # 7 anchors at 0, 16.7, ..., 100

X <- as.matrix(pilot[sliders])
A <- round(X / step) * step                        # nearest anchor (NA-safe)
colMeans(X != A, na.rm = TRUE)                     # share of between-anchor responses per slider

# ---- Criteria (theta), always excluding slider j itself --------------------
# Built from anchor-rounded sliders, so a person's habit of nudging every
# slider the same way cannot leak into the criterion.

# Main: leave-one-out mean of the other (rounded) sliders
theta_loo <- (rowSums(A, na.rm = TRUE) - A) / (rowSums(!is.na(A)) - 1)

# Robustness: leave-one-out CFA factor score of the other (rounded) sliders
theta_cfa <- sapply(sliders, \(s) {
  fit <- cfa(paste("pol =~", paste(setdiff(sliders, s), collapse = " + ")),
             as.data.frame(A), estimator = "MLR", missing = "fiml", std.lv = TRUE)
  out <- rep(NA, nrow(A))
  out[lavInspect(fit, "case.idx")] <- lavPredict(fit)[, 1]
  out
})
diag(cor(theta_loo, theta_cfa, use = "pairwise"))  # should be high and positive

# ---- Long format: one row per person x slider ------------------------------
long <- data.frame(id        = rep(pilot$ResponseId, length(sliders)),
                   drug      = factor(rep(sliders, each = nrow(pilot))),
                   anchor    = c(A),
                   dev       = c(X - A),
                   theta_loo = c(theta_loo),
                   theta_cfa = c(theta_cfa))
contrasts(long$drug) <- contr.sum                  # 'anchor' = average slope across sliders

# ---- Pooled test across all sliders ----------------------------------------
# OLS with person-clustered SEs. No random person intercept: theta is largely a
# between-person quantity, so (1 | id) would absorb exactly the variance we test.
m_loo <- lm(theta_loo ~ drug * anchor + dev, long)
m_cfa <- lm(theta_cfa ~ drug * anchor + dev, long)
vc <- \(m) sandwich::vcovCL(m, cluster = ~ id)

for (m in list(loo = m_loo, cfa = m_cfa)) {
  print(coef(m)[c("anchor", "dev")])                               # dev / anchor = share of an anchor step
  print(car::linearHypothesis(m, "dev = 0", vcov. = vc(m)))       # is it noise?
  print(car::linearHypothesis(m, "dev = anchor", vcov. = vc(m)))  # is it fully interval?
}

# Does the dev effect differ between sliders?
m_het <- update(m_loo, . ~ . + dev:drug)
car::linearHypothesis(m_het, grep("^drug.*:dev$|^dev:drug", names(coef(m_het)), value = TRUE), vcov. = vc(m_het))

# ---- Per slider, Holm-corrected --------------------------------------------
per_slider <- \(theta) do.call(rbind, lapply(sliders, \(s) {
  m <- lm(reformulate(c("anchor", "dev"), theta), subset(long, drug == s))
  data.frame(slider     = s,
             b_anchor   = coef(m)[["anchor"]],
             b_dev      = coef(m)[["dev"]],
             p_noise    = car::linearHypothesis(m, "dev = 0")[2, "Pr(>F)"],
             p_interval = car::linearHypothesis(m, "dev = anchor")[2, "Pr(>F)"])
}))

res <- list(loo = per_slider("theta_loo"), cfa = per_slider("theta_cfa"))
res <- lapply(res, transform, p_noise    = p.adjust(p_noise, "holm"),
                              p_interval = p.adjust(p_interval, "holm"))
res
