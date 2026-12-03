# =============================================================================
# soft_launch_pca.R
# -----------------------------------------------------------------------------
# A principal component analysis per block, for the Analyses part of
# soft_launch/descriptive_plots.Rmd. The decisions are those of the pilots'
# PCA.R (now old/PCA.R), carried over unchanged so the soft launch and the
# pilots are decomposed the same way:
#
#   - the Spearman matrix the correlation screen plots, so the screen and the
#     PCA read as one argument;
#   - retention by Horn's parallel analysis on the RANKED data, because
#     psych::fa.parallel() has no Spearman option and Spearman is Pearson on
#     the ranks;
#   - oblimin, because sub-scales of one block are expected to correlate;
#   - |loading| >= .40 to call an item a member;
#   - a block of fewer than five items is too short for a component structure
#     and gets one unrotated component only.
#
# old/PCA.R itself cannot be sourced here: it builds its blocks from the pilot
# data layer's objects at load time.
#
# Sourcing defines; nothing runs.
# =============================================================================

PCA_METHOD    <- "spearman"
PCA_ROTATION  <- "oblimin"
PCA_LOAD_MIN  <- 0.40
PCA_MIN_ITEMS <- 5
PCA_N_ITER    <- 100
PCA_SEED      <- 2026

pca_block <- function(x) {
  # parallel analysis simulates data: seeded per block, so a block's retention
  # count does not depend on how many blocks were fitted before it
  set.seed(PCA_SEED)
  x <- as.matrix(x)
  # an item without variance has no correlations, and eigen() would refuse
  # the whole matrix for it
  x <- x[, apply(x, 2, function(v) isTRUE(stats::var(v, na.rm = TRUE) > 0)), drop = FALSE]
  complete <- complete.cases(x)
  R <- cor(x, use = "pairwise.complete.obs", method = PCA_METHOD)
  eig <- eigen(R, only.values = TRUE)$values

  thin <- ncol(x) < PCA_MIN_ITEMS
  if (thin) {
    k_pa <- NA_integer_; k <- 1L
  } else {
    ranked <- apply(x[complete, , drop = FALSE], 2, rank)
    invisible(capture.output(suppressWarnings(
      pa <- psych::fa.parallel(ranked, fa = "pc", n.iter = PCA_N_ITER, plot = FALSE))))
    k_pa <- pa$ncomp
    k <- max(1L, min(as.integer(k_pa), ncol(x) - 1L))
  }
  fit <- psych::principal(R, nfactors = k, rotate = if (k == 1) "none" else PCA_ROTATION,
                          n.obs = sum(complete))
  loads <- unclass(fit$loadings)
  colnames(loads) <- paste0("C", seq_len(k))
  primary <- apply(abs(loads), 1, which.max)
  assigned <- apply(abs(loads), 1, max) >= PCA_LOAD_MIN

  list(R = R, eigen = eig, variance = eig / ncol(x) * 100, k_pa = k_pa, k = k,
       thin = thin, n = sum(complete), loadings = loads,
       primary = ifelse(assigned, colnames(loads)[primary], "-"),
       kmo = if (thin) NA_real_ else psych::KMO(R)$MSA,
       phi = fit$Phi)
}
