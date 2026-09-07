# =============================================================================
# liss_involvement_browser.R
# -----------------------------------------------------------------------------
# The involvement x bimodality analysis of the pilot reports, run on the LISS
# panel. Everything substantive is build_involvement_data() in R/involvement.R;
# this file only decides which items, which involvement measures, and on what
# terms.
#
# WHY IT IS WORTH RUNNING HERE. In the pilots each involvement subgroup holds
# about 35 respondents, which is few enough that a mode count can rest on a
# handful of people - hence the jackknife stability check there. LISS gives
# roughly 1 300 per quartile. If involvement really reshapes these
# distributions, this is where it should be visible; and if it does not show up
# at n = 1 300, a null result here is worth more than a null result at n = 35.
#
# THREE DECISIONS, all of them forced by the data rather than chosen.
#
# 1. SEVEN-POINT ITEMS ONLY. build_involvement_data() puts every item on one
#    ordinal scale, because the browser's small multiples share an axis and a
#    modality count is a statement about a fixed number of categories. ap08a
#    mixes five-point items (012-063), seven-point ones (064-109) and a
#    four-category strictness question, so the analysis runs on the seven-point
#    block: everything from 064 to 109 except the involvement items themselves.
#    The five-point policy items are the loss, and the section says so.
#
# 2. NO STABILITY JACKKNIFE. remode_stability() is about 1 000 ReMoDe calls per
#    subgroup, and one call on 1 300 observations takes ~0.45 s; the full grid
#    would run for days. It is switched off, and at these subgroup sizes that is
#    defensible rather than merely necessary - the fragility it guards against
#    is a small-sample problem.
#
# 3. INVOLVEMENT IS LISS'S OWN, NOT A TRANSLATION OF OURS. Our three sliders ask
#    about personal relevance, knowledge and vote weight; LISS asks how often
#    you talked about drug policy and how closely you followed the news. The
#    combined definition is ap08a105 + ap08a108, which is what the 2022
#    secondary analysis of this dataset used, so the two analyses of the same
#    data answer with the same variable.
# =============================================================================

library(here)

source(here("R", "liss_data.R"))
source(here("R", "liss_crosswalk.R"))
source(here("R", "involvement.R"))   # build_involvement_data() and its helpers


# The seven-point attitude items, minus the four that measure involvement.
LISS_IV_INVOLVEMENT <- liss_var("ap08a", 105:108)
LISS_IV_ITEMS <- setdiff(liss_var("ap08a", c(64:104, 109)), LISS_IV_INVOLVEMENT)

LISS_IV_DEF_LABELS <- list(
  ap08a105 = "Hoe vaak erover gesproken met familie, vrienden of collega's",
  ap08a106 = "Opvattingen gedeeld met de eigen sociale groep",
  ap08a107 = "Opvattingen gevormd door de eigen persoonlijke mening",
  ap08a108 = "Hoe intensief het nieuws over drugsbeleid gevolgd",
  combined = "Praten + nieuws volgen (gemiddelde) — de definitie van 2022"
)

# The cache is keyed on the count vector, so LISS's counts cannot collide with
# the pilots'; it still gets its own file, because the pilots' cache is small
# and hand-managed and there is no reason to mix them.
LISS_IV_CACHE <- here("liss_remode_cache.rds")

# The whole cube is cached, not just the stability part. 42 items x 5
# definitions x 4 quartiles is about 840 ReMoDe calls and takes three minutes;
# paying that on every knit of the report would be three minutes spent
# recomputing a number that cannot have changed. The key is a digest of the
# inputs, so new data or a changed item list rebuilds it by itself - the same
# arrangement network_cache.rds already uses.
LISS_IV_DATA_CACHE <- here("liss_involvement_cache.rds")

build_liss_involvement <- function(data = liss, items = LISS_IV_ITEMS,
                                   stability = FALSE,
                                   cache = LISS_IV_DATA_CACHE) {
  key <- NULL
  if (!is.null(cache) && requireNamespace("digest", quietly = TRUE)) {
    key <- digest::digest(list(as.matrix(data[items]),
                               data[LISS_IV_INVOLVEMENT], stability))
    if (file.exists(cache)) {
      old <- readRDS(cache)
      if (identical(old$key, key)) return(old$data)
    }
  }
  out <- build_liss_involvement_uncached(data, items, stability)
  if (!is.null(key)) saveRDS(list(key = key, data = out), cache)
  out
}

build_liss_involvement_uncached <- function(data = liss, items = LISS_IV_ITEMS,
                                            stability = FALSE) {
  scale <- liss_scale(items[1], data)
  # The seven-point items label only their anchors, so liss_scale() fills the
  # middle codes with their own number. That is what the browser shows.
  valid_codes <- as.numeric(scale$code)

  m <- as.matrix(data[items])
  colnames(m) <- items

  inv <- list(
    ap08a105 = as.numeric(data$ap08a105),
    ap08a106 = as.numeric(data$ap08a106),
    ap08a107 = as.numeric(data$ap08a107),
    ap08a108 = as.numeric(data$ap08a108)
  )
  inv[["combined"]] <- rowMeans(cbind(inv$ap08a105, inv$ap08a108), na.rm = TRUE)
  inv[["combined"]][is.nan(inv[["combined"]])] <- NA_real_

  titles <- stats::setNames(
    lapply(items, function(v) unname(liss_wording[v])), items)

  build_involvement_data(
    items        = m,
    inv          = inv,
    def_labels   = LISS_IV_DEF_LABELS,
    valid_codes  = valid_codes,
    scale_labels = scale$label,
    titles       = titles,
    stability    = stability,
    cache_file   = LISS_IV_CACHE
  )
}


RUN_STANDALONE <- sys.nframe() == 0 && !isTRUE(getOption("knitr.in.progress"))

if (RUN_STANDALONE) {
  cat("Items:", length(LISS_IV_ITEMS), " betrokkenheidsdefinities:",
      length(LISS_IV_DEF_LABELS), "\n")
  t0 <- Sys.time()
  d <- build_liss_involvement()
  cat("Klaar in", round(as.numeric(Sys.time() - t0, units = "mins"), 1),
      "minuten\n")
  cat("beliefs:", length(d$beliefs), " bins:", length(d$binLabels), "\n")
  ranked <- vapply(d$beliefs, function(b) b$crit[["combined"]]$score, numeric(1))
  cat("rangscore (combined) over de items: min", min(ranked, na.rm = TRUE),
      " max", max(ranked, na.rm = TRUE),
      " mediaan", stats::median(ranked, na.rm = TRUE), "\n")
}
