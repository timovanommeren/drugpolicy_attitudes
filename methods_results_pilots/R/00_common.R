# =============================================================================
# R/00_common.R -- objects every section script needs.
#
# Sourced by each of the seven section scripts; nothing here draws anything.
# Run a section script from the repository root:  Rscript 01_data_and_items/01_data_and_items.R
# =============================================================================

# The container starts R in the C locale, where a UTF-8 gsub pattern is
# rejected; C.utf8 is present and is enough for the substitutions below.
invisible(Sys.setlocale("LC_CTYPE", "C.utf8"))
library(ggplot2); library(quantreg)

ROOT  <- if (nzchar(Sys.getenv("PROTO_ROOT"))) Sys.getenv("PROTO_ROOT") else "."
CACHE <- file.path(ROOT, "data", "screening_cache.rds")
list2env(readRDS(CACHE), globalenv())

# Each script sets SECTION; every figure and table it writes lands there.
out_path <- function(f) file.path(ROOT, SECTION, f)

# ---- text --------------------------------------------------------------------
# The figure font carries no Dutch diacritics and no typographic punctuation.
ascii <- function(x) {
  from <- c("ë", "ï", "é", "è", "ê", "ö", "ü",
            "á", "í", "ó", "ú", "à", "ç", "’",
            "‘", "“", "”", "–", "—", "…")
  to   <- c("e", "i", "e", "e", "e", "o", "u", "a", "i", "o", "u", "a", "c", "'",
            "'", '"', '"', "-", "-", "...")
  x <- as.character(x); Encoding(x) <- "UTF-8"
  x <- iconv(x, "UTF-8", "UTF-8", sub = "")
  for (k in seq_along(from)) x <- gsub(from[k], to[k], x, fixed = TRUE)
  iconv(x, "UTF-8", "ASCII", sub = "")
}

# Wrap, never clip. Item wording is never truncated anywhere in this report.
wrap <- function(x, width = 46, lines = Inf) vapply(x, function(s) {
  w <- strwrap(s, width)
  if (length(w) > lines) w <- c(w[seq_len(lines - 1)],
                               paste(w[lines:length(w)], collapse = " "))
  paste(w, collapse = "\n")
}, character(1), USE.NAMES = FALSE)

cb <- read.csv(file.path(ROOT, "data", "codebook.csv"), stringsAsFactors = FALSE)
WORDING <- setNames(cb$label, cb$variable)
wording_of <- function(v) {
  base <- sub("_scored$", "", v)
  base <- sub("^gebruik_nicotine_dichotomized$", "gebruik_nicotine", base)
  out <- unname(ifelse(base %in% names(WORDING), WORDING[base], base))
  # An own-use item's wording in the codebook is just the substance name, which
  # is ambiguous beside a column of substances, so it is prefixed here.
  ifelse(grepl("^gebruik_", base), paste("own use:", out), out)
}
ITEM_WORDING <- setNames(ascii(wording_of(ITEMS)), ITEMS)

# A factor of wrapped wordings in a chosen order, guaranteed unique, so two
# items opening with the same words never collapse into one row.
labeller <- function(v, width = 46, order = v) {
  factor(wrap(ITEM_WORDING[v], width), levels = unique(wrap(ITEM_WORDING[order], width)))
}

ASKED_COLOURS <- setNames(viridisLite::mako(3, begin = 0.15, end = 0.7),
                          c("both pilots", "pilot 1 only", "pilot 2 only"))

# ---- how each block is fitted ------------------------------------------------
# No behaviour item was asked in both pilots, so a pooled behaviour model
# represents the block by two disjoint item sets, each zero outside its own
# pilot, joined by the pilot dummy. The item coefficients then absorb the
# between-pilot difference in the slider and the explained variance is inflated:
# pooled adjusted R-squared reaches 0.42 for MDMA against 0.25 and 0.11 in the
# two pilots separately. Every model of the behaviour block is therefore fitted
# within pilot, on that pilot's own items and without the dummy.
BEHAVIOUR_PER_PILOT <- TRUE

# One entry per block model to fit for a substance: label, items, model frame,
# and whether the pilot dummy belongs in it.
model_units <- function(s, b) {
  if (!BEHAVIOUR_PER_PILOT || b != "behaviour")
    return(list(list(label = b, items = BLOCKS[[b]], frame = MODELS[[s]][[b]]$frame,
                     dummy = TRUE)))
  lapply(1:2, function(k) {
    js <- intersect(BLOCKS[[b]], names(ASKED)[ASKED == paste("pilot", k, "only")])
    d <- data.frame(y = pilot[[POLICY[[s]]]], pilot[js])[pilot$pilot == k, , drop = FALSE]
    list(label = sprintf("%s (pilot %d)", b, k), items = js,
         frame = d[complete.cases(d), ], dummy = FALSE)
  })
}
unit_formula <- function(u) reformulate(c(if (u$dummy) "pilot2", u$items), "y")

# Block labels in report order, with behaviour split when it is fitted per pilot.
UNIT_LEVELS <- unlist(lapply(BLOCK_LEVELS, function(b)
  if (BEHAVIOUR_PER_PILOT && b == "behaviour")
    c("behaviour (pilot 1)", "behaviour (pilot 2)") else b))
UNIT_COLOURS <- setNames(LINE_COLOURS[sub(" \\(pilot [12]\\)$", "", UNIT_LEVELS)],
                         UNIT_LEVELS)

# ---- quantile identification -------------------------------------------------
# A quantile of the slider is identified when the value the empirical quantile
# returns carries less than `cut` of the answers. Inside a larger point mass the
# estimate is fixed by the size of that mass rather than by where the
# distribution is rising.
TAU19 <- seq(0.05, 0.95, 0.05)
TAU5  <- c(0.1, 0.3, 0.5, 0.7, 0.9)
identified <- function(s, taus = TAU19, cut = 0.05) {
  v <- pilot[[POLICY[[s]]]]; v <- v[!is.na(v)]
  q <- quantile(v, taus, type = 1)
  taus[vapply(q, function(x) mean(v == x), numeric(1)) < cut]
}

# The nid sandwich needs a non-singular design at every tau; with sixty-six
# predictors and 240 respondents it occasionally is not, so the standard errors
# fall back to the iid form and then to none, and the document records which.
rq_summary <- function(f, taus) {
  for (se in c("nid", "iid")) {
    out <- tryCatch(suppressWarnings(summary(f, se = se)), error = function(e) NULL)
    if (!is.null(out))
      return(list(s = if (length(taus) == 1) list(out) else out, se = se))
  }
  cf <- coef(f)
  list(s = lapply(seq_along(taus), function(k) list(coefficients = cbind(
         Estimate = cf[, k], `Std. Error` = NA, `t value` = NA, `Pr(>|t|)` = NA))),
       se = "none")
}

# ---- output ------------------------------------------------------------------
# A caption written as one long string runs off the edge of the device, so it is
# re-wrapped to the figure's own width before saving. cpi is characters per inch
# at the caption's font size.
cap <- function(txt, width = 116) paste(vapply(
  strsplit(txt, "\n[ \t]*\n")[[1]],
  function(p) paste(strwrap(gsub("[ \t\n]+", " ", p), width), collapse = "\n"),
  character(1)), collapse = "\n\n")

png_wrap <- function(file, p, w, h, cpi = 12, dpi = 160) {
  if (!is.null(p$labels$caption))
    p$labels$caption <- cap(p$labels$caption, floor(w * cpi))
  ggsave(out_path(file), p, width = w, height = h, dpi = dpi, bg = "white")
  invisible(file)
}
write_tab <- function(file, d) {
  write.csv(d, out_path(file), row.names = FALSE)
  invisible(file)
}
