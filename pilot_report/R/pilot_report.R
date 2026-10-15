# =============================================================================
# pilot_report.R
# -----------------------------------------------------------------------------
# What the seven documents of the pilot report (pilot_report/sections/, 01 to
# 07) share. Each document keeps its own analysis; this file holds only what
# more than one of them needs:
#
#   pilot_report_data()                 the pooled dataset, its blocks and items
#   model_units(), unit_formula()       how a block model is fitted
#   identified(), rq_summary()          quantile identification and its SEs
#   ps_delong(), ps_ranksum()           the probability of superiority
#   perm_z(), composite_scores()        calibration and composites
#   ascii(), wrap(), labeller(), cap(), png_wrap(), details(), show_table()
#
# Sourcing defines; nothing is computed or drawn. The dataset is the one
# data_analysis_both_pilots.Rmd reads, Data/export/pilots_joined.csv, so the
# report is reproducible from the cleaned export and its codebook alone. The
# constants of R/pilot_data.R and R/pilot2_data.R (POLICY_COLUMNS and friends)
# are built from the raw Qualtrics exports and cannot be had from that file,
# which is why the substance and slider constants are defined here once.
# =============================================================================

library(here)


# ---- The instrument ---------------------------------------------------------
SUBSTANCES <- c(alcohol      = "Alcohol",
                nicotine     = "Nicotine",
                cannabis     = "Cannabis",
                psychedelica = "Psychedelics",
                mdma         = "MDMA",
                cocaine      = "Cocaine / crack",
                speed        = "Speed",
                heroine      = "Heroin",
                pijnstillers = "Painkillers / sleeping pills")
POLICY <- setNames(paste0("beleid_", names(SUBSTANCES)), names(SUBSTANCES))

# The seven labelled points of the policy slider, evenly spaced over 0-100 as
# the instrument places them.
ANCHORS <- c("ban", "no sale", "medical use only", "sale, no profit",
             "sale, no ads", "sale with ads", "free sale")
anchors <- data.frame(pos = seq(0, 100, length.out = length(ANCHORS)),
                      label = ANCHORS)

# A cut sits midway between two adjacent labelled anchors, so the number of cuts
# is fixed by the response format: one fewer than the number of anchors.
CUTS       <- (anchors$pos[-1] + anchors$pos[-nrow(anchors)]) / 2
CUT_LABELS <- paste(anchors$label[-nrow(anchors)], "|", anchors$label[-1])

BLOCK_LEVELS <- c("beliefs", "behaviour", "own use", "involvement", "emotions",
                  "all together")
ITEM_BLOCKS  <- setdiff(BLOCK_LEVELS, "all together")

# The quantile grid of the regressions, and the coarser grid of the tables.
TAU19 <- seq(0.05, 0.95, 0.05)
TAU5  <- c(0.1, 0.3, 0.5, 0.7, 0.9)


# ---- The look ---------------------------------------------------------------
DARK <- "#1D4E62"; WARM <- "#A6572F"

# Block colours tied to the name, pulled off the pale end of mako so that a thin
# line in the lightest colour stays visible against white.
LINE_COLOURS <- setNames(rev(viridisLite::mako(length(BLOCK_LEVELS),
                                               begin = 0.08, end = 0.80)),
                         BLOCK_LEVELS)
LINE_COLOURS[["all together"]] <- "#111111"

ASKED_COLOURS <- setNames(viridisLite::mako(3, begin = 0.15, end = 0.7),
                          c("both pilots", "pilot 1 only", "pilot 2 only"))

policy_theme <- ggplot2::theme_minimal(base_size = 9) +
  ggplot2::theme(
    plot.title       = ggplot2::element_text(face = "bold", size = 11),
    plot.subtitle    = ggplot2::element_text(colour = "grey40", size = 8.5),
    plot.caption     = ggplot2::element_text(colour = "grey35", size = 7.5,
                                             hjust = 0, lineheight = 1.1),
    plot.caption.position = "plot",
    plot.title.position   = "plot",
    panel.grid.minor = ggplot2::element_blank(),
    strip.text       = ggplot2::element_text(face = "bold"))


# ---- Text -------------------------------------------------------------------
# The figure font carries no Dutch diacritics and no typographic punctuation, so
# figure text is transliterated. Prose keeps both.
ascii <- function(x) {
  from <- c("\u00eb", "\u00ef", "\u00e9", "\u00e8", "\u00ea", "\u00f6", "\u00fc",
            "\u00e1", "\u00ed", "\u00f3", "\u00fa", "\u00e0", "\u00e7", "\u2019",
            "\u2018", "\u201c", "\u201d", "\u2013", "\u2014", "\u2026", "\u00b2")
  to   <- c("e", "i", "e", "e", "e", "o", "u", "a", "i", "o", "u", "a", "c", "'",
            "'", '"', '"', "-", "-", "...", "2")
  x <- enc2utf8(as.character(x))
  for (k in seq_along(from)) x <- gsub(from[k], to[k], x, fixed = TRUE)
  iconv(x, "UTF-8", "ASCII", sub = "")
}

# A number for prose: fixed decimals and a typographic minus sign.
fmt <- function(x, digits = 2)
  sub("^-", "\u2212", formatC(x, format = "f", digits = digits))

# Wrap, never clip: item wording is never truncated anywhere in the report.
wrap <- function(x, width = 46) vapply(as.character(x), function(s)
  paste(strwrap(s, width), collapse = "\n"), character(1), USE.NAMES = FALSE)

# A factor of wrapped wordings in a chosen order, unique by construction, so two
# items opening with the same words never collapse into one row.
labeller <- function(v, wording, width = 46, order = v)
  factor(wrap(wording[v], width), levels = unique(wrap(wording[order], width)))

# A caption is re-wrapped to the width of its device; a blank line in the source
# starts a new paragraph. `width` is in characters.
cap <- function(txt, width = 116) paste(vapply(
  strsplit(txt, "\n[ \t]*\n")[[1]],
  function(p) paste(strwrap(gsub("[ \t\n]+", " ", p), width), collapse = "\n"),
  character(1)), collapse = "\n\n")

# Re-wraps the caption to the chunk's figure width, writes the figure under its
# report file name to pilot_report/figures/, and returns it for printing. `cpi` is
# characters per inch at the caption's font size.
png_wrap <- function(p, file, width = knitr::opts_current$get("fig.width"),
                     height = knitr::opts_current$get("fig.height"), cpi = 18,
                     dpi = 200) {
  if (!is.null(p$labels$caption))
    p$labels$caption <- cap(p$labels$caption, floor(width * cpi))
  dir <- here("pilot_report", "figures")
  dir.create(dir, showWarnings = FALSE)
  ggplot2::ggsave(file.path(dir, file), p, width = width, height = height,
                  dpi = dpi, bg = "white")
  p
}

# A collapsed block. Tables are emitted as HTML, because markdown inside a raw
# HTML block is not processed.
details <- function(label, body) {
  cat("<details><summary>", label, "</summary>\n", sep = "")
  body()
  cat("</details>\n")
}

show_table <- function(x, digits = getOption("digits"))
  cat(knitr::kable(x, format = "html", digits = digits, row.names = FALSE,
                   table.attr = 'class="table table-condensed"'), "\n")


# ---- The dataset ------------------------------------------------------------
# Everything a document conditions on, built once from the cleaned export.
pilot_report_data <- function(path = here("Data", "export", "pilots_joined.csv"),
                              codebook = here("Data", "export", "codebook.xlsx")) {
  pilot <- read.csv(path, encoding = "UTF-8")
  pilot$pilot2 <- as.integer(pilot$pilot == 2)

  # Nicotine use is dichotomized as use in the past year against no use in the
  # past year: the slider steps once between those groups rather than moving along
  # the ladder (appendix A of data_analysis_both_pilots.Rmd).
  pilot$gebruik_nicotine_dichotomized <- as.integer(pilot$gebruik_nicotine >= 2)
  use <- setNames(paste0("gebruik_", names(SUBSTANCES)), names(SUBSTANCES))
  use[["nicotine"]] <- "gebruik_nicotine_dichotomized"

  # Beliefs and behaviour enter as their reverse-scored copies, so that a higher
  # value always favours liberalisation.
  columns <- names(pilot)
  scored <- function(prefix) {
    it <- grep(prefix, columns, value = TRUE)
    copy <- paste0(it, "_scored")
    unique(ifelse(copy %in% columns, copy, it))
  }
  blocks <- list(
    beliefs     = scored("^beliefs"),
    behaviour   = scored("^gedrag_beleid"),
    `own use`   = unname(use),
    involvement = grep("^betrokkenheid_[0-9]+$", columns, value = TRUE),
    emotions    = grep("^emo_.*_(boos|bang_bezorgd|hoop|blij)$", columns,
                       value = TRUE))
  items <- unlist(blocks, use.names = FALSE)
  blocks[["all together"]] <- items
  block_of <- setNames(rep(ITEM_BLOCKS, lengths(blocks[ITEM_BLOCKS])), items)

  asked <- vapply(items, function(j) {
    a <- tapply(!is.na(pilot[[j]]), pilot$pilot, any)
    if (all(a)) "both pilots" else paste("pilot", names(a)[a], "only")
  }, character(1))

  # Dummy-variable adjustment: an item one pilot did not ask is set to zero for
  # that pilot's respondents, and the pilot indicator absorbs the constant.
  filled <- pilot
  for (j in items) for (p in 1:2)
    if (all(is.na(filled[[j]][filled$pilot == p]))) filled[[j]][filled$pilot == p] <- 0

  cb <- as.data.frame(readxl::read_excel(codebook))
  label <- setNames(sub("^\\[[^]]*\\] ", "", cb$label), cb$variable)
  base  <- sub("_scored$", "", items)
  base[base == "gebruik_nicotine_dichotomized"] <- "gebruik_nicotine"
  wording <- unname(label[base])
  # An own-use item's wording is only the substance name, which is ambiguous in
  # a column of substances.
  wording <- ifelse(grepl("^gebruik_", base), paste("own use:", wording), wording)
  wording[items == "gebruik_nicotine_dichotomized"] <-
    paste(wording[items == "gebruik_nicotine_dichotomized"], "(in het laatste jaar gebruikt)")

  report <- list(pilot = pilot, filled = filled, USE = use, BLOCKS = blocks,
                 ITEMS = items, block_of = block_of, ASKED = asked,
                 WORDING = setNames(wording, items),
                 ITEM_WORDING = setNames(ascii(wording), items),
                 CODEBOOK = cb)

  # Sliders are ordered by what all 66 items explain within pilots, highest
  # first, as in figure 2c of data_analysis_both_pilots.Rmd.
  r2 <- vapply(names(SUBSTANCES), function(s) {
    fr <- model_units(s, "all together", report)[[1]]$frame
    full <- lm(unit_formula(model_units(s, "all together", report)[[1]]), fr)
    base <- lm(y ~ pilot2, fr)
    1 - (deviance(full) / df.residual(full)) / (deviance(base) / df.residual(base))
  }, numeric(1))
  report$ORDER <- unname(SUBSTANCES[names(sort(r2, decreasing = TRUE))])
  report
}


# ---- How a block is fitted --------------------------------------------------
# No behaviour item was asked in both pilots. A pooled behaviour model would
# represent the block by two disjoint item sets, each zero outside its own
# pilot, joined by the pilot dummy, and the item coefficients would absorb the
# difference between the pilots in the slider. The behaviour block is therefore
# fitted within pilot, on that pilot's own items and without the dummy.
#
# One entry per model to fit for slider `s` and block `b`: its label, items,
# complete-case model frame, and whether the pilot dummy belongs in it.
model_units <- function(s, b, report) {
  y <- POLICY[[s]]
  if (b != "behaviour") {
    items <- report$BLOCKS[[b]]
    d <- data.frame(y = report$filled[[y]], pilot2 = report$filled$pilot2,
                    report$filled[items])
    return(list(list(label = b, items = items, frame = d[complete.cases(d), ],
                     dummy = TRUE)))
  }
  lapply(1:2, function(k) {
    items <- intersect(report$BLOCKS[[b]],
                       names(report$ASKED)[report$ASKED == paste("pilot", k, "only")])
    rows <- report$pilot$pilot == k
    d <- data.frame(y = report$pilot[[y]][rows], report$pilot[rows, items, drop = FALSE])
    list(label = sprintf("%s (pilot %d)", b, k), items = items,
         frame = d[complete.cases(d), ], dummy = FALSE)
  })
}

unit_formula <- function(u) reformulate(c(if (u$dummy) "pilot2", u$items), "y")

UNIT_LEVELS <- c("beliefs", "behaviour (pilot 1)", "behaviour (pilot 2)", "own use",
                 "involvement", "emotions", "all together")
UNIT_COLOURS <- setNames(LINE_COLOURS[sub(" \\(pilot [12]\\)$", "", UNIT_LEVELS)],
                         UNIT_LEVELS)


# ---- Quantile identification ------------------------------------------------
# The tau-th quantile of y is identified when the value the empirical quantile
# returns carries less than `cut` of the answers. Inside a larger point mass the
# sample quantile is fixed by the width of that mass rather than by where the
# distribution is rising. Returns the identified taus.
identified <- function(y, taus = TAU19, cut = 0.05) {
  y <- y[!is.na(y)]
  q <- quantile(y, taus, type = 1, names = FALSE)
  taus[vapply(q, function(x) mean(y == x), numeric(1)) < cut]
}

# The nid sandwich needs a design that is not singular at any tau; with many
# predictors it occasionally is, so the standard errors fall back to the iid
# form and then to none, and which was used is returned with them.
rq_summary <- function(f, taus) {
  for (se in c("nid", "iid")) {
    out <- tryCatch(suppressWarnings(summary(f, se = se)), error = function(e) NULL)
    if (!is.null(out))
      return(list(s = if (length(taus) == 1) list(out) else out, se = se))
  }
  cf <- as.matrix(coef(f))
  list(s = lapply(seq_along(taus), function(k) list(coefficients = cbind(
         Estimate = cf[, k], `Std. Error` = NA, `t value` = NA, `Pr(>|t|)` = NA))),
       se = "none")
}


# ---- The probability of superiority -----------------------------------------
# PS = P(X_above > X_below) + 0.5 P(X_above = X_below), with the variance of
# DeLong, DeLong and Clarke-Pearson (1988) from the structural components of
# the same kernel, which counts a tie as a half and so needs no tie correction.
# `pos` marks the group above the cut. Below `min_n` on either side nothing is
# estimated.
ps_delong <- function(x, pos, min_n = 10) {
  ok <- !is.na(x) & !is.na(pos)
  a <- x[ok & pos]; b <- x[ok & !pos]
  n1 <- length(a); n0 <- length(b)
  if (n1 < min_n || n0 < min_n)
    return(c(ps = NA, se = NA, ties = NA, n1 = n1, n0 = n0))
  psi <- outer(a, b, ">") + 0.5 * outer(a, b, "==")
  v10 <- rowMeans(psi); v01 <- colMeans(psi)
  c(ps = mean(psi), se = sqrt(var(v10) / n1 + var(v01) / n0),
    ties = mean(outer(a, b, "==")), n1 = n1, n0 = n0)
}

# The same point estimate from midranks, (R_above - n1 (n1 + 1) / 2) / (n1 n0),
# which costs one rank() rather than an n1 x n0 kernel and is what the
# permutations of section 07 use.
ps_ranksum <- function(x, pos, min_n = 10) {
  ok <- !is.na(x) & !is.na(pos)
  n1 <- sum(pos[ok]); n0 <- sum(!pos[ok])
  if (n1 < min_n || n0 < min_n) return(NA_real_)
  (sum(rank(x[ok])[pos[ok]]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}


# ---- Calibration ------------------------------------------------------------
# z = (observed - mean of the permuted draws) / (sd of the same), per item.
# `draws` is items x draws; the permuted draws are standardised the same way,
# which is what the bands of section 07 are built from.
perm_z <- function(observed, draws) {
  mu <- rowMeans(draws, na.rm = TRUE)
  s  <- apply(draws, 1, sd, na.rm = TRUE)
  list(z = (observed - mu) / s, null_z = (draws - mu) / s)
}


# ---- Composites -------------------------------------------------------------
# The unit-weighted mean of the standardised items (Wainer 1976) and the first
# principal component of the same items, both standardised over the respondents
# with every item observed, and the component signed to agree with the mean.
composite_scores <- function(m) {
  z <- scale(as.matrix(m))
  keep <- complete.cases(z)
  mean_score <- pc <- rep(NA_real_, nrow(z))
  mean_score[keep] <- rowMeans(z[keep, , drop = FALSE])
  p <- prcomp(z[keep, , drop = FALSE])
  pc[keep] <- p$x[, 1] * sign(cor(p$x[, 1], mean_score[keep]))
  list(sum = as.numeric(scale(mean_score)), pc1 = as.numeric(scale(pc)),
       var1 = p$sdev[1]^2 / sum(p$sdev^2), k = ncol(z))
}
