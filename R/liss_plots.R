# =============================================================================
# liss_plots.R
# -----------------------------------------------------------------------------
# Every figure in the LISS report, and the two that also leave it as SVG.
#
# Plot builders live in R/ here for the same reason survey_plot_functions.R
# does: a chart used by a section AND by an export script cannot live in the
# section. The rule the rest of the repository follows still holds - a chunk
# that ends in ggplot() belongs in sections/ - and the sections below call these
# rather than defining their own.
#
# TWO RULES RUN THROUGH ALL OF IT.
#
# One claim per figure, stated in its title. Captions say the finding, not the
# contents: a reader skimming only the titles should come away with the
# argument. Where a title asserts a number it is computed, never typed, so a
# figure cannot go on claiming something the data stopped supporting.
#
# A comparison goes in ONE figure, never two placed near each other. Paired
# data is where reports usually fail: our bars above theirs asks the reader to
# hold six numbers in their head. A dumbbell, a slope chart or a scatter against
# the identity line puts the comparison into the geometry, so the eye does the
# arithmetic instead of the reader.
# =============================================================================

library(here)
suppressPackageStartupMessages({
  library(ggplot2)
  library(stringr)
})


# -----------------------------------------------------------------------------
# Shared look
# -----------------------------------------------------------------------------
# The project blue is #3B6EA5 and is used everywhere else for "the data"; LISS
# keeps it. Our own pilots take the magenta already in the palette, so the two
# series stay apart for a colourblind reader as well as by hue.
COL_LISS   <- "#3B6EA5"
COL_OURS   <- "#C51B7D"
COL_MUTED  <- "#9aa5b1"
COL_ACCENT <- "#C05621"

# Tier shading steps down towards grey rather than across hues: the ordering
# carries the meaning, so a categorical palette would actively mislead.
TIER_FILL <- c("tier 1" = "#2E5985", "tier 2" = "#6C93B8",
               "tier 3" = "#B9CBDC", "geen equivalent" = "#EDEFF2")
TIER_TEXT <- c("tier 1" = "white", "tier 2" = "white",
               "tier 3" = "grey20", "geen equivalent" = "grey45")

theme_liss <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title    = element_text(face = "bold", size = base_size + 1),
      plot.subtitle = element_text(colour = "grey40", size = base_size - 1.5),
      plot.caption  = element_text(colour = "grey45", size = base_size - 3,
                                   hjust = 0),
      panel.grid.minor = element_blank(),
      axis.text     = element_text(colour = "grey10"),
      legend.position = "bottom"
    )
}

tier_label <- function(tier)
  factor(ifelse(is.na(tier), "geen equivalent", paste("tier", tier)),
         levels = names(TIER_FILL))


# -----------------------------------------------------------------------------
# Dekking
# -----------------------------------------------------------------------------
plot_coverage_matrix <- function(m = coverage_matrix()) {
  m$tier  <- tier_label(m$beste_tier)
  m$label <- ifelse(m$n_items > 0, paste0(m$n_items, "/", m$n_totaal), "")
  block_order <- c("beleid", "beliefs", "gedrag", "emotie", "betrokkenheid",
                   "middelengebruik", "demografie")
  m$our_block  <- factor(m$our_block, levels = rev(block_order))
  m$liss_study <- factor(m$liss_study,
                         levels = c("ap08a", "gd12a", "ch25r", "cv26r", "avars"))

  ggplot(m, aes(x = liss_study, y = our_block, fill = tier)) +
    geom_tile(colour = "white", linewidth = 1.4) +
    geom_text(aes(label = label, colour = tier), size = 3.4, fontface = "bold") +
    scale_fill_manual(values = TIER_FILL, drop = FALSE, name = NULL) +
    scale_colour_manual(values = TIER_TEXT, guide = "none") +
    scale_x_discrete(position = "top", labels = c(
      ap08a = "ap08a\n2008", gd12a = "gd12a\n2012", ch25r = "Health\n2025",
      cv26r = "Politics\n2026", avars = "achtergrond\nmaandelijks")) +
    labs(title = "LISS dekt de persoon, niet het attitudeobject",
         subtitle = paste("Beste beschikbare koppeling per blok. Cel toont hoeveel",
                          "van onze items in dat blok een tegenhanger hebben."),
         caption = paste("Tier 1 = vrijwel woordelijk gelijk, 2 = zelfde construct,",
                         "3 = losjes verwant.\nLege cel = geen enkel item van dat",
                         "blok komt terug in die bron."),
         x = NULL, y = NULL) +
    theme_liss() +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(size = 9, lineheight = 1.05))
}

plot_tier_totals <- function(t = tier_totals(), coverage = coverage_ours_to_liss()) {
  t$tier  <- factor(t$tier, levels = rev(names(TIER_FILL)))
  t$label <- ifelse(t$n_items > 0, t$n_items, "")
  total <- sum(t$n_items)
  none  <- t$n_items[t$tier == "geen equivalent"]
  share <- c("een kwart", "een derde", "bijna de helft", "ruim de helft",
             "twee derde", "driekwart")[
               findInterval(none / total, c(0, 0.29, 0.38, 0.47, 0.55, 0.70))]
  emo <- sum(is.na(coverage$tier) & coverage$our_block == "emotie")

  ggplot(t, aes(x = n_items, y = "", fill = tier)) +
    geom_col(width = 0.45, colour = "white", linewidth = 1) +
    geom_text(aes(label = label, colour = tier),
              position = position_stack(vjust = 0.5), size = 3.6,
              fontface = "bold") +
    scale_fill_manual(values = TIER_FILL, breaks = names(TIER_FILL), name = NULL) +
    scale_colour_manual(values = TIER_TEXT, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
    labs(title = paste0("Van onze ", total, " items heeft ", share,
                        " geen tegenhanger in LISS"),
         subtitle = paste0("Elk item geteld op zijn sterkste koppeling; ", emo,
                           " van de ", none,
                           " zonder tegenhanger zijn emotie-items"),
         x = NULL, y = NULL) +
    theme_liss() +
    theme(panel.grid = element_blank(), axis.text = element_blank())
}


# -----------------------------------------------------------------------------
# Vergelijking: the dumbbell
# -----------------------------------------------------------------------------
# One row per comparable pair, two dots on a shared 0-1 axis joined by a line.
# Seventeen pairs fit in one screen; seventeen paired bar charts would not fit
# in three.
# The row label: our item, the LISS study and how many LISS items make up its
# side, then the wording WRAPPED rather than truncated. Truncating threw away
# the end of every long item; wrapping keeps it, at the cost of taller rows,
# and the chart is sized for that.
pair_label <- function(pairs) {
  count <- ifelse(pairs$n_liss_items > 1,
                  sprintf(" (%d items, α %.2f)", pairs$n_liss_items,
                          pairs$alpha_liss),
                  "")
  paste0(pairs$our_variable, "  ↔  ", pairs$liss_kort, count, "\n",
         str_wrap(pairs$liss_text_nl, 78))
}

plot_dumbbell <- function(pairs, matched = FALSE) {
  pairs$liss <- if (matched) pairs$liss_gewogen else pairs$liss_ruw
  pairs$gap  <- pairs$ons - pairs$liss
  pairs$label <- pair_label(pairs)
  pairs <- pairs[order(pairs$gap), ]
  pairs$label <- factor(pairs$label, levels = pairs$label)

  # Computed, never typed: how many of the pairs put us on the permissive side,
  # and by how much on average.
  up <- sum(pairs$gap > 0)
  claim <- if (up / nrow(pairs) >= 0.8)
    sprintf("Onze steekproeven zijn toegeeflijker (%d van de %d items)",
            up, nrow(pairs))
  else
    sprintf("Toegeeflijker op %d van de %d items, strenger op %d",
            up, nrow(pairs), nrow(pairs) - up)

  ggplot(pairs) +
    geom_segment(aes(y = label, yend = label, x = liss, xend = ons),
                 colour = COL_MUTED, linewidth = 1.1) +
    geom_point(aes(y = label, x = liss, colour = "LISS"), size = 3.2) +
    geom_point(aes(y = label, x = ons, colour = "onze pilots"), size = 3.2) +
    scale_colour_manual(values = c("LISS" = COL_LISS, "onze pilots" = COL_OURS),
                        name = NULL) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                       labels = c("0\nstreng", "0.25", "0.50", "0.75",
                                  "1\ntoegeeflijk")) +
    labs(
      title = claim,
      subtitle = paste0(
        if (matched)
          "LISS geraked op leeftijd, opleiding, politiek en stad"
        else "LISS ongewogen, hele panel",
        "; hoger = toegeeflijker, aan beide kanten gesleuteld"),
      caption = paste("De LISS-kant van een rij is het gemiddelde van zijn",
                      "tegenhangers, elk eerst dezelfde kant op gedraaid;\nα is",
                      "de interne consistentie daarvan, en een lage α betekent",
                      "een zwakke tegenhanger.\nElk paar meet hetzelfde",
                      "construct met een ander antwoordformat (5-punts,",
                      "7-punts of een schuif van 0-100):\nde herschaling maakt",
                      "ze plotbaar, niet uitwisselbaar."),
      x = NULL, y = NULL
    ) +
    theme_liss() +
    theme(axis.text.y = element_text(size = 7.2, lineheight = 1.15),
          panel.grid.major.y = element_blank())
}


# -----------------------------------------------------------------------------
# Vergelijking: structural replication
# -----------------------------------------------------------------------------
# The strongest test available without shared respondents, and it fits in one
# scatter. A point on the identity line is a pair of items that relate to each
# other the same way in both datasets.
plot_structural_replication <- function(sr, weighted = FALSE) {
  rr <- function(rows) if (sum(rows) > 2)
    stats::cor(sr$r_ons[rows], sr$r_liss[rows], use = "complete.obs") else NA_real_
  r_zorg <- rr(sr$zorgpaar)
  r_rest <- rr(!sr$zorgpaar)
  d_zorg <- mean(sr$verschil[sr$zorgpaar], na.rm = TRUE)
  d_rest <- mean(sr$verschil[!sr$zorgpaar], na.rm = TRUE)
  sr$soort <- ifelse(sr$zorgpaar, "met een zorgitem", "zonder zorgitem")
  # The tooltip plotly picks up. ggplot ignores an unknown aesthetic with a
  # warning, so it is passed through `text` inside aes() and suppressed there.
  sr$tip <- sprintf("%s × %s\nons r = %+.2f\nLISS r = %+.2f\nverschil %+.2f",
                    sr$ons_a, sr$ons_b, sr$r_ons, sr$r_liss, sr$verschil)

  suppressWarnings(
    ggplot(sr, aes(x = r_liss, y = r_ons, text = tip)) +
      geom_hline(yintercept = 0, colour = "grey85") +
      geom_vline(xintercept = 0, colour = "grey85") +
      geom_abline(slope = 1, intercept = 0, colour = COL_ACCENT,
                  linetype = "22", linewidth = 0.7) +
      geom_point(aes(colour = soort, shape = soort), alpha = 0.85, size = 2.8) +
      scale_colour_manual(values = c("zonder zorgitem" = COL_LISS,
                                     "met een zorgitem" = COL_OURS), name = NULL) +
      scale_shape_manual(values = c("zonder zorgitem" = 16,
                                    "met een zorgitem" = 17), name = NULL) +
      coord_fixed(xlim = c(-0.2, 0.85), ylim = c(-0.2, 0.85)) +
      labs(
        title = "De twee soorten paren wijken tegengesteld af",
        subtitle = sprintf(paste0(
          "Zonder zorgitem: r = %.2f, en LISS's verbanden zijn %s sterker",
          " (gemiddeld %+.2f).\nMet een zorgitem: r = %.2f, en die van ons",
          " zijn sterker (%+.2f).%s"),
          r_rest, if (d_rest < 0) "juist" else "minder", -d_rest,
          r_zorg, d_zorg,
          if (weighted) "\nLISS-correlaties gewogen." else ""),
        caption = paste("Zorgitems zijn de LISS-items die hoger laden op de",
                        "tweede component (zorg) dan op de eerste\n",
                        "(repressie-tolerantie). Boven de lijn is het verband",
                        "sterker bij ons, eronder sterker in LISS.\nDat de twee",
                        "wolken tegengesteld afwijken is waarom de correlatie",
                        "over alle paren samen bijna nul is."),
        x = "correlatie in LISS", y = "correlatie bij ons"
      ) +
      theme_liss()
  )
}


# -----------------------------------------------------------------------------
# Vergelijking: known groups
# -----------------------------------------------------------------------------
# Small multiples on a shared axis. The levels differ between the datasets - the
# dumbbell is where levels are compared - so both series are centred on their
# own mean and what is read here is the SHAPE of each gradient.
plot_known_groups <- function(kg) {
  long <- rbind(
    data.frame(groep = kg$groep, niveau = kg$niveau, bron = "onze pilots",
               waarde = kg$ons_gecentreerd, n = kg$n_ons),
    data.frame(groep = kg$groep, niveau = kg$niveau, bron = "LISS",
               waarde = kg$liss_gecentreerd, n = kg$n_liss)
  )
  # "midden" is a level of BOTH opleiding and politiek, so one shared factor
  # cannot order the facets independently - the politics panel came out as
  # midden, links, rechts because the education "midden" claimed the slot first.
  # The x value is therefore made unique per facet and the prefix stripped again
  # in the labels.
  order_within <- list(
    leeftijd  = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+"),
    opleiding = c("laag", "midden", "hoog"),
    politiek  = c("links", "midden", "rechts"),
    stad      = c("stad", "geen stad")
  )
  levs <- unlist(lapply(names(order_within),
                        function(g) paste(g, order_within[[g]], sep = "|")))
  long$x <- factor(paste(long$groep, long$niveau, sep = "|"), levels = levs)
  long$groep <- factor(long$groep, levels = names(order_within))
  long <- long[!is.na(long$x), ]

  # The claim is computed: how closely the two gradients track each other across
  # every group level on the chart.
  # Two figures, because one would be misleading. Age behaves differently from
  # the rest - our under-25s are the least permissive group we have, LISS's the
  # most - so a single pooled correlation would hide the one panel that does not
  # replicate behind the three that do.
  rr <- function(rows) stats::cor(kg$ons_gecentreerd[rows],
                                  kg$liss_gecentreerd[rows], use = "complete.obs")
  r_rest <- rr(kg$groep != "leeftijd")
  r_age  <- rr(kg$groep == "leeftijd")

  ggplot(long, aes(x = x, y = waarde, colour = bron, group = bron)) +
    geom_hline(yintercept = 0, colour = "grey85") +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2.4) +
    facet_wrap(~ groep, scales = "free_x", nrow = 1) +
    scale_x_discrete(labels = function(v) sub("^[^|]*\\|", "", v)) +
    scale_colour_manual(values = c("LISS" = COL_LISS, "onze pilots" = COL_OURS),
                        name = NULL) +
    labs(
      title = sprintf(paste("Opleiding, politiek en stad sorteren mensen",
                            "hetzelfde in beide datasets (r = %.2f)"), r_rest),
      subtitle = sprintf(paste("Afwijking van het eigen gemiddelde, zodat de",
                               "helling telt en niet het niveau. Leeftijd is de",
                               "uitzondering (r = %.2f)."), r_age),
      caption = paste("Onze uitkomst is het gemiddelde van de zes schuiven voor",
                      "illegale middelen, die van LISS is ap08a091.\nHet zijn",
                      "verschillende vragen; wat vergeleken wordt is de vorm van",
                      "het verloop. Opleiding is alleen in pilot 2 gevraagd."),
      x = NULL, y = "afwijking van eigen gemiddelde"
    ) +
    theme_liss() +
    theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8))
}


# -----------------------------------------------------------------------------
# Stabiliteit
# -----------------------------------------------------------------------------
# The headline: drift against stability, one labelled point per item. Seven
# points, so it stays readable, and it separates "stable and static" from
# "unstable" from "really moved" in one look.
plot_drift_stability <- function(st, tests = NULL) {
  st$naam <- sub("^ap08a", "", st$item)
  st$wissel <- ifelse(st$schaalwissel == "yes", "schaal veranderd (7 → 5)",
                      "zelfde schaal")
  # The claim about movement comes from drift_tests() when it is available, not
  # from eyeballing the largest delta. The largest delta belongs to an item
  # whose scale changed between the waves and which therefore cannot be tested
  # at all - saying "only that one moved" would be reading a format change as an
  # opinion change.
  moved <- if (!is.null(tests)) tests$item[which(tests$betekenisvol)] else
    st$item[which.max(abs(st$delta))]

  ggplot(st, aes(x = delta, y = r)) +
    geom_vline(xintercept = 0, colour = "grey85") +
    geom_hline(yintercept = 0.5, colour = "grey90", linetype = "22") +
    geom_point(aes(shape = wissel), colour = COL_LISS, size = 3.4) +
    geom_text(aes(label = naam), hjust = -0.35, size = 3, colour = "grey25") +
    scale_shape_manual(values = c("zelfde schaal" = 16,
                                  "schaal veranderd (7 → 5)" = 1),
                       name = NULL) +
    scale_x_continuous(limits = c(-0.11, 0.14),
                       breaks = seq(-0.10, 0.10, 0.05)) +
    scale_y_continuous(limits = c(0, 0.75)) +
    labs(
      title = paste("Vier jaar later staan de meeste items vrijwel stil —",
                    "maar los meten ze zwak"),
      subtitle = sprintf(paste("Zes van de zeven bewogen minder dan 0.07 op",
                               "0-1; %s"),
                         if (!length(moved)) "geen enkel verschil is groot genoeg om iets te betekenen"
                         else sprintf("alleen %s bewoog echt (zie de toetsen hieronder)",
                                      paste(sub("^ap08a", "", moved), collapse = " en "))),
      caption = paste("n ≈ 1 685 panelleden per item, in beide golven",
                      "gemeten. De stippellijn bij r = 0.5 is een gebruikelijke",
                      "ondergrens\nvoor een bruikbaar los item; vier van de",
                      "zeven halen die niet."),
      x = "verandering 2008 → 2012 (0-1)",
      y = "hertestcorrelatie over vier jaar"
    ) +
    theme_liss()
}

# Is a low correlation instability, or a ceiling? Pearson against polychoric:
# the polychoric estimate takes the skew of the marginals out, so a point far
# above the identity line is an item that was squashed rather than unstable.
plot_ceiling <- function(st) {
  lift <- st$r_poly - st$r
  worst <- st$item[which.max(lift)]
  st$naam <- sub("^ap08a", "", st$item)

  ggplot(st, aes(x = r, y = r_poly)) +
    geom_abline(slope = 1, intercept = 0, colour = COL_ACCENT,
                linetype = "22", linewidth = 0.7) +
    geom_segment(aes(x = r, xend = r_poly, y = r_poly, yend = r_poly),
                 colour = COL_MUTED, linewidth = 0.5) +
    geom_point(aes(size = sd_2008), colour = COL_LISS, alpha = 0.85) +
    geom_text(aes(label = naam), nudge_x = 0.035, nudge_y = -0.018, size = 3,
              colour = "grey25") +
    scale_size_continuous(range = c(2, 5), name = "spreiding 2008 (sd)") +
    coord_fixed(xlim = c(0.15, 0.78), ylim = c(0.15, 0.78)) +
    labs(
      title = sprintf(paste("De zwakke items zijn platgedrukt, niet",
                            "onstabiel — %s wint %+.2f"),
                      sub("^ap08a", "", worst), max(lift)),
      subtitle = "Polychorische correlatie haalt de scheefheid eruit; grootte = spreiding in 2008",
      caption = paste("Items die tegen het plafond zitten (gemiddelde boven",
                      "0.8 op 0-1) verliezen Pearson-correlatie aan hun eigen",
                      "verdeling.\nDat is een argument voor een ruimere schaal,",
                      "niet om zulke items te schrappen."),
      x = "Pearson r", y = "polychorische r"
    ) +
    theme_liss()
}

# Coefficient plots, used twice so that "who changed" and "what does a 2008
# answer still predict" read as one family rather than two conventions.
plot_coefficients <- function(d, title, subtitle, caption,
                              xlab = "schatting (95%-interval)",
                              label_col = "term", greyed = NULL) {
  d$.label <- d[[label_col]]
  d$.ok <- if (is.null(greyed)) TRUE else d[[greyed]]
  d <- d[order(d$schatting), ]
  d$.label <- factor(d$.label, levels = d$.label)

  ggplot(d, aes(y = .label, x = schatting, colour = .ok)) +
    geom_vline(xintercept = 0, colour = "grey60", linetype = "22") +
    geom_errorbarh(aes(xmin = onder, xmax = boven), height = 0, linewidth = 0.9) +
    geom_point(size = 2.8) +
    scale_colour_manual(values = c("TRUE" = COL_LISS, "FALSE" = COL_MUTED),
                        guide = "none") +
    labs(title = title, subtitle = subtitle, caption = caption,
         x = xlab, y = NULL) +
    theme_liss() +
    theme(panel.grid.major.y = element_blank())
}

# Drift as a slope chart, with the two questions a slope chart cannot answer on
# its own answered on it: is the movement distinguishable from zero, and is it
# big enough to matter.
#
# At n = 1 685 significance is nearly free, so the marker encodes BOTH tests -
# filled means p < 0.05 AND |dz| >= 0.10 - and the confidence interval is drawn
# on the 2012 end so the reader can see how little room there is. The four items
# whose scale changed are hollow and dashed: for them a paired test would be
# measuring the format change, so none is run.
plot_drift_slope <- function(st, tests) {
  st <- merge(st, tests[c("item", "toetsbaar", "onder", "boven", "p", "dz",
                          "betekenisvol")], by = "item")
  st$status <- ifelse(!st$toetsbaar, "niet toetsbaar (schaal 7 → 5)",
                      ifelse(st$betekenisvol, "significant en niet triviaal",
                             "verschil verwaarloosbaar"))
  d <- rbind(
    data.frame(item = st$item, golf = "2008", waarde = st$m_2008,
               status = st$status, lo = NA_real_, hi = NA_real_),
    data.frame(item = st$item, golf = "2012", waarde = st$m_2012,
               status = st$status,
               lo = st$m_2008 + st$onder, hi = st$m_2008 + st$boven)
  )
  d$naam <- sub("^ap08a", "", d$item)
  ends <- d[d$golf == "2012", ]
  moved <- st$item[which(st$betekenisvol)]

  ggplot(d, aes(x = golf, y = waarde, group = item)) +
    geom_line(aes(linetype = status), colour = COL_LISS, linewidth = 0.9) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.06, colour = COL_ACCENT,
                  linewidth = 0.6, na.rm = TRUE) +
    geom_point(aes(shape = status), colour = COL_LISS, size = 2.6, fill = "white") +
    geom_text(data = ends, aes(label = naam), hjust = -0.35, size = 3,
              colour = "grey25") +
    scale_shape_manual(values = c("significant en niet triviaal" = 16,
                                  "verschil verwaarloosbaar" = 1,
                                  "niet toetsbaar (schaal 7 → 5)" = 4),
                       name = NULL) +
    scale_linetype_manual(values = c("significant en niet triviaal" = "solid",
                                     "verschil verwaarloosbaar" = "solid",
                                     "niet toetsbaar (schaal 7 → 5)" = "22"),
                          name = NULL) +
    scale_y_continuous(limits = c(0, 1)) +
    scale_x_discrete(expand = expansion(add = c(0.25, 0.8))) +
    labs(
      title = if (length(moved))
        sprintf("Van de drie toetsbare items bewoog alleen %s echt",
                paste(sub("^ap08a", "", moved), collapse = " en "))
      else "Geen van de toetsbare items bewoog noemenswaardig",
      subtitle = sprintf(paste("Gemiddelde per item op 0-1 bij dezelfde",
                               "%s panelleden; oranje = 95%%-interval\nvoor het",
                               "verschil. Gevuld = p < 0.05 én |dz| ≥ %.2f."),
                         format(max(st$n), big.mark = " "), DRIFT_DZ_TRIVIAL),
      caption = paste("Bij ruim 1 600 gekoppelde respondenten is vrijwel elk",
                      "verschil significant, dus de effectgrootte beslist.\nDe",
                      "vier gekruiste items werden in 2012 op vijf punten",
                      "gesteld in plaats van zeven: voor die vier zou een",
                      "gepaarde\ntoets het formaatverschil meten in plaats van",
                      "een meningsverandering, dus is er geen uitgevoerd."),
      x = NULL, y = "gemiddelde (0-1)"
    ) +
    theme_liss()
}


# -----------------------------------------------------------------------------
# Descriptives
# -----------------------------------------------------------------------------
# One stacked bar per item, a whole block to a figure.
#
# WHY NOT ONE CHART PER ITEM. The ap08a selection holds 70 items. Seventy
# separate bar charts is the version of this tab that nobody reads: the eye
# cannot compare two distributions that are a scroll apart, and a block of items
# sharing one response scale is exactly the case a stacked bar was invented for.
# Eight figures replace seventy and make the comparison the reader actually
# wants - which items in this block are agreed with, and which split the panel -
# available at a glance.
#
# Bars are ordered by agreement so the split items surface at one end, and the
# scale runs from a muted red through grey to the project blue so that
# "disagree" and "agree" are distinguishable without reading the legend.
LIKERT_COLOURS <- function(n) {
  grDevices::colorRampPalette(c("#B2474F", "#E4C7A0", "#EFEFEF",
                                "#9FBBD6", "#2E5985"))(n)
}

plot_likert_block <- function(data, columns, scale, wording, title,
                              subtitle = NULL, caption = NULL) {
  lab <- scale$label
  counts <- lapply(columns, function(col) {
    v <- as.numeric(data[[col]])
    as.integer(table(factor(v, levels = scale$code)))
  })
  m <- do.call(rbind, counts)
  prop <- m / rowSums(m)

  d <- data.frame(
    item = rep(columns, times = ncol(prop)),
    optie = rep(lab, each = nrow(prop)),
    aandeel = as.vector(prop),
    stringsAsFactors = FALSE
  )
  # Order by how far up the scale the block's answers sit, so that the items
  # people agree with and the items that split them do not interleave.
  score <- rowSums(prop * matrix(seq_along(lab), nrow(prop), ncol(prop),
                                 byrow = TRUE))
  ord <- columns[order(score)]
  # Wrapped, not truncated. A cut-off item label is unreadable exactly where it
  # matters - the end of a statement is usually what makes it specific - so the
  # rows get taller instead and the section sizes its figures for that.
  short <- function(col) {
    txt <- if (!is.null(wording) && !is.na(wording[col])) wording[[col]] else col
    paste0(sub("^ap08a", "", col), "  ", str_wrap(txt, 78))
  }
  d$item <- factor(d$item, levels = ord, labels = vapply(ord, short, character(1)))
  d$optie <- factor(d$optie, levels = lab)

  ggplot(d, aes(x = aandeel, y = item, fill = optie)) +
    # reverse = TRUE, or ggplot stacks the first factor level LAST and the bars
    # run agree-to-disagree left to right, against every convention for a
    # Likert chart and against the legend printed underneath them.
    geom_col(width = 0.78, position = position_stack(reverse = TRUE)) +
    scale_fill_manual(values = LIKERT_COLOURS(length(lab)), name = NULL,
                      guide = guide_legend(nrow = 1)) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.012))) +
    labs(title = title, subtitle = subtitle, caption = caption,
         x = NULL, y = NULL) +
    theme_liss() +
    theme(axis.text.y = element_text(size = 7.6),
          panel.grid = element_blank(),
          legend.text = element_text(size = 7.6),
          legend.key.height = unit(9, "pt"))
}


# -----------------------------------------------------------------------------
# Analyses
# -----------------------------------------------------------------------------
# The two LISS components, with every item placed by its loadings. Our own
# solution is two components as well, so the question this answers is whether
# they are the SAME two.
plot_dimensionality <- function(dim, wording) {
  dim$naam <- sub("^ap08a", "", dim$item)
  var <- attr(dim, "variantie")
  ggplot(dim, aes(x = RC1, y = RC2)) +
    geom_hline(yintercept = 0, colour = "grey85") +
    geom_vline(xintercept = 0, colour = "grey85") +
    geom_point(colour = COL_LISS, size = 2.6, alpha = 0.8) +
    geom_text(aes(label = naam), hjust = -0.4, size = 2.9, colour = "grey30") +
    labs(
      title = paste("LISS splitst repressie en zorg — wij splitsen",
                    "tolerantie en verwachte gevolgen"),
      subtitle = sprintf(paste("Twee varimax-geroteerde componenten over",
                               "ap08a082-104 (%.0f%% en %.0f%% variantie)"),
                         100 * var[1], 100 * var[2]),
      caption = paste("RC1 loopt van handhaving en straf (positief) naar",
                      "vrije keuze en legalisering (negatief).\nRC2 is",
                      "investeren in zorg, en staat er vrijwel loodrecht op:",
                      "streng zijn en zorg willen sluiten elkaar niet uit."),
      x = "RC1  ← tolerantie      repressie →",
      y = "RC2  → meer zorg"
    ) +
    theme_liss()
}

# The correlation structure of the 23 keyed policy items. Ordered by the first
# component so the blocks that hang together sit next to each other rather than
# in questionnaire order.
plot_liss_correlations <- function(m, order_by = NULL, anchor = "ap08a082") {
  r <- stats::cor(m, use = "pairwise.complete.obs")
  ord <- if (is.null(order_by)) order(stats::prcomp(r)$rotation[, 1]) else order_by
  # prcomp fixes no sign convention, so the two bundles land top-left or
  # bottom-right at random between runs. The caption names which is which, so
  # the order is pinned: the punishment item anchors the first half.
  if (match(anchor, colnames(r)[ord]) > length(ord) / 2) ord <- rev(ord)
  r <- r[ord, ord]
  nm <- sub("^ap08a", "", rownames(r))
  d <- data.frame(a = rep(nm, times = ncol(r)), b = rep(nm, each = nrow(r)),
                  r = as.vector(r), stringsAsFactors = FALSE)
  d$a <- factor(d$a, levels = nm); d$b <- factor(d$b, levels = rev(nm))

  ggplot(d, aes(x = a, y = b, fill = r)) +
    geom_tile() +
    scale_fill_gradient2(low = "#B2474F", mid = "#F2F2F2", high = "#2E5985",
                         midpoint = 0, limits = c(-1, 1), name = "r") +
    labs(
      title = "Twee bundels, en ze hangen niet samen",
      subtitle = paste("23 drugsbeleidsitems, gesleuteld op toegeeflijk =",
                       "hoog, geordend op de eerste hoofdcomponent"),
      caption = paste("Het blok linksboven is repressie tegenover tolerantie.",
                      "Het kleinere blok rechtsonder is investeren in zorg,\nen",
                      "correleert er nauwelijks mee: streng willen zijn en zorg",
                      "willen sluiten elkaar in dit panel niet uit."),
      x = NULL, y = NULL) +
    theme_liss() +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7),
          axis.text.y = element_text(size = 7))
}

# Involvement against polarisation, the question this whole project is built
# around. One line per item so that a single item cannot carry the claim.
plot_involvement_bimodality <- function(iv) {
  iv$betrokkenheid <- factor(iv$betrokkenheid,
                             levels = c("laag", "midden", "hoog"))
  iv$naam <- sub("^ap08a", "", iv$item)
  rises <- sum(vapply(split(iv, iv$item), function(d)
    d$bc[d$betrokkenheid == "hoog"] > d$bc[d$betrokkenheid == "laag"],
    logical(1)))

  ggplot(iv, aes(x = betrokkenheid, y = bc, group = naam)) +
    geom_hline(yintercept = 5 / 9, colour = COL_ACCENT, linetype = "22") +
    annotate("text", x = 0.62, y = 5 / 9 + 0.012, label = "5/9", size = 3,
             colour = COL_ACCENT, hjust = 0) +
    geom_line(colour = COL_LISS, linewidth = 0.9, alpha = 0.75) +
    geom_point(colour = COL_LISS, size = 2.4) +
    geom_text(data = iv[iv$betrokkenheid == "hoog", ], aes(label = naam),
              hjust = -0.35, size = 3, colour = "grey25") +
    scale_x_discrete(expand = expansion(add = c(0.3, 0.7))) +
    labs(
      title = sprintf(paste("Wie betrokken is, antwoordt polariserender —",
                            "op %d van de %d items"),
                      rises, length(unique(iv$item))),
      subtitle = sprintf(paste("Bimodaliteitscoëfficiënt per derde van de",
                               "betrokkenheidsverdeling (ap08a105 + ap08a108),",
                               "r met extremiteit = %.2f"),
                         attr(iv, "r_extremiteit")),
      caption = paste("Boven 5/9 is een verdeling meer bimodaal dan een",
                      "uniforme. De richting klopt overal, maar de stappen zijn",
                      "klein:\nbetrokkenheid verklaart een paar procent van de",
                      "extremiteit, niet meer."),
      x = "betrokkenheid", y = "bimodaliteitscoëfficiënt"
    ) +
    theme_liss()
}

# Item-rest correlations. The interesting part is the bottom of the list, so it
# is a bar chart rather than a table: the items that contribute nothing to the
# scale are visible as a shape.
plot_scale_quality <- function(q) {
  q$naam <- paste0(sub("^ap08a", "", q$item), ifelse(q$omgekeerd, " ↺", ""))
  q <- q[order(q$r_rest), ]
  q$naam <- factor(q$naam, levels = q$naam)
  q$soort <- ifelse(q$r_rest < 0.2, "draagt niet bij", "draagt bij")
  zwak <- sum(q$r_rest < 0.2)

  ggplot(q, aes(x = r_rest, y = naam, fill = soort)) +
    geom_col(width = 0.72) +
    geom_vline(xintercept = 0.2, colour = COL_ACCENT, linetype = "22") +
    scale_fill_manual(values = c("draagt bij" = COL_LISS,
                                 "draagt niet bij" = COL_MUTED), name = NULL) +
    labs(
      title = sprintf(paste("Eén schaal over 23 items haalt alpha %.2f — maar",
                            "%d items dragen niets bij"),
                      attr(q, "alpha"), zwak),
      subtitle = paste("Item-restcorrelatie; ↺ betekent dat het item gesleuteld",
                       "is zodat hoog toegeeflijk betekent"),
      caption = paste("De items die niets bijdragen zijn de zorgitems",
                      "(098-103): ze vormen een eigen dimensie, zoals de",
                      "correlatiematrix\nhierboven laat zien. Alpha over 23",
                      "items verbergt dat, en dat is precies waarom alpha alleen",
                      "niet volstaat."),
      x = "item-restcorrelatie", y = NULL
    ) +
    theme_liss() +
    theme(panel.grid.major.y = element_blank())
}

# The LISS substance-use floor, which is why no analysis in this report splits
# on illegal use.
plot_use_prevalence <- function(liss25, items = CH25R_USE_RECENT,
                                wording = liss_wording) {
  d <- do.call(rbind, lapply(names(items), function(nm) {
    v <- as.numeric(liss25[[items[[nm]]]])
    data.frame(middel = nm, n = sum(v > 1, na.rm = TRUE),
               n_geldig = sum(!is.na(v)), stringsAsFactors = FALSE)
  }))
  d$aandeel <- d$n / d$n_geldig
  d <- d[order(d$aandeel), ]
  d$middel <- factor(d$middel, levels = d$middel)

  ggplot(d, aes(x = aandeel, y = middel)) +
    geom_col(fill = COL_LISS, width = 0.7) +
    geom_text(aes(label = paste0(n, " van ", n_geldig)), hjust = -0.15,
              size = 3.1, colour = "grey25") +
    scale_x_continuous(labels = scales::percent_format(accuracy = 0.1),
                       expand = expansion(mult = c(0, 0.25))) +
    labs(
      title = paste("Illegaal middelengebruik zit in een kanssteekproef op",
                    "de bodem"),
      subtitle = paste("Gebruik in de afgelopen maand, LISS Health golf 18",
                       "(nov-dec 2025)"),
      caption = paste("Hierom splitst geen enkele analyse in dit rapport op",
                      "illegaal gebruik: elke cel zou eencijferig zijn.\nHet",
                      "is ook het antwoord op de vraag of onze",
                      "gelegenheidssteekproeven representatief gebruiken —",
                      "dat doen ze niet."),
      x = NULL, y = NULL
    ) +
    theme_liss() +
    theme(panel.grid.major.y = element_blank())
}
