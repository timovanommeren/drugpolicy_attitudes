# =============================================================================
# codebook.R
# -----------------------------------------------------------------------------
# The crosswalk between the two instruments, and the codebook built from it.
#
# The two pilots asked overlapping but different questions. Everything that
# depends on knowing WHICH question is which lives here: the item crosswalk, the
# rule for naming a column in the joined dataset, and the codebook that explains
# the result to someone who did not build it.
#
# WHY THE CROSSWALK IS WRITTEN OUT BY HAND. It is the only table in this
# repository that is not derived. The obvious candidate for deriving it was
# drugsbeleid_itempool.xlsx, matching both pilots' items to a shared pool row -
# and it does not work: the pool was rewritten to B1 Dutch after pilot 1, so
# pilot 2's items match it almost exactly while pilot 1's match at edit
# distances of 0.4 to 1.2, with three separate collisions where different v1
# items land on the same pool row. Two items being "the same question" is a
# judgement about meaning, and it is recorded here as one.
# =============================================================================

library(here)


# -----------------------------------------------------------------------------
# ITEM_CROSSWALK: pilot 2's name -> pilot 1's name, for items asked in both
# -----------------------------------------------------------------------------
# Twelve of pilot 1's 23 attitude items survived into pilot 2, reworded to B1
# Dutch. The comment on each line is the claim the item makes; where the
# rewording changed more than the reading level it says so, because those are
# the pairings a reader should check before pooling the two pilots.
#
# The `gedrag_beleid` block is deliberately absent: all four of pilot 1's
# behaviour items were dropped and three new ones written, so nothing in that
# block joins.
ITEM_CROSSWALK <- c(
  # --- criminaliteit en handhaving -------------------------------------------
  beliefs_crim_1 = "beliefs_1",   # less crime if sale is allowed. v1 says
                                  # "regulering", v2 "als de verkoop wordt
                                  # toegestaan" - regulating vs permitting.
  beliefs_crim_2 = "beliefs_6",   # more police -> fewer drug problems
  beliefs_crim_3 = "beliefs_16",  # higher sentences have little effect

  # --- gebruik en hulp -------------------------------------------------------
  beliefs_heal_1 = "beliefs_2",   # allowing sale increases use. v1 says
                                  # *misbruik* increases, v2 that the drugs will
                                  # be *used more*: abuse became use.
  beliefs_heal_2 = "beliefs_10",  # easier to seek help
  beliefs_heal_3 = "beliefs_15",  # young people get hold of it more easily
  beliefs_heal_4 = "beliefs_17",  # heroin provision to addicts is sensible

  # --- drugs en de samenleving -----------------------------------------------
  beliefs_soci_1 = "beliefs_4",   # people may decide for themselves
  beliefs_soci_2 = "beliefs_5",   # trouble with other countries. v1 was
                                  # double-barrelled and also cited
                                  # international treaties; v2 kept one claim.
  beliefs_soci_3 = "beliefs_9",   # undermines norms and values

  # --- hoe gevaarlijk zijn drugs ---------------------------------------------
  beliefs_harm_1 = "beliefs_3",   # cannabis leads to hard drugs. v1 asked about
                                  # cannabis AND XTC, v2 about cannabis only.
  beliefs_harm_2 = "beliefs_7"    # banned hard drugs unhealthier than
                                  # alcohol and tobacco
)

# Pairings deliberately NOT made, recorded so the decision is not re-litigated
# from scratch every time someone reads the two item lists side by side:
#
#   beliefs_19 "gunstig voor de staatkas"  vs  beliefs_soci_4 "profiteren vooral
#     grote bedrijven" - both about who gains economically, different beneficiary
#   beliefs_18 "sommigen gebruiken harddrugs zonder nadelige gevolgen"  vs
#     beliefs_harm_3 "minder gevaarlijk als de verkoop wordt toegestaan" -
#     individual harm vs the effect of regulation
#   beliefs_12 "legaliseren van softdrugs leidt tot legaliseren van harddrugs"
#     vs beliefs_harm_1 - a policy slippery slope vs an individual gateway;
#     beliefs_3 is the gateway item and is the one that pairs
#   beliefs_14 "legaliseren zou drugsgebruik normaliseren" - normalising is not
#     the same claim as more use, so it does not compete with beliefs_2


# -----------------------------------------------------------------------------
# pilot_marked() / pilot_unmarked()
# -----------------------------------------------------------------------------
# The name a column takes when BOTH pilots used it for DIFFERENT questions - the
# behaviour block, which was rewritten between the waves.
#
# THE MARKER GOES BEFORE THE ITEM NUMBER, not after the whole name:
# `gedrag_beleid_p1_1`, not `gedrag_beleid_1_p1`. select_items() matches
# "<prefix>, any segments, then the item NUMBER", so a name ending in `_p1` is
# not an item name at all - the pooled report simply could not see those seven
# questions, in the descriptives or the correlation screen. Marked this way they
# sort as p1's items followed by p2's, which is the order to read them in:
# they are different questions, not two versions of one.
#
# A `_scored` copy keeps its suffix outermost, so the two functions strip and
# re-append it rather than treating it as part of the stem.
pilot_marked <- function(columns, marker) {
  scored <- grepl("_scored$", columns)
  stem   <- sub("_scored$", "", columns)
  stem   <- ifelse(grepl("_[0-9]+$", stem),
                   sub("_([0-9]+)$", paste0("_", marker, "_\\1"), stem),
                   paste0(stem, "_", marker))
  ifelse(scored, paste0(stem, "_scored"), stem)
}

pilot_unmarked <- function(columns) {
  scored <- grepl("_scored$", columns)
  stem   <- sub("_scored$", "", columns)
  stem   <- sub("_p[12]_([0-9]+)$", "_\\1", sub("_p[12]$", "", stem))
  ifelse(scored, paste0(stem, "_scored"), stem)
}


# -----------------------------------------------------------------------------
# crosswalk_report()
# -----------------------------------------------------------------------------
# Every attitude item in either pilot, classified. This is what the codebook's
# Crosswalk sheet shows and what the tests check for completeness: an item that
# is in neither the crosswalk nor one of the "only" lists has been forgotten.
crosswalk_report <- function(v1_items, v2_items) {
  shared <- names(ITEM_CROSSWALK)[ITEM_CROSSWALK %in% v1_items &
                                  names(ITEM_CROSSWALK) %in% v2_items]
  only_1 <- setdiff(v1_items, ITEM_CROSSWALK)
  only_2 <- setdiff(v2_items, names(ITEM_CROSSWALK))

  # An unpaired item whose NAME occurs in the other pilot too is a different
  # question wearing the same name - the rewritten behaviour block - so it goes
  # into the joined set suffixed. The rule has to match join_pilots(); if the
  # two ever disagree, the codebook describes columns that do not exist.
  suffixed <- function(items, other, marker)
    ifelse(items %in% other, pilot_marked(items, marker), items)

  rbind(
    data.frame(joined_name = shared,
               pilot_1 = unname(ITEM_CROSSWALK[shared]), pilot_2 = shared,
               status = "both", stringsAsFactors = FALSE),
    data.frame(joined_name = suffixed(only_1, v2_items, "p1"),
               pilot_1 = only_1, pilot_2 = NA,
               status = "pilot 1 only", stringsAsFactors = FALSE),
    data.frame(joined_name = suffixed(only_2, v1_items, "p2"),
               pilot_1 = NA, pilot_2 = only_2,
               status = "pilot 2 only", stringsAsFactors = FALSE))
}


# -----------------------------------------------------------------------------
# crosswalk_directions()
# -----------------------------------------------------------------------------
# Pro / Anti per JOINED column name. Keyed that way rather than by the item's own
# name because the two pilots share names for DIFFERENT questions: both have a
# `gedrag_beleid_1`, with different directions, and one map keyed by the bare
# name silently returns whichever pilot happened to be listed first.
#
# What this decides is whether a `_scored` copy was actually flipped. Only the
# Anti items are: a Pro item is already worded so that agreeing means more
# pro-liberalisation, so its scored copy is a straight duplicate of the raw
# column, and calling it "omgepoold" says the opposite of the truth.
crosswalk_directions <- function(crosswalk, d1, d2) {
  direction <- ifelse(is.na(crosswalk$pilot_2),
                      unname(d1[crosswalk$pilot_1]),
                      unname(d2[crosswalk$pilot_2]))
  stats::setNames(direction, crosswalk$joined_name)
}


# -----------------------------------------------------------------------------
# join_pilots()
# -----------------------------------------------------------------------------
# The two datasets stacked into one, 242 rows, with a leading `pilot` column.
#
# NAMING. A shared item takes pilot 2's name, because those names say which
# sub-block an item belongs to (`beliefs_crim_1` rather than `beliefs_1`). An
# item asked in only one pilot keeps the name it had there. The codebook is what
# makes that legible; nothing about the names themselves says which is which.
#
# A respondent who was never asked a question is NA for it. That is the whole
# point of the exercise and it is not the same as a skipped question - the
# codebook's `pilot_1` / `pilot_2` columns are what tells the two apart.
#
# FACTOR LEVELS ARE UNIONED rather than left to rbind, which silently produces
# NA when two factor columns carry different level sets. In practice the two
# instruments' demographic scales are identical, so the union is a no-op - but
# it is a no-op that will keep working when one of them changes.
join_pilots <- function(p1, p2) {
  shared <- ITEM_CROSSWALK[ITEM_CROSSWALK %in% names(p1) &
                           names(ITEM_CROSSWALK) %in% names(p2)]
  # the reverse-scored copies travel with their items
  rename <- c(shared, stats::setNames(paste0(shared, "_scored"),
                                      paste0(names(shared), "_scored")))
  rename <- rename[rename %in% names(p1)]
  names(p1)[match(rename, names(p1))] <- names(rename)

  # ---- The collision this function exists to prevent -------------------------
  # An attitude item is the same question in both pilots ONLY if the crosswalk
  # says so. A SHARED NAME PROVES NOTHING: the behaviour block was rewritten
  # from scratch between the pilots, so `gedrag_beleid_1` is "Ik vermijd
  # drugsgebruikers" in the first and "Als ik zag dat iemand op een feest drugs
  # verkocht, zou ik dat melden" in the second. Left alone, rbind would stack
  # them into one column of 242 answers to two different questions - and it
  # would look complete, which is what makes it dangerous.
  #
  # Any item-block column still present in both after the crosswalk rename is
  # therefore split, with the pilot appended to each name.
  is_item <- function(names_) grepl("^(beliefs|gedrag_beleid)_", names_)
  collisions <- intersect(names(p1)[is_item(names(p1))],
                          names(p2)[is_item(names(p2))])
  collisions <- setdiff(collisions, c(names(shared), paste0(names(shared), "_scored")))
  if (length(collisions)) {
    names(p1)[match(collisions, names(p1))] <- pilot_marked(collisions, "p1")
    names(p2)[match(collisions, names(p2))] <- pilot_marked(collisions, "p2")
  }

  columns <- union(names(p1), names(p2))
  # A column missing from one pilot is filled with NA OF THE OTHER PILOT'S TYPE.
  # Assigning a bare NA makes a logical column, and rbind then flattens a factor
  # against it - `opleiding` came out as text with its six answer options gone,
  # which is exactly the kind of loss a codebook is supposed to prevent.
  # Subsetting by NA_integer_ yields a typed NA and keeps a factor's levels.
  pad <- function(d, other) {
    for (column in setdiff(columns, names(d)))
      d[[column]] <- rep(other[[column]][NA_integer_], nrow(d))
    d[columns]
  }
  p1 <- pad(p1, p2); p2 <- pad(p2, p1)

  for (column in columns) {
    if (is.factor(p1[[column]]) && is.factor(p2[[column]])) {
      levels_all <- union(levels(p1[[column]]), levels(p2[[column]]))
      ordered_column <- is.ordered(p1[[column]]) && is.ordered(p2[[column]])
      p1[[column]] <- factor(as.character(p1[[column]]), levels_all,
                             ordered = ordered_column)
      p2[[column]] <- factor(as.character(p2[[column]]), levels_all,
                             ordered = ordered_column)
    }
  }
  rbind(cbind(pilot = 1L, p1), cbind(pilot = 2L, p2))
}


# -----------------------------------------------------------------------------
# The codebook
# -----------------------------------------------------------------------------
# One row per column of the joined dataset. Wording and answer options are read
# from each pilot's own metadata rather than typed here, so the codebook cannot
# drift from the instrument; only `block` and the crosswalk are editorial.
#
# `values` is the answer scale as a single readable string, which is what a
# spreadsheet column can hold. Anything continuous says its range instead.

# Labels for the columns nobody was asked. Each says what it was computed from,
# since that is the only thing a reader can check it against. The `_scored`
# copies are handled separately - they take their item's own wording, so a
# hand-written label for each of the 22 would only go stale.
DERIVED_LABELS <- c(
  pilot              = "Uit welke pilot deze respondent komt",
  ResponseId         = "Anoniem responsnummer uit Qualtrics",
  duration_sec       = "Invulduur in seconden (Qualtrics)",
  duration_min       = "Invulduur in minuten (= duration_sec / 60)",
  UserLanguage       = "Taal waarin de vragenlijst is ingevuld",
  betrokkenheid_mean = "Gemiddelde van de drie betrokkenheidsvragen",
  politics           = paste("Politieke positie, samengevat uit stemgedrag:",
                             "1-2 links/D66, 3-5 rechts;",
                             "niet-stemmers en 'Anders' zijn NA"),
  substance_group    = paste("Middelengebruik in vier groepen, naar hoe zwaar",
                             "iemand gebruikt (zie appendix A)"),
  substance_ladder   = paste("Middelengebruik in vier groepen, naar WELKE",
                             "middelen iemand ooit gebruikt heeft"),
  Q22                = "Hoe heb je deze vragenlijst gevonden?"
)

# Which block a column belongs to, decided by name. Ordered: the first pattern
# that matches wins.
#
# A `_scored` copy takes ITS OWN item's block, not a fixed one. It used to match
# a `_scored$` rule that said "beliefs (omgepoold)" for every scored column, so
# the behaviour items' scored copies were filed under beliefs - wrong all along,
# and invisible until the pilot marker moved and those names started ending in
# `_scored` again.
codebook_block <- function(column) {
  if (grepl("_scored$", column))
    return(paste0(codebook_block(sub("_scored$", "", column)), " (omgepoold)"))

  rules <- c(
    "^pilot$|^ResponseId$|^duration_|^UserLanguage$|^consent$" = "admin",
    "^beliefs_"                                                = "beliefs",
    "^gedrag_beleid_"                                          = "gedrag",
    "^beleid_"                                                 = "beleidsvoorkeur",
    "^gebruik_"                                                = "middelengebruik",
    "^betrokkenheid"                                           = "betrokkenheid",
    "^emo_[a-z]+_"                                             = "emotie (binair)",
    "^emo_[a-z]+$"                                             = "emotie (ruw)",
    "^(leeftijd|geslacht|opleiding|stad|stemgedrag|politics|Q22)$" = "demografie",
    "^substance_"                                              = "afgeleide groepering"
  )
  hit <- which(vapply(names(rules), grepl, logical(1), x = column))
  if (!length(hit)) "overig" else unname(rules[hit[1]])
}

# The answer options for one column, as text. `scales` is a named list of
# code -> label data frames, keyed by column name; anything not in it is
# described from the data.
codebook_values <- function(column, values, scales) {
  if (!is.null(scales[[column]])) {
    scale <- scales[[column]]
    return(paste(scale$code, "=", scale$label, collapse = "; "))
  }
  if (is.factor(values))
    return(paste(seq_along(levels(values)), "=", levels(values),
                 collapse = "; "))
  if (all(values %in% c(0, 1, NA)))
    return("0 = niet aangekruist; 1 = aangekruist")
  if (is.numeric(values)) {
    finite <- values[is.finite(values)]
    if (!length(finite)) return("")
    return(sprintf("numeriek, %g tot %g", min(finite), max(finite)))
  }
  "vrije tekst"
}

# `wordings` and `scales` are named lists keyed by column name, one entry per
# pilot; pilot 2's is preferred where a column exists in both, since a shared
# item's joined name is its pilot 2 name and its wording should match.
# Where a joined column came from: which pilot(s) asked it, and under what name
# there. Four cases, and the suffixed ones are why this is a function rather
# than two %in% tests - `gedrag_beleid_1_p1` is in neither pilot under that name.
column_origin <- function(column, v1, v2) {
  if (identical(column, "pilot"))
    return(list(in_1 = TRUE, in_2 = TRUE, name_1 = NA, name_2 = NA))

  bare <- pilot_unmarked(column)
  if (grepl("_p1(_[0-9]+)?(_scored)?$", column) && bare %in% names(v1))
    return(list(in_1 = TRUE, in_2 = FALSE, name_1 = bare, name_2 = NA))
  if (grepl("_p2(_[0-9]+)?(_scored)?$", column) && bare %in% names(v2))
    return(list(in_1 = FALSE, in_2 = TRUE, name_1 = NA, name_2 = bare))

  # a paired item lives in pilot 1 under its OLD name; its _scored copy too
  stem <- sub("_scored$", "", column)
  old  <- unname(ITEM_CROSSWALK[stem])
  if (!is.na(old)) {
    if (grepl("_scored$", column)) old <- paste0(old, "_scored")
    return(list(in_1 = old %in% names(v1), in_2 = column %in% names(v2),
                name_1 = old, name_2 = column))
  }
  list(in_1 = column %in% names(v1), in_2 = column %in% names(v2),
       name_1 = if (column %in% names(v1)) column else NA,
       name_2 = if (column %in% names(v2)) column else NA)
}

build_codebook <- function(joined, v1, v2, wordings, scales,
                           directions = character(0)) {
  # `wording` is a named character VECTOR, so [[ ]] errors on a name it does not
  # carry rather than returning NULL. Membership is tested first.
  lookup <- function(table, column, fallback = NA_character_) {
    if (is.null(table) || is.na(column) || !column %in% names(table))
      return(fallback)
    hit <- unname(table[[column]])
    if (!length(hit) || is.na(hit)) fallback else hit
  }
  all_scales <- utils::modifyList(scales$p1, scales$p2)
  # A pilot-suffixed column is the same question as its unsuffixed name in the
  # pilot it came from, so it takes that name's answer scale and its direction.
  bare <- function(column) pilot_unmarked(column)
  # keyed by the JOINED name, so a pilot suffix is part of the key and must NOT
  # be stripped; only `_scored` is, since a copy shares its item's direction
  direction_of <- function(column) {
    hit <- unname(directions[sub("_scored", "", column)])
    if (is.null(hit) || is.na(hit)) "" else hit
  }

  rows <- lapply(names(joined), function(column) {
    origin <- column_origin(column, v1, v2)
    # pilot 2's wording where the column exists there, since a paired item's
    # joined name is its pilot 2 name and the two wordings differ
    label <- lookup(wordings$p2, origin$name_2,
                    lookup(wordings$p1, origin$name_1, ""))
    # Qualtrics prefixes a matrix sub-item's wording with the question stem
    # ("<stem> - alcohol"); only the part after it identifies the item.
    label <- trimws(sub("^.*? - ", "", gsub("[\r\n]+", " ", label)))

    # A derived column has no wording, because nobody was asked it. Its label
    # says what it was computed FROM - which is the only thing a reader can
    # check it against.
    if (!nzchar(label)) {
      if (grepl("_scored(_p[12])?$", column)) {
        # A scored copy takes its own item's wording. The base column is the
        # name with `_scored` removed - KEEPING any pilot suffix, which sits
        # outside it (gedrag_beleid_1_scored_p1 -> gedrag_beleid_1_p1) - and it
        # is resolved through column_origin() like any other, so a _p1 copy
        # cannot end up labelled with pilot 2's wording for the same name.
        base_column <- sub("_scored", "", column)
        base_origin <- column_origin(base_column, v1, v2)
        base <- lookup(wordings$p2, base_origin$name_2,
                       lookup(wordings$p1, base_origin$name_1, ""))
        base <- trimws(sub("^.*? - ", "", gsub("[\r\n]+", " ", base)))

        # ONLY THE ANTI ITEMS ARE ACTUALLY FLIPPED. A "Pro" item is already
        # worded so that agreeing means more pro-liberalisation, so its scored
        # copy is a straight duplicate of the raw column. Labelling all of them
        # "omgepoold" said the opposite of the truth for those - seven of pilot
        # 2's seventeen items.
        label <- paste0(
          if (identical(direction_of(column), "Anti"))
            "[omgepoold] " else
            paste0("[niet omgepoold, gelijk aan ", base_column, "] "),
          base)
      } else {
        label <- unname(DERIVED_LABELS[column])
        if (is.na(label)) label <- ""
      }
    }
    # The consent item's wording is the entire information letter, some 2600
    # characters. Left whole it makes the column unreadable in a spreadsheet and
    # tells a reader nothing they need; the instrument holds the full text.
    if (nchar(label) > 300) label <- paste0(substr(label, 1, 297), "...")

    data.frame(
      variable = column,
      block    = codebook_block(column),
      label    = label,
      values   = codebook_values(bare(column), joined[[column]], all_scales),
      richting = direction_of(column),
      pilot_1  = if (origin$in_1) "ja" else "nee",
      pilot_2  = if (origin$in_2) "ja" else "nee",
      naam_pilot_1 = origin$name_1,
      naam_pilot_2 = origin$name_2,
      n_ingevuld   = sum(!is.na(joined[[column]])),
      stringsAsFactors = FALSE, row.names = NULL)
  })
  out <- do.call(rbind, rows)
  out$toelichting <- ifelse(
    out$variable == "pilot", "1 = eerste pilot, 2 = tweede pilot",
    ifelse(out$pilot_1 == "ja" & out$pilot_2 == "ja",
      ifelse(out$variable %in% names(ITEM_CROSSWALK) |
             sub("_scored$", "", out$variable) %in% names(ITEM_CROSSWALK),
             "in beide pilots; formulering aangepast naar B1-Nederlands",
             "in beide pilots"),
    ifelse(out$pilot_1 == "ja",
      ifelse(grepl("_p1$", out$variable),
             "alleen pilot 1 - andere vraag dan de gelijknamige in pilot 2",
             "alleen pilot 1 - vervallen na pilot 1"),
      ifelse(grepl("_p2$", out$variable),
             "alleen pilot 2 - andere vraag dan de gelijknamige in pilot 1",
             "alleen pilot 2 - nieuw"))))
  out
}
