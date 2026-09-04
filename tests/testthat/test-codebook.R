# Tests for R/codebook.R - the crosswalk between the two instruments and the
# joined dataset built from it.
#
# The crosswalk is the one table in this repository that is a judgement rather
# than a derivation, so what is tested is not whether the pairings are RIGHT -
# no test can settle that - but that the bookkeeping around them is closed:
# every item accounted for exactly once, nothing stacked that was not paired,
# nothing silently lost.
#
# The global `pilot` is pilot 1; `pilot2` is the environment run_tests.R builds
# pilot 2 into.

v1_items <- c(select_items("beliefs", names(pilot)),
              select_items("gedrag_beleid", names(pilot)))
v2_items <- c(select_items("beliefs", names(pilot2$pilot)),
              select_items("gedrag_beleid", names(pilot2$pilot)))
joined   <- join_pilots(pilot, pilot2$pilot)


test_that("the crosswalk names real items on both sides", {
  expect_true(all(ITEM_CROSSWALK %in% v1_items))
  expect_true(all(names(ITEM_CROSSWALK) %in% v2_items))
  # no item is paired twice in either direction
  expect_equal(anyDuplicated(ITEM_CROSSWALK), 0L)
  expect_equal(anyDuplicated(names(ITEM_CROSSWALK)), 0L)
})

test_that("every item in either pilot is accounted for exactly once", {
  report <- crosswalk_report(v1_items, v2_items)

  expect_setequal(report$pilot_1[!is.na(report$pilot_1)], v1_items)
  expect_setequal(report$pilot_2[!is.na(report$pilot_2)], v2_items)
  expect_equal(anyDuplicated(report$joined_name), 0L)
  expect_equal(sum(report$status == "both"), length(ITEM_CROSSWALK))
  # nothing falls between the three categories
  expect_setequal(unique(report$status),
                  c("both", "pilot 1 only", "pilot 2 only"))
  expect_equal(nrow(report),
               length(ITEM_CROSSWALK) +
                 length(setdiff(v1_items, ITEM_CROSSWALK)) +
                 length(setdiff(v2_items, names(ITEM_CROSSWALK))))
})

test_that("the joined dataset is the two pilots stacked", {
  expect_equal(nrow(joined), nrow(pilot) + nrow(pilot2$pilot))
  expect_equal(sum(joined$pilot == 1L), nrow(pilot))
  expect_equal(sum(joined$pilot == 2L), nrow(pilot2$pilot))
  expect_equal(anyDuplicated(joined$ResponseId), 0L)
  expect_equal(names(joined)[1], "pilot")
})

test_that("a paired item is its two source columns, stacked", {
  for (v2 in names(ITEM_CROSSWALK)) {
    v1 <- ITEM_CROSSWALK[[v2]]
    expect_equal(joined[[v2]], c(pilot[[v1]], pilot2$pilot[[v2]]),
                 info = paste(v2, "<-", v1))
    # and the reverse-scored copy travelled with it
    expect_equal(joined[[paste0(v2, "_scored")]],
                 c(pilot[[paste0(v1, "_scored")]],
                   pilot2$pilot[[paste0(v2, "_scored")]]),
                 info = paste(v2, "_scored"))
  }
  # a v1 name no longer appears for anything that was paired
  expect_equal(intersect(names(joined), unname(ITEM_CROSSWALK)), character(0))
})

test_that("an item asked in only one pilot is NA for exactly the other's rows", {
  only_1 <- setdiff(v1_items, ITEM_CROSSWALK)
  only_2 <- setdiff(v2_items, names(ITEM_CROSSWALK))
  # the ones whose NAMES do not also occur in the other pilot; the rest are
  # tested by the collision test below, under their suffixed names
  only_1 <- setdiff(only_1, names(pilot2$pilot))
  only_2 <- setdiff(only_2, names(pilot))

  for (column in only_1)
    expect_equal(which(is.na(joined[[column]])), which(joined$pilot == 2L),
                 info = column)
  for (column in only_2)
    expect_equal(which(is.na(joined[[column]])), which(joined$pilot == 1L),
                 info = column)
  expect_gt(length(only_1), 0L)
  expect_gt(length(only_2), 0L)
})

test_that("two different questions sharing a name are NOT stacked", {
  # THE FAILURE THIS GUARDS. The behaviour block was rewritten between the
  # pilots, so `gedrag_beleid_1` is "Ik vermijd drugsgebruikers" in the first
  # and "Als ik zag dat iemand op een feest drugs verkocht, zou ik dat melden"
  # in the second. Matching on the name alone stacks them into one column of
  # 242 answers to two different questions - and the column looks COMPLETE,
  # which is what makes it dangerous rather than merely wrong.
  collisions <- setdiff(intersect(v1_items, v2_items), names(ITEM_CROSSWALK))
  expect_true(length(collisions) > 0)          # else this test proves nothing

  for (column in collisions) {
    expect_false(column %in% names(joined), info = column)
    for (suffix in c("_p1", "_p2"))
      expect_true(pilot_marked(column, sub("_", "", suffix)) %in% names(joined),
                  info = pilot_marked(column, sub("_", "", suffix)))
    # each half holds its own pilot's answers and nothing else
    expect_equal(which(!is.na(joined[[pilot_marked(column, "p1")]])),
                 which(joined$pilot == 1L), info = column)
    expect_equal(which(!is.na(joined[[pilot_marked(column, "p2")]])),
                 which(joined$pilot == 2L), info = column)
  }
})

test_that("nothing is lost: every source column reaches the joined set", {
  # under its own name, its crosswalked name, or its pilot-suffixed name
  reached <- function(source_names, suffix, crosswalk) {
    vapply(source_names, function(column) {
      candidates <- c(column, pilot_marked(column, sub("_", "", suffix)),
                      names(crosswalk)[crosswalk == column],
                      if (grepl("_scored$", column))
                        paste0(names(crosswalk)[crosswalk ==
                          sub("_scored$", "", column)], "_scored"))
      any(candidates %in% names(joined))
    }, logical(1))
  }
  expect_true(all(reached(names(pilot), "_p1", ITEM_CROSSWALK)))
  expect_true(all(reached(names(pilot2$pilot), "_p2", ITEM_CROSSWALK)))
})

test_that("column_origin resolves every kind of joined column", {
  # The codebook's labels and presence flags are built on this, and both label
  # bugs it has had came from a case it got wrong.
  v1 <- pilot; v2 <- pilot2$pilot

  # the pilot marker belongs to neither instrument and to both datasets
  expect_equal(column_origin("pilot", v1, v2)[c("in_1", "in_2")],
               list(in_1 = TRUE, in_2 = TRUE))

  # a paired item lives in pilot 1 under its OLD name
  paired <- column_origin("beliefs_crim_1", v1, v2)
  expect_true(paired$in_1 && paired$in_2)
  expect_equal(paired$name_1, "beliefs_1")
  expect_equal(paired$name_2, "beliefs_crim_1")
  expect_equal(column_origin("beliefs_crim_1_scored", v1, v2)$name_1,
               "beliefs_1_scored")

  # a pilot-suffixed column belongs to that pilot ONLY, under its bare name -
  # the case that had `gedrag_beleid_1_scored_p1` labelled with pilot 2's item
  for (suffix in c("_p1", "_p2")) {
    origin <- column_origin(pilot_marked("gedrag_beleid_1", sub("_", "", suffix)), v1, v2)
    expect_equal(c(origin$in_1, origin$in_2), c(suffix == "_p1", suffix == "_p2"))
    expect_equal(c(origin$name_1, origin$name_2)[c(origin$in_1, origin$in_2)],
                 "gedrag_beleid_1")
  }
  # the marker sits BEFORE the item number, so the name is still an item name
  # and select_items() can see it - which is what makes those seven questions
  # visible in the pooled descriptives at all
  expect_equal(pilot_marked("gedrag_beleid_1_scored", "p1"),
               "gedrag_beleid_p1_1_scored")
  expect_equal(pilot_unmarked("gedrag_beleid_p1_1_scored"),
               "gedrag_beleid_1_scored")
  expect_length(select_items("gedrag_beleid", "gedrag_beleid_p1_1"), 1L)

  # an unpaired, unsuffixed column is looked up under its own name
  expect_true(column_origin("beliefs_19", v1, v2)$in_1)
  expect_false(column_origin("beliefs_19", v1, v2)$in_2)
  expect_true(column_origin("beliefs_soci_4", v1, v2)$in_2)
  expect_false(column_origin("beliefs_soci_4", v1, v2)$in_1)
})

test_that("the join keeps a one-pilot factor's answer options", {
  # `opleiding` is asked in pilot 2 only. Padding the missing side with a bare
  # NA makes a logical column, and rbind then flattens the factor - the six
  # education options came out as text and the codebook could not state them.
  expect_true(is.factor(joined$opleiding))
  expect_equal(nlevels(joined$opleiding), nlevels(pilot2$pilot$opleiding))
  expect_equal(levels(joined$opleiding), levels(pilot2$pilot$opleiding))

  # a factor asked in BOTH keeps the union of their levels
  expect_true(is.factor(joined$geslacht))
  expect_setequal(levels(joined$geslacht),
                  union(levels(pilot$geslacht), levels(pilot2$pilot$geslacht)))
  expect_equal(sum(is.na(joined$geslacht)), 0L)
})

test_that("only the Anti items are actually reverse-scored", {
  # `_scored` is a copy of the item with high = more pro-liberalisation. An Anti
  # item is flipped to get there; a Pro item is ALREADY there, so its scored
  # copy is a straight duplicate. The codebook labelled all of them "omgepoold",
  # which was the opposite of the truth for the Pro half - 7 of pilot 2's 17.
  for (env in list(list(d = pilot, m = item_meta),
                   list(d = pilot2$pilot, m = pilot2$item_meta))) {
    meta <- env$m
    for (i in seq_len(nrow(meta))) {
      raw    <- env$d[[meta$variable[i]]]
      scored <- env$d[[paste0(meta$variable[i], "_scored")]]
      if (meta$direction_used[i] == "Pro") {
        expect_identical(raw, scored, info = meta$variable[i])
        expect_equal(meta$reverse_coded[i], "no", info = meta$variable[i])
      } else {
        expect_equal(scored, (SCALE_MIN + SCALE_MAX) - raw,
                     info = meta$variable[i])
        expect_equal(meta$reverse_coded[i], "yes", info = meta$variable[i])
      }
    }
  }
})

test_that("crosswalk_directions keys on the joined name, not the item name", {
  # Both pilots have a `gedrag_beleid_1`; they are different questions and may
  # carry different directions. A map keyed by the bare name returns whichever
  # pilot was listed first, which mislabelled six scored columns.
  report <- crosswalk_report(v1_items, v2_items)
  directions <- crosswalk_directions(
    report,
    stats::setNames(item_meta$direction_used, item_meta$variable),
    stats::setNames(pilot2$item_meta$direction_used, pilot2$item_meta$variable))

  expect_setequal(names(directions), report$joined_name)
  expect_false(anyNA(directions))
  expect_true(all(directions %in% c("Pro", "Anti")))

  # each side of a name collision takes ITS OWN pilot's direction
  for (column in setdiff(intersect(v1_items, v2_items), names(ITEM_CROSSWALK))) {
    expect_equal(unname(directions[pilot_marked(column, "p1")]),
                 item_meta[column, "direction_used"], info = column)
    expect_equal(unname(directions[pilot_marked(column, "p2")]),
                 pilot2$item_meta[column, "direction_used"], info = column)
  }
  # a paired item takes pilot 2's, since the joined column is pilot 2's name
  expect_equal(unname(directions["beliefs_crim_1"]),
               pilot2$item_meta["beliefs_crim_1", "direction_used"])
})
