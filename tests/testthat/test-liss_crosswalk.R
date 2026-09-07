# Tests for R/liss_crosswalk.R - the crosswalk between our instrument and LISS.
#
# Like ITEM_CROSSWALK in codebook.R, this table is a judgement, so what is
# tested is the bookkeeping around it and not whether a pairing is right: every
# name on both sides real, every item accounted for exactly once, nothing
# silently dropped by a filter.
#
# The LISS microdata lives OUTSIDE this repository and a fresh checkout will not
# have it, so the tests that check LISS variable names skip when the files are
# absent rather than failing. The tests on our own side always run.

joined_names <- names(join_pilots(pilot, pilot2$pilot))
pairs        <- liss_pairs()
repeats      <- liss_repeats()
items        <- our_items(joined_names)


test_that("the crosswalk is well formed", {
  expect_true(all(pairs$tier %in% 1:3))
  expect_true(all(pairs$relation %in%
                    c("same", "reversed", "component_of", "different_object")))
  expect_true(all(pairs$liss_study %in% LISS_SOURCES$study | pairs$liss_study == "avars"))
  expect_true(all(nzchar(pairs$liss_text_nl)))
  # A pair is (our item, their item). The same pair twice is a bookkeeping
  # error, not a stronger claim.
  expect_equal(anyDuplicated(paste(pairs$our_variable, pairs$liss_variable)), 0L)
})


test_that("every our_variable is a real column or a declared derived score", {
  known <- c(joined_names, names(DERIVED_OUR_VARIABLES))
  expect_true(all(pairs$our_variable %in% known),
              info = paste("onbekend:",
                           paste(setdiff(pairs$our_variable, known), collapse = ", ")))
  # our_block in the CSV must agree with the block our_items() derives from the
  # column name, or the coverage matrix would file an item under two headings.
  m <- merge(pairs, items, by = "our_variable", suffixes = c("_csv", "_derived"))
  expect_equal(m$our_block_csv, m$our_block_derived)
})


test_that("every LISS variable exists in the file the crosswalk names", {
  files <- c(ap08a = liss_file("ap08a"), gd12a = liss_file("gd12a"),
             ch25r = liss_file("ch25r"), cv26r = liss_file("cv26r"),
             avars = liss_file("avars08"))
  skip_if_not(all(file.exists(files)),
              "LISS-bestanden niet aanwezig (secondary_data/LISS/)")

  read_names <- function(path) {
    if (grepl("\\.sav$", path)) names(haven::read_sav(path))
    else names(utils::read.csv2(path, nrows = 1, fileEncoding = "UTF-8-BOM"))
  }
  for (study in names(files)) {
    want <- unique(pairs$liss_variable[pairs$liss_study == study])
    if (!length(want)) next
    have <- read_names(files[[study]])
    expect_true(all(want %in% have),
                info = paste(study, "mist:",
                             paste(setdiff(want, have), collapse = ", ")))
  }
})


test_that("the repeated-item table is the seven ap08a items asked again", {
  expect_equal(nrow(repeats), 7L)
  expect_equal(anyDuplicated(repeats$ap08a_variable), 0L)
  expect_equal(anyDuplicated(repeats$gd12a_variable), 0L)
  # scale_changed is not a free-text note: it must follow from the two maxima,
  # because Part 3 splits its drift estimate on exactly this flag.
  expect_equal(repeats$scale_changed,
               ifelse(repeats$ap08a_max == repeats$gd12a_max, "no", "yes"))
  expect_true(all(repeats$richting %in% c("pro", "anti", "neutraal", "ambigu")))
  expect_true(all(repeats$composite_role %in% c("pro", "anti", "excluded")))
  # An item may only enter the composite under its own direction.
  scored <- repeats[repeats$composite_role != "excluded", ]
  expect_equal(scored$composite_role, scored$richting)
  expect_gte(nrow(scored), 3L)
  # Two of the seven have no direction on their face - keeping the soft/hard
  # distinction and trusting the policy of the day both cut either way - so
  # their `richting` was read off the first principal component instead. The
  # recorded loading has to agree with the recorded direction, or the
  # justification in the note no longer describes the column beside it.
  expect_equal(sign(repeats$pc1_lading),
               ifelse(repeats$richting == "pro", 1, -1))
})


test_that("the recorded PC1 loadings are the ones the 2008 data gives", {
  skip_if_not(file.exists(liss_file("ap08a")),
              "LISS-bestanden niet aanwezig (secondary_data/LISS/)")
  ap <- haven::read_sav(liss_file("ap08a"))
  x  <- sapply(seq_len(nrow(repeats)), function(i)
    harmonise(ap[[repeats$ap08a_variable[i]]], 1, repeats$ap08a_max[i]))
  loadings <- princomp(covmat = cor(x, use = "pairwise.complete.obs"))$loadings[, 1]
  # princomp fixes no sign convention, so orient the component by the item whose
  # direction is not in doubt before comparing.
  if (loadings[repeats$ap08a_variable == "ap08a091"] < 0) loadings <- -loadings
  expect_equal(round(unname(loadings), 2), repeats$pc1_lading, tolerance = 0.005)
})


test_that("the ap08a items in liss_repeats are also in the crosswalk", {
  # The two tables serve different sections but describe one instrument. An item
  # that LISS asked twice and that we can map should appear in both; the ones
  # that appear only in liss_repeats are the items with no counterpart of ours,
  # which is a fact about our instrument and is allowed.
  #
  # ap08a090 joined that list when beliefs_harm_1 lost its pairing: the gateway
  # belief and support for the legal soft/hard distinction are different
  # questions, so LISS asked ap08a090 twice and we ask nothing like it.
  in_crosswalk <- repeats$ap08a_variable %in% pairs$liss_variable
  expect_true(any(in_crosswalk))
  expect_setequal(repeats$ap08a_variable[!in_crosswalk],
                  c("ap08a050", "ap08a051", "ap08a090", "ap08a109"))
})


test_that("the deliberately unpaired items are out of the crosswalk", {
  # LISS_NOT_PAIRED records three pairings that were made once and taken out.
  # If one crept back in, the record would be describing a table it no longer
  # matches, which is worse than not having the record at all.
  for (i in seq_len(nrow(LISS_NOT_PAIRED))) {
    ov   <- LISS_NOT_PAIRED$our_variable[i]
    gone <- trimws(strsplit(LISS_NOT_PAIRED$overwogen[i], ",")[[1]])
    have <- pairs$liss_variable[pairs$our_variable == ov]
    expect_false(any(gone %in% have),
                 info = paste(ov, "heeft weer een koppeling die eruit hoort"))
  }
  # And the six individual illegal-drug sliders have none: LISS has no item per
  # substance, so only the mean over them has a counterpart.
  sliders <- c("beleid_cocaine", "beleid_heroine", "beleid_mdma",
               "beleid_speed", "beleid_psychedelica", "beleid_nicotine")
  expect_false(any(sliders %in% pairs$our_variable))
  expect_true("beleid_illegaal_mean" %in% pairs$our_variable)
})


test_that("liss_sets collapses the crosswalk without losing a member", {
  sets <- liss_sets()

  expect_equal(anyDuplicated(paste(sets$our_variable, sets$liss_study)), 0L)
  # Every member of every set is a row of the crosswalk with the same our-item
  # and study, and nothing is dropped or counted twice.
  for (i in seq_len(nrow(sets))) {
    members <- strsplit(sets$liss_items[i], ",")[[1]]
    expect_equal(length(members), sets$n_items[i])
    from_csv <- pairs$liss_variable[
      pairs$our_variable == sets$our_variable[i] &
        pairs$liss_study == sets$liss_study[i] &
        pairs$relation %in% c("same", "reversed")]
    expect_setequal(members, from_csv)
  }
  # The set's tier is the strongest of its members'.
  for (i in seq_len(nrow(sets))) {
    tiers <- pairs$tier[pairs$our_variable == sets$our_variable[i] &
                          pairs$liss_study == sets$liss_study[i] &
                          pairs$relation %in% c("same", "reversed")]
    expect_equal(sets$tier[i], min(tiers))
  }
  # liss_set_members() returns exactly the rows liss_sets() summarised.
  m <- liss_set_members("beleid_alcohol", "ap08a", pairs)
  expect_equal(nrow(m), 8L)
  expect_equal(sum(m$relation == "same"), 1L)   # only ap08a043 is permissive
  expect_equal(m$liss_variable[m$relation == "same"], "ap08a043")
})


test_that("a multi-item set records a loading for every member", {
  multi <- liss_sets()
  multi <- multi[multi$n_items > 1, ]
  expect_gt(nrow(multi), 3)
  for (i in seq_len(nrow(multi))) {
    d <- pairs[pairs$our_variable == multi$our_variable[i] &
                 pairs$liss_study == multi$liss_study[i] &
                 pairs$relation %in% c("same", "reversed"), ]
    # Sets whose members are not obviously signed had their direction read off
    # the set's own first principal component; the loading is stored so the
    # judgement can be checked. Where every member is obvious - the two-item
    # sets - no loading is required.
    if (nrow(d) < 4) next
    expect_false(any(is.na(d$pc1_lading)),
                 info = paste(multi$our_variable[i], "mist een lading"))
    # The recorded sign must agree with the recorded relation, relative to
    # whichever member anchors the set.
    same_sign <- sign(d$pc1_lading) == sign(d$pc1_lading[1])
    expect_equal(same_sign, d$relation == d$relation[1])
  }
})


test_that("the coverage table keeps every item exactly once", {
  cov <- coverage_ours_to_liss(items, pairs)

  expect_equal(anyDuplicated(cov$our_variable), 0L)
  expect_setequal(cov$our_variable,
                  c(items$our_variable, names(DERIVED_OUR_VARIABLES)))
  # An item with no LISS match stays in the table. The absences are the finding,
  # so they may not be a missing row.
  expect_true(any(is.na(cov$tier)))
  expect_equal(cov$bron[is.na(cov$tier)],
               rep("geen equivalent", sum(is.na(cov$tier))))
  # The best tier is the smallest tier among that item's pairs.
  for (v in unique(pairs$our_variable))
    expect_equal(cov$tier[cov$our_variable == v],
                 min(pairs$tier[pairs$our_variable == v]))
  expect_equal(sum(tier_totals(cov)$n_items), nrow(cov))
})


test_that("the coverage matrix agrees with the pair table", {
  m <- coverage_matrix(items, pairs)

  expect_equal(anyDuplicated(paste(m$our_block, m$liss_study)), 0L)
  # Every block total is the number of items our_items() puts in that block,
  # derived scores included; a cell can never claim more items than the row has.
  expect_true(all(m$n_items <= m$n_totaal))
  expect_true(all(is.na(m$beste_tier) == (m$n_items == 0L)))
  # Each study column reproduces the pair table's own count.
  for (s in unique(m$liss_study)) {
    want <- length(unique(pairs$our_variable[pairs$liss_study == s]))
    expect_equal(sum(m$n_items[m$liss_study == s]), want)
  }
})


test_that("harmonise puts every scale on 0-1", {
  expect_equal(harmonise(c(1, 4, 7), 1, 7), c(0, 0.5, 1))
  expect_equal(harmonise(c(1, 3, 5), 1, 5), c(0, 0.5, 1))
  expect_equal(harmonise(c(0, 50, 100), 0, 100), c(0, 0.5, 1))
  expect_true(is.na(harmonise(NA_real_, 1, 7)))
  expect_error(harmonise(1, 5, 5), "groter")
})
