# Tests for R/pilot_data.R
#
# The data layer's contract with everything downstream. These are the
# assertions that make it safe to move cleaning code around: if `pilot` still
# has these properties, no section can have broken.

test_that("the exported dataset matches the one in scope", {
  # The report, PCA.R and network_analysis.R all read the .rds rather than
  # rebuilding. If the two ever diverge, every downstream result is stale.
  expect_equal(readRDS(here::here("Data", "pilot_analysis.rds")), pilot)
})

test_that("cleaning keeps only genuine, complete respondents", {
  expect_equal(nrow(pilot), n_pilot)
  expect_lte(n_pilot, n_genuine)
  expect_equal(nrow(pilot) + nrow(dropped), n_genuine)
  expect_false(anyNA(pilot$ResponseId))
  expect_equal(anyDuplicated(pilot$ResponseId), 0L)
})

test_that("no participant identifier survives into the dataset", {
  expect_false(any(c("PROLIFIC_PID", "STUDY_ID", "SESSION_ID", "prolific_ID") %in%
                     names(pilot)))
})

test_that("every required question is answered by everyone kept", {
  expect_false(any(is.na(pilot[intersect(REQUIRED_COLS, names(pilot))])))
})

test_that("the policy sliders are renamed by substance, in survey order", {
  expect_equal(unname(POLICY_COLUMNS), paste0("beleid_", names(SUBSTANCE_COLUMNS)))
  expect_true(all(POLICY_COLUMNS %in% names(pilot)))
  # the wording must have been aliased onto the new names, or every downstream
  # lookup silently returns NA
  expect_false(any(is.na(wording[POLICY_COLUMNS])))
})

test_that("reverse scoring flips only the items marked for it", {
  reverse <- item_meta$variable[item_meta$reverse_coded == "yes"]
  keep    <- setdiff(likert_cols, reverse)

  # untouched items: the _scored copy equals the raw answer. Stripped to a bare
  # matrix because the two frames differ by design in the one thing
  # expect_equal would compare first - their column names.
  expect_equal(unname(as.matrix(pilot[paste0(keep, "_scored")])),
               unname(as.matrix(pilot[keep])))
  # reversed items: raw + scored sums to min + max
  expect_true(all(pilot[reverse] + pilot[paste0(reverse, "_scored")] ==
                    SCALE_MIN + SCALE_MAX, na.rm = TRUE))
})

test_that("Likert answers stay inside the response scale", {
  likert <- unlist(pilot[c(likert_cols, paste0(likert_cols, "_scored"))])
  expect_gte(min(likert, na.rm = TRUE), SCALE_MIN)
  expect_lte(max(likert, na.rm = TRUE), SCALE_MAX)
})

test_that("policy sliders stay on their 0-100 range", {
  sliders <- unlist(pilot[unname(POLICY_COLUMNS)])
  expect_gte(min(sliders, na.rm = TRUE), 0)
  expect_lte(max(sliders, na.rm = TRUE), 100)
})

test_that("involvement is the mean of its three sliders, NA when all missing", {
  manual <- rowMeans(pilot[invol_cols], na.rm = TRUE)
  manual[is.nan(manual)] <- NA
  expect_equal(pilot$betrokkenheid_mean, manual)
})

test_that("the emotion binaries are one column per emotion x topic", {
  expect_equal(ncol(emotions_binary) - 1L,
               length(topics) * length(emotions))
  values <- unlist(emotions_binary[setdiff(names(emotions_binary), "ResponseId")])
  expect_true(all(values %in% c(0L, 1L, NA_integer_)))
})

test_that("a code is matched whole, not as a prefix", {
  # the bug this guards: code "1" also matching the "12" inside "12,3"
  expect_false(grepl("(^|,)1(,|$)", "12,3"))
  expect_true(grepl("(^|,)1(,|$)", "1,12"))
  expect_true(grepl("(^|,)12(,|$)", "1,12"))
})

test_that("the grouping factors have their documented levels", {
  expect_equal(levels(pilot$politics),        c("links", "midden", "rechts"))
  expect_equal(levels(pilot$substance_group), SUBSTANCE_GROUP_LABELS)
})

test_that("the demographic questions carry their own answer options", {
  # There is ONE column per question, holding the answer rather than its code.
  # The labelled copies that used to sit beside them (`gender`, `age_band`) are
  # gone, and this is what replaced them.
  expect_true(is.factor(pilot$geslacht))
  expect_true(is.factor(pilot$leeftijd))
  expect_equal(nlevels(pilot$leeftijd), 7L)
  expect_null(pilot$gender)
  expect_null(pilot$age_band)

  # `geslacht` keeps everyone. The old `gender` mapped only codes 1 and 2 and
  # left whoever answered "Anders" as NA, which is the loss this removed.
  expect_equal(sum(is.na(pilot$geslacht)), 0L)
  expect_true("Anders" %in% levels(pilot$geslacht))

  # read through the survey's own scale, respondent by respondent - nobody is
  # moved, dropped or invented on the way
  scale <- build_scale(data_values, data_labels, "geslacht")
  expect_equal(levels(pilot$geslacht), scale$label)

  # every demographic question, so the dataset is uniform
  for (column in c("leeftijd", "geslacht", "stad", "stemgedrag"))
    expect_true(is.factor(pilot[[column]]), info = column)

  # `politics` is built from stemgedrag's NUMBERS, so it has to be derived
  # before the relabelling. If the order is ever reversed, every comparison in
  # it silently fails and politics comes out all-NA - which is what this checks.
  expect_true(is.factor(pilot$politics))
  expect_equal(levels(pilot$politics), c("links", "midden", "rechts"))
  expect_lt(sum(is.na(pilot$politics)), nrow(pilot))
})

test_that("the derived summaries that were dropped are really gone", {
  for (column in c("substance_history", "affect_score", "affect_group",
                   "gender", "age_band",
                   "emo_angst_woede", "emo_dubbele_maat", "emo_betrokkenheid"))
    expect_false(column %in% names(pilot))
  expect_false(exists("affect_balance"))
  expect_false(exists("emotion_groupings"))

  # `emo_beleid` is NOT on that list, and the reason is a name that changed
  # hands: it used to be the "emotie over beleid" grouping, and it is now the
  # drugsbeleid topic's own answer column, since every emotion column is stored
  # under an `emo_` stem. Same name, different thing - asserted here so nobody
  # reads a leftover grouping into it.
  expect_true("emo_beleid" %in% names(pilot))
  expect_equal(unname(EMOTION_TOPIC_CODES[["drugsbeleid"]]), "emo_beleid")
  expect_true(all(paste0("emo_beleid_", EMOTION_TYPES) %in% names(pilot)))
})

test_that("no derived column can be swept into an item block", {
  # select_items() matches "^<prefix>_<digits>$"; a derived column named that
  # way would silently join a block
  blocks <- c(likert_cols, slider_cols, invol_cols, subst_cols)
  expect_false(any(grepl(
    "^(beliefs|gedrag_beleid|gebruik_ooit|beleid_voorkeur|betrokkenheid)_[0-9]+$",
    setdiff(names(pilot), blocks))))
})

test_that("sourcing the data layer again is a no-op", {
  before <- pilot
  source(here::here("R", "pilot_data.R"))
  expect_identical(pilot, before)
})
