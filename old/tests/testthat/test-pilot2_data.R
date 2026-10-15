# Tests for R/pilot2_data.R
#
# The second pilot's data layer has the same contract with the sections as the
# first one, so most of these mirror test-pilot_data.R. What is tested here on
# top of that is everything the v2 instrument changed: which sample is kept,
# where the item directions come from, and the emotion options that moved.
#
# `pilot2` is the environment tests/run_tests.R builds this dataset into; the
# global `pilot` belongs to the first pilot.

test_that("the exported dataset matches the one in scope", {
  expect_equal(readRDS(here::here("Data", "pilot2_analysis.rds")), pilot2$pilot)
})

test_that("only Prolific respondents are kept", {
  # The export holds both pilots. PROLIFIC_PID is the only thing that separates
  # them: dates interleave and row order does not track the sample.
  raw <- readr::read_csv(
    here::here("Data", "pilot_prolific", pilot2$PILOT2_EXPORT),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE)[-(1:2), ]
  prolific <- raw[!(is.na(raw$PROLIFIC_PID) | raw$PROLIFIC_PID == ""), ]

  # No hard-coded count here: responses keep arriving, and a number baked into
  # the test only records when it was written. What must hold whatever the n is,
  # is that the kept respondents are exactly the Prolific ones, and that nobody
  # without a PROLIFIC_PID slipped through.
  expect_true(all(pilot2$pilot$ResponseId %in% prolific$ResponseId))
  expect_lte(nrow(pilot2$pilot), nrow(prolific))
  expect_gt(nrow(prolific), 0L)
  expect_lt(nrow(prolific), nrow(raw))          # the export holds both samples
})

test_that("no participant identifier survives into the dataset", {
  expect_false(any(c("PROLIFIC_PID", "STUDY_ID", "SESSION_ID", "prolific_ID") %in%
                     names(pilot2$pilot)))
  expect_false(any(c("PROLIFIC_PID", "STUDY_ID", "SESSION_ID", "prolific_ID") %in%
                     names(pilot2$wording)))
})

test_that("cleaning keeps only genuine, complete respondents", {
  expect_equal(nrow(pilot2$pilot), pilot2$n_pilot)
  expect_lte(pilot2$n_pilot, pilot2$n_genuine)
  expect_equal(nrow(pilot2$pilot) + nrow(pilot2$dropped), pilot2$n_genuine)
  expect_equal(anyDuplicated(pilot2$pilot$ResponseId), 0L)
  expect_false(any(is.na(
    pilot2$pilot[intersect(pilot2$REQUIRED_COLS, names(pilot2$pilot))])))
})

test_that("every scored item is matched to the item pool", {
  # An unmatched item would lose its reverse-coding silently, which flips its
  # contribution to every scale it enters.
  expect_equal(nrow(pilot2$item_meta), 17L)          # 14 beliefs + 3 gedrag
  expect_false(any(is.na(pilot2$item_meta$direction_used)))
  expect_false(any(is.na(pilot2$item_meta$category)))
  expect_setequal(pilot2$item_meta$variable, pilot2$likert_cols)
})

test_that("reverse_coded follows the pool direction", {
  expect_equal(pilot2$item_meta$reverse_coded,
               ifelse(pilot2$item_meta$direction_used == "Anti", "yes", "no"))
})

test_that("the beliefs blocks are the item pool's categories", {
  # The four matrix blocks in the survey are exactly the four pool categories,
  # which is what makes the text matching trustworthy rather than lucky.
  beliefs <- pilot2$item_meta[grepl("^beliefs_", pilot2$item_meta$variable), ]
  block   <- sub("^beliefs_([a-z]+)_.*$", "\\1", beliefs$variable)
  expect_equal(length(unique(block)), 4L)
  expect_true(all(tapply(beliefs$category, block,
                         function(x) length(unique(x)) == 1L)))
})

test_that("each named block is the pool category its comment claims", {
  # The block names are shorthand chosen by hand, so what they stand for is
  # asserted rather than left to the reader. If Qualtrics ever renumbers the
  # matrices, this is what catches `crim` landing on the health items.
  beliefs <- pilot2$item_meta[grepl("^beliefs_", pilot2$item_meta$variable), ]
  block   <- sub("^beliefs_([a-z]+)_.*$", "\\1", beliefs$variable)
  category_of <- tapply(beliefs$category, block, unique)

  expect_equal(category_of[["crim"]], "Criminaliteit en handhaving")
  expect_equal(category_of[["heal"]], "Gebruik en hulp")
  expect_equal(category_of[["soci"]], "Drugs en de samenleving")
  expect_equal(category_of[["harm"]], "Hoe gevaarlijk zijn drugs")

  # the blocks keep survey order, which is what numbers the items in the report
  expect_equal(unique(block), names(pilot2$BELIEF_BLOCKS))

  # the .qsf is still keyed by block NUMBER, so each renamed block must alias
  # back to its tag or the answer labels become unreachable
  expect_equal(pilot2$QSF_TAGS[["beliefs_crim"]], "beliefs_1")
  expect_equal(pilot2$QSF_TAGS[["beliefs_harm"]], "beliefs_4")
  expect_false(any(grepl("^beliefs_[0-9]", names(pilot2$pilot))))
})

test_that("reverse scoring flips only the items marked for it", {
  meta    <- pilot2$item_meta
  reverse <- meta$variable[meta$reverse_coded == "yes"]
  keep    <- setdiff(pilot2$likert_cols, reverse)

  # Stripped to a bare matrix because the two frames differ by design in the one
  # thing expect_equal compares first - their column names.
  expect_equal(unname(as.matrix(pilot2$pilot[paste0(keep, "_scored")])),
               unname(as.matrix(pilot2$pilot[keep])))
  expect_true(all(pilot2$pilot[reverse] + pilot2$pilot[paste0(reverse, "_scored")] ==
                    pilot2$SCALE_MIN + pilot2$SCALE_MAX, na.rm = TRUE))
})

test_that("the emotion question is reshaped over six topics and four options", {
  # v2 added two topics and removed the "hoop" option. Qualtrics did NOT
  # renumber what was left, so the codes are 1, 2, 4, 5 - a reshape that
  # assumed 1..n would put ticks in the wrong columns.
  expect_equal(pilot2$emotion_scale$code, c("1", "2", "4", "5"))
  expect_false("hoop" %in% pilot2$emotions)
  expect_equal(length(pilot2$topics), 6L)

  # The topics are stored under short stems, so the whole emotion block shares
  # one `emo_` prefix. The two topics v2 split `drugsbeleid` into are the ones
  # to check: they are the reason the stems are a lookup rather than a rule.
  expect_true(all(c("emo_wod", "emo_leg") %in% pilot2$topics))
  expect_true(all(grepl("^emo_", pilot2$topics)))
  expect_false(any(grepl("^Q28_", names(pilot2$pilot))))

  binaries <- ncol(pilot2$emotions_binary) - 1L      # minus ResponseId
  expect_equal(binaries, 6L * 4L)
  expect_true(all(paste0(rep(pilot2$topics, each = 4L), "_",
                         rep(pilot2$emotions, times = 6L)) %in% names(pilot2$pilot)))
})

test_that("'geen van deze' is exactly the absence of the other three", {
  for (topic in pilot2$topics) {
    others <- rowSums(pilot2$pilot[paste0(topic, "_", pilot2$EMOTION_TYPES)])
    none   <- pilot2$pilot[[paste0(topic, "_", pilot2$EMOTION_NONE)]]
    expect_equal(none, as.integer(others == 0), info = topic)
  }
})

test_that("positive affect rests on 'blij' alone", {
  # Not a rename: with "hoop" gone the affect index is not comparable with
  # pilot 1's. Asserted so the change cannot pass unnoticed.
  expect_equal(pilot2$POSITIVE_EMOTIONS, "blij")
  expect_setequal(pilot2$NEGATIVE_EMOTIONS, c("boos", "bang_bezorgd"))
})

test_that("the policy sliders are renamed by substance, in survey order", {
  expect_equal(unname(pilot2$POLICY_COLUMNS),
               paste0("beleid_", names(SUBSTANCE_COLUMNS)))
  expect_true(all(pilot2$POLICY_COLUMNS %in% names(pilot2$pilot)))
  expect_false(any(is.na(pilot2$wording[pilot2$POLICY_COLUMNS])))
})

test_that("the two pilots stay separate", {
  # Same object name, different data. If run_tests.R ever loads them in the
  # wrong order, this is what catches it.
  expect_false(identical(pilot2$pilot$ResponseId, pilot$ResponseId))
  expect_true("opleiding" %in% names(pilot2$pilot))       # v2 only
  expect_false("opleiding" %in% names(pilot))
})

test_that("the education question is renamed and keeps its scale and wording", {
  # Q31 is the one question Qualtrics exported under a tag rather than a name.
  # The rename must carry the wording and the .qsf lookup with it - a column
  # renamed on its own would plot under an empty title, or fail to find a scale.
  expect_false("Q31" %in% names(pilot2$pilot))
  expect_true("opleiding" %in% pilot2$demo_cols)
  expect_match(pilot2$wording[["opleiding"]], "opleiding")
  expect_false("Q31" %in% names(pilot2$wording))

  # The alias is what makes the answer scale reachable under the new name.
  # It cannot be exercised from here - question_scale() closes over the data
  # layer's globals, and run_tests.R replaces those with pilot 1's after taking
  # the snapshot. It is exercised where it matters instead: the data layer
  # calls question_scale("opleiding") inside a stopifnot() while building
  # `pilot`, so a broken alias fails the build and every test with it.
  expect_equal(pilot2$RENAMED_QUESTIONS, c(opleiding = "Q31"))
  expect_equal(pilot2$QSF_TAGS[["opleiding"]], "Q31")
})

test_that("education keeps the survey's own six options, in order", {
  # Not collapsed into wider levels: the charts show the answers respondents
  # actually gave. The labels come from the .qsf, so this asserts that the
  # column follows the survey rather than a list written out by hand.
  #
  # There is ONE column now. `opleiding` used to hold the code and
  # `opleiding_niveau` a labelled copy of it; the question is stored as its
  # answer options directly.
  scale <- qsf_scale("Q31", qsf_questions(pilot2$QSF_PATH))
  expect_equal(levels(pilot2$pilot$opleiding), scale$label)
  expect_equal(nlevels(pilot2$pilot$opleiding), 6L)
  expect_null(pilot2$pilot$opleiding_niveau)
  expect_equal(sum(table(pilot2$pilot$opleiding)),
               sum(!is.na(pilot2$pilot$opleiding)))
})

test_that("the derived summaries that were dropped are really gone", {
  for (column in c("substance_history", "affect_score", "affect_group",
                   "gender", "age_band", "opleiding_niveau",
                   "emo_angst_woede", "emo_dubbele_maat", "emo_betrokkenheid"))
    expect_false(column %in% names(pilot2$pilot))
})

test_that("respondents can be excluded by Prolific ID, and typos cannot pass", {
  # The list lives outside version control - a Prolific ID identifies a
  # participant and this repository is public - so what is asserted here is the
  # MECHANISM, not the contents, which differ per machine.
  path <- here::here("Data", pilot2$EXCLUDED_IDS_FILE)
  skip_if_not(file.exists(path), "no exclusion list on this machine")

  ids <- trimws(sub("#.*$", "", readLines(path, warn = FALSE)))
  ids <- ids[nzchar(ids)]

  # the count the data layer reports is the number of listed IDs that matched
  expect_true(is.numeric(pilot2$n_excluded))
  expect_lte(pilot2$n_excluded, length(ids))

  # no identifier survives into the dataset, so an excluded respondent cannot be
  # found there by ID - only by their absence from the count
  expect_false(any(pilot2$ID_COLUMNS %in% names(pilot2$pilot)))

  # every listed ID matched something. The data layer stops when one does not,
  # which is the whole point: a mistyped ID excludes nobody and looks identical
  # to a working one.
  expect_equal(pilot2$n_excluded, length(ids))
})
