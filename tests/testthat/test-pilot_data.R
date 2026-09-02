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
  expect_equal(levels(pilot$politics),          c("links", "midden", "rechts"))
  expect_equal(levels(pilot$gender),            c("Man", "Vrouw"))
  expect_equal(levels(pilot$substance_group),   SUBSTANCE_GROUP_LABELS)
  expect_equal(levels(pilot$substance_history), SUBSTANCE_HISTORY_LABELS)
  expect_equal(nlevels(pilot$age_band), 7L)
  # groups 3 and 4 are the same people in both substance splits, by
  # construction - see descriptives_interactive.R
  expect_equal(which(as.integer(pilot$substance_group)  >= 3),
               which(as.integer(pilot$substance_history) >= 3))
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
