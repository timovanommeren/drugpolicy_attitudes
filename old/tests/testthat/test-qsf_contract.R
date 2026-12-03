# The contract between the code and the instrument
#
# Everything here asserts an assumption the CODE makes against what the pinned
# .qsf actually says. This is the file that should fail when the survey is
# edited and the .qsf redownloaded — that is its whole purpose. A failure here
# is not a bug, it is the instrument telling you which assumptions the edit
# broke.
#
# WHY IT MATTERS THAT THIS IS TESTED RATHER THAN TRUSTED. Some drift is loud:
# rename or delete a question and qsf_scale() throws "no question tagged ...".
# The dangerous kind is quiet. Reorder the items inside a matrix question and
# every export column keeps its name while its MEANING moves — gebruik_ooit_3
# stops being cannabis — and nothing downstream can tell. That single change
# would mislabel the substance ladder, the network nodes, the PCA block and the
# whole substance appendix at once, consistently, with no error.
#
# `pilot2` is the second pilot's environment built by tests/run_tests.R; its
# QSF_PATH is the snapshot under qsf/ that produced its data.

qsf <- qsf_questions(pilot2$QSF_PATH)

test_that("the pinned instrument is the one that produced pilot 2's data", {
  # Not the repo-root .qsf, which is whatever Qualtrics has today.
  expect_true(file.exists(pilot2$QSF_PATH))
  expect_match(pilot2$QSF_PATH, "qsf/pilot2_2026-08-25\\.qsf$")

  # the file name is the instrument's own LastModified, so it can be checked
  meta <- jsonlite::fromJSON(pilot2$QSF_PATH, simplifyVector = FALSE)$SurveyEntry
  expect_equal(substr(meta$LastModified, 1, 10), "2026-08-25")
})

test_that("every question tag the data layer names exists in the instrument", {
  # The tags are spelled out here rather than scraped from the source: a test
  # that derives its expectations from the thing under test cannot fail.
  named <- c("consent", "leeftijd", "stad", "stemgedrag", "geslacht",
             "gebruik_ooit", "beleid_voorkeur", "betrokkenheid",
             "gedrag_beleid", "Q28", "Q31",
             paste0("beliefs_", 1:4))
  missing <- setdiff(named, names(qsf))
  expect_equal(missing, character(0))
})

test_that("SUBSTANCE_COLUMNS means what it says, not just where it points", {
  # The existing guard in the data layer only checks that the export's column
  # ORDER matches this vector. Reorder the substances in Qualtrics and that
  # guard still passes while every substance silently changes identity. This
  # checks the identity itself, against the instrument's own item labels.
  labels <- qsf_items("gebruik_ooit", qsf)
  expected <- c(alcohol = "alcohol", nicotine = "nicotine",
                cannabis = "cannabis", psychedelica = "psychodelica",
                mdma = "mdma", cocaine = "cocaine", speed = "speed",
                heroine = "hero", pijnstillers = "pijnstiller")

  for (substance in names(expected)) {
    column <- SUBSTANCE_COLUMNS[[substance]]
    expect_match(tolower(labels[[column]]), expected[[substance]],
                 info = paste0(substance, " is mapped to ", column,
                               ", which the instrument calls '",
                               labels[[column]], "'"))
  }
  expect_equal(length(labels), length(SUBSTANCE_COLUMNS))
})

test_that("each belief block is the subject BELIEF_BLOCKS claims", {
  # The block numbers carry the crim/heal/soci/harm names. If Qualtrics ever
  # renumbers the matrices, this catches `crim` landing on the health items —
  # matched on a distinctive word from the block's first item rather than on
  # full text, so ordinary rewording does not fail the test.
  distinctive <- c(crim = "criminaliteit", heal = "gebruikt",
                   soci = "zelf beslissen", harm = "cannabis")

  for (block in names(pilot2$BELIEF_BLOCKS)) {
    tag   <- paste0("beliefs_", pilot2$BELIEF_BLOCKS[[block]])
    first <- tolower(qsf_items(tag, qsf)[[paste0(tag, "_1")]])
    expect_match(first, distinctive[[block]],
                 info = paste0("block '", block, "' is ", tag,
                               ", whose first item reads: ", first))
  }
})

test_that("the answer scales are the shape the analysis assumes", {
  # Each of these numbers is relied on somewhere: the Likert width by
  # SCALE_MIN/SCALE_MAX and every reverse-scored copy, the four use levels by
  # substance_gebruik(), the age bands by the age_band factor, the six
  # education options by the opleiding split.
  expect_equal(nrow(qsf_scale("beliefs_1", qsf)), 7L)
  expect_equal(nrow(qsf_scale("gedrag_beleid", qsf)), 7L)
  expect_equal(pilot2$SCALE_MAX - pilot2$SCALE_MIN + 1L, 7L)

  expect_equal(nrow(qsf_scale("gebruik_ooit", qsf)), 4L)
  expect_equal(nrow(qsf_scale("leeftijd", qsf)), 7L)
  expect_equal(nrow(qsf_scale("Q31", qsf)), length(pilot2$BELIEF_BLOCKS) + 2L)

  # The policy sliders are a numeric range, so they have no discrete scale.
  # An empty frame here is the honest answer, and block_frequencies() branches
  # on exactly this to bin them instead.
  expect_equal(nrow(qsf_scale("beleid_voorkeur", qsf)), 0L)
})

test_that("the emotion codes are still the non-consecutive ones", {
  # Qualtrics did NOT renumber when the "hoop" option was removed, so the codes
  # are 1, 2, 4, 5. Any code that assumed 1..n would put ticks in the wrong
  # columns, silently. If a future edit restores consecutive numbering this
  # test fails, which is the warning that the reshape needs rechecking.
  scale <- qsf_scale("Q28", qsf)
  expect_equal(scale$code, c("1", "2", "4", "5"))
  expect_false(identical(scale$code, as.character(seq_len(nrow(scale)))))
})

test_that("the emotion topics are the six the data layer built", {
  topics <- qsf_items("Q28", qsf)
  expect_equal(length(topics), 6L)
  expect_equal(length(pilot2$EMOTION_TOPICS), 6L)
})

test_that("the renamed question still exists under its original tag", {
  # `opleiding` is `Q31` in the instrument. If that tag is ever given a proper
  # DataExportTag in Qualtrics, this fails and RENAMED_QUESTIONS needs updating
  # — otherwise the column arrives under a new name and listwise deletion drops
  # every respondent for a question that is no longer missing.
  for (name in names(pilot2$RENAMED_QUESTIONS))
    expect_true(pilot2$RENAMED_QUESTIONS[[name]] %in% names(qsf))
})

test_that("the policy sliders and the substance items ask about the same nine", {
  # POLICY_COLUMNS pairs these two questions off BY POSITION, and the trend
  # analysis's diagonal (beleid_cannabis against gebruik_cannabis) depends on
  # that pairing holding. Reorder either question in Qualtrics and every pair
  # is wrong, with no error anywhere.
  #
  # Matched on substance identity rather than on text, because the two
  # questions genuinely word three of them differently:
  #     use: Nicotineproducten   policy: Tabak (of vapes)
  #     use: Psychodelica        policy: Psychedelica (zoals paddos en LSD)
  #     use: Cocaine / crack     policy: Cocaine / crack   (diacritic)
  # Each alias set below has to match BOTH questions at that position.
  aliases <- list(
    alcohol      = "alcohol",
    nicotine     = "nicotine|tabak",
    cannabis     = "cannabis",
    psychedelica = "psych[eo]delica",
    mdma         = "mdma",
    cocaine      = "coca",
    speed        = "speed",
    heroine      = "hero",
    pijnstillers = "pijnstiller")

  policy <- tolower(unname(qsf_items("beleid_voorkeur", qsf)))
  use    <- tolower(unname(qsf_items("gebruik_ooit", qsf)))
  expect_equal(length(policy), length(aliases))
  expect_equal(length(use), length(aliases))

  for (i in seq_along(aliases)) {
    substance <- names(aliases)[i]
    expect_match(use[i], aliases[[i]],
                 info = paste0("gebruik_ooit item ", i, " should be ", substance,
                               ", reads: ", use[i]))
    expect_match(policy[i], aliases[[i]],
                 info = paste0("beleid_voorkeur item ", i, " should be ", substance,
                               ", reads: ", policy[i]))
  }
})

test_that("matrix sub-items are numbered by position, not by Choice key", {
  # Qualtrics keeps a deleted choice's key forever while the CSV export
  # renumbers consecutively. Two questions here are already in that state, so
  # this is not a hypothetical: naming by key pointed at columns that do not
  # exist and, after the gap, silently pointed one item off.
  expect_equal(names(qsf_items("beliefs_1", qsf)),
               paste0("beliefs_1_", 1:3))       # Choice keys are 1, 2, 4
  expect_equal(names(qsf_items("gedrag_beleid", qsf)),
               paste0("gedrag_beleid_", 1:3))   # Choice keys are 1, 3, 4

  # and the counts match what the dataset ended up with, after the block was
  # renamed from beliefs_1_* to beliefs_crim_*
  expect_equal(length(qsf_items("beliefs_1", qsf)),
               sum(grepl("^beliefs_crim_", pilot2$likert_cols)))
})

test_that("qsf_text decodes what the export shows as characters", {
  expect_equal(qsf_text("prijs &euro;2,33"), "prijs \u20ac2,33")
  expect_equal(qsf_text("prijs &#8364;5"), "prijs \u20ac5")
  expect_equal(qsf_text("<b>bold</b> &amp; <i>italic</i>"), "bold & italic")
  # a stripped tag must not leave a space before punctuation
  expect_equal(qsf_text("mail <a href='#'>x@y.nl</a>, of"), "mail x@y.nl, of")
  # but it must still keep words apart across a line break
  expect_equal(qsf_text("regel1<br>regel2"), "regel1 regel2")
})

test_that("the instrument and the export agree on every item's wording", {
  # This is what makes the pin verifiable rather than asserted. The data layer
  # already stops the build on a mismatch; this repeats it as a test so the
  # failure names the columns rather than only aborting the render.
  raw <- readr::read_csv(
    here::here("Data", "pilot_prolific", pilot2$PILOT2_EXPORT),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, n_max = 1)
  export <- stats::setNames(as.character(unlist(raw[1, ])), names(raw))

  squish <- function(x) trimws(gsub("[[:space:]]+", " ", x))
  from_qsf <- unlist(lapply(names(qsf), function(tag) {
    items <- tryCatch(qsf_items(tag, qsf), error = function(e) character(0))
    if (length(items)) items
    else stats::setNames(qsf_text(qsf[[tag]]$QuestionText), tag)
  }))

  shared <- intersect(names(from_qsf), names(export))
  expect_gt(length(shared), 30L)
  expect_equal(unname(squish(sub("^.*? - ", "", export[shared]))),
               unname(squish(from_qsf[shared])))
})
