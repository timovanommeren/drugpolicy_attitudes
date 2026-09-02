# Tests for select_items() in R/survey_plot_functions.R
#
# Every block of the report is resolved through this one function, so what it
# matches and the order it returns decide which items appear and how they are
# numbered. The cases below are the three shapes the two pilots actually use
# plus the trap that a widened pattern fell into: `pilot` carries a `_scored`
# copy of every Likert item, and a pattern allowing any trailing segment
# swallows those, after which every caller asks for `beliefs_1_scored_scored`.

test_that("flat numeric items sort numerically, not as strings", {
  expect_equal(select_items("beliefs", paste0("beliefs_", c(1, 10, 2, 3))),
               paste0("beliefs_", c(1, 2, 3, 10)))
})

test_that("two numeric segments sort block first, then item", {
  cols <- c("beliefs_2_1", "beliefs_1_10", "beliefs_1_2", "beliefs_10_1")
  expect_equal(select_items("beliefs", cols),
               c("beliefs_1_2", "beliefs_1_10", "beliefs_2_1", "beliefs_10_1"))
})

test_that("named blocks keep the order they appear in, not alphabetical order", {
  # A block name has no order of its own. Sorting these alphabetically would
  # give crim, harm, heal, soci - moving the questionnaire's last block to
  # second and silently renumbering the items after it.
  cols <- c("beliefs_crim_1", "beliefs_crim_2",
            "beliefs_heal_1", "beliefs_heal_2",
            "beliefs_soci_1", "beliefs_harm_1")
  expect_equal(select_items("beliefs", cols), cols)
  expect_equal(sub("^beliefs_([a-z]+)_.*$", "\\1", select_items("beliefs", cols)),
               c("crim", "crim", "heal", "heal", "soci", "harm"))
})

test_that("derived copies are not items", {
  cols <- c("beliefs_1", "beliefs_1_scored",
            "beliefs_crim_1", "beliefs_crim_1_scored")
  expect_equal(select_items("beliefs", cols), c("beliefs_1", "beliefs_crim_1"))
})

test_that("a prefix matching nothing returns nothing, without erroring", {
  expect_length(select_items("nosuchblock", c("beliefs_1", "gedrag_beleid_2")), 0L)
})

test_that("the prefix must match whole segments", {
  # "beleid_voorkeur" and "beleid_mdma" share a stem; asking for one must not
  # return the other
  cols <- c("beleid_voorkeur_1", "beleid_voorkeur_2", "beleid_mdma")
  expect_equal(select_items("beleid_voorkeur", cols),
               c("beleid_voorkeur_1", "beleid_voorkeur_2"))
})

test_that("both pilots resolve every block through it", {
  # the real column names, so a change to the naming has to pass here too
  expect_length(select_items("beliefs", names(pilot2$pilot)), 14L)
  expect_length(select_items("beliefs", names(pilot)), 19L)
  expect_true(all(grepl("^beliefs_[a-z]+_[0-9]+$",
                        select_items("beliefs", names(pilot2$pilot)))))
  expect_true(all(grepl("^beliefs_[0-9]+$",
                        select_items("beliefs", names(pilot)))))
})
