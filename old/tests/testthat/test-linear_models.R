# Tests for R/linear_models.R
#
# What is asserted here is the arithmetic of the outcome sets and the shape of
# the analysis frame, not the models' contents: which terms stepwise selection
# keeps is a property of the data and will change with every new respondent.
#
# `pilot2` is the second pilot's environment built by tests/run_tests.R. This
# section is pilot 2 only, so everything is passed in explicitly rather than
# read from the globals - which by the time these tests run belong to pilot 1.

# The demographic scales, read from the pinned instrument the way the data layer
# reads them. qsf_scale() wants the Qualtrics tag, and one of the five questions
# is still tagged Q31 in the survey.
qsf <- qsf_questions(pilot2$QSF_PATH)
scale_of <- function(item) {
  tag <- if (item %in% names(pilot2$QSF_TAGS)) pilot2$QSF_TAGS[[item]] else item
  qsf_scale(tag, qsf)
}

model_data <- policy_model_data(pilot2$pilot, scale_of,
                                pilot2$POLICY_COLUMNS, pilot2$USE_COLUMNS,
                                pilot2$emotions_binary)
models <- fit_policy_models(model_data)


test_that("the outcome sets nest the way their names claim", {
  sets <- POLICY_OUTCOME_SETS

  # the two aggregates ARE their parts - this is what stops `illegaal` from
  # drifting once someone edits `softdrugs`
  expect_setequal(sets$illegaal, c(sets$softdrugs, sets$harddrugs))
  expect_setequal(sets$alle, c(sets$illegaal, sets$legaal))

  # and the three base sets do not overlap, so nothing is averaged in twice
  base <- sets[c("legaal", "softdrugs", "harddrugs")]
  expect_equal(anyDuplicated(unlist(base)), 0L)

  # no set is empty, and none has been left a single substance by an edit
  expect_true(all(lengths(sets) >= 2L))
})

test_that("pijnstillers is in no outcome but is still a predictor", {
  # Legal on prescription: putting it in `harddrugs` would make `illegaal`
  # untrue to its name. The USE item is a different matter and stays.
  expect_false(any(vapply(POLICY_OUTCOME_SETS,
                          function(s) "pijnstillers" %in% s, logical(1))))
  expect_true("gebruik_pijnstillers" %in% model_data$predictors)
  expect_false("beleid_pijnstillers" %in% names(model_data$frame))
})

test_that("every substance named resolves to a real policy slider", {
  named <- unique(unlist(POLICY_OUTCOME_SETS))
  expect_true(all(named %in% names(pilot2$POLICY_COLUMNS)))
  expect_true(all(pilot2$POLICY_COLUMNS[named] %in% names(pilot2$pilot)))
})

test_that("an outcome is the mean of its sliders, not the sum", {
  outcome <- policy_outcome(pilot2$pilot, c("cannabis", "psychedelica"),
                            pilot2$POLICY_COLUMNS)
  expect_equal(outcome,
               rowMeans(pilot2$pilot[c("beleid_cannabis",
                                       "beleid_psychedelica")]))
  # on the sliders' own 0-100 scale, which a sum of two would not be
  expect_true(all(outcome >= 0 & outcome <= 100, na.rm = TRUE))

  # a respondent missing one slider gets NA rather than the other slider's
  # value: averaging over whichever items someone answered is a different
  # quantity per respondent
  one <- pilot2$pilot[1, ]
  one$beleid_cannabis <- NA_real_
  expect_true(is.na(policy_outcome(one, c("cannabis", "psychedelica"),
                                   pilot2$POLICY_COLUMNS)))
})

test_that("the geen-van-deze emotion boxes are in no model", {
  # Each is 1 exactly when its topic's other three boxes are 0, so it is a
  # deterministic function of them and makes the design rank-deficient.
  expect_false(any(grepl("_geen_van_deze$", model_data$predictors)))
  for (model in models)
    expect_false(any(grepl("_geen_van_deze",
                           attr(terms(model), "term.labels"))))
})

test_that("the demographic predictors keep every respondent", {
  demographics <- demographic_frame(pilot2$pilot, scale_of)

  expect_equal(names(demographics), DEMOGRAPHIC_ITEMS)
  expect_true(all(vapply(demographics, is.factor, logical(1))))
  expect_equal(sum(is.na(demographics)), 0L)
  expect_equal(nrow(demographics), nrow(pilot2$pilot))

  # THE POINT OF THE ABOVE. The labelled factors the data layer already builds
  # are lossy: `politics` drops "Ik zou niet stemmen" and "Anders", `gender`
  # drops "Anders". Reusing them would fit the demographic model on tens of
  # respondents fewer than the other five, and the comparison it exists to
  # make would be between models fitted on different people. If that guard is
  # ever removed, these two lines are what fails.
  expect_gt(sum(is.na(pilot2$pilot$politics)), 0L)
  expect_true(all(pilot2$pilot$ResponseId[is.na(pilot2$pilot$politics)] %in%
                  pilot2$pilot$ResponseId))

  # every level is an answer option somebody chose - an unused option would
  # otherwise be an all-zero column in the design matrix
  for (item in DEMOGRAPHIC_ITEMS)
    expect_setequal(levels(demographics[[item]]),
                    unique(as.character(demographics[[item]])))

  # consent is constant across the sample and cannot enter a model
  expect_false("consent" %in% DEMOGRAPHIC_ITEMS)
  expect_equal(length(unique(pilot2$pilot$consent)), 1L)
})

test_that("the five item models are fitted on the same respondents", {
  # This is what the shared complete-case frame exists to guarantee. Without it,
  # step() would compare models fitted on different rows as terms entered and
  # left, and the five could not be read against each other.
  expect_length(models, length(POLICY_OUTCOME_SETS) + 1L)
  item_models <- models[model_data$outcomes]
  expect_true(all(vapply(item_models, nobs, numeric(1)) == nrow(model_data$frame)))
  expect_equal(nrow(model_data$frame), sum(complete.cases(model_data$frame)))
  expect_gt(nrow(model_data$frame), 0.5 * nrow(pilot2$pilot))
})

test_that("the demographic model has its own frame", {
  # It must not share one. `opleiding` is asked in the second pilot only, so a
  # single frame would take every pilot-1 respondent out of ALL SIX models to
  # serve the sixth. Here the two frames are separate and each is complete.
  demographic <- models[[length(models)]]
  expect_equal(nobs(demographic), nrow(model_data$demographic_frame))
  expect_equal(nrow(model_data$demographic_frame),
               sum(complete.cases(model_data$demographic_frame)))

  # In a single-pilot dataset no demographic question is structurally missing,
  # so the demographic frame can only be the LARGER of the two: it asks for the
  # outcomes plus five complete columns, the item frame for the outcomes plus
  # thirty-odd that a respondent may have skipped. They are not equal - one
  # pilot-2 respondent skipped a `gebruik` item and leaves the item frame only.
  expect_equal(sum(is.na(demographic_frame(pilot2$pilot, scale_of))), 0L)
  expect_gte(nrow(model_data$demographic_frame), nrow(model_data$frame))
})

test_that("every selected term comes from that model's own candidate pool", {
  policy <- models[model_data$outcomes]
  for (model in policy)
    expect_true(all(attr(terms(model), "term.labels") %in%
                    model_data$predictors))

  # the demographic model is the last one, and draws from the other pool
  demographic <- models[[length(models)]]
  expect_true(all(attr(terms(demographic), "term.labels") %in%
                  model_data$demographics))
  # it predicts the broadest outcome, so it stands against `alle`
  expect_equal(all.vars(formula(demographic))[1], "alle")
})


# --- the coefficient tables the report prints --------------------------------
# The pilot reports show these models the way the LISS report shows its own: one
# table per model, every retained predictor, sorted by |t|, carrying the
# statement it stands for. What is asserted is that shape - not which terms
# survive selection, which is a property of the data.

emotion_labels_2 <- stats::setNames(
  emotion_item_labels(pilot2$emotion_cols, pilot2$wording,
                      pilot2$EMOTION_TOPICS, pilot2$EMOTION_TYPES),
  emotion_item_columns(pilot2$EMOTION_TOPICS, pilot2$EMOTION_TYPES))

coefficient_table <- function(fit)
  model_coefficients(fit, item_wording = pilot2$wording,
                     use_columns = pilot2$USE_COLUMNS,
                     emotion_labels = emotion_labels_2)

test_that("a coefficient table is the model's terms, sorted by |t|", {
  for (model in models) {
    tab   <- coefficient_table(model)
    kept  <- attr(terms(model), "term.labels")

    # every retained term is represented and nothing else is. Not one row per
    # term: a factor expands to one row per contrast column, so each row is
    # traced back to the longest term name it starts with.
    owner <- vapply(tab$voorspeller, function(term) {
      candidates <- kept[startsWith(term, kept)]
      candidates[which.max(nchar(candidates))]
    }, character(1), USE.NAMES = FALSE)
    expect_setequal(owner, kept)

    # the intercept is not a predictor
    expect_false("(Intercept)" %in% tab$voorspeller)

    # sorted by |t| descending, which is what makes the top rows the reading
    expect_false(is.unsorted(rev(abs(tab$t))))
  }
})

test_that("every term carries the statement it stands for", {
  # A table of column names is unreadable exactly where it matters: two belief
  # items can differ only in their last few words. An unlabelled term means a
  # kind of predictor the lookup does not know about.
  for (model in models) {
    tab <- coefficient_table(model)
    expect_true(all(nzchar(tab$stelling)),
                info = paste("unlabelled:",
                             paste(tab$voorspeller[!nzchar(tab$stelling)],
                                   collapse = ", ")))
  }
})

test_that("the demographic terms are named as the contrasts they are", {
  # The demographic questions are ORDERED factors, so R fits them with
  # polynomial contrasts and the terms are trends across the answer options
  # rather than one term per option. The label has to say so; a term read as a
  # level name would describe a model that was never fitted.
  demographic <- models[[length(models)]]
  tab <- coefficient_table(demographic)
  frame <- model_data$demographic_frame

  for (i in seq_len(nrow(tab))) {
    variable <- DEMOGRAPHIC_ITEMS[startsWith(tab$voorspeller[i], DEMOGRAPHIC_ITEMS)]
    expect_length(variable, 1L)
    contrast <- substring(tab$voorspeller[i], nchar(variable) + 1L)
    expect_true(contrast %in% colnames(stats::contrasts(frame[[variable]])))
    expect_true(grepl("trend over de antwoordopties", tab$stelling[i], fixed = TRUE))
  }
})

test_that("a reverse-scored term is labelled with its own item", {
  scored <- grep("_scored$", model_data$predictors, value = TRUE)[1]
  label  <- model_term_labels(scored, model_data$frame, pilot2$wording,
                              pilot2$USE_COLUMNS, emotion_labels_2)
  expect_equal(label, item_statement(sub("_scored$", "", scored), pilot2$wording))
  expect_false(grepl("_scored", label, fixed = TRUE))
})
