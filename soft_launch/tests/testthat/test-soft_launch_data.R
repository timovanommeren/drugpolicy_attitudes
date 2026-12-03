# The data layer against a hand-built export of three respondents, whose
# recoded values are known in advance. Nothing here reads the real soft-launch
# file, so the tests run on a machine without the data.

raw_export <- function() {
  cols <- c("InterviewId", "InterviewState", "InterviewStartDate",
            "InterviewEndDate", "InterviewDuration",
            "oefenvraag_adhd_1", "oefenvraag_caffeine_1",
            names(SL_POLICY_RAW), SL_BELIEF_META$raw, SL_GEDRAG_META$raw,
            names(SL_USE_RAW), SL_EMOTION_GRID$raw, SL_INVOLVEMENT_RAW,
            names(SL_DEMOGRAPHICS))
  d <- as.data.frame(matrix(1, nrow = 3, ncol = length(cols),
                            dimnames = list(NULL, cols)))
  d$InterviewId    <- c("a", "b", "c")
  d$InterviewState <- c("Completed", "Completed", "InProgress")
  d$InterviewDuration <- c(600, 300, NA)
  d$beleid_voorkeur_alcohol <- c(9, 1, 5)
  d$beleid_voorkeur_mdma    <- c(99, 3, 5)
  d$beliefs_society_1 <- c(7, 99, 1)
  d$beliefs_society_2 <- c(7, 2, 1)
  d$gebruik_1 <- c(1, 4, NA)
  d$gevoelens_1_4_2 <- c(1, 0, NA)
  d$betrokkenheid_1 <- c(12.5, 99, 0)
  f <- tempfile(fileext = ".csv")
  write.csv(d, f, row.names = FALSE)
  f
}

test_that("only completed interviews enter the analysis dataset", {
  sl <- soft_launch_data(raw_export())
  expect_equal(nrow(sl$all), 3)
  expect_equal(sl$data$ResponseId, c("a", "b"))
})

test_that("the policy slider keeps its nine rules and 99 is missing", {
  d <- soft_launch_data(raw_export())$all
  expect_equal(d$beleid_alcohol, c(9, 1, 5))
  expect_equal(d$beleid_mdma, c(NA, 3, 5))
})

test_that("use is shifted to the pilots' 0-3 ladder", {
  d <- soft_launch_data(raw_export())$all
  expect_equal(d$gebruik_alcohol, c(0, 3, NA))
})

test_that("a belief is reverse scored only when it points against liberalisation", {
  d <- soft_launch_data(raw_export())$all
  # society_1 is Pro: its scored copy is the answer itself; 99 is missing
  expect_equal(d$beliefs_society_1_scored, c(7, NA, 1))
  # society_2 is Anti: 8 - x
  expect_equal(d$beliefs_society_2_scored, c(1, 6, 7))
})

test_that("the emotion grid is read row = topic, column = emotion", {
  d <- soft_launch_data(raw_export())$all
  expect_equal(d$emo_hard_bang_bezorgd, c(1, 0, NA))
})

test_that("an involvement slider is never 99-recoded", {
  # 99 is a legitimate position on a 0-100 slider
  d <- soft_launch_data(raw_export())$all
  expect_equal(d$betrokkenheid_1, c(12.5, 99, 0))
})

test_that("every block item has wording and a direction", {
  sl <- soft_launch_data(raw_export())
  items <- unlist(sl$BLOCKS, use.names = FALSE)
  expect_true(all(items %in% names(sl$data)))
  expect_true(all(items %in% names(sl$WORDING)))
})

test_that("the substance ladder is the heaviest group ever used", {
  f <- raw_export()
  d <- read.csv(f, check.names = FALSE)
  # respondent a: never anything; b: alcohol only; c: softdrugs ever
  d[, names(SL_USE_RAW)] <- 1
  d$gebruik_1[2] <- 3
  d$gebruik_3[3] <- 2
  write.csv(d, f, row.names = FALSE)
  out <- soft_launch_data(f)$all
  expect_equal(as.character(out$substance_ladder), c("nooit", "legaal", "cannabis"))
})

test_that("age groups follow age_cont", {
  f <- raw_export()
  d <- read.csv(f, check.names = FALSE)
  d$age_cont <- c(18, 35, 55)
  write.csv(d, f, row.names = FALSE)
  out <- soft_launch_data(f)$all
  expect_equal(as.character(out$age_group), c("18-34", "35-54", "55+"))
})

test_that("all five involvement sliders are in the block and in the mean", {
  f <- raw_export()
  d <- read.csv(f, check.names = FALSE)
  d[SL_INVOLVEMENT_RAW] <- matrix(c(0, 10, 20, 30, 40), nrow = 3, ncol = 5, byrow = TRUE)
  write.csv(d, f, row.names = FALSE)
  sl <- soft_launch_data(f)
  expect_equal(sl$BLOCKS$involvement, SL_INVOLVEMENT_RAW)
  expect_equal(sl$all$betrokkenheid_mean, rep(20, 3))
})

test_that("demographics are the agency's raw codes, never labelled", {
  f <- raw_export()
  d <- read.csv(f, check.names = FALSE)
  d$sex_rec <- c(1, 2, 1)
  d$edu_3_rec <- c(3, 1, 2)
  write.csv(d, f, row.names = FALSE)
  out <- soft_launch_data(f)$all
  expect_equal(out$geslacht, c(1, 2, 1))
  expect_equal(out$opleiding_3, c(3, 1, 2))
})

test_that("99 on a practice question is geen mening, set to missing", {
  f <- raw_export()
  d <- read.csv(f, check.names = FALSE)
  d$oefenvraag_caffeine_1 <- c(8, 99, 8)
  write.csv(d, f, row.names = FALSE)
  out <- soft_launch_data(f)
  expect_equal(out$all$oefen_koffie, c(8, NA, 8))
  expect_equal(out$n99[["oefenvraag_caffeine_1"]], 1)
})

test_that("the full delivery: completed and in-progress files are joined", {
  # The 22 October delivery has no InterviewState column: completed and
  # unfinished interviews come in two files, and the first has weights the
  # second lacks.
  d <- read.csv(raw_export(), check.names = FALSE)
  d$InterviewState <- NULL
  done <- d[1:2, ]; done$weight <- c(0.8, 1.2)
  todo <- d[3, ]
  f_done <- tempfile(fileext = ".csv"); write.csv(done, f_done, row.names = FALSE)
  f_todo <- tempfile(fileext = ".csv"); write.csv(todo, f_todo, row.names = FALSE)
  sl <- soft_launch_data(f_done, in_progress = f_todo)
  expect_equal(sl$all$state, c("Completed", "Completed", "InProgress"))
  expect_equal(sl$data$ResponseId, c("a", "b"))
  expect_equal(sl$all$weight, c(0.8, 1.2, NA))
})

test_that("a delivery without age_cont has no age groups rather than failing", {
  d <- read.csv(raw_export(), check.names = FALSE)
  d$age_cont <- NULL
  f <- tempfile(fileext = ".csv"); write.csv(d, f, row.names = FALSE)
  out <- soft_launch_data(f)$all
  expect_true(all(is.na(out$age_group)))
  expect_false("age_cont" %in% names(out))
})

test_that("agency codes are labelled from the .sav, in code order, and a code without a label stops", {
  labels <- c(Man = 1, Vrouw = 2)
  x <- label_codes(c(2, 1, 2, NA), labels)
  expect_equal(as.character(x), c("Vrouw", "Man", "Vrouw", NA))
  expect_equal(levels(x), c("Man", "Vrouw"))
  # only the codes that occur become levels, as with the raw codes
  expect_equal(levels(label_codes(c(98, 1), c(D66 = 1, PVV = 2, `Niet-stemmers` = 98))),
               c("D66", "Niet-stemmers"))
  expect_error(label_codes(c(1, 3), labels), "no label")
})
