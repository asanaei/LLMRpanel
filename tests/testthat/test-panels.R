test_that("A margin with zero weight is never drawn and templates expand once", {
  p <- panel_from_margins(list(group = c("{city}" = 2, B = 0), city = c(Austin = 1)),
                          3, "{group} in {city}")
  expect_s3_class(p, "silicon_panel")
  expect_output(print(p), "silicon_panel")
  expect_identical(p$persona, rep("{city} in Austin", 3))
  expect_identical(p$persona_id, 1:3)
  expect_false(inherits(tibble::as_tibble(p), "silicon_panel"))
})

test_that("Invalid margins, fractional sizes and unknown fields stop a draw", {
  expect_error(panel_from_margins(list(age = c(young = 0, old = 0)), 3))
  expect_error(panel_from_margins(list(age = c(young = -1, old = 2)), 3))
  expect_error(sample_panel(1.5))
  expect_error(panel_from_margins(list(age = c(young = 1)), 3, "{income}"))
  expect_error(panel_from_data(data.frame(persona_id = 1, age = 42), 1))
})

test_that("Microdata draws keep whole rows and report weighted source margins", {
  people <- data.frame(age = c(24, 35, 60), town = c("A", "B", "C"), w = c(0, 1, 3))
  set.seed(42)
  p <- panel_from_data(people, 8, "{age} in {town}", weights = "w")
  rows <- attr(p, "source_rows")
  expect_true(all(rows %in% 2:3))
  expect_identical(p$persona, paste(people$age[rows], "in", people$town[rows]))
  expect_equal(as.numeric(attr(p, "margins")$town), c(0, .25, .75))
  plain <- panel_from_data(people, 1, weights = "w")
  expect_false(grepl("w:", plain$persona, fixed = TRUE))
  expect_error(panel_from_data(people, 1, "{w}", columns = c("age", "w"), weights = "w"))
})

test_that("Only selected respondent fields reach the model", {
  people <- data.frame(age = 40, case_id = "private", vote = "yes", income = "high")
  frame <- as_persona_frame(people, questions = c(vote = "School funding"),
                            demographics = "age", answers = c("vote", "case_id"))
  expect_output(print(frame), "persona_frame")
  saved <- frame
  class(saved) <- c("persona_frame", "data.frame")
  expect_output(print(saved), "persona_frame")
  p <- panel_from_data(frame, 1)
  expect_match(p$persona, "School funding.*yes")
  expect_false(grepl("private|high", p$persona))
  expect_error(as_persona_frame(people, answers = "absent"))
  expect_error(panel_from_personas(people, columns = "absent"))
})

test_that("Selected survey rows stay traceable after subsetting and relabeling", {
  people <- LLMRpanel::anes_2024_personas
  p <- panel_from_personas(people, rows = c(3, 9, 2), columns = "demo_age")
  expect_identical(p$demo_age, people$demo_age[c(3, 9, 2)])
  expect_false(any(grepl("Party identification", p$persona)))
  p <- p[c(2, 1), ]
  p$persona_id <- c("first", "second")
  result <- panel_administer(p, ballot(), sample_config(), .runner = replies("A"))
  expect_identical(result$meta$source_rows, c(9L, 3L))
  expect_identical(result$meta$fields, "demo_age")
})

test_that("Weighted draws respect the selected pool and the limit on distinct rows", {
  people <- data.frame(age = 20:23)
  p <- panel_from_personas(people, n = 1, rows = function(x) x$age > 20,
                            weights = c(0, 1, 0))
  expect_identical(attr(p, "source_rows"), 3L)
  expect_error(panel_from_personas(people, rows = 1.5))
  expect_error(panel_from_personas(people, n = 2, weights = c(1, 0, 0, 0)))
  expect_warning(all_rows <- panel_from_personas(people, n = 4, weights = 1:4))
  expect_setequal(attr(all_rows, "source_rows"), 1:4)
  expect_warning(repeated <- panel_from_personas(people, n = 2, rows = 4))
  expect_identical(attr(repeated, "source_rows"), c(4L, 4L))
})

test_that("Survey codes use their labels and scale endpoints and omit declared missing values", {
  people <- data.frame(age = 21:23)
  people$policy <- structure(c(1, 5, 98), labels = c("1. Less" = 1, "7. More" = 7,
                                                    "Skipped" = 98), na_values = 98)
  expect_message(p <- panel_from_personas(people, questions = c(policy = "Services")))
  expect_match(p$persona[1], "Services.*Less")
  expect_match(p$persona[2], "5.*1.*Less.*7.*More")
  expect_false(grepl("Services|Skipped", p$persona[3]))
})

test_that("Missing labels are omitted while substantive answers with the same words survive", {
  people <- data.frame(age = 31:32, reply = factor(c("Refused", "I refused to move")))
  frame <- as_persona_frame(people, questions = c(reply = "Reason"))
  expect_message(p <- panel_from_personas(frame))
  expect_false(grepl("Reason", p$persona[1]))
  expect_match(p$persona[2], "I refused to move")
  kept <- panel_from_personas(frame, na_strings = character())
  expect_match(kept$persona[1], "Refused")
  labels <- c("\u0646\u0645\u06cc\u200c\u062f\u0627\u0646\u0645",
              "\u0644\u0627 \u0623\u0639\u0631\u0641", "Refus\u00e9")
  answers <- paste0(labels, c("\u060c \u0634\u0627\u06cc\u062f",
                              "\u060c \u0644\u0643\u0646", " \u00e0 No\u00ebl"))
  data <- data.frame(age = "40-49", q = c(
    labels, answers, "Refused\u060c \u0628\u0644\u0647", "Refused: \u00e9"))
  expect_message(p <- panel_from_personas(data, questions = c(q = "Reason"),
                                           na_strings = c("Refused", labels)))
  expect_false(any(grepl("Reason", p$persona[1:3])))
  expect_true(all(mapply(grepl, data$q[4:8], p$persona[4:8], MoreArgs = list(fixed = TRUE))))
})
