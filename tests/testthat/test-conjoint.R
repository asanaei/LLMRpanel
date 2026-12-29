test_that("A conjoint task needs distinct attribute names and at least two profiles", {
  expect_error(conjoint_design(list(cost = 1:2, cost = 2:3)))
  expect_error(conjoint_design(list(task = 1:2, size = 1:3)))
  design <- conjoint_design(list(cost = 1:2, size = 1:3), profiles_per_task = 1)
  expect_error(conjoint_instrument(design))
})

test_that("Conjoint effects use the profiles each respondent saw", {
  set.seed(110)
  design <- conjoint_design(list(cost = c("high", "low"), size = c("S", "L")), n_tasks = 4)
  expect_s3_class(design, "conjoint_design")
  expect_output(print(design), "conjoint_design")
  expect_equal(nrow(design$profiles), 8)
  # Choosing low cost and skipping ties gives a unit effect on the usable tasks.
  choose <- function(experiments, ...) {
    experiments$response_text <- vapply(experiments$profiles, function(pair) {
      low <- which(pair$cost == "low")
      if (length(low) == 1L) paste("Profile", low) else NA_character_
    }, "")
    experiments
  }
  r <- panel_administer(sample_panel(8), conjoint_instrument(design),
                        sample_config(), .runner = choose)
  expect_equal(nrow(r$data), 32)
  expect_gt(length(unique(r$data$profiles[r$data$item_id == "task_1"])), 1)
  effects <- conjoint_amce(r)
  expect_s3_class(effects, "conjoint_amce")
  expect_output(print(effects), "conjoint_amce")
  expect_s3_class(effects[, "estimate"], "tbl_df")
  expect_equal(effects$estimate[match(c("high", "low", "L"), effects$level)], c(0, 1, 0))
  expect_true(is.na(effects$std_error[effects$level == "high"]))
  expect_equal(effects$n_dropped_na[1], sum(is.na(r$data$response)))
  expect_equal(effects$n_profiles[1], 2 * sum(!is.na(r$data$response)))
  expect_error(panel_benchmark(r, data.frame(item_id = "task_1", response = "Profile 1", share = 1)))
})

test_that("Respondents with only failed requests count toward the total but supply no estimates", {
  set.seed(42)
  design <- conjoint_design(list(cost = 1:2, size = c("S", "L")), n_tasks = 3)
  r <- panel_administer(sample_panel(6), conjoint_instrument(design), sample_config(),
                        .runner = replies("Profile 1", rep(c(FALSE, rep(TRUE, 5)), each = 3)))
  expect_warning(effects <- conjoint_amce(r))
  expect_equal(effects$n_respondents[1], 6)
  expect_equal(effects$n_execution_failures[1], 3)
  expect_equal(attr(effects, "n_clusters"), 5)
  expect_true(all(is.finite(effects$std_error[effects$level %in% c("2", "L")])))
  r$data$success <- FALSE
  expect_error(conjoint_amce(r))
})
