test_that("Benchmark shares exclude invalid answers and include every offered option", {
  r <- panel_administer(sample_panel(4), ballot(), sample_config(),
                        .runner = replies(c("A", "B", "other", "C"), c(TRUE, TRUE, TRUE, FALSE)))
  human <- data.frame(item_id = "vote", response = c("A", "B"), share = c(.75, .25))
  compared <- panel_benchmark(r, human, "City survey")
  b <- compared$benchmark
  rows <- match(c("A", "B", "C"), b$table$response)
  expect_equal(b$table$share_silicon[rows], c(.5, .5, 0))
  expect_equal(b$table$share_human[rows], c(.75, .25, 0))
  expect_equal(b$mean_abs_dev, .5 / 3)
  expect_equal(b$nonresponse$nonresponse_rate, 1 / 3)
  expect_equal(b$nonresponse$execution_failure_rate, .25)
  expect_identical(LLMR::diagnostics(compared)$benchmark_state, "BENCHMARKED")
  expect_match(LLMR::report(compared)[1], "City survey")
  skip_if_not_installed("ggplot2")
  expect_s3_class(plot(compared), "ggplot")
})

test_that("Partial benchmarks report coverage and reject invalid distributions", {
  instrument <- panel_instrument(list(ballot()$items[[1]], item_likert("trust", "Trust?")))
  r <- panel_administer(sample_panel(), instrument, sample_config(), .runner = replies("A"))
  human <- data.frame(item_id = "vote", response = "A", share = 1)
  d <- LLMR::diagnostics(panel_benchmark(r, human))
  expect_true(all(d$benchmark_state == "PARTIALLY BENCHMARKED"))
  expect_equal(c(d$items_covered[1], d$items_total[1]), c(1, 2))
  expect_error(panel_benchmark(r, transform(human, share = .3)))
  expect_error(panel_benchmark(r, transform(human, response = "D")))
  expect_error(panel_benchmark(r, transform(rbind(human, human), share = .5)))
})

test_that("An unanswered item has unknown shares and a failed item cannot be benchmarked", {
  human <- data.frame(item_id = "vote", response = "A", share = 1)
  r <- panel_administer(sample_panel(), ballot(), sample_config(), .runner = replies("other"))
  b <- panel_benchmark(r, human)$benchmark
  expect_true(all(is.na(b$table$share_silicon)))
  expect_true(is.na(b$mean_abs_dev))
  r$data$success <- FALSE
  expect_error(panel_benchmark(r, human))
})

test_that("The order test detects a consistent preference for the first option", {
  set.seed(110)
  instrument <- panel_instrument(item_choice("q", "Choose.", c("A", "B")))
  first <- function(experiments, ...) {
    experiments$response_text <- substr(experiments$option_order, 1, 1)
    experiments
  }
  r <- panel_administer(sample_panel(36), instrument, sample_config(), .runner = first)
  expect_lt(panel_bias_audit(r)$order_effect_p, .01)
  r$data <- r$data[1:4, ]
  small <- panel_bias_audit(r)
  expect_true(is.na(small$order_effect_p))
  expect_false(is.na(small$order_test_note))
})

test_that("Saved responses without a request record still print and report", {
  r <- panel_administer(sample_panel(), ballot(), sample_config(), .runner = replies("A"))
  r$requests <- r$meta <- r$instrument$prompt_templates <- NULL
  file <- tempfile()
  saveRDS(r, file)
  saved <- readRDS(file)
  expect_output(print(saved), "panel_responses")
  expect_match(LLMR::report(saved)[1], "NOT BENCHMARKED")
})
