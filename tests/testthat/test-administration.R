test_that("Replies and model records follow request IDs even when a runner changes row order", {
  dropped <- tibble::tibble(param = "temperature", action = "dropped")
  runner <- function(experiments, ...) {
    experiments$response_text <- c("A", "B", "C")
    experiments$response <- list(
      list(model_version = "served-a", adjustments = dropped, reused = TRUE),
      list(model_version = "served-b", adjustments = dropped[0, ]), NULL)
    experiments[3:1, ]
  }
  r <- panel_administer(sample_panel(3), ballot(), sample_config(temperature = .5),
                        .runner = runner)
  expect_s3_class(r, "panel_responses")
  expect_identical(tibble::as_tibble(r), r$data)
  expect_identical(r$data$persona_id, 1:3)
  expect_identical(r$data$response, c("A", "B", "C"))
  expect_identical(r$meta$served_models, c("served-a", "served-b", NA_character_))
  expect_identical(r$meta$adjustments, list(dropped, dropped[0, ], NA))
  expect_identical(r$meta$reused, c(TRUE, NA, NA))
  expect_match(paste(LLMR::report(r), collapse = " "), "served-a.*served-b.*temperature")
})

test_that("Requests carry only the generation settings the caller declared", {
  for (config in list(sample_config(), sample_config(temperature = 0, max_tokens = 64L))) {
    sent <- NULL
    record <- function(experiments, ...) {
      sent <<- lapply(experiments$config, function(x) x$model_params)
      expect_identical(list(...), list(tries = 2L))
      experiments$response_text <- "A"
      experiments
    }
    r <- panel_administer(sample_panel(), ballot(), config, .runner = record, tries = 2L)
    expect_identical(sent, rep(list(config$model_params), 2))
    expect_identical(r$meta$settings$model_params, config$model_params)
    expect_false("config" %in% names(r$requests))
    expect_named(r$requests$messages[[1]], c("system", "user"))
  }
})

test_that("The runner must account for each request exactly once", {
  invalid <- function(experiments, rows) {
    experiments$response_text <- "B"
    experiments[rows, ]
  }
  for (rows in list(1, c(1, 1))) {
    expect_error(panel_administer(sample_panel(), ballot(), sample_config(),
                                  .runner = invalid, rows = rows))
  }
})

test_that("Invalid personas and unconfirmed large runs stop before the runner starts", {
  calls <- 0L
  runner <- function(experiments, ...) {
    calls <<- calls + 1L
    experiments$response_text <- "C"
    experiments
  }
  run <- function(p, ...) panel_administer(p, ballot(), sample_config(), .runner = runner, ...)
  p <- sample_panel()
  expect_error(run(p, max_calls = 1), "max_calls")
  p$persona_id <- c(1L, 1L)
  expect_error(run(p))
  p <- sample_panel()
  p$persona[1] <- " "
  expect_error(run(p))
  expect_identical(calls, 0L)
  run(sample_panel(), max_calls = 1, confirm = TRUE)
  expect_identical(calls, 1L)
})

test_that("Blank text and failed calls cannot become answers", {
  survey <- panel_instrument(list(item_open("why", "Why?"), ballot()$items[[1]]))
  r <- panel_administer(sample_panel(), survey, sample_config(),
                        .runner = replies(c(" ", "A", "fine", "other"), c(TRUE, FALSE, TRUE, TRUE)))
  expect_identical(r$data$response, c(NA, NA, "fine", NA))
  expect_identical(r$data$response_text[2], "A")
  a <- panel_bias_audit(r)
  vote <- a[a$item_id == "vote", ]
  expect_equal(c(vote$execution_failures, vote$parse_failures), c(1, 1))
  expect_true(all(is.na(a$order_effect_p) & !is.na(a$order_test_note)))
})

test_that("Usage distinguishes unreported tokens from zero and prices recorded tokens", {
  runner <- function(experiments, ...) {
    experiments$response_text <- "A"
    experiments$sent_tokens <- c(5L, NA_integer_)
    experiments$rec_tokens <- c(2L, 0L)
    experiments$duration <- c(.1, .2)
    experiments$success <- TRUE
    experiments
  }
  price <- data.frame(model = "example-model", input = 1, output = 2)
  expect_message(r <- panel_administer(sample_panel(), ballot(), sample_config(),
                                       price_table = price, tokens_per_call = c(500, 250),
                                       .runner = runner), "0[.]002")
  usage <- panel_usage(r)
  expect_equal(usage$n_unknown_tokens, 1)
  expect_equal(usage$duration_s, .3)
  r$usage$sent_tokens[2] <- 3L
  expect_equal(panel_usage(r, price)$cost_estimate, 12e-6)
  bare <- panel_administer(sample_panel(), ballot(), sample_config(), .runner = replies("B"))
  expect_equal(nrow(panel_usage(bare)), 0)
})
