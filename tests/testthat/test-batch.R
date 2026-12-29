test_that("A saved batch connects replies by ID and retains the submitted settings", {
  state <- tempfile(fileext = ".rds")
  changed <- tibble::tibble(param = "temperature", action = "dropped")
  local_mocked_bindings(
    llm_batch_submit = function(config, messages, ...) {
      list(custom_ids = c("one", "two"), config = config,
           adjustments = list(changed, changed))
    },
    llm_batch_status = function(job) tibble::tibble(status = "completed"),
    llm_batch_fetch = function(job) {
      data <- data.frame(custom_id = rev(job$custom_ids), response_text = c("C", "B"))
      # LLMR keeps the model IDs in submission order.
      attr(data, "model_version") <- c("served", NA_character_)
      data
    },
    .package = "LLMR"
  )
  job <- panel_batch_submit(sample_panel(), ballot(), sample_config(temperature = 1), state)
  expect_s3_class(job, "panel_batch_job")
  expect_output(print(job), "panel_batch_job")
  expect_identical(panel_batch_status(state)$status, "completed")
  r <- panel_batch_fetch(state)
  expect_identical(r$data$response, c("B", "C"))
  expect_identical(r$requests$messages, job$messages)
  expect_identical(r$meta$served_models, c("served", NA_character_))
  expect_identical(r$meta$adjustments, list(changed, changed))
})

test_that("Missing batch replies count as failures and duplicate IDs stop the fetch", {
  rows <- data.frame(custom_id = "two", response_text = "A", success = TRUE)
  local_mocked_bindings(
    llm_batch_submit = function(...) list(custom_ids = c("one", "two")),
    llm_batch_fetch = function(job) rows, .package = "LLMR")
  job <- panel_batch_submit(sample_panel(), ballot(), sample_config())
  expect_warning(r <- panel_batch_fetch(job))
  expect_identical(r$data$success, c(FALSE, TRUE))
  expect_identical(r$data$response, c(NA, "A"))
  expect_identical(r$meta$omitted, 1L)
  expect_true(all(is.na(r$meta$served_models)))
  rows <- rbind(rows, rows)
  expect_error(panel_batch_fetch(job))
})

test_that("An unsafe or unwritable state file stops the batch before submission", {
  sent <- FALSE
  local_mocked_bindings(llm_batch_submit = function(...) {
    sent <<- TRUE
    list()
  }, .package = "LLMR")
  path <- tempfile()
  literal <- suppressWarnings(sample_config(api_key = "example value"))
  expect_error(panel_batch_submit(sample_panel(), ballot(), literal, path))
  expect_false(file.exists(path))
  expect_error(panel_batch_submit(sample_panel(), ballot(), sample_config(),
                                  file.path(path, "job.rds")))
  expect_error(panel_batch_submit(sample_panel(), ballot(), sample_config(), max_calls = 1))
  expect_false(sent)
})
