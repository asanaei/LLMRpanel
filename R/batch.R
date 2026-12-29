#' Administer a panel asynchronously through the batch API
#'
#' Submits one request per persona and item to a provider's batch API and returns
#' a job handle. Use [panel_batch_status()] to inspect the job and
#' [panel_batch_fetch()] to retrieve completed results. Provider services
#' determine prices and completion times.
#'
#' One configuration applies to the whole batch. Keep the saved job
#' private because it contains the questions and persona text. To save
#' a job, use [LLMR::llm_api_key_env()] without a fallback value.
#'
#' @param panel A [panel_from_margins()] / [panel_from_data()] /
#'   [panel_from_personas()] result.
#' @param instrument A [panel_instrument()].
#' @param config An `LLMR::llm_config()` for a generative model that
#'   [LLMR::llm_batch_submit()] supports.
#' @param state_path Optional path for the job's RDS file. The function checks
#'   before submission that it can write the file in an existing directory.
#' @param max_calls Integer. If the run would make more than this many calls, it
#'   stops unless `confirm = TRUE`. Default 5000.
#' @param confirm Logical. Set `TRUE` to proceed past `max_calls`.
#' @return A `panel_batch_job` handle.
#' @seealso [panel_batch_fetch()], [panel_batch_status()],
#'   [panel_administer()].
#' @examples
#' # Three personas and one item make a batch of three requests.
#' panel <- panel_from_margins(list(party = c(left = .5, right = .5)), n = 3)
#' instrument <- panel_instrument(item_likert("wk4", "A four-day work week helps."))
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' state <- file.path(tempdir(), "panel_job.rds")
#'
#' \donttest{
#' if (nzchar(Sys.getenv("GROQ_API_KEY"))) {
#'   job <- panel_batch_submit(panel, instrument, cfg, state_path = state)
#'   panel_batch_status(job)
#' }
#' }
#' @export
panel_batch_submit <- function(panel, instrument, config, state_path = NULL,
                               max_calls = 5000L, confirm = FALSE) {
  exps <- .panel_build_grid(panel, instrument, config)
  .panel_preflight(nrow(exps), max_calls, confirm)
  if (!is.null(state_path)) {
    handle <- config$api_key
    if (!is.list(handle) || !identical(handle$kind, "env") ||
        !is.null(handle$default) || !is.null(handle$value)) {
      abort(paste(
        "`state_path` cannot store a literal API key or a fallback value.",
        "Use an environment variable with `api_key = LLMR::llm_api_key_env(\"VARNAME\")`."))
    }
    .check_item_text(state_path, "state_path")
    # Leave existing files intact. Exclusive creation tests the exact
    # destination, including the file name, before a paid submission.
    writable <- if (file.exists(state_path)) {
      utils::file_test("-f", state_path) && file.access(state_path, 2L) == 0L
    } else if (dir.exists(dirname(state_path))) {
      tryCatch({
        probe <- suppressWarnings(file(state_path, open = "wbx"))
        close(probe)
        file.remove(state_path)
      }, error = function(e) FALSE)
    } else {
      FALSE
    }
    if (!writable) {
      abort(sprintf("`state_path` is '%s'. Choose a writable file in an existing directory.",
                    state_path))
    }
  }

  run_meta <- .panel_meta(panel, instrument, config)
  cli::cli_inform("Submitting {nrow(exps)} call(s) to the batch API.")
  submitted <- LLMR::llm_batch_submit(config, exps$messages, state_path = NULL)
  exps$request_id <- submitted$custom_ids %||% exps$request_id
  columns <- c("request_id", "persona_id", "item_id", "type", "item_position",
               "option_order", "model", "provider", "profiles")
  job <- structure(
    list(job = submitted, meta = exps[, intersect(columns, names(exps))],
         panel = panel, instrument = instrument,
         submitted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
         messages = exps$messages, run_meta = run_meta),
    class = "panel_batch_job")
  if (!is.null(state_path)) {
    tryCatch(saveRDS(job, state_path), error = function(e) {
      warning(sprintf(paste(
        "The provider accepted the job but saving `state_path` %s failed (%s).",
        "Save the returned job with saveRDS() before closing R."),
        state_path, conditionMessage(e)), call. = FALSE)
    })
  }
  job
}

#' Check the status of a panel batch job
#'
#' @param job A [panel_batch_submit()] job or its saved `state_path`.
#' @return A one-row tibble from [LLMR::llm_batch_status()].
#' @seealso [panel_batch_submit()], [panel_batch_fetch()].
#' @examples
#' # Pass the saved path to check progress in another session.
#' state <- file.path(tempdir(), "panel_job.rds")
#' \donttest{
#' if (file.exists(state)) {
#'   panel_batch_status(state)
#' }
#' }
#' @export
panel_batch_status <- function(job) {
  if (is.character(job) && length(job) == 1L) job <- readRDS(job)
  stopifnot(inherits(job, "panel_batch_job"))
  LLMR::llm_batch_status(job$job)
}

#' Fetch and parse a completed panel batch job
#'
#' The function fetches batch results and returns a `panel_responses`
#' object as described in [panel_administer()]. It matches replies by
#' request ID and returns them in submission order. Each omitted request
#' has `success = FALSE` and an explanation in `error_message`.
#' `meta$omitted` counts these requests.
#'
#' `meta$served_models` gives the model IDs that LLMR recorded in
#' submission order. An unknown model has value `NA`.
#'
#' @param job A [panel_batch_submit()] job or its saved `state_path`.
#' @return A `panel_responses` object.
#' @seealso [panel_batch_submit()], [panel_batch_status()].
#' @examples
#' # Fetch the answers after the provider reports completion.
#' state <- file.path(tempdir(), "panel_job.rds")
#' \donttest{
#' if (file.exists(state)) {
#'   responses <- panel_batch_fetch(state)
#' }
#' }
#' @export
panel_batch_fetch <- function(job) {
  if (is.character(job) && length(job) == 1L) job <- readRDS(job)
  stopifnot(inherits(job, "panel_batch_job"))

  fetched <- LLMR::llm_batch_fetch(job$job)
  if (!("custom_id" %in% names(fetched))) {
    abort("Batch results lack `custom_id`; cannot align to the panel grid.")
  }
  if (anyDuplicated(fetched$custom_id)) {
    abort("Batch results contain duplicate `custom_id` values.")
  }
  if (!"response_text" %in% names(fetched)) {
    abort(sprintf(paste(
      "`job` returned columns %s without `response_text`.",
      "Check the batch output and fetch results with a `response_text` column."),
      paste(names(fetched), collapse = ", ")))
  }
  res <- job$meta
  index <- match(res$request_id, fetched$custom_id)
  for (nm in intersect(names(fetched), .panel_response_fields)) {
    res[[nm]] <- fetched[[nm]][index]
  }
  missing <- is.na(index)
  omitted <- missing
  # LLMR can return a failure row for a request the provider omitted.
  if ("error_message" %in% names(res)) {
    omitted <- omitted | res$error_message %in% "not returned by provider"
  }
  if (any(omitted)) {
    if (!"success" %in% names(res)) res$success <- NA
    if (!"error_message" %in% names(res)) res$error_message <- NA_character_
    res$success[omitted] <- FALSE
    res$error_message[missing] <- "not returned by provider"
  }
  if (any(missing)) {
    warning(sprintf("The provider omitted %d of %d submitted requests.",
                    sum(missing), nrow(res)), call. = FALSE)
  }
  meta <- job$run_meta %||% list(time = job$submitted_at)
  meta$omitted <- sum(omitted)
  meta$adjustments <- job$job$adjustments
  # Fetch always contacts the provider. LLMR can reuse these replies on
  # a subsequent synchronous administration.
  meta$reused <- rep(FALSE, nrow(res))
  meta$served_models <- attr(fetched, "model_version", exact = TRUE)
  res$messages <- job$messages %||% rep(list(NA_character_), nrow(res))
  .panel_parse_responses(res, job$instrument, job$panel, meta)
}

#' @export
print.panel_batch_job <- function(x, ...) {
  cat(sprintf("<panel_batch_job | %d call(s) | provider: %s | submitted %s>\n",
              nrow(x$meta), x$job$provider %||% "?", x$submitted_at))
  cat("  fetch with panel_batch_fetch(); check with panel_batch_status().\n")
  invisible(x)
}
