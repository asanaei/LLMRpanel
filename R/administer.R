#' Administer an instrument to a panel
#'
#' Each request puts the persona in the system message and one item
#' in the user message. The user message includes any response options.
#' [panel_items] describes how the package matches replies. The function
#' sets `response` to `NA` for a failed request and keeps any text the
#' runner returns in `response_text`.
#'
#' @param panel A result from [panel_from_margins()], [panel_from_data()],
#'   or [panel_from_personas()].
#' @param instrument A [panel_instrument()] object.
#' @param config An `LLMR::llm_config()` for a generative model.
#' @param max_calls Maximum number of planned requests before confirmation
#'   is required. The default is 5000.
#' @param confirm Set `TRUE` to proceed when the request count exceeds
#'   `max_calls`.
#' @param price_table,tokens_per_call Supply both to estimate cost before
#'   sending requests. Use a table with `model`, `input` and `output` columns
#'   and prices per million tokens. Give `tokens_per_call` as
#'   `c(input, output)` for a single estimate or as a total for a range
#'   from the cheaper rate to the more expensive one. A one-row table
#'   applies to any model. A message flags a name mismatch.
#' @param .runner Optional function `(experiments, ...)` for offline or
#'   external execution. It receives a data frame with `config` and
#'   `messages` list-columns and returns the experiment rows with
#'   `request_id` and `response_text`. Each submitted request identifier
#'   must occur once. Returned rows may be reordered. The default uses
#'   [LLMR::call_llm_par()]. Keep its `response` list-column to record
#'   which model answered and how LLMR changed the settings.
#' @param ... Passed to the runner.
#' @return A `panel_responses` object.
#'
#'   - `data` contains one row per persona-item pair. Its identifiers are
#'     `persona_id`, `item_id`, and `type`.
#'   - `item_position` is the item's fixed, 1-based instrument position.
#'     `option_order` records displayed options separated by `|`. If an
#'     option contains `|`, the record gives the positions in the supplied
#'     option vector, separated by commas. For example, `2,1` means the
#'     second option appeared first.
#'   - `response` contains the matched option or open-item text. `score`
#'     gives the 1-based position on a Likert item's supplied scale.
#'   - `response_text`, `response_id`, `success`, `error_message`,
#'     `finish_reason`, `model`, and `provider` record execution details.
#'     `response_id` links the row to the provider's record. The object
#'     keeps model versions and creation times when the runner supplies them.
#'   - Conjoint administrations include recorded profile draws in a
#'     `profiles` list-column.
#'   - `panel` and `instrument` retain the supplied study objects.
#'     `benchmark` is `NULL` until [panel_benchmark()] is called.
#'   - `usage` retains available token or duration records and their
#'     execution identifiers. It is `NULL` when no usage fields were
#'     returned.
#'   - `requests` lists requests in submission order. Its `messages` column
#'     includes the rendered persona. The table omits the configuration.
#'   - `meta` records the declared model and selected generation settings, the
#'     sentences in `prompt_templates`, the fields shown, and the sampling
#'     details. `rows` lists the row numbers in the sampling pool.
#'     `source_rows` gives the source row number for each persona in panel order.
#'     The function warns and records `NA` when it cannot trace a persona
#'     to its source row.
#'     `weights` records the supplied values in pool order when used.
#'     The metadata also records the missing value patterns, start time and
#'     versions of R and the packages. The record omits credentials and
#'     transport settings. `meta$settings$hooks` lists the names of any
#'     functions supplied in [LLMR::llm_config()] to change the HTTP request
#'     (`req_builder`), request body (`request_modifier`) or reply
#'     (`response_modifier`).
#'   - `meta$served_models` gives the model IDs the provider reported in
#'     request order. `meta$reused` marks replies read from a log.
#'     Each entry in `meta$adjustments` holds the table of changes from
#'     [LLMR::call_llm()]. An empty table means LLMR made no changes.
#'     `NA` marks missing records.
#' @details
#' Each row of `panel` needs nonempty persona text and a unique `persona_id`.
#'
#' Each request presents one item on its own. Instrument position gives
#' the item's place in the supplied instrument.
#'
#' With `"option_order"` randomization, choice options are permuted for
#' each request. Likert scales retain their supplied order or are reversed,
#' each with probability one-half. Likert scores always use the supplied
#' scale order.
#'
#' To keep every model call with its full reply, call
#' `LLMR::llm_log_enable("study.jsonl")` before you administer the
#' instrument. [LLMR::llm_log_read()] opens the file as a data frame. With
#' `reuse = TRUE`, a second run with the same seed takes the replies it
#' finds in the file and sends only the rest.
#' @examples
#' set.seed(110)
#' panel <- panel_from_margins(
#'   list(party = c(left = .5, right = .5)), n = 6
#' )
#' instrument <- panel_instrument(
#'   item_likert("wk4", "A four-day work week would benefit society.")
#' )
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' runner <- function(experiments, ...) {
#'   experiments$response_text <- "agree"
#'   experiments
#' }
#' responses <- panel_administer(
#'   panel, instrument, cfg, .runner = runner
#' )
#' responses$data
#' @export
panel_administer <- function(panel, instrument, config, max_calls = 5000L,
                             confirm = FALSE, price_table = NULL,
                             tokens_per_call = NULL, .runner = NULL, ...) {
  runner <- .runner %||% LLMR::call_llm_par
  exps <- .panel_build_grid(panel, instrument, config)
  .panel_preflight(nrow(exps), max_calls, confirm, price_table, tokens_per_call,
                   model = config$model)

  meta <- .panel_meta(panel, instrument, config)
  res <- runner(exps, ...)
  out <- .panel_align_grid(exps, res)
  .panel_parse_responses(out, instrument, panel, meta)
}

.panel_align_grid <- function(exps, res) {
  if (!is.data.frame(res) || !"response_text" %in% names(res)) {
    abort("`.runner` returned no `response_text` column. Return a data frame with one reply per request.")
  }
  returned_ids <- if ("request_id" %in% names(res)) {
    as.character(res$request_id)
  } else {
    character(0)
  }
  valid_ids <- length(returned_ids) == nrow(exps) &&
    !anyNA(returned_ids) && !anyDuplicated(returned_ids) &&
    setequal(returned_ids, exps$request_id)
  if (!valid_ids) {
    abort(paste(
      "The runner must return the exact submitted `request_id` set,",
      "with each id appearing once."))
  }
  res <- res[match(exps$request_id, returned_ids), , drop = FALSE]
  # Keep the submitted assignments even if the runner returns other values.
  out <- exps
  for (nm in intersect(names(res), .panel_response_fields)) {
    out[[nm]] <- res[[nm]]
  }
  out
}

.panel_response_fields <- c(
  "response_text", "response_id", "response", "success", "error_message",
  "finish_reason", "model_version",
  "sent_tokens", "rec_tokens", "total_tokens", "reasoning_tokens",
  "cached_tokens", "duration", "duration_s", "created_at",
  "status_code", "error_code")

.check_panel <- function(panel) {
  if (!inherits(panel, "silicon_panel") || !nrow(panel)) {
    abort("`panel` must be a silicon_panel with at least one persona.")
  }
  ids <- panel[["persona_id"]]
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids)) {
    bad <- unique(ids[is.na(ids) | duplicated(ids)])
    abort(sprintf("`panel$persona_id` has missing or repeated values (%s). Give each persona a unique ID.",
                  .show_value(bad)))
  }
  text <- panel[["persona"]]
  if (is.null(text)) abort("`panel$persona` is NULL. Supply a column of persona text.")
  empty <- is.na(text) | !nzchar(trimws(text, whitespace = "[\\h\\v]"))
  if (any(empty)) {
    abort(sprintf(paste(
      "`panel$persona` has missing or empty text (%s) for persona_id %s.",
      "Supply persona text or remove those rows."),
      .show_value(unique(text[empty])), .show_value(ids[empty])))
  }
}

.panel_meta <- function(panel, instrument, config) {
  params <- config$model_params
  generation <- c("temperature", "top_p", "top_k", "seed", "max_tokens",
                  "max_completion_tokens", "max_output_tokens", "stop",
                  "stop_sequences", "frequency_penalty", "presence_penalty",
                  "reasoning_effort", "thinking", "thinking_budget",
                  "include_thoughts", "logprobs", "top_logprobs", "n",
                  "verbosity", "min_p", "repeat_penalty", "repetition_penalty",
                  "response_format", "json_schema", "response_schema",
                  "response_json_schema", "response_mime_type", "tools", "tool_choice")
  # Structured settings may contain nested lists. Keep plain data without
  # copying executable objects, custom attributes or authentication fields.
  setting <- function(x) {
    if (is.object(x) || !typeof(x) %in% c("list", "logical", "integer", "double", "character")) {
      return(NULL)
    }
    keys <- names(x)
    attributes(x) <- NULL
    if (!is.null(keys)) {
      names(x) <- keys
      sensitive <- grepl(paste0(
        "authorization|authentication|^auth$|credential|secret|password|passwd|",
        "token$|key$|header|cookie|api_url|base_url"), keys, ignore.case = TRUE)
      x <- x[!sensitive]
    }
    if (is.list(x)) x <- Filter(Negate(is.null), lapply(x, setting))
    x
  }
  declared <- params[intersect(names(params), generation)]
  declared <- Filter(Negate(is.null), lapply(declared, setting))
  hooks <- intersect(names(params), c("req_builder", "request_modifier", "response_modifier"))
  design <- attr(panel, "design")
  source_rows <- attr(panel, "source_rows")
  if (!is.null(source_rows) || !is.null(design$rendered) ||
      isTRUE(attr(panel, "source") %in% c("microdata", "personas"))) {
    index <- design$index %||% seq_along(source_rows)
    source_rows <- source_rows[index]
    rendered <- design$rendered
    if (is.null(rendered) || length(source_rows) != length(rendered)) {
      source_rows <- rep(NA_integer_, nrow(panel))
    } else if (!identical(panel$persona, rendered)) {
      # Some table operations copy attributes without subsetting them.
      # A text shared by different source rows cannot identify the draw.
      distinct <- unique(data.frame(rendered, source_rows))
      ambiguous <- distinct$rendered[duplicated(distinct$rendered)]
      source_rows <- source_rows[match(panel$persona, rendered)]
      source_rows[panel$persona %in% ambiguous] <- NA_integer_
    }
    if (anyNA(source_rows)) {
      warning(sprintf(paste(
        "Cannot trace %d persona(s) to source rows. Their source rows are NA.",
        "Rebuild the panel from the source data to recover the field record."),
        sum(is.na(source_rows))), call. = FALSE)
    }
  }
  list(format_version = 1L, time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
       versions = c(R = as.character(getRversion()),
                    LLMR = as.character(getNamespaceVersion("LLMR")),
                    LLMRpanel = as.character(getNamespaceVersion("LLMRpanel"))),
       settings = list(provider = as.character(config$provider),
                       model = as.character(config$model), model_params = declared,
                       no_change = config$no_change, hooks = hooks),
       prompt_templates = instrument$prompt_templates %||% .panel_sentences,
       randomize = instrument$randomize, persona_template = design$persona_template,
       fields = design$fields, rows = design$rows,
       source_rows = source_rows,
       weights = design$weights, weight_column = design$weight_column,
       sampled = design$sampled, na_strings = design$na_strings)
}

# Request IDs link batch replies to their assignments when replies arrive
# out of order.
.panel_build_grid <- function(panel, instrument, config) {
  .check_panel(panel)
  stopifnot(inherits(instrument, "panel_instrument"))
  if (!inherits(config, "llm_config")) {
    abort("`config` must be an LLMR::llm_config().")
  }
  sentences <- instrument$prompt_templates %||% .panel_sentences
  rows <- list()
  has_conjoint <- any(vapply(instrument$items, function(item) {
    !is.null(item$conjoint)
  }, logical(1)))
  for (p in seq_len(nrow(panel))) {
    items <- instrument$items
    for (j in seq_along(items)) {
      it <- items[[j]]
      profiles <- NULL
      item_text <- it$text
      if (!is.null(it$conjoint)) {
        spec <- it$conjoint
        profiles <- .draw_conjoint_task(
          spec$attributes, spec$task, spec$profiles)
        attr_cols <- names(spec$attributes)
        lines <- vapply(seq_len(nrow(profiles)), function(i) {
          vals <- vapply(attr_cols, function(a) {
            as.character(profiles[[a]][i])
          }, character(1))
          sprintf("Profile %s: %s.", profiles$profile[i],
                  paste(sprintf("%s: %s", attr_cols, vals), collapse = "; "))
        }, character(1))
        item_text <- paste0(item_text, "\n\n", paste(lines, collapse = "\n"))
      }
      opts <- it$options
      if (!is.null(opts) && "option_order" %in% instrument$randomize) {
        # Reversal preserves the sequence of points along a Likert scale.
        opts <- if (identical(it$type, "likert")) {
          if (sample.int(2L, 1L) == 2L) rev(opts) else opts
        } else {
          sample(opts)
        }
      }
      sys <- paste(
        sentences$system,
        sprintf("PERSONA: %s", panel$persona[p]),
        if (is.null(opts)) sentences$open else sentences$closed,
        sep = "\n")
      usr <- if (is.null(opts)) item_text else
        paste0(item_text, "\nOptions: ", paste(opts, collapse = " | "))
      row <- tibble::tibble(
        persona_id = panel$persona_id[p],
        item_id = it$id, type = it$type,
        item_position = j,
        option_order = if (is.null(opts)) {
          NA_character_
        } else if (any(grepl("|", opts, fixed = TRUE))) {
          paste(match(opts, it$options), collapse = ",")
        } else {
          paste(opts, collapse = "|")
        },
        model = as.character(config$model),
        provider = as.character(config$provider),
        config = list(config),
        messages = list(c(system = sys, user = usr)))
      if (has_conjoint) row$profiles <- list(profiles)
      rows[[length(rows) + 1L]] <- row
    }
  }
  exps <- do.call(rbind, rows)
  exps$request_id <- sprintf("llmr-%06d", seq_len(nrow(exps)))
  exps
}

.panel_parse_responses <- function(res, instrument, panel, meta) {
  stopifnot(is.data.frame(res), "response_text" %in% names(res))
  grid <- c("run", "persona_id", "item_id", "type", "item_position",
            "option_order", "model", "provider", "messages", "profiles", "request_id")
  requests <- tibble::as_tibble(res[, intersect(grid, names(res)), drop = FALSE])

  # Keep the call record in grid order before replacing response with the
  # matched answer. Only replies read from a log carry LLMR's reuse flag.
  replies <- res[["response"]]
  if (!is.list(replies)) replies <- vector("list", nrow(res))
  meta$served_models <- as.character(meta$served_models %||% res[["model_version"]] %||%
                                      rep(NA_character_, nrow(res)))
  meta$adjustments <- meta$adjustments %||% rep(list(NA), nrow(res))
  meta$reused <- meta$reused %||% rep(NA, nrow(res))
  for (i in seq_along(replies)) {
    reply <- replies[[i]]
    if (is.null(meta$adjustments[[i]])) meta$adjustments[[i]] <- NA
    if (!is.list(reply)) next
    meta$served_models[i] <- reply$model_version %||% meta$served_models[i]
    meta$adjustments[[i]] <- reply$adjustments %||% meta$adjustments[[i]]
    meta$reused[i] <- reply$reused %||% if (inherits(reply, "llmr_response")) FALSE else NA
  }
  meta$served_models[!nzchar(meta$served_models)] <- NA_character_
  # Only the submitted part of a stopped run contributes fields.
  missing <- attr(panel, "design")$missing
  if (length(missing)) {
    rows <- meta$source_rows[panel$persona_id %in% res$persona_id]
    if (anyNA(rows)) {
      meta$fields <- NA_character_
    } else {
      absent <- vapply(missing, function(index) all(rows %in% index), logical(1))
      meta$fields <- meta$fields[!absent]
    }
  }
  res$response_text <- as.character(res$response_text)
  if (!"response_id" %in% names(res)) res$response_id <- NA_character_
  if (!"success" %in% names(res)) res$success <- NA
  if (!"error_message" %in% names(res)) res$error_message <- NA_character_
  if (!"finish_reason" %in% names(res)) res$finish_reason <- NA_character_
  if (!"model" %in% names(res)) res$model <- NA_character_
  if (!"provider" %in% names(res)) res$provider <- NA_character_
  res$response_id <- as.character(res$response_id)
  res$success <- as.logical(res$success)
  res$error_message <- as.character(res$error_message)
  res$finish_reason <- as.character(res$finish_reason)
  res$model <- as.character(res$model)
  res$provider <- as.character(res$provider)

  item_index <- stats::setNames(instrument$items,
                                vapply(instrument$items, `[[`, "", "id"))
  res$response <- vapply(seq_len(nrow(res)), function(i) {
    it <- item_index[[res$item_id[i]]]
    raw <- res$response_text[i] %||% NA_character_
    if (identical(res$success[i], FALSE)) return(NA_character_)
    if (identical(it$type, "open")) {
      answer <- trimws(raw)
      if (!nzchar(trimws(answer, whitespace = "[\\h\\v]"))) return(NA_character_)
      return(answer)
    }
    .match_option(raw, it$options)
  }, character(1))
  res$score <- vapply(seq_len(nrow(res)), function(i) {
    it <- item_index[[res$item_id[i]]]
    if (!identical(it$type, "likert")) return(NA_real_)
    as.numeric(match(res$response[i], it$options))
  }, numeric(1))

  # A model can spend the full output budget on reasoning before it emits
  # any answer.
  starved <- !nzchar(trimws(res$response_text %||% "")) &
    (res$finish_reason %in% "length")
  starved[is.na(starved)] <- FALSE
  if (any(starved)) {
    cli::cli_warn(paste(
      "{sum(starved)} of {nrow(res)} repl{?y/ies} came back empty with",
      "finish_reason 'length'. The output budget ran out before any visible",
      "text. Raise `max_tokens` and run the instrument again."))
  }

  keep <- c(intersect("run", names(res)), "persona_id", "item_id", "type", "item_position",
            "option_order", intersect("profiles", names(res)),
            "response_text", "response_id", "success", "error_message",
            "finish_reason", "model", "provider",
            intersect(c("model_version", "created_at"), names(res)),
            "response", "score")
  out <- res[, keep]
  out <- tibble::as_tibble(out)

  usage_cols <- intersect(
    c("sent_tokens", "rec_tokens", "total_tokens", "reasoning_tokens",
      "cached_tokens", "duration", "duration_s"), names(res))
  usage <- NULL
  if (length(usage_cols)) {
    keep <- intersect(
      c("run", "persona_id", "item_id", "response_text", "response_id", "success",
        "error_message", "finish_reason", "model", "provider", usage_cols),
      names(res))
    u <- res[, keep, drop = FALSE]
    usage <- tibble::as_tibble(u)
  }

  structure(
    list(data = out, panel = panel, instrument = instrument,
         benchmark = NULL, usage = usage, requests = requests, meta = meta),
    class = "panel_responses")
}

.panel_preflight <- function(n_calls, max_calls, confirm, price_table = NULL,
                             tokens_per_call = NULL, model = NULL) {
  msg <- sprintf("%d call(s)", n_calls)
  priced <- !is.null(price_table) && !is.null(tokens_per_call)
  if (priced) {
    msg <- paste0(msg,
                  .panel_cost_estimate(n_calls, price_table, tokens_per_call,
                                       model))
  }
  if (n_calls >= 100L || priced) cli::cli_inform("Administering: {msg}.")
  if (n_calls > max_calls && !isTRUE(confirm)) {
    abort(sprintf(paste0(
      "This run would make %d calls, above max_calls = %d. ",
      "Pass confirm = TRUE to proceed, or raise max_calls."), n_calls, max_calls))
  }
  invisible(n_calls)
}

.panel_cost_estimate <- function(n_calls, price_table, tokens_per_call, model) {
  if (!is.data.frame(price_table) ||
      !all(c("model", "input", "output") %in% names(price_table))) {
    abort(paste("`price_table` must be a data frame with columns model, input,",
                "output (prices per million tokens), the LLMR::llm_usage() format."))
  }
  if (!is.numeric(tokens_per_call) || anyNA(tokens_per_call) ||
      any(tokens_per_call < 0) || !(length(tokens_per_call) %in% 1:2)) {
    abort(paste("`tokens_per_call` must be one nonnegative number (total tokens",
                "per call) or two, c(input, output)."))
  }
  idx <- if (!is.null(model)) match(model, price_table$model) else NA_integer_
  if (is.na(idx) && nrow(price_table) == 1L) {
    cli::cli_inform("Using the only row in `price_table` ({price_table$model[1]}) for model {model}.")
    idx <- 1L
  }
  if (is.na(idx)) {
    cli::cli_warn(paste(
      "Model {.val {model}} has no row in `price_table`;",
      "no cost figure is reported."))
    return("")
  }
  p_in <- as.numeric(price_table$input[idx])
  p_out <- as.numeric(price_table$output[idx])
  if (length(tokens_per_call) == 2L) {
    tk <- tokens_per_call
    if (!is.null(names(tk)) && all(c("input", "output") %in% names(tk))) {
      tk <- tk[c("input", "output")]
    }
    cost <- n_calls * (tk[[1]] * p_in + tk[[2]] * p_out) / 1e6
    sprintf(" (~%s tokens/call; est. cost %.4g by your price_table)",
            format(sum(tk)), cost)
  } else {
    # With only a token total, the two rates bound the possible cost.
    total <- n_calls * tokens_per_call / 1e6
    lo <- total * min(p_in, p_out)
    hi <- total * max(p_in, p_out)
    sprintf(" (~%s tokens/call; est. cost %.4g-%.4g by your price_table)",
            format(tokens_per_call), lo, hi)
  }
}

#' @export
print.panel_responses <- function(x, ...) {
  if (!is.null(x$meta$demo_notice)) cat(x$meta$demo_notice, "\n")
  data <- x$data
  benchmark <- x$benchmark
  execution_failures <- sum(data$success %in% FALSE)
  parse_failures <- sum(is.na(data$response) & data$type != "open" &
                          !(data$success %in% FALSE))
  cat(sprintf(paste0(
    "<panel_responses | %d persona(s) x %d item(s) | ",
    "%d execution failure(s), %d parse failure(s)>\n"),
              length(unique(data$persona_id)), length(unique(data$item_id)),
              execution_failures, parse_failures))
  if (is.null(benchmark)) {
    cat(cli::format_inline(
      paste("  {.strong NOT BENCHMARKED}: no benchmark comparison has been",
            "run; see panel_benchmark().")),
      "\n")
  } else if (benchmark$items_covered < benchmark$items_total) {
    cat(cli::format_inline(paste0(
      "  {.strong PARTIALLY BENCHMARKED} ({benchmark$items_covered}/",
      "{benchmark$items_total}): vs '{benchmark$benchmark_name}",
      "', mean abs. deviation {sprintf('%.3f', benchmark$mean_abs_dev)}",
      " on covered items.")), "\n")
  } else {
    cat(sprintf("  BENCHMARKED against '%s' (%d/%d items): mean abs. deviation %.3f (max %.3f)\n",
                benchmark$benchmark_name, benchmark$items_covered,
                benchmark$items_total, benchmark$mean_abs_dev,
                benchmark$max_dev))
  }
  invisible(x)
}

#' @exportS3Method tibble::as_tibble
as_tibble.panel_responses <- function(x, ...) {
  tibble::as_tibble(x$data, ...)
}

#' Usage diagnostics for an administered panel
#'
#' [LLMR::llm_usage()] summarizes the `usage` field from [panel_administer()]
#' or [panel_batch_fetch()]. The result includes the requested model and
#' provider. A price table adds `cost_estimate`. When the runner supplies
#' `duration`, `duration_s` gives the sum of recorded call times.
#' Demo replies have no billable usage and give an empty table.
#'
#' @param responses A [panel_administer()] result.
#' @param price_table Optional price table passed to [LLMR::llm_usage()].
#' @return A one-row usage tibble, or a typed empty tibble when the runner
#'   returned no recorded usage fields.
#' @seealso [panel_administer()], [LLMR::llm_usage()].
#' @examples
#' panel <- panel_from_margins(list(group = c(A = 1)), n = 2)
#' instrument <- panel_instrument(
#'   item_choice("pick", "Choose one.", c("A", "B")),
#'   randomize = character(0))
#' config <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' runner <- function(experiments, ...) {
#'   experiments$response_text <- "A"
#'   experiments$sent_tokens <- 4L
#'   experiments$rec_tokens <- 1L
#'   experiments$total_tokens <- 5L
#'   experiments$success <- TRUE
#'   experiments
#' }
#' responses <- panel_administer(panel, instrument, config, .runner = runner)
#' panel_usage(responses)
#' @export
panel_usage <- function(responses, price_table = NULL) {
  stopifnot(inherits(responses, "panel_responses"))
  u <- responses$usage
  if (identical(responses$meta$mode, "demo") || is.null(u) || !nrow(u)) {
    empty <- tibble::tibble(success = logical(), finish_reason = character())
    out <- tibble::add_column(LLMR::llm_usage(empty)[0, ],
                              model = character(), provider = character(), .before = 1)
    if (!is.null(price_table)) out$cost_estimate <- numeric()
    return(out)
  }
  out <- LLMR::llm_usage(u, price_table = price_table)
  one_value <- function(x) {
    value <- unique(stats::na.omit(as.character(x)))
    if (length(value)) value[[1]] else NA_character_
  }
  tibble::add_column(
    out, model = one_value(u$model), provider = one_value(u$provider),
    .before = 1)
}
