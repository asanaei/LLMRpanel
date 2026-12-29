#' Launch the LLMRpanel Shiny GUI
#'
#' Starts a Shiny application that builds a persona panel, administers a choice
#' item or conjoint instrument, and presents the package's diagnostics and
#' design analyses. Choice-item response shares can be compared with an
#' optional benchmark.
#'
#' The zip file includes the result object, settings, seeds, LLMR log,
#' responses, report and any benchmark table. Unzip the file and run
#' `source("rebuild.R")` in that directory. The script builds the tables
#' from the saved answers without contacting a provider. Keep the files
#' private. They contain persona text and replies.
#'
#' If you turned on a log with [LLMR::llm_log_enable()], the app records
#' its calls there. With `reuse = TRUE` it reads the replies that the log
#' holds and sends the other requests. With `reuse = "only"` it sends
#' nothing.
#' The downloaded log contains only exchanges made during the run. It is
#' empty for a demo or a run that only reads saved replies.
#'
#' The app shows progress between requests in live mode. Selecting Stop keeps
#' completed rows. Each repetition uses the same panel, option orders and
#' conjoint profiles, when present. The app uses [panel_bias_audit()] to
#' test in each run whether the chosen response is associated with the option
#' shown first. The consistency table and plot need at least
#' two complete runs. A blank token limit lets LLMR and the provider
#' use their defaults.
#'
#' The result records the panel and assignment seeds in `meta`. A blank
#' seed uses the session's random stream. For repeated runs with a blank
#' seed, the app draws and records an assignment seed.
#'
#' The GUI needs the suggested packages `shiny`, `bslib`, `DT` and
#' `LLMR.shiny`. Set API keys in the environment. The demo runs offline.
#'
#' @param ... Passed to [shiny::runApp()] (e.g. `port`, `launch.browser`).
#' @return The value returned by [shiny::runApp()].
#' @examples
#' if (interactive() &&
#'     requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("LLMR.shiny", quietly = TRUE)) {
#'   run_panel_studio()
#' }
#' @export
run_panel_studio <- function(...) {
  need <- c("shiny", "bslib", "DT", "LLMR.shiny")
  missing <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("The LLMRpanel GUI needs these packages: ",
         paste(missing, collapse = ", "),
         ". Install them with install.packages() / remotes::install_github(), then retry.",
         call. = FALSE)
  }
  app <- shiny::shinyApp(ui = .panel_gui_ui(), server = .panel_gui_server)
  shiny::runApp(app, ...)
}

# Live runs above this request count require explicit confirmation in the GUI.
.panel_gui_large_run_threshold <- 100L

.panel_gui_seed <- function(value) {
  if (is.null(value) || is.na(value) || !nzchar(trimws(value))) return(NA_integer_)
  seed <- suppressWarnings(as.numeric(value))
  if (!is.finite(seed) || seed != trunc(seed) || abs(seed) > .Machine$integer.max) {
    abort(sprintf("`seed` is %s. Enter an integer or leave the field blank.", .show_value(value)))
  }
  as.integer(seed)
}

.panel_gui_primary_action <- function(input_id, label, reason = NULL) {
  disabled <- !is.null(reason)
  reason_id <- paste0(input_id, "_reason")
  button <- shiny::actionButton(
    input_id, label,
    class = "btn-primary",
    disabled = disabled,
    `aria-describedby` = if (disabled) reason_id else NULL
  )
  if (!disabled) return(button)
  shiny::tagList(
    button,
    shiny::tags$p(
      id = reason_id,
      class = "text-muted mt-1 mb-0 llmr-action-reason",
      reason
    )
  )
}

# Use the supplied labels when a bar in a label makes the displayed
# separator ambiguous. The text determines a repeatable selection.
.panel_gui_demo_responder <- function(options = NULL) {
  function(text) {
    text <- text %||% ""
    opts <- options
    if (!any(grepl("|", opts, fixed = TRUE))) {
      m <- regmatches(text, regexpr("Options:\\s*(.*)$", text))
      if (!length(m)) return("neutral")
      opts <- trimws(strsplit(sub("^Options:\\s*", "", m), "|", fixed = TRUE)[[1]])
      opts <- opts[nzchar(opts)]
    }
    if (!length(opts)) return("")
    opts[[(sum(utf8ToInt(text)) %% length(opts)) + 1L]]
  }
}

# Failed replies still count as submitted requests. Only a short grid
# disqualifies a repetition from the comparison.
.panel_gui_incomplete_runs <- function(responses) {
  if (!"run" %in% names(responses$data)) return(integer())
  counts <- table(responses$data$run)
  expected <- nrow(responses$panel) * length(responses$instrument$items)
  as.integer(names(counts)[counts != expected])
}

# Count all offered options, including options nobody chose. A run with
# no usable replies has counts of zero and unknown shares.
.panel_gui_run_shares <- function(responses, complete_only = FALSE) {
  data <- responses$data
  run <- data[["run"]] %||% rep(1L, nrow(data))
  runs <- sort(unique(run))
  if (complete_only) runs <- setdiff(runs, .panel_gui_incomplete_runs(responses))
  valid <- !(data$success %in% FALSE) & !is.na(data$response)
  rows <- lapply(responses$instrument$items, function(item) {
    if (is.null(item$options)) return(NULL)
    keep <- valid & data$item_id == item$id
    counts <- table(factor(run[keep], levels = runs),
                    factor(data$response[keep], levels = item$options))
    n <- as.integer(counts)
    n_valid <- rep(as.integer(rowSums(counts)), times = ncol(counts))
    tibble::tibble(
      run = rep(runs, times = ncol(counts)), item_id = item$id,
      response = rep(item$options, each = length(runs)),
      n = n, n_valid = n_valid,
      share = ifelse(n_valid > 0L, n / n_valid, NA_real_)
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    return(tibble::tibble(run = integer(), item_id = character(), response = character(),
                          n = integer(), n_valid = integer(), share = numeric()))
  }
  out[order(out$item_id, out$response, out$run), ]
}

.panel_gui_run_summary <- function(shares) {
  if (!nrow(shares) || length(unique(shares$run)) < 2L) {
    return(tibble::tibble(
      item_id = character(), response = character(), mean_share = numeric(),
      sd_share = numeric(), min_share = numeric(), max_share = numeric()
    ))
  }
  groups <- split(shares, paste(shares$item_id, shares$response, sep = "\r"))
  rows <- lapply(groups, function(group) {
    values <- group$share[is.finite(group$share)]
    tibble::tibble(
      item_id = group$item_id[[1]],
      response = group$response[[1]],
      mean_share = if (length(values)) mean(values) else NA_real_,
      sd_share = if (length(values) > 1L) stats::sd(values) else NA_real_,
      min_share = if (length(values)) min(values) else NA_real_,
      max_share = if (length(values)) max(values) else NA_real_
    )
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.panel_gui_timing_summary <- function(responses) {
  duration <- as.numeric(responses$usage[["duration"]])
  duration <- duration[is.finite(duration) & duration >= 0]
  if (!length(duration)) return(NULL)
  seconds <- c(responses$meta$wall_seconds %||% NA_real_, sum(duration),
               mean(duration), stats::median(duration),
               stats::quantile(duration, 0.9, names = FALSE))
  values <- ifelse(is.finite(seconds), sprintf("%.2f seconds", seconds), "not recorded")
  data.frame(
    Metric = c("Total wall time", "Recorded calls", "Total call time",
               "Mean per call", "Median per call", "90th percentile per call"),
    Value = append(values, as.character(length(duration)), after = 1L)
  )
}

# The studio and its offline download use the same tables.
.panel_gui_tables <- function(responses, amce = NULL) {
  meta <- responses$meta
  diagnostics <- LLMR.shiny::diagnostics_table(responses)
  diagnostics$served_model <- diagnostics$served_model %||% NA_character_
  recorded <- vapply(meta$adjustments, is.data.frame, logical(1))
  diagnostics$not_sent <- diagnostics$not_sent %||%
    if (length(recorded) && all(recorded)) "none" else NA_character_
  diagnostics$reused_calls <- if (identical(meta$mode, "demo")) 0L else
    diagnostics$reused_calls %||% NA_integer_

  shares <- .panel_gui_run_shares(responses)
  pooled <- if (nrow(shares)) {
    stats::aggregate(cbind(n, n_valid) ~ item_id + response, data = shares, FUN = sum)
  } else {
    shares[, c("item_id", "response", "n", "n_valid")]
  }
  pooled$share <- ifelse(pooled$n_valid > 0L, pooled$n / pooled$n_valid, NA_real_)
  complete <- !shares$run %in% .panel_gui_incomplete_runs(responses)
  list(responses = responses$data,
       response_shares = tibble::as_tibble(pooled[order(pooled$item_id, pooled$response), ]),
       run_summary = .panel_gui_run_summary(shares[complete, ]),
       timing = .panel_gui_timing_summary(responses), bias = panel_bias_audit(responses),
       diagnostics = diagnostics, benchmark = responses$benchmark$table,
       amce = amce)
}

.panel_gui_datatable <- function(data, wide_column = NULL,
                                 wrap_columns = character(),
                                 identifier_columns = character(),
                                 hide_identifiers = FALSE,
                                 page_length = 10L) {
  data <- LLMR.shiny::as_display_table(data)
  identifiers <- intersect(identifier_columns, names(data))
  if (length(identifiers)) {
    data <- data[c(setdiff(names(data), identifiers), identifiers)]
  }

  safe_render <- DT::JS(paste0(
    "function(data, type, row, meta) {",
    "if (type !== 'display') return data;",
    "var span = document.createElement('span');",
    "span.textContent = data === null ? '' : String(data);",
    "return span.innerHTML;",
    "}"
  ))
  wrap_cell <- DT::JS(paste0(
    "function(td, cellData, rowData, row, col) {",
    "td.style.whiteSpace = 'normal';",
    "td.style.wordBreak = 'normal';",
    "td.style.overflowWrap = 'break-word';",
    "td.style.lineHeight = '1.35';",
    "}"
  ))
  column_defs <- list(list(targets = "_all", render = safe_render))
  columns <- function(x) match(intersect(x, names(data)), names(data)) - 1L
  wide <- columns(wide_column)
  wrap <- columns(setdiff(wrap_columns, wide_column))
  if (length(wide)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      targets = wide, width = "55%", createdCell = wrap_cell)
  }
  if (length(wrap)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      targets = wrap, width = "18%", createdCell = wrap_cell)
  }
  if (length(identifiers)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      targets = columns(identifiers), width = "7%", visible = !hide_identifiers)
  }

  options <- list(
    dom = if (isTRUE(hide_identifiers)) "Bfrtip" else "t",
    scrollX = TRUE,
    autoWidth = TRUE,
    pageLength = page_length,
    columnDefs = column_defs
  )
  if (isTRUE(hide_identifiers)) {
    options$buttons <- list(list(extend = "colvis", text = "Columns"))
  }
  DT::datatable(
    data,
    rownames = FALSE,
    escape = FALSE,
    extensions = if (isTRUE(hide_identifiers)) "Buttons" else character(),
    options = options
  )
}

.panel_gui_encode_profiles <- function(profiles) {
  vapply(profiles, function(profile) {
    if (is.null(profile) || !nrow(profile)) return("")
    rows <- vapply(seq_len(nrow(profile)), function(row) {
      values <- vapply(profile, function(column) {
        encodeString(as.character(column[[row]]), quote = "\"")
      }, character(1))
      paste(sprintf("%s=%s", names(values), values), collapse = "; ")
    }, character(1))
    paste(rows, collapse = " || ")
  }, character(1))
}

# Keep the run's settings separate from the session's current controls.
.panel_gui_bundle_artifacts <- function(responses, file, log, amce = FALSE) {
  stopifnot(inherits(responses, "panel_responses"))
  file <- file.path(normalizePath(dirname(file)), basename(file))
  out_dir <- tempfile("llmrpanel-artifacts-")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(out_dir, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  meta <- responses$meta
  notice <- meta$demo_notice

  resp_df <- as.data.frame(tibble::as_tibble(responses))
  if ("profiles" %in% names(resp_df)) {
    resp_df$profiles <- .panel_gui_encode_profiles(resp_df$profiles)
  }
  utils::write.csv(resp_df, file.path(out_dir, "responses.csv"),
                   row.names = FALSE)

  report_text <- LLMR.shiny::report_text(responses)
  if (!is.null(notice)) report_text <- paste(notice, report_text, sep = "\n\n")
  writeLines(report_text, file.path(out_dir, "report.txt"))

  saveRDS(responses, file.path(out_dir, "result.rds"))
  settings <- c(meta$settings, list(mode = meta$mode, runs = meta$runs,
                                    amce = amce, demo_notice = notice))
  saveRDS(settings, file.path(out_dir, "settings.rds"))
  seeds <- c(panel = meta$panel_seed %||% NA_integer_,
             assignment = meta$seed %||% NA_integer_)
  saveRDS(seeds, file.path(out_dir, "seed.rds"))
  destination <- file.path(out_dir, "run.jsonl")
  if (!file.copy(log, destination)) {
    abort("Could not copy the log for this run.")
  }
  script <- system.file("studio", "rebuild.R", package = "LLMRpanel", mustWork = TRUE)
  if (!file.copy(script, out_dir)) abort("Could not copy rebuild.R.")
  benchmark <- responses$benchmark
  if (!is.null(benchmark)) {
    benchmark_df <- as.data.frame(benchmark$table)
    if (!is.null(notice)) benchmark_df$demo_notice <- notice
    utils::write.csv(benchmark_df, file.path(out_dir, "benchmark.csv"),
                     row.names = FALSE)
  }

  setwd(out_dir)
  if (utils::zip(zipfile = "run.zip", files = list.files()) != 0L ||
      !file.copy("run.zip", file, overwrite = TRUE)) {
    abort("Could not create the zip file. Check that zip is installed.")
  }
  invisible(file)
}

.panel_gui_ui <- function() {
  bslib::page_navbar(
    title = "LLMRpanel",
    id = "main_nav",
    fillable = FALSE,
    theme = LLMR.shiny::llmr_theme("panel"),
    sidebar = LLMR.shiny::shell_sidebar(),
    bslib::nav_panel("Silicon panel", shiny::uiOutput(shiny::NS("panel", "module_ui")))
  )
}

.panel_gui_server <- function(input, output, session) {
  shared <- LLMR.shiny::shell_context(input, output, session)
  .panel_gui_module_server("panel", shared)
}

.panel_gui_module_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    panel <- shiny::reactiveVal(NULL)
    responses <- shiny::reactiveVal(NULL)
    amce_result <- shiny::reactiveVal(NULL)
    run_log <- shiny::reactiveVal(NULL)
    log_dir <- tempfile("llmrpanel-")
    dir.create(log_dir, mode = "0700")
    session$onSessionEnded(function() unlink(log_dir, recursive = TRUE))
    run_error <- shiny::reactiveVal(NULL)
    analysis_error <- shiny::reactiveVal(NULL)
    persona_source <- LLMRpanel::anes_2024_personas
    persona_fields <- setdiff(names(persona_source), "ideology_score")
    selected_fields <- shiny::reactive({
      # Shiny can send NULL when the last checkbox is cleared. Only an
      # absent control should request the constructor's default fields.
      if (!"persona_columns" %in% names(input)) return(NULL)
      input$persona_columns %||% character()
    })
    panel_seed <- shiny::reactiveVal(NA_integer_)
    revision <- shiny::reactiveVal(0L)
    current_job <- shiny::reactiveVal(NULL)
    completed <- shiny::reactiveVal(0L)
    pieces <- list()

    output$module_ui <- shiny::renderUI({
      bslib::card(
        bslib::card_header("Silicon survey panel"),
        bslib::card_body(
          shiny::uiOutput(ns("run_error")),
          bslib::accordion(
            id = ns("configuration_steps"),
            open = "panel_source",
            multiple = FALSE,
            bslib::accordion_panel(
              "1. Build the persona panel",
              value = "panel_source",
              shiny::radioButtons(
                ns("source"), "Persona source",
                choices = c(
                  "Population margins" = "margins",
                  "ANES 2024 personas" = "anes"
                ),
                selected = "margins", inline = TRUE
              ),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'margins'", ns("source")),
                shiny::textAreaInput(
                  ns("margins"),
                  shiny::tagList(
                    "Population margins ",
                    LLMR.shiny::help_tip(
                      paste(
                        "Enter one attribute per line as name: level=weight, level=weight.",
                        "Use decimal points. Weights must be finite and nonnegative,",
                        "with a positive total for each attribute.",
                        "Weights are normalized when the panel is drawn."
                      )
                    )
                  ),
                  rows = 4,
                  value = paste(
                    "cohort: young=0.3, middle=0.45, older=0.25",
                    "party: left=0.45, right=0.45, independent=0.10",
                    sep = "\n"
                  )
                ),
                shiny::textAreaInput(
                  ns("persona_tmpl"),
                  shiny::tagList(
                    "Persona template ",
                    LLMR.shiny::help_tip(
                      "Use braces around a margin name where its sampled level should appear."
                    )
                  ),
                  rows = 2,
                  value = "A {cohort} voter who leans {party}."
                )
              ),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'anes'", ns("source")),
                shiny::radioButtons(
                  ns("anes_mode"), "Panel construction",
                  choices = c(
                    "Draw a sample of personas" = "draw",
                    "Use the respondents I select" = "selected"
                  ),
                  selected = "draw"
                ),
                shiny::conditionalPanel(
                  condition = sprintf(
                    "input['%s'] == 'draw'", ns("anes_mode")
                  ),
                  shiny::tags$p(
                    class = "text-muted",
                    sprintf(
                      paste(
                        "ANES contains %d respondents. If panel size exceeds",
                        "%d, respondents are drawn more than once (sampling",
                        "with replacement)."
                      ),
                      nrow(persona_source), nrow(persona_source)
                    )
                  )
                ),
                shiny::conditionalPanel(
                  condition = sprintf(
                    "input['%s'] == 'selected'", ns("anes_mode")
                  ),
                  shiny::tags$p(
                    class = "text-muted",
                    paste(
                      "Select one or more respondents. The list runs from most",
                      "liberal at the top to most conservative at the bottom."
                    )
                  ),
                  LLMR.shiny::persona_selector_ui(ns("personas"))
                ),
                bslib::accordion(
                  bslib::accordion_panel(
                    "Persona fields",
                    shiny::tags$p(
                      class = "text-muted",
                      "The initial selection includes only demographic fields."
                    ),
                    shiny::tags$div(
                      style = "max-height: 16rem; overflow-y: auto;",
                      shiny::checkboxGroupInput(
                        ns("persona_columns"),
                        shiny::tagList(
                          "Fields rendered into each persona ",
                          LLMR.shiny::help_tip(
                            "Clear a field to omit it from the persona text sent with each request."
                          )
                        ),
                        choices = persona_fields,
                        selected = intersect(
                          LLMR::llm_persona_demographic_fields(persona_source),
                          persona_fields
                        )
                      )
                    ),
                    shiny::conditionalPanel(
                      condition = sprintf(
                        "input['%s'] == 'selected'", ns("anes_mode")
                      ),
                      shiny::tags$h6("Selected persona as sent"),
                      LLMR.shiny::text_block_output(
                        ns("persona_text"), height = "12rem"
                      )
                    )
                  ),
                  open = FALSE
                )
              ),
              shiny::conditionalPanel(
                condition = sprintf(
                  paste0(
                    "input['%s'] == 'margins' || ",
                    "(input['%s'] == 'anes' && input['%s'] == 'draw')"
                  ),
                  ns("source"), ns("source"), ns("anes_mode")
                ),
                shiny::numericInput(
                  ns("n"),
                  shiny::tagList(
                    "Panel size ",
                    LLMR.shiny::help_tip(
                      "This is the number of personas administered each instrument item."
                    )
                  ),
                  value = 30, min = 2, step = 1
                )
              ),
              shiny::uiOutput(ns("build_panel_action")),
              shiny::uiOutput(ns("panel_status"))
            ),
            bslib::accordion_panel(
              "2. Define the instrument",
              value = "instrument",
              shiny::radioButtons(
                ns("instrument_type"), "Instrument type",
                choices = c(
                  "Choice item" = "choice",
                  "Conjoint tasks" = "conjoint"
                ),
                selected = "choice", inline = TRUE
              ),
              shiny::conditionalPanel(
                condition = sprintf(
                  "input['%s'] == 'choice'", ns("instrument_type")
                ),
                shiny::textAreaInput(
                  ns("item_text"), "Question wording",
                  rows = 3,
                  value = "Should the government increase public spending?"
                ),
                shiny::textInput(
                  ns("item_opts"), "Options (comma-separated)",
                  value = "yes, no, unsure"
                )
              ),
              shiny::conditionalPanel(
                condition = sprintf(
                  "input['%s'] == 'conjoint'", ns("instrument_type")
                ),
                shiny::textAreaInput(
                  ns("conjoint_attributes"),
                  shiny::tagList(
                    "Conjoint attributes ",
                    LLMR.shiny::help_tip(
                      "Enter one attribute per line as name: level, level."
                    )
                  ),
                  rows = 4,
                  value = paste(
                    "tax rate: lower, unchanged, higher",
                    "public services: fewer, unchanged, more",
                    sep = "\n"
                  )
                ),
                shiny::numericInput(
                  ns("conjoint_tasks"),
                  shiny::tagList(
                    "Tasks per persona ",
                    LLMR.shiny::help_tip(
                      "The studio draws profiles separately for each persona and task."
                    )
                  ),
                  value = 6, min = 2, max = 20, step = 1
                ),
                shiny::numericInput(
                  ns("conjoint_profiles"),
                  shiny::tagList(
                    "Profiles per task ",
                    LLMR.shiny::help_tip(
                      "Each persona chooses one of this many profiles in every task."
                    )
                  ),
                  value = 2, min = 2, max = 5, step = 1
                ),
                shiny::textAreaInput(
                  ns("conjoint_question"), "Question wording",
                  rows = 3,
                  value = "Which policy package do you prefer?"
                )
              )
            ),
            bslib::accordion_panel(
              "3. Set administration",
              value = "administration",
              shiny::tags$p(
                class = "text-muted",
                paste(
                  "Each persona-item pair is sent as a separate request.",
                  "Earlier items and responses are not included."
                )
              ),
              shiny::numericInput(
                ns("runs"),
                shiny::tagList(
                  "Runs ",
                  LLMR.shiny::help_tip(
                    "Repeat the same persona-item requests to assess response consistency."
                  )
                ),
                value = 1, min = 1, max = 20, step = 1
              ),
              shiny::numericInput(
                ns("seed"),
                shiny::tagList(
                  "Random seed (optional) ",
                  LLMR.shiny::help_tip(
                    paste(
                      "Governs the panel draw, the conjoint profile draws, and",
                      "the option order each persona sees. Leave it blank to",
                      "draw from the session's own random stream."
                    )
                  )
                ),
                value = NA, min = 1, step = 1
              ),
              shiny::uiOutput(ns("max_tokens_status"))
            ),
            bslib::accordion_panel(
              "4. Compare with a benchmark (optional)",
              value = "benchmark",
              shiny::conditionalPanel(
                condition = sprintf(
                  "input['%s'] == 'choice'", ns("instrument_type")
                ),
                shiny::textInput(
                  ns("benchmark"),
                  shiny::tagList(
                    "Benchmark shares ",
                    LLMR.shiny::help_tip(
                      paste(
                        "Enter level=share pairs separated by commas. Use decimal points.",
                        "Shares must be probabilities and must sum to 1 within",
                        "the allowed rounding tolerance."
                      )
                    )
                  ),
                  value = ""
                ),
                shiny::textInput(
                  ns("benchmark_name"), "Benchmark name",
                  value = "user benchmark"
                ),
                shiny::uiOutput(ns("benchmark_action"))
              ),
              shiny::conditionalPanel(
                condition = sprintf(
                  "input['%s'] == 'conjoint'", ns("instrument_type")
                ),
                shiny::tags$p(
                  class = "text-muted",
                  "Benchmark shares are available for choice items."
                )
              )
            )
          ),
          if (identical(shared$mode(), "demo")) LLMR.shiny::demo_banner_ui(),
          shiny::uiOutput(ns("administer_plan")),
          shiny::uiOutput(ns("administer_action")),
          shiny::uiOutput(ns("run_progress")),
          shiny::tags$hr(),
          shiny::uiOutput(ns("results"))
        )
      )
    })

    output$run_error <- shiny::renderUI(run_error())
    output$analysis_error <- shiny::renderUI(analysis_error())

    parse_opts <- function(txt) {
      # Appending a delimiter keeps an empty final label for validation.
      trimws(strsplit(paste0(txt %||% "", ","), ",", fixed = TRUE)[[1]])
    }
    parse_shares <- function(txt, margin = NULL) {
      label <- if (is.null(margin)) "Benchmark" else sprintf("Margin '%s'", margin)
      tokens <- parse_opts(txt)
      equals <- regexpr("=", tokens, fixed = TRUE)
      levels <- trimws(substr(tokens, 1L, equals - 1L))
      values <- suppressWarnings(as.numeric(trimws(substring(tokens, equals + 1L))))
      invalid <- which(equals < 1L | !nzchar(levels) | is.na(values))
      if (length(invalid)) {
        i <- invalid[1]
        abort(sprintf("%s has an invalid entry '%s' at position %d. Use level=share pairs and a decimal point for fractional shares.",
                      label, tokens[i], i))
      }
      duplicate <- anyDuplicated(levels)
      if (!is.null(margin) && duplicate) {
        abort(sprintf("%s repeats level '%s' in token '%s'.",
                      label, levels[duplicate], tokens[duplicate]))
      }
      stats::setNames(values, levels)
    }
    parse_margins <- function(txt) {
      lines <- trimws(strsplit(txt %||% "", "\n", fixed = TRUE)[[1]])
      if (!any(nzchar(lines))) abort("Enter at least one population margin.")
      out <- list()
      for (i in which(nzchar(lines))) {
        colon <- regexpr(":", lines[i], fixed = TRUE)
        name <- trimws(substr(lines[i], 1L, colon - 1L))
        if (!nzchar(name)) {
          abort(sprintf("Population margin line %d needs a name followed by a colon.", i))
        }
        if (name %in% names(out)) {
          abort(sprintf("Population margin line %d repeats the name '%s'.", i, name))
        }
        out[[name]] <- parse_shares(substring(lines[i], colon + 1L), name)
      }
      out
    }
    parse_attributes <- function(txt) {
      lines <- trimws(strsplit(txt %||% "", "\n", fixed = TRUE)[[1]])
      lines <- lines[nzchar(lines)]
      bad <- !grepl(":", lines, fixed = TRUE)
      if (any(bad)) {
        abort(sprintf("Enter `attributes` as name: level, level. Check %s.", .show_value(lines[bad])))
      }
      stats::setNames(lapply(sub("^[^:]*:", "", lines), parse_opts),
                      trimws(sub(":.*$", "", lines)))
    }
    input_error <- function(e) list(error = conditionMessage(e))

    build_inputs <- shiny::reactive(tryCatch({
      if (!is.null(current_job())) abort("Wait for the run to finish or stop it first.")
      source <- input$source %||% "margins"
      mode <- input$anes_mode %||% "draw"
      n <- if (source != "anes" || mode != "selected") input$n %||% 30L
      if (!is.null(n)) {
        .check_count(n, "n")
        if (n < 2L) abort("Set panel size to an integer of at least 2.")
      }
      seed <- .panel_gui_seed(input$seed)
      if (identical(source, "anes")) {
        rows <- if (identical(mode, "selected")) persona_rows()
        if (identical(mode, "selected") && !length(rows)) abort("Select at least one respondent.")
        columns <- selected_fields()
        if (!is.null(columns)) .check_fields(columns, persona_fields, "columns")
        list(source = source, n = n, rows = rows, columns = columns, seed = seed)
      } else {
        margins <- parse_margins(input$margins)
        template <- trimws(input$persona_tmpl %||% "")
        .check_margins(margins, template)
        list(source = source, n = n, margins = margins, template = template, seed = seed)
      }
    }, error = input_error))

    administer_inputs <- shiny::reactive(tryCatch({
      if (!is.null(current_job())) abort("The panel is running.")
      if (is.null(panel())) abort("Build a panel before administering the instrument.")
      .check_panel(panel())
      runs <- input$runs %||% 1L
      .check_count(runs, "runs")
      if (runs > 20L) abort("Set runs to an integer from 1 through 20.")
      seed <- .panel_gui_seed(input$seed)
      if (identical(input$instrument_type, "conjoint")) {
        attributes <- parse_attributes(input$conjoint_attributes)
        tasks <- input$conjoint_tasks %||% 6L
        profiles <- input$conjoint_profiles %||% 2L
        question <- trimws(input$conjoint_question %||% "")
        .check_conjoint(attributes, tasks, profiles, min_levels = 2L)
        .check_item_text(question, "question")
        if (tasks < 2 || tasks > 20 || profiles < 2 || profiles > 5) {
          abort("Set conjoint tasks to 2 through 20 and profiles to 2 through 5.")
        }
        spec <- list(attributes = attributes, tasks = tasks, profiles = profiles,
                     question = question)
      } else {
        choice <- item_choice("q1", trimws(input$item_text %||% ""), parse_opts(input$item_opts))
        spec <- list(instrument = panel_instrument(choice), tasks = 1L)
      }
      mode <- shared$mode()
      if (!isTRUE(mode %in% c("live", "demo"))) abort("Select a run mode.")
      revision()
      logging <- LLMR::llm_log_active()
      if (mode == "live") {
        .check_item_text(shared$model(), "model")
        if (!identical(logging$reuse, "only") && !isTRUE(shared$can_run())) {
          abort("Set the provider API key in the environment before starting a live run.")
        }
      }
      c(spec, list(
        panel = panel(), panel_seed = panel_seed(), seed = seed, runs = as.integer(runs),
        mode = mode, logging = logging, provider = shared$provider(), model = shared$model(),
        temperature = shared$temperature(), max_tokens = shared$max_tokens(),
        reasoning_effort = shared$reasoning_effort(),
        n_calls = as.integer(nrow(panel()) * spec$tasks * runs)
      ))
    }, error = input_error))

    benchmark_inputs <- shiny::reactive(tryCatch({
      r <- responses()
      if (is.null(r)) abort("Administer a choice item before comparing it with a benchmark.")
      if (!is.null(r$instrument$conjoint)) abort("Benchmark shares require choice-item responses.")
      text <- trimws(input$benchmark %||% "")
      if (!nzchar(text)) abort("Enter benchmark shares as level=share pairs.")
      shares <- parse_shares(text)
      name <- trimws(input$benchmark_name %||% "")
      if (!nzchar(name)) abort("Enter a benchmark name.")
      bench <- data.frame(item_id = "q1", response = names(shares),
                          share = unname(shares))
      list(value = panel_benchmark(r, bench, name))
    }, error = input_error))

    output$administer_action <- shiny::renderUI({
      if (!is.null(current_job())) return(shiny::actionButton(ns("stop"), "Stop"))
      .panel_gui_primary_action(ns("administer"), "Administer to panel", administer_inputs()$error)
    })
    output$benchmark_action <- shiny::renderUI({
      .panel_gui_primary_action(ns("compare_benchmark"), "Compare with benchmark",
                                benchmark_inputs()$error)
    })
    output$build_panel_action <- shiny::renderUI({
      .panel_gui_primary_action(ns("build_panel"), "Build panel", build_inputs()$error)
    })
    output$max_tokens_status <- shiny::renderUI({
      value <- shared$max_tokens()
      text <- if (is.null(value) || is.na(value) || !nzchar(trimws(value))) {
        "The sidebar field is blank. The studio sends no output limit."
      } else {
        sprintf("Maximum output tokens per response: %s, from the sidebar.", value)
      }
      shiny::tags$p(class = "text-muted", text)
    })

    administer_warning <- function(message) {
      run_error(bslib::card(class = "border-warning", bslib::card_body(message)))
      shiny::showNotification(message, type = "warning", session = session)
      invisible(NULL)
    }
    reset_results <- function() {
      responses(NULL)
      amce_result(NULL)
      if (!is.null(run_log())) unlink(run_log())
      run_log(NULL)
      analysis_error(NULL)
    }
    persona_rows <- LLMR.shiny::persona_selector_server(
      "personas", persona_source, empty_selection_note = NULL
    )

    output$persona_text <- shiny::renderText({
      rows <- persona_rows()
      if (!length(rows)) {
        return("Select a persona row above to inspect the text sent for it.")
      }
      columns <- selected_fields()
      if (!is.null(columns) && !length(columns)) {
        return("Select at least one persona field.")
      }
      row <- rows[[1]]
      preview <- panel_from_personas(persona_source, rows = row, columns = columns)
      text <- preview$persona[[1]]
      paste0(
        "Source row ", row,
        if (length(rows) > 1L) " (the first selected row)" else "",
        "\n\n",
        if (nzchar(text)) text else "(no text: every selected field is missing for this respondent)"
      )
    })

    shiny::observeEvent(input$build_panel, {
      run_error(NULL)
      args <- build_inputs()
      if (!is.null(args$error)) return(administer_warning(args$error))
      res <- LLMR.shiny::safe_llmr_call({
        if (!is.na(args$seed)) set.seed(args$seed)
        if (identical(args$source, "anes")) {
          panel_from_personas(persona_source, n = args$n, rows = args$rows,
                              columns = args$columns)
        } else {
          panel_from_margins(args$margins, args$n, args$template)
        }
      }, shared$provider())
      if (!res$ok) { run_error(res$ui); return() }
      panel_seed(args$seed)
      panel(res$value)
      reset_results()
      bslib::accordion_panel_open(
        "configuration_steps", "instrument", session = session
      )
    })

    output$panel_status <- shiny::renderUI({
      if (is.null(panel())) return(NULL)
      shiny::tags$p(class = "text-success", paste0("Panel of ", nrow(panel()), " personas built."))
    })

    output$administer_plan <- shiny::renderUI({
      if (is.null(panel())) {
        return(shiny::tags$p(
          class = "text-muted",
          "Build a panel to see how many requests the run may send."
        ))
      }
      job <- administer_inputs()
      if (!is.null(job$error)) return(NULL)
      note <- if (job$mode == "demo") "The demo makes no API calls." else
        if (identical(job$logging$reuse, "only")) "The studio reads the log and sends nothing." else
        if (isTRUE(job$logging$reuse)) "The studio reads matching replies and sends the rest." else
          "The studio records replies from the provider."
      shiny::tags$p(class = "text-muted",
        sprintf("%d run(s), %d expected response rows.", job$runs, job$n_calls), note,
        if (job$mode == "live" && !identical(job$logging$reuse, "only"))
          sprintf("Up to %d calls excluding retries. Runs above %d need confirmation.",
                  job$n_calls, .panel_gui_large_run_threshold))
    })

    shiny::observe({
      job <- current_job() %||% administer_inputs()
      live <- identical(job$mode, "live") && !identical(job$logging$reuse, "only")
      shiny::isolate(shared$set_plan(if (live) job$n_calls else 0L, "Panel (maximum before retries)"))
    })

    changed <- function(job) {
      if (job$mode != "live" || identical(job$logging, LLMR::llm_log_active())) return(FALSE)
      revision(revision() + 1L)
      administer_warning("Logging changed. Check the call estimate and start again.")
      TRUE
    }

    # Draw once and reuse the same grid for every repetition. The browser
    # can change controls during a run without changing its assignments.
    administer_panel <- function(job) {
      reset_results()
      res <- LLMR.shiny::safe_llmr_call({
        if (!is.na(job$seed)) set.seed(job$seed)
        if (is.null(job$instrument)) {
          design <- conjoint_design(job$attributes, job$tasks, job$profiles)
          job$instrument <- conjoint_instrument(design, job$question)
        }
        cfg <- LLMR.shiny::build_llm_config(
          job$provider, job$model, temperature = job$temperature,
          max_tokens = job$max_tokens, reasoning_effort = job$reasoning_effort
        )
        if (is.na(job$seed) && job$runs > 1L) job$seed <- sample.int(.Machine$integer.max, 1L)
        if (!is.na(job$seed)) set.seed(job$seed)
        job$grid <- .panel_build_grid(job$panel, job$instrument, cfg)
        job$meta <- .panel_meta(job$panel, job$instrument, cfg)
        job$meta$versions["LLMR.shiny"] <- as.character(getNamespaceVersion("LLMR.shiny"))
        job$meta$seed <- job$seed
        job$meta$panel_seed <- job$panel_seed
        job$meta$mode <- job$mode
        if (job$mode == "demo") job$meta$demo_notice <- LLMR.shiny::demo_notice()
        job$meta$runs <- job$runs
        job$meta$planned_calls <- job$n_calls
        job$started <- proc.time()[["elapsed"]]
        job$log <- tempfile(tmpdir = log_dir, fileext = ".jsonl")
        job$runner <- LLMR.shiny::build_runner(
          job$mode, .panel_gui_demo_responder(job$instrument$items[[1]]$options),
          in_process = TRUE, log = job$log)
        job
      }, job$provider)
      if (!res$ok) { run_error(res$ui); return() }
      completed(0L)
      current_job(res$value)
    }

    finish_run <- function(job, status) {
      current_job(NULL)
      if (!length(pieces)) return()
      grid <- do.call(rbind, pieces)
      pieces <<- list()
      res <- LLMR.shiny::safe_llmr_call(
        .panel_parse_responses(grid, job$instrument, job$panel, job$meta), job$provider)
      if (!res$ok) { run_error(res$ui); return() }
      result <- res$value
      result$meta$status <- status
      result$meta$wall_seconds <- proc.time()[["elapsed"]] - job$started
      if (job$mode == "demo") {
        result$data <- LLMR.shiny::annotate_demo_result(result$data)
        result$usage <- LLMR.shiny::annotate_demo_result(result$usage)
        grid <- result$usage
      }
      responses(result)
      run_log(job$log)
      # Give usage rows distinct IDs across repetitions of the same grid.
      grid$request_id <- seq_len(nrow(grid))
      usage <- LLMR.shiny::extract_token_counts(grid)
      usage$result_rows <- nrow(grid)
      shared$add_usage(usage)
    }

    output$run_progress <- shiny::renderUI({
      job <- current_job()
      if (is.null(job)) return(NULL)
      shiny::tagList(
        shiny::tags$progress(value = completed(), max = job$n_calls),
        shiny::tags$span(role = "status", sprintf(" %d of %d complete", completed(), job$n_calls))
      )
    })

    shiny::observeEvent(input$stop, {
      job <- current_job()
      if (!is.null(job)) finish_run(job, "stopped")
    }, priority = 1)

    # A job change or the timer starts a chunk. The browser can stop
    # the run between live requests.
    shiny::observe({
      job <- current_job()
      if (is.null(job)) return()
      if (shiny::isolate(changed(job))) return(shiny::isolate(finish_run(job, "stopped")))
      done <- shiny::isolate(completed())
      size <- nrow(job$grid)
      first <- done %% size + 1L
      chunk_size <- if (identical(job$mode, "live")) 1L else 25L
      rows <- seq.int(first, min(size, first + chunk_size - 1L))
      chunk <- job$grid[rows, ]
      res <- LLMR.shiny::safe_llmr_call(
        .panel_align_grid(chunk, job$runner(chunk)), job$provider)
      if (!res$ok) {
        run_error(res$ui)
        shiny::isolate(finish_run(job, "failed"))
        return()
      }
      part <- res$value
      # The demo runner numbers its replies from one within each chunk.
      if (identical(job$mode, "demo")) part$response_id <- paste0("demo-", rows)
      if (job$runs > 1L) part$run <- as.integer(done %/% size + 1L)
      pieces[[length(pieces) + 1L]] <<- part
      done <- done + length(rows)
      completed(done)
      if (done == job$n_calls) {
        shiny::isolate(finish_run(job, "complete"))
      } else {
        shiny::invalidateLater(50L, session)
      }
    })

    pending <- NULL
    shiny::observeEvent(input$administer, {
      run_error(NULL)
      job <- administer_inputs()
      if (!is.null(job$error)) return(administer_warning(job$error))
      pending <<- NULL
      if (changed(job)) return()
      if (job$mode == "live" && !identical(job$logging$reuse, "only") &&
          job$n_calls > .panel_gui_large_run_threshold) {
        pending <<- job
        shiny::showModal(shiny::modalDialog(
          title = "Confirm Large Live Run",
          shiny::tags$p(sprintf(
            paste0(
              "This administration allows up to %d API calls across ",
              "%d run(s) and expects %d response rows."
            ),
            job$n_calls, job$runs, job$n_calls
          )),
          shiny::tags$p(
            "Retries are excluded from these counts and may add API requests."
          ),
          easyClose = TRUE,
          footer = shiny::tagList(
            shiny::modalButton("Cancel"),
            shiny::actionButton(
              ns("confirm_administer"),
              sprintf("Administer %d Calls", job$n_calls),
              class = "btn-primary"
            )
          )
        ))
        return()
      }
      administer_panel(job)
    })

    shiny::observeEvent(input$confirm_administer, {
      shiny::removeModal()
      run_error(NULL)
      job <- pending
      pending <<- NULL
      if (is.null(job) || !identical(job, administer_inputs())) {
        return(administer_warning("Settings changed. Check the call count and start again."))
      }
      if (!changed(job)) administer_panel(job)
    })

    shiny::observeEvent(input$compare_benchmark, {
      run_error(NULL)
      res <- benchmark_inputs()
      if (!is.null(res$error)) return(administer_warning(res$error))
      responses(res$value)
    })

    tables <- shiny::reactive({
      shiny::req(responses())
      .panel_gui_tables(responses(), amce_result())
    })

    output$amce_action <- shiny::renderUI({
      r <- responses()
      reason <- if (is.null(r$instrument$conjoint)) {
        "Administer a conjoint instrument before estimating AMCEs."
      } else {
        tryCatch({
          .conjoint_responses(r)
          NULL
        }, error = conditionMessage)
      }
      .panel_gui_primary_action(ns("calculate_amce"), "Estimate conjoint AMCE", reason)
    })

    shiny::observeEvent(input$calculate_amce, {
      analysis_error(NULL)
      r <- responses()
      if (is.null(r)) return()
      res <- LLMR.shiny::safe_llmr_call(
        conjoint_amce(r),
        shared$provider()
      )
      if (!res$ok) {
        analysis_error(res$ui)
        amce_result(NULL)
        return()
      }
      amce_result(res$value)
    })

    output$results <- shiny::renderUI({
      shiny::validate(shiny::need(
        !is.null(responses()),
        "Administer the instrument to view responses and the report."
      ))
      r <- responses()
      incomplete <- .panel_gui_incomplete_runs(r)
      complete <- setdiff(unique(r$data[["run"]]), incomplete)
      shiny::tagList(
        shiny::uiOutput(ns("result_status")),
        shiny::tags$h5("Response shares"),
        DT::DTOutput(ns("response_shares_tbl")),
        if (length(complete) > 1L || length(incomplete)) shiny::tagList(
          shiny::tags$h5("Consistency across runs"),
          if (length(complete) > 1L) {
            DT::DTOutput(ns("run_summary_tbl"))
          } else {
            shiny::tags$p("The comparison needs at least two complete runs.")
          },
          if (length(incomplete)) shiny::tags$p(
            class = "text-muted",
            sprintf("The comparison excludes incomplete run %s.", paste(incomplete, collapse = ", "))
          ),
          if (length(complete) > 1L) shiny::uiOutput(ns("variation_ui"))
        ),
        shiny::uiOutput(ns("timing_ui")),
        shiny::tags$h5("Bias audit"),
        shiny::tags$p(
          class = "text-muted",
          "Parse and execution failures are counts. The order-effect p-value tests sensitivity to the first option shown."
        ),
        DT::DTOutput(ns("bias_tbl")),
        shiny::tags$h5("Diagnostics"),
        DT::DTOutput(ns("diagnostics_tbl")),
        shiny::uiOutput(ns("analysis_controls")),
        shiny::uiOutput(ns("analysis_error")),
        shiny::uiOutput(ns("benchmark_results")),
        bslib::accordion(
          bslib::accordion_panel(
            "Technical details",
            shiny::tags$h6("Response-level data"),
            DT::DTOutput(ns("responses_tbl")),
            shiny::tags$h6("Report"),
            LLMR.shiny::text_block_output(ns("report"), height = "20rem")
          ),
          open = FALSE
        ),
        shiny::downloadButton(ns("download_bundle"), "Download run files"),
        shiny::tags$p(class = "text-muted",
          "The zip includes the result, settings, seeds and call log.",
          "Run rebuild.R in the unzipped folder to recreate the tables offline.",
          "Keep the files private because they contain persona text and answers.")
      )
    })

    output$result_status <- shiny::renderUI({
      r <- responses()
      shiny::req(r)
      data <- r$data
      n_runs <- if ("run" %in% names(data)) length(unique(data$run)) else 1L
      details <- tables()$diagnostics
      failures <- sum(details$execution_failures)
      parse_failures <- sum(details$parse_failures)
      benchmark_state <- tolower(details$benchmark_state[1])
      bslib::card(
        class = if (failures || parse_failures || !identical(r$meta$status, "complete")) "border-warning" else "border-success",
        bslib::card_body(
          if (identical(r$meta$mode, "demo") && !identical(shared$mode(), "demo")) {
            LLMR.shiny::demo_banner_ui()
          },
          if (isTRUE(r$meta$status %in% c("stopped", "failed"))) {
            shiny::tags$p(sprintf("Run %s. Kept %d of %d requests.",
                                  r$meta$status, nrow(data), r$meta$planned_calls))
          },
          if (!identical(r$meta$mode, "demo")) {
            details <- details[1, ]
            shiny::tags$dl(
              shiny::tags$dt("Served model"), shiny::tags$dd(details$served_model),
              shiny::tags$dt("Settings not sent"), shiny::tags$dd(details$not_sent),
              shiny::tags$dt("Replies read from the log"), shiny::tags$dd(details$reused_calls)
            )
          },
          shiny::tags$p(
            class = "mb-0",
            sprintf(
              paste0(
                "%d response row(s) from %d run(s). %d execution failure(s), ",
                "%d parse failure(s); %s."
              ),
              nrow(data), n_runs, failures, parse_failures, benchmark_state
            )
          )
        )
      )
    })

    output$response_shares_tbl <- DT::renderDT({
      .panel_gui_datatable(tables()$response_shares, wide_column = "response",
                           identifier_columns = "item_id")
    })
    output$run_summary_tbl <- DT::renderDT({
      .panel_gui_datatable(tables()$run_summary, wide_column = "response",
                           identifier_columns = "item_id")
    })

    output$variation_ui <- shiny::renderUI({
      if (!nrow(tables()$run_summary)) return(NULL)
      if (!requireNamespace("ggplot2", quietly = TRUE)) {
        return(LLMR.shiny::install_guidance_ui(
          "ggplot2", "Response-share variation plot"
        ))
      }
      shiny::plotOutput(ns("variation_plot"), height = "360px")
    })

    output$variation_plot <- shiny::renderPlot({
      shiny::req(requireNamespace("ggplot2", quietly = TRUE))
      shares <- .panel_gui_run_shares(responses(), complete_only = TRUE)
      shiny::req(length(unique(shares$run)) > 1L)
      ggplot2::ggplot(
        shares,
        ggplot2::aes(
          x = run, y = share, colour = response, group = response
        )
      ) +
        ggplot2::geom_line(linewidth = 0.7, na.rm = TRUE) +
        ggplot2::geom_point(size = 2.4, na.rm = TRUE) +
        ggplot2::facet_wrap(ggplot2::vars(item_id)) +
        ggplot2::scale_x_continuous(
          breaks = sort(unique(shares$run))
        ) +
        ggplot2::scale_y_continuous(limits = c(0, 1)) +
        ggplot2::labs(
          caption = responses()$meta$demo_notice,
          x = "run", y = "share of valid responses", colour = "response"
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          legend.position = "bottom",
          axis.text = ggplot2::element_text(size = 11),
          strip.text = ggplot2::element_text(size = 11)
        )
    })

    output$timing_ui <- shiny::renderUI({
      timing <- tables()$timing
      if (is.null(timing)) return(NULL)
      shiny::tagList(
        shiny::tags$h5("Timing"),
        shiny::tableOutput(ns("timing_tbl")),
        if (requireNamespace("ggplot2", quietly = TRUE)) {
          shiny::plotOutput(ns("timing_plot"), height = "300px")
        } else {
          LLMR.shiny::install_guidance_ui("ggplot2", "Call timing plot")
        }
      )
    })

    output$timing_tbl <- shiny::renderTable({
      shiny::req(tables()$timing)
    }, striped = TRUE, bordered = TRUE, spacing = "s")

    output$timing_plot <- shiny::renderPlot({
      shiny::req(requireNamespace("ggplot2", quietly = TRUE))
      usage <- responses()$usage
      duration <- suppressWarnings(as.numeric(usage$duration))
      keep <- is.finite(duration) & duration >= 0
      timing <- data.frame(
        call = seq_len(sum(keep)),
        duration = duration[keep],
        run = if ("run" %in% names(usage)) usage$run[keep] else 1L
      )
      ggplot2::ggplot(
        timing,
        ggplot2::aes(x = call, y = duration, colour = factor(run))
      ) +
        ggplot2::geom_point(size = 2.2) +
        ggplot2::labs(
          caption = responses()$meta$demo_notice,
          x = "recorded call", y = "seconds", colour = "run"
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          legend.position = "bottom",
          axis.text = ggplot2::element_text(size = 11)
        )
    })

    output$bias_tbl <- DT::renderDT({
      .panel_gui_datatable(tables()$bias, identifier_columns = "item_id")
    })
    output$diagnostics_tbl <- DT::renderDT({
      .panel_gui_datatable(tables()$diagnostics, identifier_columns = "item_id")
    })

    output$analysis_controls <- shiny::renderUI({
      r <- shiny::req(responses())
      if (is.null(r$instrument$conjoint)) {
        return(shiny::tags$p(class = "text-muted",
          "Response and order diagnostics for this administration appear above."))
      }
      shiny::tagList(
        shiny::tags$h5("Conjoint AMCE"),
        shiny::tags$p(class = "text-muted",
          "Estimate average marginal component effects from the recorded profile assignments."),
        shiny::uiOutput(ns("amce_action")),
        DT::DTOutput(ns("amce_tbl"))
      )
    })

    output$amce_tbl <- DT::renderDT({
      .panel_gui_datatable(shiny::req(tables()$amce), wide_column = "level",
                           wrap_columns = "attribute")
    })

    output$benchmark_results <- shiny::renderUI({
      if (is.null(responses()$benchmark)) return(NULL)
      shiny::tagList(
        shiny::tags$h5("Benchmark comparison"),
        DT::DTOutput(ns("benchmark_tbl")),
        if (requireNamespace("ggplot2", quietly = TRUE)) {
          shiny::plotOutput(ns("benchmark_plot"), height = "360px")
        } else {
          LLMR.shiny::install_guidance_ui(
            "ggplot2", "Benchmark comparison plot"
          )
        }
      )
    })

    output$benchmark_tbl <- DT::renderDT({
      .panel_gui_datatable(shiny::req(tables()$benchmark), wide_column = "response",
                           identifier_columns = "item_id")
    })

    output$benchmark_plot <- shiny::renderPlot({
      shiny::req(
        responses()$benchmark,
        requireNamespace("ggplot2", quietly = TRUE)
      )
      plot(responses())
    })

    output$download_bundle <- shiny::downloadHandler(
      filename = function() paste0("llmrpanel_artifacts_", Sys.Date(), ".zip"),
      content = function(file) {
        .panel_gui_bundle_artifacts(
          shiny::req(responses()), file, run_log(), amce = !is.null(amce_result())
        )
      }
    )

    output$responses_tbl <- DT::renderDT({
      shiny::req(responses())
      .panel_gui_datatable(
        tables()$responses,
        wide_column = "response_text",
        wrap_columns = c(
          "response", "error_message", "option_order", "profiles"
        ),
        identifier_columns = c(
          "run", "persona_id", "item_id", "response_id"
        ),
        hide_identifiers = TRUE,
        page_length = 5L
      )
    })

    output$report <- shiny::renderText({
      shiny::req(responses())
      LLMR.shiny::report_text(responses())
    })
  })
}
