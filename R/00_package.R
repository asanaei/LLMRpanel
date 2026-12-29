#' Survey and experiment design with language model persona panels
#'
#' Use a simulated panel to pilot question wording or check whether the
#' model's answer depends on which option appears first. The answers
#' describe the model under the personas you supply. They cannot estimate
#' public opinion. Agreement with human answers on one item does not
#' establish agreement on others.
#'
#' [panel_from_margins()] draws attributes independently.
#' [panel_from_data()] samples whole rows with replacement.
#' [panel_from_personas()] lets you select respondents and decide which
#' past answers to show. See [anes_2024_personas] for sample records.
#'
#' [panel_instrument()] combines survey items into an instrument.
#' [conjoint_design()] and [conjoint_instrument()] create forced-choice
#' conjoint tasks.
#'
#' [panel_administer()] sends an independent request for each persona-item
#' pair. It records the item's fixed instrument position and the displayed
#' option order. Choice options can be permuted, and Likert scales can be
#' displayed in their original or reversed order.
#' [panel_batch_submit()] submits administrations through a provider's
#' batch API.
#'
#' [panel_benchmark()] compares response shares with a supplied benchmark.
#' [panel_bias_audit()] counts parse failures and tests first-option
#' sensitivity. [conjoint_amce()] estimates conjoint effects from the
#' recorded respondent-level profile assignments.
#'
#' @keywords internal
#' @importFrom rlang %||% abort
"_PACKAGE"

#' Shared generic methods
#'
#' LLMRpanel provides `LLMR::diagnostics()`, `LLMR::report()`, and `plot()`
#' methods for `panel_responses` objects, and `tibble::as_tibble()` methods
#' for `panel_responses` and `silicon_panel` objects.
#'
#' @return `diagnostics()` returns the [panel_bias_audit()] tibble, one row per
#'   item in each run. Four columns repeat on every row. `benchmark_state`
#'   gives `"NOT BENCHMARKED"`, `"PARTIALLY BENCHMARKED"`, or `"BENCHMARKED"`.
#'   `items_covered` counts closed items covered by the benchmark, and
#'   `items_total` counts closed items administered. `mean_abs_dev` gives the
#'   benchmark's mean absolute deviation, or `NA` when there is no benchmark.
#'
#'   `report()` returns a `panel_report` character vector that
#'   prints one line per element. The lines give the benchmark state, the
#'   panel's source and fields shown to the model, and the response and failure
#'   counts. They name the models that answered and the settings LLMR left
#'   out when those details are available. They also summarize each item's
#'   test from [panel_bias_audit()].
#'
#'   `as_tibble()` returns a tibble. For `panel_responses`, it is the `data`
#'   field, with one row per persona-item pair. For a `silicon_panel`, it is
#'   the persona table without the `silicon_panel` class or the `margins`,
#'   `source`, `source_rows`, and `design` attributes.
#'
#' @name panel_generics
#' @aliases diagnostics.panel_responses report.panel_responses
#' @aliases as_tibble.silicon_panel as_tibble.panel_responses
NULL

utils::globalVariables(c("item_id", "response", "share", "share_human",
                         "share_silicon", "response_key", "series", "run",
                         "call", "duration"))

# Braces inside an inserted value stay literal.
.fill <- function(template, values) {
  hits <- gregexpr("\\{[^{}]+\\}", template)
  tags <- regmatches(template, hits)[[1]]
  if (!length(tags)) return(template)
  keys <- substring(tags, 2L, nchar(tags) - 1L)
  replacements <- vapply(keys, function(key) {
    if (key %in% names(values)) as.character(values[[key]])
    else paste0("{", key, "}")
  }, character(1))
  regmatches(template, hits) <- list(unname(replacements))
  template
}

# Try the reply as written before stripping punctuation so labels such as
# "None." can match verbatim.
.match_option <- function(x, options) {
  x <- trimws(as.character(x))
  if (x %in% options) return(x)
  hit <- match(tolower(x), tolower(options))
  if (!is.na(hit)) return(options[hit])
  quo <- "[\"'`\u2018\u2019\u201c\u201d]+"
  y <- gsub(paste0("^", quo, "|", quo, "$"), "", x)
  y <- trimws(sub("[.!,]+$", "", y))
  if (nzchar(y) && !identical(y, x)) {
    if (y %in% options) return(y)
    hit <- match(tolower(y), tolower(options))
    if (!is.na(hit)) return(options[hit])
  }
  NA_character_
}
