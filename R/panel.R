# Keep the dictionary and field groups aligned with the selected columns.
.restrict_persona_frame <- function(frame, columns) {
  .check_fields(columns, names(frame), "columns")
  keep <- unique(columns)
  out <- frame[, keep, drop = FALSE]
  dict <- attr(frame, "dictionary")
  if (!is.null(dict)) attr(out, "dictionary") <- dict[dict$handle %in% keep, , drop = FALSE]
  df <- attr(frame, "demographic_fields")
  if (!is.null(df)) attr(out, "demographic_fields") <- intersect(df, keep)
  af <- attr(frame, "answer_fields")
  if (!is.null(af)) attr(out, "answer_fields") <- intersect(af, keep)
  class(out) <- unique(c("llmrpanel_persona_frame", "persona_frame", class(frame)))
  out
}

.check_fields <- function(fields, available, arg) {
  unknown <- setdiff(fields, available)
  if (!is.character(fields) || length(unknown) ||
      (arg == "columns" && !length(fields))) {
    bad <- if (length(unknown)) unknown else fields
    abort(sprintf("`%s` contains %s. Select one or more column names from `data`.",
                  arg, .show_value(bad)))
  }
}

.check_margins <- function(margins, persona_template) {
  if (!is.list(margins) || !length(margins) || is.null(names(margins)) ||
      anyNA(names(margins)) || any(!nzchar(names(margins)))) {
    abort("`margins` must be a named list of named probability vectors.")
  }
  .check_reserved_names(names(margins), "`margins`")
  for (name in names(margins)) {
    m <- margins[[name]]
    if (is.null(names(m)) || anyNA(names(m)) || any(!nzchar(names(m)))) {
      abort("Every margin must be a named probability vector.")
    }
    if (!is.numeric(m) || any(!is.finite(m)) || any(m < 0)) {
      abort(sprintf("`margins` has %s for '%s'. Supply finite, nonnegative weights.",
                    .show_value(m), name))
    }
    if (!is.finite(sum(m)) || sum(m) <= 0) {
      abort(sprintf("Margin '%s' must have a positive, finite total weight.", name))
    }
  }
  if (is.null(persona_template)) return(names(margins))
  .check_item_text(persona_template, "persona_template")
  keys <- .panel_template_keys(persona_template)
  unknown <- setdiff(keys, names(margins))
  if (length(unknown)) {
    abort(sprintf("`persona_template` contains %s. Use names from `margins` inside braces.",
                  paste0("{", unknown, "}", collapse = ", ")))
  }
  keys
}

# Base data-frame subsetting can drop the ANES dictionary. Matching column
# names let the renderer recover question labels and recognize demographics.
.panel_restore_dictionary <- function(data) {
  if (!is.null(attr(data, "dictionary"))) return(data)
  ref <- LLMRpanel::anes_2024_personas
  cols <- names(data)
  if (!length(cols) || !all(cols %in% names(ref))) return(data)
  dict <- attr(ref, "dictionary")
  attr(data, "dictionary") <- dict[dict$handle %in% cols, , drop = FALSE]
  attr(data, "demographic_fields") <- intersect(attr(ref, "demographic_fields"), cols)
  message(paste("`data` has no dictionary. Using the question labels and",
                "demographic fields from `anes_2024_personas` for matching columns."))
  data
}

# The panel reserves these names for its own ID and rendered text.
.check_reserved_names <- function(nms, what) {
  bad <- intersect(c("persona_id", "persona"), nms)
  if (length(bad)) {
    abort(sprintf(
      "%s must not use the reserved name(s) %s; the panel creates its own `persona_id` and `persona` columns. Rename the input.",
      what, paste(sprintf("'%s'", bad), collapse = ", ")))
  }
  invisible(nms)
}

#' Draw a persona panel from population margins
#'
#' The function draws each attribute independently for `n` personas.
#' Use [panel_from_data()] to keep observed combinations of attributes
#' together. Set a seed before the draw to reproduce it.
#'
#' @param margins A named list of named numeric vectors, such as
#'   `list(age = c("18-34" = .3, "35-64" = .45, "65+" = .25))`.
#'   The weights must be finite and nonnegative, with a positive finite
#'   sum. The function divides each weight by the sum.
#' @param n Panel size. Supply a positive whole number.
#' @param persona_template Text with `{attribute}` placeholders filled in
#'   for each persona. Each placeholder must name a margin. `NULL` builds a
#'   plain "attribute: value" persona.
#' @return A `silicon_panel` tibble with `persona_id`, one column per
#'   attribute, and `persona` (the persona text). The `design` attribute
#'   records the template and the field names it uses.
#' @examples
#' set.seed(110)
#' panel <- panel_from_margins(
#'   list(cohort = c(young = .3, middle = .45, older = .25),
#'        party  = c(left = .45, right = .45, independent = .10)),
#'   n = 50,
#'   persona_template = "A {cohort} voter who leans {party}."
#' )
#' panel
#' @export
panel_from_margins <- function(margins, n, persona_template = NULL) {
  .check_count(n, "n")
  fields <- .check_margins(margins, persona_template)
  cols <- lapply(margins, function(m) {
    sample(names(m), n, replace = TRUE, prob = m / sum(m))
  })
  out <- tibble::as_tibble(cols)
  out <- tibble::add_column(out, persona_id = seq_len(n), .before = 1)
  out$persona <- vapply(seq_len(n), function(i) {
    vals <- lapply(cols, `[[`, i)
    if (is.null(persona_template)) {
      paste(sprintf("%s: %s", names(vals), unlist(vals)), collapse = "; ")
    } else {
      .fill(persona_template, vals)
    }
  }, character(1))
  structure(out, class = c("silicon_panel", class(out)),
            margins = margins, source = "margins",
            design = list(fields = fields, persona_template = persona_template))
}

#' Draw a persona panel from microdata rows
#'
#' The function samples whole rows with replacement. Each persona keeps
#' the combination of values in one row. Set a seed to repeat the draw.
#'
#' The panel's `margins` attribute gives proportions in the source data
#' for each selected column. The proportions exclude missing values and use
#' sampling weights when supplied. [LLMR::report()] names the source and the
#' fields shown. See [panel_from_personas()] for how the package converts
#' values to text.
#'
#' @param data A data frame with one row per source case.
#' @param n Panel size. Supply a positive whole number.
#' @param persona_template Text with `{attribute}` placeholders named for
#'   columns in `columns`. Missing values leave blanks and trigger a warning.
#'   Unknown names stay in braces and trigger a warning. The function rejects
#'   placeholders for recognized identifiers, `ideology_score` and the named
#'   weight column. With `NULL`, plain data frames give "attribute: value"
#'   pairs. A frame from [as_persona_frame()] separates background from answers.
#' @param columns Attribute columns to keep. Defaults to every column
#'   except the `weights` column when one is given. The panel keeps identifier
#'   columns but omits them from the persona text.
#' @param weights Optional name of a single column of nonnegative sampling
#'   weights. Rows are drawn with probability proportional to their weights.
#'   The weight column is omitted from the persona text.
#' @inheritParams panel_from_personas
#' @return A `silicon_panel` tibble with `persona_id`, the selected
#'   attribute columns, and `persona`. Its `source_rows` attribute gives the
#'   source row in `data` for each persona in `persona_id` order.
#'   The `design` attribute retains the sampling and rendering settings.
#' @examples
#' set.seed(110)
#' src <- data.frame(
#'   education = c("college", "college", "no college", "no college"),
#'   income    = c("high", "high", "low", "low"),
#'   weight    = c(2, 2, 1, 1))
#' panel_from_data(src, n = 10, columns = c("education", "income"),
#'                 weights = "weight",
#'                 persona_template = "A {education} respondent earning {income}.")
#' @export
panel_from_data <- function(data, n, persona_template = NULL,
                            columns = NULL, weights = NULL, na_strings = NULL) {
  stopifnot(is.data.frame(data))
  .check_count(n, "n")
  if (!nrow(data)) abort("`data` must contain at least one row.")
  if (!is.null(weights)) {
    stopifnot(is.character(weights), length(weights) == 1L)
    if (!(weights %in% names(data))) abort("`weights` must name a column in `data`.")
    prob <- data[[weights]]
    if (!is.numeric(prob) || anyNA(prob) || any(prob < 0) || sum(prob) <= 0) {
      abort("`weights` must name a nonnegative numeric column with positive total weight.")
    }
  } else {
    prob <- NULL
  }
  if (is.null(columns)) {
    columns <- setdiff(names(data), weights %||% character(0))
  }
  .check_fields(columns, names(data), "columns")
  .check_reserved_names(columns, "`columns`")
  na <- .panel_check_na_strings(na_strings)
  weight_col <- weights %||% character(0)
  never <- .panel_excluded(data, c(weight_col, "ideology_score"))
  if (!is.null(persona_template)) {
    blocked <- intersect(.panel_template_keys(persona_template), never)
    if (length(blocked)) {
      abort(sprintf(paste(
        "`persona_template` uses %s, which holds case identifiers, sampling",
        "weights, or `ideology_score`; such columns are never rendered into",
        "persona text."),
        paste0("{", blocked, "}", collapse = ", ")))
    }
  }

  # A persona frame supplies question labels and separates background from
  # answers when there is no template.
  use_rich <- is.null(persona_template) && inherits(data, "persona_frame")
  if (use_rich) {
    src <- .restrict_persona_frame(data, columns)
    fields <- .panel_persona_fields(src, exclude = weight_col)
    shown <- fields$field
  } else {
    shown <- setdiff(columns, never)
  }
  if (is.null(persona_template) && !length(shown)) {
    abort(paste(
      "`columns` selects only columns that are never rendered into persona text",
      "(identifiers, the weight column, or `ideology_score`); select at least",
      "one attribute column."))
  }

  idx <- sample(seq_len(nrow(data)), n, replace = TRUE, prob = prob)
  attrs <- as.data.frame(data)[idx, columns, drop = FALSE]
  out <- tibble::as_tibble(attrs)
  out <- tibble::add_column(out, persona_id = seq_len(n), .before = 1)

  if (use_rich) {
    .panel_wording_conditions(fields)
    prepared <- .panel_prepare(src, fields$field, idx, na)
    rendered <- lapply(idx, function(r) {
      .render_persona_text(src, r, na_strings = na, exclude = weight_col,
                           fields = fields, prepared = prepared)
    })
  } else if (is.null(persona_template)) {
    prepared <- .panel_prepare(data, shown, idx, na)
    rendered <- lapply(idx, function(r) .panel_flat_text(r, prepared))
  } else {
    unknown <- setdiff(.panel_template_keys(persona_template), columns)
    if (length(unknown)) {
      warning(sprintf(paste("`persona_template` names %s, not among `columns`; the",
                            "placeholder is left in the text as written."),
                      paste0("{", unknown, "}", collapse = ", ")), call. = FALSE)
    }
    keys <- intersect(.panel_template_keys(persona_template), columns)
    prepared <- .panel_prepare(data, keys, idx, na)
    rendered <- lapply(idx, function(r) {
      .panel_template_text(r, persona_template, prepared)
    })
  }
  out$persona <- .panel_texts(rendered)
  .panel_rendering_conditions(rendered, template = !is.null(persona_template))
  # Source margins use rendered categories and the weights used for sampling.
  margins <- lapply(stats::setNames(columns, columns), function(cl) {
    col <- .panel_decode_column(data[[cl]], na)
    if (is.null(prob)) {
      prop.table(table(col))
    } else {
      w <- tapply(prob, col, sum)
      w[is.na(w)] <- 0
      prop.table(w)
    }
  })
  structure(out, class = c("silicon_panel", class(out)), margins = margins,
            source = "microdata", source_rows = as.integer(idx),
            design = list(rendered = out$persona, fields = prepared$columns,
                          missing = prepared$missing,
                          rows = seq_len(nrow(data)), weights = as.vector(prob),
                          weight_column = weights, sampled = TRUE, na_strings = na,
                          persona_template = persona_template))
}

#' Draw a panel from a persona data frame
#'
#' Each row supplies one person's background and past survey answers.
#' [LLMR::llm_persona_demographic_fields()] identifies background fields.
#' The remaining eligible columns supply answers unless the frame's
#' `answer_fields` attribute limits them. The model sees each answer with
#' the label in the dictionary's `question` column or the text you supply
#' in `questions`. If a label is missing, the function warns and uses the
#' column name.
#'
#' The `margins` attribute gives demographic proportions among the drawn
#' personas. The constructor numbers personas from 1 in draw order.
#' If you keep those `persona_id` values when you subset the panel, use
#' `attr(panel, "source_rows")[panel$persona_id]` to find the source row
#' for each remaining persona.
#' The result of [panel_administer()] records source rows in panel order
#' in `meta$source_rows`. Set a seed before sampling to repeat the draw.
#'
#' @section Rendering of values:
#' * The package reads value labels from the `labels` attribute, including
#'   those from `haven::read_dta()` and `haven::read_sav()`. It removes
#'   code prefixes such as "1. " from "1. Male" and reads coded factor
#'   levels and text such as "\[1\] 1. Male".
#' * On a scale with labeled endpoints, an unlabeled value can appear as
#'   "5 on a scale from 1 (Fewer services) to 7 (More services)".
#'   A scale centered on zero can also have a labeled midpoint.
#'   Outside a recognized scale, an unlabeled negative code in a labeled
#'   numeric column triggers a warning and counts as missing. Other
#'   unlabeled codes appear as numbers. The package warns about them
#'   unless the column has at most one nonnegative substantive label or
#'   only labels for bounds such as "Age 80 or older".
#' * The package omits missing values and blank text. It respects SPSS
#'   `na_values` and `na_range` on labeled columns. A label matching
#'   `na_strings` counts as missing if its code is negative or at least
#'   90, or if only filler words and annotations remain after the match.
#'   For example, "Refused to answer" drops out and "I refused to answer
#'   the door" stays. The package reports omissions by field and lists
#'   up to eight fields per message.
#' * Check warnings about negative labels outside centered scales and
#'   labels exactly 80 characters long. A negative code may indicate
#'   missing data, and a Stata label may have been cut short.
#' * The model never sees `persona`, `ideology_score`, a column named by
#'   `weights`, or recognized identifiers. These include columns labeled
#'   as case or respondent IDs and columns with any of these names,
#'   regardless of letter case.
#'   `id`, `caseid`, `case_id`, `respondent_id`, `respid`, `resp_id`,
#'   `persona_id`, `uid`, `record_id`, `row_id`, `responseid`, `response_id`,
#'   `participant_id`, `participantid`, `subject_id`, `subjectid`, `user_id`,
#'   `userid`, `prolific_pid`, `workerid`, `worker_id`, `caseno` and `qkey`.
#'   Use `columns` to leave out other identifiers or analysis variables.
#'
#' @param data A data frame with one row per person, such as [anes_2024_personas].
#' @param n Use `NULL` to keep the selected rows in order. With a positive whole
#'   number, the function draws that many rows without replacement up to the
#'   pool size. Above that size, it draws with replacement and warns.
#' @param rows Select the pool before sampling. Supply whole row numbers,
#'   a logical vector with one entry per row, or a function that takes
#'   `data` and returns such a vector. The function warns and skips
#'   missing logical values. Factors and character vectors cause an error.
#' @param weights Supply a column name or a numeric vector aligned with
#'   the selected rows. Weights must be finite and nonnegative with a
#'   positive sum. `NULL` gives equal chances. Each draw uses weights in
#'   proportion to their values among the rows available for that draw. Without
#'   replacement, inclusion probabilities need not be proportional to
#'   weights. At least `n` rows must then have positive weight.
#'   The function warns when you supply weights and `n` equals the pool
#'   size because the weights can affect only the order. It also warns
#'   when you supply weights with `n = NULL` because it skips sampling.
#' @param columns Character vector of fields to render. `NULL` uses all
#'   eligible fields, including survey answers. Select demographic fields
#'   alone to withhold prior answers. Row selection and sampling use the
#'   full frame.
#' @param questions Optional named character vector of question texts, with
#'   column names as names, as in
#'   `c(services = "Should the government provide fewer or more services?")`.
#'   These texts take precedence over questions in the frame's dictionary.
#'   The function warns about names that are not columns of `data`.
#' @param na_strings Regular expressions for missing values. Matching
#'   ignores case. The defaults include "Refused", "Don't know" and
#'   "Not asked". Supply your own patterns to replace the defaults or
#'   `character(0)` to turn off pattern matching.
#' @return A `silicon_panel` tibble with `persona_id`, the demographic
#'   columns as they appear in the persona text (`NA` where a value is left
#'   out), and `persona`. The attributes `margins`, `source` and `source_rows`
#'   describe the panel. `design` retains the sampling and rendering settings.
#' @seealso [anes_2024_personas], [as_persona_frame()], [panel_administer()].
#' @examples
#' set.seed(110)
#' people <- LLMRpanel::anes_2024_personas
#' panel <- panel_from_personas(people, n = 8,
#'                              columns = attr(people, "demographic_fields"))
#' panel
#'
#' # The text places 5 on the scale and leaves out -9.
#' survey <- data.frame(age = c("18-29", "65 or older", "30-49"))
#' survey$services <- structure(c(1, 5, -9), labels = c(
#'   "1. Government should provide many fewer services" = 1,
#'   "7. Government should provide many more services" = 7,
#'   "-9. Refused" = -9))
#' labeled_panel <- panel_from_personas(
#'   survey, questions = c(services = "Government services and spending"))
#' labeled_panel$persona
#' @export
panel_from_personas <- function(data, n = NULL, rows = NULL,
                                weights = NULL, questions = NULL,
                                na_strings = NULL, columns = NULL) {
  if (missing(data) || is.null(data)) {
    abort(paste(
      "`data` is required. For the bundled example personas pass",
      "LLMRpanel::anes_2024_personas explicitly (100 diversity-selected United",
      "States respondents, no survey weights, not representative)."))
  }
  stopifnot(is.data.frame(data))
  if (!nrow(data)) abort("`data` must contain at least one row.")
  data <- .panel_restore_dictionary(data)
  na <- .panel_check_na_strings(na_strings)
  questions <- .panel_check_questions(questions, names(data))

  N <- nrow(data)
  idx <- seq_len(N)
  if (!is.null(rows)) {
    if (is.function(rows)) {
      flag <- rows(data)
      if (!is.logical(flag) || length(flag) != N) {
        abort("A `rows` predicate must return one logical per row of `data`.")
      }
      if (anyNA(flag)) {
        warning(sprintf(paste("The `rows` predicate returned NA for %d row(s); they",
                              "are left out."), sum(is.na(flag))), call. = FALSE)
      }
      idx <- which(flag)
    } else if (is.logical(rows)) {
      if (length(rows) != N) {
        abort("A logical `rows` selector must have one entry per row of `data`.")
      }
      if (anyNA(rows)) {
        warning(sprintf(paste("The logical `rows` selector is NA for %d row(s); they",
                              "are left out."), sum(is.na(rows))), call. = FALSE)
      }
      idx <- which(rows)
    } else {
      if (!is.numeric(rows) || anyNA(rows) || any(rows != floor(rows)) ||
          any(rows < 1) || any(rows > N)) {
        abort("`rows` indices must be whole numbers between 1 and nrow(data), with no NA.")
      }
      idx <- as.integer(rows)
    }
    if (!length(idx)) abort("`rows` selected no respondents.")
  }

  selected <- idx
  if (!is.null(n)) .check_count(n, "n")
  prob <- NULL
  if (!is.null(weights) && is.null(n)) {
    cli::cli_warn(paste(
      "`weights` are used only when `n` draws a sample; with `n = NULL`",
      "every selected row enters the panel and the weights are ignored."))
  }
  weight_col <- character(0)
  if (!is.null(weights)) {
    w <- if (is.character(weights) && length(weights) == 1L) {
      if (!(weights %in% names(data))) abort("`weights` must name a column in `data`.")
      weight_col <- weights
      col <- data[[weights]]
      if (!is.numeric(col)) {
        abort("`weights` must name a numeric column (a factor would be read as its codes).")
      }
      as.numeric(col)[idx]
    } else {
      if (!is.numeric(weights)) abort("`weights` must be numeric.")
      as.numeric(weights)
    }
    if (length(w) != length(idx)) abort("`weights` length must match the selected rows.")
    if (any(!is.finite(w)) || any(w < 0)) {
      abort("`weights` must be nonnegative with no NA or infinite values.")
    }
    if (sum(w) <= 0) abort("`weights` must have positive total weight.")
    prob <- w / sum(w)
  }

  if (!is.null(columns)) data <- .restrict_persona_frame(data, columns)
  if (!is.null(n)) {
    n <- as.integer(n)
    pool <- length(idx)
    if (!is.null(prob) && n <= pool && n > sum(prob > 0)) {
      abort(sprintf(paste(
        "`n` is %d but only %d selected rows have positive `weights`.",
        "Reduce `n` or supply more positive weights."), n, sum(prob > 0)))
    }
    if (!is.null(prob) && n == pool) {
      warning(sprintf(paste(
        "`n` equals the pool size (%d). Sampling without replacement includes",
        "every selected row. The weights can affect only the order."), pool),
        call. = FALSE)
    }
    if (n > pool) {
      warning(sprintf(paste0(
        "Drawing %d personas from %d distinct respondent(s) (~%.0f-fold ",
        "duplication). Diversity is capped by the source; supply a larger frame ",
        "or use panel_from_margins() for more distinct respondents."),
        n, pool, n / pool), call. = FALSE)
    }
    # Sample positions because sample() treats a single row number as a range.
    idx <- idx[sample.int(pool, n, replace = n > pool, prob = prob)]
  }

  .check_reserved_names(intersect(LLMR::llm_persona_demographic_fields(data), names(data)),
                        "The demographic columns of `data`")
  fields <- .panel_persona_fields(data, exclude = weight_col, questions = questions)
  demo_cols <- fields$field[fields$kind == "demographic"]
  if (!length(demo_cols)) {
    cli::cli_inform(paste(
      "No demographic columns were recognized in `data`; personas render from",
      "their stated answers alone, and the panel cites no demographic margins."))
  }
  .panel_wording_conditions(fields)

  # Compute margins from the same demographic labels the personas state.
  attrs <- tibble::as_tibble(lapply(stats::setNames(demo_cols, demo_cols), function(f) {
    as.character(.panel_decode_column(data[[f]], na))[idx]
  }), .rows = length(idx))
  out <- tibble::add_column(attrs, persona_id = seq_along(idx), .before = 1)
  prepared <- .panel_prepare(data, fields$field, idx, na)
  rendered <- lapply(idx, function(r) {
    .render_persona_text(data, r, na_strings = na, exclude = weight_col,
                         questions = questions, fields = fields, prepared = prepared)
  })
  out$persona <- .panel_texts(rendered)
  .panel_rendering_conditions(rendered)

  margins <- lapply(attrs[demo_cols], function(col) prop.table(table(col[!is.na(col)])))
  structure(out, class = c("silicon_panel", class(out)), margins = margins,
            source = "personas", source_rows = as.integer(idx),
            design = list(rendered = out$persona, fields = fields$field,
                          missing = prepared$missing,
                          rows = selected, weights = if (!is.null(prob)) w,
                          weight_column = if (length(weight_col)) weight_col,
                          sampled = !is.null(n), na_strings = na))
}

# Keep the constructor's source_rows indexed by the original IDs. Track
# the positions of a row subset separately so users can relabel IDs.
#' @export
`[.silicon_panel` <- function(x, i, j, drop = FALSE, ...) {
  out <- NextMethod("[")
  design <- attr(x, "design")
  dimensions <- nargs() - 1L - as.integer(!missing(drop))
  if (dimensions == 2L && !missing(i) && inherits(out, "silicon_panel") &&
      !is.null(design$rendered)) {
    if (is.character(i)) i <- match(i, rownames(x))
    index <- design$index %||% seq_len(nrow(x))
    design$index <- index[i]
    design$rendered <- design$rendered[i]
    attr(out, "design") <- design
  }
  out
}

#' @export
print.silicon_panel <- function(x, ...) {
  cat(sprintf("<silicon_panel | %d persona(s) | attributes: %s>\n",
              nrow(x), paste(names(attr(x, "margins")), collapse = ", ")))
  preview <- as.character(x$persona[1])
  if (nchar(preview) > 160L) preview <- paste0(substr(preview, 1L, 157L), "...")
  cat(sprintf("  e.g. %s\n", preview))
  invisible(x)
}

#' @exportS3Method tibble::as_tibble
as_tibble.silicon_panel <- function(x, ...) {
  attr(x, "margins") <- NULL
  attr(x, "source") <- NULL
  attr(x, "source_rows") <- NULL
  attr(x, "design") <- NULL
  class(x) <- setdiff(class(x), "silicon_panel")
  tibble::as_tibble(x, ...)
}
