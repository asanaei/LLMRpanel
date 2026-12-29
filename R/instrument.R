#' Survey items
#'
#' [item_choice()] offers a set of labels. [item_likert()] scores the
#' supplied scale in order, starting at 1. [item_open()] accepts free text.
#' [panel_administer()] trims open answers and records blank ones as `NA`.
#'
#' For closed items, the package trims the reply and checks for an exact
#' match, first with case and then ignoring case. If neither works, it
#' removes surrounding quotes and trailing periods, commas or exclamation
#' marks and tries again. Use nonempty labels without surrounding spaces.
#' Labels that differ only in case or surrounding spaces cause an error.
#'
#' @param id A nonempty string unique within the instrument.
#' @param text A nonempty string giving the question.
#' @param scale Two or more response labels in scoring order.
#' @param options Two or more choice labels.
#' @return An object of class `panel_item`.
#' @examples
#' item_likert("wk4", "A four-day work week would benefit society.")
#' item_choice("vote", "Which proposal do you prefer?", c("A", "B"))
#' item_open("why", "What would improve the city council's work?")
#' @name panel_items
NULL

# A short printed form of an offending value, for error messages.
.show_value <- function(x) {
  shown <- paste(deparse(x, width.cutoff = 60L), collapse = " ")
  if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
  shown
}

.check_count <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 1 ||
      x != round(x)) {
    abort(sprintf("`%s` must be one whole number of at least 1, not %s.",
                  arg, .show_value(x)))
  }
  invisible(x)
}

.check_item_text <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    abort(sprintf("`%s` must be one nonempty character string, not %s.",
                  arg, .show_value(x)))
  }
  invisible(x)
}

# Reject labels that would be ambiguous after trimming and folding case.
.check_labels <- function(x, arg) {
  if (!is.character(x) || length(x) < 2L) {
    abort(sprintf("`%s` must be a character vector of at least two labels, not %s.",
                  arg, .show_value(x)))
  }
  bad <- is.na(x) | !nzchar(trimws(x))
  if (any(bad)) {
    abort(sprintf("`%s` has a missing or empty label at position %s.",
                  arg, paste(which(bad), collapse = ", ")))
  }
  key <- tolower(trimws(x))
  clash <- duplicated(key) | duplicated(key, fromLast = TRUE)
  if (any(clash)) {
    abort(sprintf(paste(
      "`%s` has labels that replies cannot tell apart: %s.",
      "Labels must differ by more than case or surrounding spaces."),
      arg, paste(sprintf("\"%s\"", x[clash]), collapse = ", ")))
  }
  invisible(x)
}

#' @rdname panel_items
#' @export
item_likert <- function(id, text,
                        scale = c("strongly disagree", "disagree", "neutral",
                                  "agree", "strongly agree")) {
  .check_item_text(id, "id")
  .check_item_text(text, "text")
  .check_labels(scale, "scale")
  structure(list(id = id, text = text, type = "likert", options = scale),
            class = "panel_item")
}

#' @rdname panel_items
#' @export
item_choice <- function(id, text, options) {
  .check_item_text(id, "id")
  .check_item_text(text, "text")
  .check_labels(options, "options")
  structure(list(id = id, text = text, type = "choice", options = options),
            class = "panel_item")
}

#' @rdname panel_items
#' @export
item_open <- function(id, text) {
  .check_item_text(id, "id")
  .check_item_text(text, "text")
  structure(list(id = id, text = text, type = "open", options = NULL),
            class = "panel_item")
}

.panel_sentences <- list(
  system = paste("You are answering a survey strictly in character as the following",
                 "person, with their views, not yours."),
  closed = "Reply with exactly one of the listed options, nothing else.",
  open = "Answer briefly, in character."
)

#' Assemble an instrument
#'
#' Combines survey items and records the option-order randomization used
#' during administration.
#'
#' @param items A list of [panel_items], or a single item. Item identifiers
#'   must be unique.
#' @param randomize The default is `"option_order"`, which permutes choice
#'   options for each response. A Likert scale keeps its supplied order or is
#'   reversed, each with probability one-half. Use `character(0)` to keep
#'   the supplied option order.
#' @param prompt_templates A named list of replacement sentences. `system`
#'   introduces the persona. `closed` asks for one listed option and `open`
#'   asks for a short answer. Each entry takes one nonempty string. Omit
#'   an entry to keep its wording. `NULL` keeps all three sentences.
#' @return A `panel_instrument` with `items`, `randomize`, and the complete
#'   `prompt_templates` list.
#' @details
#' Each persona-item pair is a separate request. The model does not receive
#' earlier items or responses, so `"item_order"` is not allowed.
#'
#' Administration records the displayed options in `option_order`.
#' If any option contains a vertical bar, the record uses positions in
#' the supplied vector. See [panel_administer()] for the format.
#' `item_position` is the item's fixed, 1-based position in the instrument.
#' Likert scores use the supplied scale order, including when the displayed
#' scale is reversed.
#' @examples
#' panel_instrument(list(
#'   item_likert("trust", "The city council acts in the public interest."),
#'   item_open("reason", "What would improve the city council's work?")
#' ))
#'
#' panel_instrument(
#'   item_choice("fund", "Choose an investment.", c("transit", "roads")),
#'   randomize = character(0),
#'   prompt_templates = list(closed = "Give just one option as written.")
#' )
#' @export
panel_instrument <- function(items, randomize = "option_order",
                             prompt_templates = NULL) {
  if (inherits(items, "panel_item")) items <- list(items)
  stopifnot(is.list(items), length(items) >= 1L)
  for (it in items) {
    if (!inherits(it, "panel_item")) {
      abort("`items` must be built with item_likert()/item_choice()/item_open().")
    }
  }
  ids <- vapply(items, `[[`, "", "id")
  if (anyDuplicated(ids)) {
    abort(sprintf("Item ids must be unique; repeated: %s.",
                  paste(sprintf("\"%s\"", unique(ids[duplicated(ids)])),
                        collapse = ", ")))
  }
  if ("item_order" %in% randomize) {
    abort(paste(
      "`item_order` is unavailable because each item goes in a separate request.",
      "Use `option_order` to randomize the response options."))
  }
  bad <- setdiff(randomize, "option_order")
  if (length(bad)) abort("`randomize` may contain only 'option_order'.")
  sentences <- .panel_sentences
  if (!is.null(prompt_templates)) {
    keys <- names(prompt_templates)
    if (!is.list(prompt_templates) || is.null(keys) || anyNA(keys) ||
        anyDuplicated(keys) || !all(keys %in% names(sentences))) {
      abort(sprintf(paste(
        "`prompt_templates` has invalid entries %s.",
        "Supply a named list with each of system, closed and open at most once."),
        .show_value(keys %||% prompt_templates)))
    }
    for (key in keys) {
      .check_item_text(prompt_templates[[key]], paste0("prompt_templates$", key))
      sentences[[key]] <- unname(prompt_templates[[key]])
    }
  }
  structure(list(items = items, randomize = randomize, prompt_templates = sentences),
            class = "panel_instrument")
}

#' @export
print.panel_instrument <- function(x, ...) {
  cat(sprintf("<panel_instrument | %d item(s) | randomized: %s>\n",
              length(x$items),
              if (length(x$randomize)) paste(x$randomize, collapse = ", ")
              else "nothing"))
  for (it in x$items) cat(sprintf("  [%s] (%s) %s\n", it$id, it$type, it$text))
  invisible(x)
}

.draw_conjoint_task <- function(attributes, task, profiles) {
  draw_profile <- function() {
    # sample() treats a single positive integer level as a range of values.
    vapply(attributes,
           function(lv) as.character(lv[[sample.int(length(lv), 1L)]]),
           character(1))
  }

  rows <- list()
  seen <- character(0)
  for (pf in profiles) {
    prof <- draw_profile()
    tries <- 0L
    while (paste(prof, collapse = "\r") %in% seen && tries < 25L) {
      prof <- draw_profile()
      tries <- tries + 1L
    }
    seen <- c(seen, paste(prof, collapse = "\r"))
    rows[[length(rows) + 1L]] <- tibble::as_tibble(
      c(list(task = task, profile = pf), as.list(prof)))
  }
  do.call(rbind, rows)
}

.check_conjoint <- function(attributes, n_tasks, profiles_per_task, min_levels = 1L) {
  if (!is.list(attributes) || length(attributes) < 2L) {
    abort("`attributes` must be a named list with at least two attributes.")
  }
  nms <- names(attributes)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(trimws(nms)))) {
    abort("`attributes` must be a named list of level vectors.")
  }
  if (anyDuplicated(nms)) {
    abort(sprintf("Attribute names must be unique; repeated: %s.",
                  paste(sprintf("\"%s\"", unique(nms[duplicated(nms)])),
                        collapse = ", ")))
  }
  reserved <- intersect(nms, c("task", "profile", "persona_id", "chosen"))
  if (length(reserved)) {
    abort(sprintf(paste(
      "Attribute name %s is reserved for the design's own columns;",
      "rename the attribute."),
      paste(sprintf("\"%s\"", reserved), collapse = ", ")))
  }
  for (a in nms) {
    lv <- attributes[[a]]
    if (!is.atomic(lv) || !length(lv)) {
      abort(sprintf("Attribute \"%s\" must be a vector of at least one level.", a))
    }
    if (length(lv) < min_levels) {
      abort(sprintf(paste(
        "`attributes` gives only %s for '%s'.",
        "Supply at least %d distinct levels for each attribute."),
        .show_value(lv), a, min_levels))
    }
    lv <- as.character(lv)
    if (anyNA(lv) || any(!nzchar(trimws(lv)))) {
      abort(sprintf("Attribute \"%s\" has a missing or empty level at position %s.",
                    a, paste(which(is.na(lv) | !nzchar(trimws(lv))), collapse = ", ")))
    }
    if (anyDuplicated(lv)) {
      abort(sprintf("Attribute \"%s\" repeats the level(s) %s.", a,
                    paste(sprintf("\"%s\"", unique(lv[duplicated(lv)])),
                          collapse = ", ")))
    }
  }
  .check_count(n_tasks, "n_tasks")
  .check_count(profiles_per_task, "profiles_per_task")
}

#' Conjoint tasks
#'
#' The function draws a set of profiles for each forced-choice task. Each
#' attempt draws one level per attribute independently with equal probability
#' for each level. The function retries a duplicate up to 25 times within
#' a task and warns if duplicates remain, including when the number of
#' profiles exceeds the number of possible combinations.
#'
#' Administration draws profiles again for each persona, with the same retry
#' rule and no duplicate warning. Set a seed before each step to reproduce
#' its draws.
#'
#' @param attributes Named list of level vectors, with at least two
#'   attributes. Attribute names must be unique and nonempty and must not be
#'   `task`, `profile`, `persona_id`, or `chosen`, which name the design's own
#'   columns. Each attribute needs at least one level, and its levels must be
#'   unique, nonempty, and not missing.
#' @param n_tasks Number of tasks per persona. Supply a positive integer.
#' @param profiles_per_task Number of profiles per task. The default is
#'   two. The design accepts one or more, and [conjoint_instrument()]
#'   needs at least two.
#' @return A `conjoint_design` list with fields `profiles`, a tibble containing
#'   `task`, `profile`, and one column per attribute, and `attributes`, the
#'   named list of attribute levels. Use [conjoint_instrument()] to create
#'   forced-choice items from the design, then estimate with [conjoint_amce()]
#'   after administration.
#' @examples
#' set.seed(110)
#' conjoint_design(
#'   list(price = c("$10", "$20"), speed = c("slow", "fast")),
#'   n_tasks = 4)
#' @export
conjoint_design <- function(attributes, n_tasks = 5L, profiles_per_task = 2L) {
  .check_conjoint(attributes, n_tasks, profiles_per_task)
  nms <- names(attributes)
  rows <- lapply(seq_len(n_tasks), function(tk) {
    .draw_conjoint_task(attributes, tk, seq_len(profiles_per_task))
  })
  cramped <- any(vapply(rows, function(task) {
    anyDuplicated(task[, nms, drop = FALSE]) > 0L
  }, logical(1)))
  if (cramped) {
    space <- prod(lengths(attributes))
    if (space < profiles_per_task) {
      cli::cli_warn(paste(
        "The attribute space is too small for distinct profiles: it holds",
        "{space} distinct profile{?s} and each task shows {profiles_per_task},",
        "so every task contains duplicates."))
    } else {
      cli::cli_warn(paste(
        "Some tasks contain duplicate profiles because 25 redraws found no",
        "distinct one, although the attribute space holds {space} distinct",
        "profiles. Draw the design again, or show fewer profiles per task."))
    }
  }
  profiles <- tibble::as_tibble(do.call(rbind, rows))
  structure(list(profiles = profiles, attributes = attributes),
            class = "conjoint_design")
}

#' @export
print.conjoint_design <- function(x, ...) {
  profiles <- x$profiles
  cat(sprintf("<conjoint_design | %d task(s) x %d profile(s) | %d attribute(s)>\n",
              length(unique(profiles$task)), length(unique(profiles$profile)),
              length(x$attributes)))
  invisible(x)
}

#' Build a conjoint instrument
#'
#' Converts a conjoint design into one forced-choice item per task.
#' Administration draws profiles for each persona and asks the model to
#' choose a profile by its label.
#'
#' @param design A [conjoint_design()] object.
#' @param question Question text shown above each task's profiles.
#' @return A `panel_instrument` with task identifiers such as `task_1` and
#'   profile options such as `"Profile 1"`. Each item retains the attribute
#'   levels used for profile draws. The instrument's `conjoint` field
#'   retains the design metadata used by [conjoint_amce()].
#' @details
#' Each persona-task pair is a separate request. Its `item_position` records
#' its position in the instrument and does not describe an order of exposure.
#' Profile choice options are permuted for each request.
#'
#' Profile descriptions appear in profile-number order. Within each
#' description, attributes follow the design's attribute order.
#' The profile table in `design` shows example draws.
#' @examples
#' set.seed(110)
#' panel <- panel_from_margins(list(group = c(A = 1)), n = 4)
#' design <- conjoint_design(
#'   list(economy = c("weak", "strong"), taxes = c("lower", "higher")),
#'   n_tasks = 3
#' )
#' instrument <- conjoint_instrument(
#'   design, "Which candidate do you prefer?"
#' )
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' runner <- function(experiments, ...) {
#'   experiments$response_text <- "Profile 1"
#'   experiments
#' }
#' panel_administer(panel, instrument, cfg, .runner = runner)
#' @export
conjoint_instrument <- function(design,
                                question = "Which profile do you prefer?") {
  if (!inherits(design, "conjoint_design")) {
    abort("`design` must be a conjoint_design built with conjoint_design().")
  }
  .check_item_text(question, "question")
  profiles <- design$profiles
  if (!is.data.frame(profiles) ||
      !all(c("task", "profile") %in% names(profiles))) {
    abort("`design` must have columns task and profile.")
  }
  attrs <- design$attributes
  if (is.null(attrs) || !is.list(attrs)) {
    abort("`design` is missing its attribute metadata; rebuild it with conjoint_design().")
  }
  attr_cols <- names(attrs)
  if (!length(attr_cols) || !all(attr_cols %in% names(profiles))) {
    abort("`design` has no attribute columns.")
  }

  tasks <- sort(unique(profiles$task))
  items <- lapply(tasks, function(k) {
    dk <- profiles[profiles$task == k, , drop = FALSE]
    dk <- dk[order(dk$profile), , drop = FALSE]
    profile_ids <- dk$profile
    item <- item_choice(paste0("task_", k), question,
                        paste("Profile", profile_ids))
    item$conjoint <- list(
      attributes = attrs[attr_cols], task = k, profiles = profile_ids)
    item
  })
  out <- panel_instrument(items, randomize = "option_order")
  out$conjoint <- design
  out
}
