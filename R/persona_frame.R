#' Separate background from survey answers
#'
#' [panel_from_data()] uses the field groups and question labels when
#' `persona_template` is `NULL`. [panel_from_personas()] also uses them.
#'
#' @param data A data frame with one row per person. The panel constructors
#'   convert labeled values to text. See [panel_from_personas()].
#' @param questions A named character vector such as
#'   `c(pid = "Party identification")`. An answer without question text
#'   appears under its column name and triggers a warning during rendering.
#' @param demographics Names of background columns. The default recognizes
#'   common names such as `age`. Select `demo_` columns explicitly.
#' @param answers Names of columns to use as survey answers. The default
#'   skips demographics and common ID and weight names. Specify the
#'   columns to keep other analysis variables out of the text.
#' @details Each name in `questions`, `demographics` or `answers` must name
#'   a column of `data`.
#' @return The data frame with three attributes. `demographic_fields`
#'   names the background columns, and `answer_fields` names the survey
#'   answer columns. `dictionary` is a table with one row per selected
#'   column. It gives the column name (`handle`), the label used in the
#'   persona text (`question`), and the group (`domain`, either
#'   `"demographic"` or `"answer"`). The leading classes are
#'   `llmrpanel_persona_frame` and `persona_frame`.
#' @seealso [panel_from_data()], [panel_from_personas()],
#'   [LLMR::llm_persona_split()].
#' @examples
#' df <- data.frame(
#'   age = c("35-44", "65+"),
#'   pid = c("Strong Democrat", "Strong Republican"),
#'   ab  = c("Always legal", "Never legal"))
#' pf <- as_persona_frame(
#'   df,
#'   questions = c(pid = "Party identification", ab = "Abortion position"),
#'   demographics = "age")
#' @export
as_persona_frame <- function(data, questions = NULL, demographics = NULL,
                             answers = NULL) {
  stopifnot(is.data.frame(data))
  if (!nrow(data)) abort("`data` must contain at least one row.")
  nms <- names(data)
  if (length(questions)) {
    if (is.null(names(questions))) {
      abort(sprintf("`questions` is %s. Name each question after its column in `data`.",
                    .show_value(questions)))
    }
    .check_fields(names(questions), nms, "questions")
  }
  if (!is.null(demographics)) .check_fields(demographics, nms, "demographics")
  if (!is.null(answers)) .check_fields(answers, nms, "answers")

  # Automatic selection uses common column names. Select `demo_` fields
  # explicitly.
  if (is.null(demographics)) {
    attr(data, "demographic_fields") <- NULL
    common <- LLMR::llm_persona_demographic_fields(data)
    demographics <- common[!startsWith(common, "demo_")]
  }
  demographics <- unique(demographics)

  # The default excludes common ID and weight names, including compounds
  # such as caseid and caseweight. A field such as identity stays eligible.
  if (is.null(answers)) {
    drop <- grepl(paste0(
      "(^|[._ ])(id|ids|weight|weights|wt)([._ ]|$)",
      "|(case|resp|respondent|user|person|subject|panel|row)ids?$",
      "|[a-z0-9]weights?$"),
      nms, ignore.case = TRUE)
    answers <- setdiff(nms[!drop], demographics)
  }
  answers <- unique(answers)

  field_cols <- union(demographics, answers)
  dict <- data.frame(
    handle   = field_cols,
    question = vapply(field_cols, function(h) {
      q <- if (!is.null(questions) && h %in% names(questions)) questions[[h]] else NULL
      if (is.null(q) || !nzchar(q)) h else q
    }, ""),
    domain   = ifelse(field_cols %in% demographics, "demographic", "answer"),
    stringsAsFactors = FALSE)

  attr(data, "dictionary") <- dict
  attr(data, "demographic_fields") <- demographics
  attr(data, "answer_fields") <- answers
  class(data) <- unique(c("llmrpanel_persona_frame", "persona_frame", class(data)))

  LLMR::llm_validate_persona_frame(data)
  data
}

#' @export
print.llmrpanel_persona_frame <- function(x, ...) {
  fields <- .panel_persona_fields(x)
  n_demo <- sum(fields$kind == "demographic")
  n_ans <- sum(fields$kind == "answer")
  cat(sprintf("<persona_frame | %d respondent(s) | %d demographic field(s), %d answer field(s)>\n",
              nrow(x), n_demo, n_ans))
  has_q <- any(fields$worded)
  cat(if (has_q) "  question wording attached\n"
      else "  no question wording (column names stand in)\n")
  invisible(x)
}

# Saved frames can have only the shared class. The panel frame is a data
# frame, while the agent frame is a list with its own print method.
#' @export
print.persona_frame <- function(x, ...) {
  if (is.data.frame(x)) return(print.llmrpanel_persona_frame(x, ...))
  if ("LLMRagent" %in% loadedNamespaces()) {
    method <- utils::getS3method("print", "persona_frame", envir = asNamespace("LLMRagent"))
    if (!identical(method, print.persona_frame)) return(method(x, ...))
  }
  NextMethod()
}

.register_frame_print <- function(...) {
  registerS3method("print", "persona_frame", print.persona_frame)
}

.onLoad <- function(libname, pkgname) {
  setHook(packageEvent("LLMRagent", "onLoad"), .register_frame_print)
}

.onUnload <- function(libpath) {
  event <- packageEvent("LLMRagent", "onLoad")
  hooks <- Filter(function(f) !identical(f, .register_frame_print), getHook(event))
  setHook(event, hooks, action = "replace")
}
