sample_panel <- function(n = 2L) {
  panel_from_margins(list(group = c(A = 1)), n, "Group {group}")
}

sample_config <- function(...) LLMR::llm_config("groq", "example-model", ...)

ballot <- function() {
  panel_instrument(item_choice("vote", "Choose a plan.", c("A", "B", "C")),
                   randomize = character())
}

replies <- function(text, success = TRUE) {
  function(experiments, ...) {
    experiments$response_text <- text
    experiments$success <- success
    experiments
  }
}
