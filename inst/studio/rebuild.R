# Run this script in the unzipped folder with LLMRpanel, LLMR and
# LLMR.shiny installed. It uses the saved answers and sends no requests.
library(LLMRpanel)
result <- readRDS("result.rds")
settings <- readRDS("settings.rds")
seed <- readRDS("seed.rds")
if (!is.null(settings$demo_notice)) message(settings$demo_notice)

# The log contains the exchanges with the provider. A demo has no calls.
log <- if (file.size("run.jsonl") > 0) LLMR::llm_log_read("run.jsonl")

# The saved result contains the actual draws, so rebuilding needs no seed.
# Find response shares in tables$response_shares and diagnostics in tables$diagnostics.
tables <- LLMRpanel:::.panel_gui_tables(
  result, amce = if (settings$amce) conjoint_amce(result)
)
print(LLMR::report(result))
print(tables)
