---
name: llmrpanel
description: Create persona panels, administer survey and experimental instruments, and compare response shares with supplied benchmarks.
---

# LLMRpanel usage guide

Install with `install.packages("LLMRpanel")`. See
`vignette("design", package = "LLMRpanel")` for an offline pilot.

Use a simulated panel to test wording or measure how a model responds
to different personas. Its shares cannot estimate population opinions.
A human benchmark measures agreement on the covered items only.

## Function reference

```r
panel_from_margins(margins, n, persona_template = NULL)
panel_from_data(data, n, persona_template = NULL, columns = NULL,
                weights = NULL, na_strings = NULL)   # joint draws from rows
panel_from_personas(data, n = NULL, rows = NULL, weights = NULL,
                    questions = NULL, na_strings = NULL, columns = NULL)
as_persona_frame(data, questions = NULL, demographics = NULL, answers = NULL)
item_likert(id, text, scale = c("strongly disagree", "disagree", "neutral",
                                "agree", "strongly agree"))
item_choice(id, text, options)
item_open(id, text)
panel_instrument(items, randomize = "option_order", prompt_templates = NULL)
conjoint_design(attributes, n_tasks = 5L, profiles_per_task = 2L)
conjoint_instrument(design, question = "Which profile do you prefer?")

panel_administer(panel, instrument, config, max_calls = 5000L, confirm = FALSE,
                 price_table = NULL, tokens_per_call = NULL, .runner = NULL, ...)
panel_batch_submit(panel, instrument, config, state_path = NULL,
                   max_calls = 5000L, confirm = FALSE)
panel_batch_fetch(job)
panel_batch_status(job)
panel_usage(responses, price_table = NULL)
panel_benchmark(responses, benchmark, benchmark_name = "benchmark")
panel_bias_audit(responses)
conjoint_amce(responses)                     # AMCEs, persona-clustered SEs
run_panel_studio(...)

LLMR::diagnostics(responses)
LLMR::report(responses)
tibble::as_tibble(responses)
tibble::as_tibble(panel)
```

## Offline pilot

```r
library(LLMRpanel)
set.seed(110)
people <- LLMRpanel::anes_2024_personas
panel <- panel_from_personas(people, n = 40,
                             columns = attr(people, "demographic_fields"))
instrument <- panel_instrument(
  list(item_likert("wk4", "A four-day work week would benefit society."),
       item_choice("fund", "What should the city fund first?",
                   c("public transit", "road repair"))),
  prompt_templates = list(closed = "Give just one option as written.")
)
cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
pick_first <- function(experiments, ...) {
  experiments$response_text <- sub("[|].*", "", experiments$option_order)
  experiments$success <- TRUE
  experiments
}
resp <- panel_administer(panel, instrument, cfg, .runner = pick_first)
resp$requests$messages[[1]]
LLMR::diagnostics(resp)
bench <- data.frame(item_id = "fund",
                    response = c("public transit", "road repair"),
                    share = c(.41, .59))
resp <- panel_benchmark(resp, bench, "Invented shares")
resp$benchmark$table
LLMR::report(resp)

set.seed(110)
design <- conjoint_design(list(price = c("low", "high"),
                               origin = c("domestic", "imported")), n_tasks = 4)
cj <- panel_administer(panel, conjoint_instrument(design), cfg,
                       .runner = pick_first)
amce <- conjoint_amce(cj)
amce
```

The runner chooses the first displayed label. It works for these items
because none of their labels contain a vertical bar. To use the model,
configure Groq and omit `.runner`. The survey schedules 80 requests
and the conjoint schedules 160. Both administration routes stop above
`max_calls` unless you set `confirm = TRUE`.

## Choose the panel

- `panel_from_margins()` draws each attribute independently. Name each
  level and supply nonnegative finite weights with a positive total.
  Every `{name}` in the template must match a margin.
- `panel_from_data()` samples rows with replacement. Name a weight
  column to draw in proportion to its values. A plain data frame gives
  field names and values. Use `as_persona_frame()` to separate background
  from stated answers and attach question labels.
- `panel_from_personas()` applies `rows` before sampling. Supply row
  numbers, a logical vector or a function returning one logical value
  per row. Use a weight column name or numeric weights aligned with
  that pool. With `n = NULL`, every selected row enters once and weights
  have no effect. Sampling uses replacement only above the pool size.
  Otherwise weights apply to the remaining rows at each draw. Drawing
  the whole pool lets weights affect only the order.
- The 100 bundled ANES respondents were chosen for variety and have
  no survey weights. The default includes up to 105 attitude and vote
  fields. Select `columns` to avoid giving away an answer. The studio
  starts with demographics alone.
- Inspect `panel$persona` before administration. The constructors decode
  labeled survey values and omit missing labels such as "-9. Refused".
  Customize missing labels with `na_strings`. The model sees the short
  dictionary labels unless `questions` supplies replacements. Recognized
  identifiers, `ideology_score` and the column named by `weights` stay
  out of the text. Exclude other sensitive fields yourself.
- Set a seed before drawing a panel and again before administration
  to repeat assignments. Each persona needs text and a unique ID.

## Read the responses

- Each persona-item pair gets a separate request without earlier answers.
  The `prompt_templates` entries are `system` for the opening, `closed`
  for listed options and `open` for free text. Omitted entries keep
  their defaults.
- `item_position` counts from 1 in the instrument. The package shuffles choice labels.
  It reverses Likert scales with probability one-half. Use
  `randomize = character(0)` for fixed order. If a label contains `|`,
  `option_order` gives comma-separated positions such as `2,1`.
- `panel_administer()` and `panel_batch_fetch()` return a `panel_responses`
  list with `data`, `panel`, `instrument`, `benchmark`, `usage`, `requests`
  and `meta`. Use `tibble::as_tibble(resp)` for `resp$data`.
  Compare `response_text` with `response`. Failed requests, unmatched
  closed answers and blank open replies give `NA`. Likert `score` counts
  from 1 in the supplied scale order.
- `panel_bias_audit()` counts execution failures and unmatched closed
  replies separately. It tests association with the first option shown.
  Check `order_test_note` for missing p-values. `LLMR::diagnostics()`
  adds benchmark state, coverage and mean absolute deviation.
- Use unique `item_id` and `response` pairs with exact option labels.
  Each item's `share` values must sum to 1 within 0.01. Omitted options
  count as zero on covered items. The example prints
  `PARTIALLY BENCHMARKED` because only one of two closed items has
  benchmark shares. `deviation` subtracts human shares from panel shares
  among valid answers. Check `resp$benchmark$nonresponse` for failure
  rates and missing answers among requests that did not fail.
- Conjoint tasks cannot use marginal benchmarks. Administration draws
  profiles per persona and stores them in `cj$data$profiles`. The design
  warns about duplicates after 25 retries. Use fewer profiles or more
  levels. `conjoint_amce()` clusters standard errors by persona.
  `attr(amce, "reference")` gives the first declared level present for
  each attribute in usable profiles. Absent levels may never have been
  drawn or may have appeared only in unusable tasks. Reference rows
  have estimate zero and missing standard errors.

An item with no matching replies has undefined panel shares. Its
deviations and the overall mean absolute deviation are `NA`. If every
request for a covered item failed, the comparison stops. Check
`success` and `error_message` before changing the question. An empty
reply with `finish_reason` equal to "length" can mean that the model
spent its output budget on reasoning.

For conjoint estimates, compare `n_respondents` with
`attr(amce, "n_clusters")`. The first counts all personas in the tasks.
The second counts those with at least one usable choice. The printed
header gives both counts. The returned table also separates failed
requests from missing choices.

## Keep a record

- The default runner uses `LLMR::call_llm_par()`. A custom runner must
  return each submitted `request_id` once with `response_text`, in any
  order. Read the first persona in `experiments$messages[[1]][["system"]]`
  and the question in `experiments$messages[[1]][["user"]]`.
- Keep results private. `requests` contains messages with persona text.
  `meta` records sampling details and wording. Inspect `served_models`,
  `adjustments` and `reused` in request order. `NA` means unknown.
  `LLMR::report(resp)` names fields shown and settings dropped.
  `panel_usage(resp)` summarizes recorded usage by the requested model.
- Enable `LLMR::llm_log_enable("study.jsonl", reuse = TRUE)` before
  administration to reuse matching replies and send missing requests.
  Use `reuse = "only"` for offline replay. A missing reply fails that row.
- For batches, use `LLMR::llm_api_key_env("GROQ_API_KEY")` without a
  fallback for Groq. Choose a writable `state_path`. Pass the saved
  path to `panel_batch_status()` and fetch after completion. The job file
  contains persona text and questions. The result counts omitted requests
  in `meta$omitted` and marks them as failures.
- The studio keeps completed rows when stopped. Repetitions share
  assignments and have separate order tests. Run `source("rebuild.R")`
  in the unzipped download to rebuild tables offline.
