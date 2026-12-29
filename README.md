# LLMRpanel <img src="man/figures/logo.png" align="right" width="120" alt="LLMRpanel icon" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/asanaei/LLMRpanel/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/asanaei/LLMRpanel/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

LLMRpanel lets you pilot a survey or a conjoint experiment with a language
model. Give the model a different background for each persona and check
how its answers change when you reorder the options.

## Install

```r
install.packages("LLMRpanel")
```

## Check for a preference for the first option

This example runs without an API key. The function `pick_first` always
chooses the first option on the screen. The city question stays the same,
but the package shuffles the options for each persona.

```r
library(LLMRpanel)
set.seed(110)
panel <- panel_from_margins(list(area = c(urban = .6, rural = .4)), n = 40)
survey <- panel_instrument(
  item_choice("fund", "What should the city fund first?", c("buses", "roads"))
)
cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
pick_first <- function(experiments, ...) {
  experiments$response_text <- sub("[|].*", "", experiments$option_order)
  experiments$success <- TRUE
  experiments
}
result <- panel_administer(panel, survey, cfg, .runner = pick_first)
head(result$data[c("option_order", "response")])
panel_bias_audit(result)
```

The small p-value in `order_effect_p` reflects the rule we gave
`pick_first`. To try the question with a model, [set up
LLMR](https://asanaei.github.io/LLMR/articles/setup.html) and omit
`.runner = pick_first`. That schedules 40 requests. Run
`LLMR::llm_log_enable("study.jsonl")` first to keep every reply in full.

## Read more

The [design guide](https://asanaei.github.io/LLMRpanel/articles/design.html)
covers the limits of simulated panels and shows how to compare answers
with a human survey. See the [function reference](https://asanaei.github.io/LLMRpanel/reference/)
for details, including how to open the offline demo with `run_panel_studio()`.
