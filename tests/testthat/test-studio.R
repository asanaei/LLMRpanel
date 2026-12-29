test_that("The studio starts offline and its demo download rebuilds the tables", {
  skip_if_not_installed("LLMR.shiny", "0.2.0")
  for (pkg in c("shiny", "bslib", "DT")) skip_if_not_installed(pkg)
  skip_if(!nzchar(Sys.which("zip")), "The zip program is unavailable.")
  local_mocked_bindings(runApp = function(app, ...) app, .package = "shiny")
  local_mocked_bindings(
    key_state = function(...) list(found = FALSE, display = "Offline", env_vars = "DEMO"),
    .package = "LLMR.shiny")
  app <- run_panel_studio()
  expect_s3_class(app, "shiny.appobj")
  folder <- tempfile()
  shiny::testServer(app, {
    session$setInputs(run_mode = "demo", provider = "groq", model = "example-model",
                      `panel-source` = "margins", `panel-margins` = "group: A=1",
                      `panel-persona_tmpl` = "{group}", `panel-n` = 3,
                      `panel-item_text` = "Choose.", `panel-item_opts` = "A, B",
                      `panel-seed` = 42, `panel-build_panel` = 1)
    session$setInputs(`panel-administer` = 1)
    utils::unzip(output[["panel-download_bundle"]], exdir = folder)
  })
  old <- setwd(folder)
  on.exit(setwd(old))
  expect_identical(read.csv("responses.csv")$demo_notice, rep(LLMR.shiny::demo_notice(), 3))
  expect_identical(readLines("report.txt", n = 1), LLMR.shiny::demo_notice())
  rebuilt <- new.env()
  utils::capture.output(suppressMessages(source("rebuild.R", local = rebuilt)))
  tables <- rebuilt$tables
  expect_identical(tables$responses, readRDS("result.rds")$data)
  expect_equal(sum(tables$response_shares$n), 3)
})
