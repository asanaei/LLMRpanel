test_that("Items need distinct IDs and unambiguous response labels", {
  expect_error(item_open("", "Why?"))
  expect_error(item_choice("q", "Choose.", c("Yes", " yes ")))
  expect_error(item_likert("q", "Rate.", c("low", NA)))
  q <- item_open("q", "Why?")
  expect_error(panel_instrument(list(q, q)))
  expect_error(panel_instrument(q, randomize = "item_order"))
})

test_that("Each item has its own request with the selected wording and fixed position", {
  items <- list(item_choice("q", "Which road?", c("North", "South")),
                item_open("why", "Your reason?"))
  instrument <- panel_instrument(items, randomize = character(),
                                 prompt_templates = list(system = "Speak as a resident."))
  expect_s3_class(instrument, "panel_instrument")
  expect_output(print(instrument), "panel_instrument")
  r <- panel_administer(sample_panel(1), instrument, sample_config(),
                        .runner = replies(c('"north."', "  Near home. ")))
  expect_identical(r$data$item_position, 1:2)
  expect_identical(r$data$option_order, c("North|South", NA_character_))
  expect_identical(r$data$response, c("North", "Near home."))
  messages <- r$requests$messages
  expect_match(messages[[1]][["system"]], "Speak as a resident.*Group A")
  expect_false(any(grepl("North|South", messages[[2]])))
  expect_identical(r$meta$prompt_templates, instrument$prompt_templates)
})

test_that("Reversing a displayed Likert scale leaves scores in the declared order", {
  scale <- c("low", "middle", "high")
  instrument <- panel_instrument(item_likert("q", "Rate.", scale))
  set.seed(110)
  r <- panel_administer(sample_panel(12), instrument, sample_config(),
                        .runner = replies("HIGH"))
  expect_setequal(r$data$option_order, c("low|middle|high", "high|middle|low"))
  expect_true(all(r$data$score == 3))
})

test_that("A bar in an option label is preserved and order is recorded by position", {
  item <- item_choice("route", "Choose.", c("A|B", "C"))
  r <- panel_administer(sample_panel(1), panel_instrument(item, character()),
                        sample_config(), .runner = replies("A|B"))
  expect_identical(r$data$response, "A|B")
  expect_identical(r$data$option_order, "1,2")
})
