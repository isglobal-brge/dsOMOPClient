test_that("validation summaries expose success, failures and missing sites without inventing counts", {
  skip_if_not_installed("shiny")
  result <- list(value = dsomop_result(list(
    north = list(validation = list(valid = TRUE), outputs = list(baseline = list(
      n_persons = NA_real_, n_persons_available = FALSE,
      n_persons_unavailable_reason = "Preview does not execute output populations."))),
    south = list(validation = list(valid = FALSE, errors = "Unknown source")), west = NULL)),
    sites = c("north", "south", "west"))
  before <- result
  html <- .st_html(.studio_preview_ui(result))
  summary <- strsplit(html, "<details>", fixed = TRUE)[[1L]][1L]
  for (term in c("north", "south", "west", ">Valid<", "Not valid", "Unavailable", "Unknown source",
                 "baseline", "Preview does not execute output populations.")) expect_match(summary, term, fixed = TRUE)
  expect_false(grepl(">0<|Pooled", summary))
  expect_identical(result, before)
  calls <- .st_public("recipe_validate", result$value)
  shiny::testServer(.studio_execute_server, args = list(state = .st_state()), {
    state$recipe <- omop_recipe(variables = list(sex = omop_sex()), outputs = omop_output("baseline"))
    session$setInputs(source = "recipe", validate = 1)
    expect_identical(calls$log[[1L]]$args$type, "split")
    expect_match(output$preview_result$html, "Full validation and preview details", fixed = TRUE)
  })
})

test_that("publication summaries show actual handles and retain skipped sites", {
  skip_if_not_installed("shiny")
  result <- list(value = list(north = list(baseline = list(data = list(symbol = "D_actual", n_columns = 2))),
    south = NULL), sites = c("north", "south"), warnings = "south refused publication")
  before <- result
  html <- .st_html(.studio_publication_ui(result))
  summary <- strsplit(html, "<details>", fixed = TRUE)[[1L]][1L]
  for (term in c("D_actual", "Published name", "Published", "Not released / unavailable",
                 "south refused publication")) expect_match(summary, term, fixed = TRUE)
  expect_identical(result, before)
  result$value <- c(baseline = "D_complete")
  summary <- strsplit(.st_html(.studio_publication_ui(result)), "<details>", fixed = TRUE)[[1L]][1L]
  expect_match(summary, "north", fixed = TRUE)
  expect_match(summary, "south", fixed = TRUE)
  expect_equal(length(gregexpr("D_complete", summary, fixed = TRUE)[[1L]]), 2L)
})

test_that("tool summaries distinguish absent result tables from a missing site response", {
  skip_if_not_installed("shiny")
  result <- list(value = dsomop_result(list(
    north = list(tool_name = "CohortDiagnostics", available = FALSE, tables = data.frame(table_name = character())),
    south = NULL)), sites = c("north", "south"), view = "ohdsi.summary")
  before <- result
  html <- .st_html(.studio_ohdsi_result_ui(result))
  summary <- strsplit(html, "<details>", fixed = TRUE)[[1L]][1L]
  for (term in c("CohortDiagnostics", "No result tables", "Unavailable", "Not released / unavailable", ">0<"))
    expect_match(summary, term, fixed = TRUE)
  expect_identical(result, before)
})
