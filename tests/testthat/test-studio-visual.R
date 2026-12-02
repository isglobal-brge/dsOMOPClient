test_that("nested results stay compact and single-site releases are not duplicated", {
  skip_if_not_installed("shiny")
  x <- list(rows = 2690, persons = 2690, nested = list(a = list(b = 1)))
  html <- .st_html(.studio_value_ui(x))
  expect_match(html, "<th>Field</th>", fixed = TRUE)
  expect_false(grepl("<details open", html, fixed = TRUE))
  expect_match(html, "<summary>nested</summary>", fixed = TRUE)
  result <- list(value = dsomop_result(list(site = x), pooled = x))
  single <- .st_html(.studio_result_ui(result))
  expect_false(grepl("Pooled", single, fixed = TRUE))
  expect_identical(length(gregexpr("<td>rows</td>", single, fixed = TRUE)[[1L]]), 1L)
  # At six sites the primary pooled table precedes collapsed per-site releases.
  result$value$per_site <- stats::setNames(rep(list(x), 6), paste0("site", 1:6))
  html <- .st_html(.studio_result_ui(result))
  expect_lt(regexpr("Pooled", html)[[1L]], regexpr("Per-site results", html)[[1L]])
  expect_match(html, '<details class="studio-site">', fixed = TRUE)
  expect_false(grepl("<details open", html, fixed = TRUE))
})

test_that("metadata shows common content once and preserves only site differences", {
  skip_if_not_installed("shiny")
  a <- data.frame(id = c(1, 2), name = c("shared", "north only"))
  b <- data.frame(id = c(1, 3), name = c("shared", "south only"))
  result <- list(value = dsomop_result(list(north = a, south = b)), metadata = TRUE)
  before <- result
  html <- .st_html(.studio_result_ui(result))
  expect_identical(length(gregexpr("<td>shared</td>", html, fixed = TRUE)[[1L]]), 1L)
  expect_match(html, "north only", fixed = TRUE)
  expect_match(html, "south only", fixed = TRUE)
  expect_false(grepl("Pooled", html, fixed = TRUE))
  expect_identical(result, before)
  result$value$per_site$south <- a
  html <- .st_html(.studio_result_ui(result))
  expect_match(html, "Shared by north, south", fixed = TRUE)
  expect_false(grepl("Metadata differs", html, fixed = TRUE))
  result$value$per_site <- list(north = a[FALSE, ], south = a[FALSE, ])
  html <- .st_html(.studio_result_ui(result))
  expect_match(html, "No matching entries", fixed = TRUE)
  expect_false(grepl("suppressed categories", html, fixed = TRUE))
  calls <- .st_public("ds.omop.analysis.get", result$value)
  shiny::isolate(.studio_read(.st_state(), "ds.omop.analysis.get", list(name = "example")))
  expect_identical(calls$log[[1]]$args$type, "split")
})

test_that("Overview and Settings summarize public connection and record counts", {
  skip_if_not_installed("shiny")
  status <- list(value = list(capabilities = list(north = list(dbms = "sqlite",
    cdm_info = list(cdm_version = "5.3"), total_persons = 895)),
    ping = list(north = list(alive = TRUE))), sites = "north")
  html <- .st_html(.studio_status_ui(status))
  for (term in c("sqlite", "5.3", "895", "Connected", "Full connection details")) expect_match(html, term, fixed = TRUE)
  records <- list(condition_occurrence = list(value = dsomop_result(
    list(north = list(rows = 20, persons = 10)), pooled = list(rows = 20, persons = 10))))
  html <- .st_html(.studio_record_counts_ui(records))
  expect_match(html, "<th>People</th>", fixed = TRUE)
  expect_match(html, "<th>Records</th>", fixed = TRUE)
  expect_match(html, ">20<", fixed = TRUE)
  expect_match(html, "Record count details and R calls", fixed = TRUE)
})

test_that("OHDSI summary choices come from public status and refuse unknown IDs locally", {
  skip_if_not_installed("shiny")
  value <- dsomop_result(list(a = list(cohort_diagnostics = list(
    tool_name = "CohortDiagnostics", available = FALSE))))
  calls <- .st_public(c("ds.omop.ohdsi.status", "ds.omop.ohdsi.summary"), value)
  shiny::testServer(.studio_ohdsi_server, args = list(state = .st_state()), {
    session$setInputs(view = "ohdsi.summary", tool = "")
    expect_identical(unname(tool_choices()), "cohort_diagnostics")
    session$setInputs(run = 1)
    expect_match(result()$error, "Choose a tool", fixed = TRUE)
    expect_identical(length(calls$log), 1L)
    session$setInputs(tool = "invented", run = 2)
    expect_identical(length(calls$log), 1L)
    session$setInputs(tool = "cohort_diagnostics", run = 3)
    expect_null(result()$error)
    expect_identical(tail(calls$log, 1)[[1]]$args$tool_id, "cohort_diagnostics")
    expect_identical(tail(calls$log, 1)[[1]]$args$type, "split")
  })
})

test_that("empty Studio cards explain the action they await", {
  skip_if_not_installed("shiny")
  shiny::testServer(.studio_concepts_server, args = list(state = .st_state()), {
    expect_match(output$basket$html, "Your basket is empty", fixed = TRUE)
    expect_false(grepl("unavailable", output$basket$html, fixed = TRUE))
    expect_match(output$result$html, "Enter search text", fixed = TRUE)
  })
  shiny::testServer(.studio_execute_server, args = list(state = .st_state()), {
    expect_match(output$plan$html, "Upload a plan file", fixed = TRUE)
    state$recipe <- recipe_library_instantiate("demographics.baseline")
    session$setInputs(source = "recipe", validate = 1)
    expect_match(preview()$error, "Unbound parameters: index", fixed = TRUE)
    expect_false(grepl("recipe_bind|recipe_to_plan|v1", preview()$error))
  })
})


test_that("compact metadata tables preserve suppression markers", {
  skip_if_not_installed("shiny")
  x <- data.frame(concept_id = 123, concept_name = "hidden name", vocabulary_id = "hidden vocab",
    domain_id = "hidden domain", standard_concept = "S", concept_code = "hidden code",
    valid_start = "2000-01-01", valid_end = "2099-12-31", suppressed = TRUE)
  html <- .st_html(.studio_table_ui(x))
  expect_false(grepl("hidden|>123<", html))
  expect_match(html, "Suppressed", fixed = TRUE)
  expect_match(html, "All returned columns", fixed = TRUE)
})


test_that("published factor views lead with public counts rather than row proportions", {
  skip_if_not_installed("shiny")
  counts <- as.table(matrix(c(10, 15, 20, 25), ncol = 2,
    dimnames = list(category = c("F", "M"), site = c("a", "b"))))
  x <- structure(list(output.list = list(TABLE_rvar.by.study_row.props = counts / 70,
    TABLE_rvar.by.study_counts = counts,
    TABLES.COMBINED_all.sources_counts = as.table(c(F = 30, M = 40))),
    validity.message = "Data in all studies were valid"), class = c("dsomop_table", "list"))
  before <- x
  html <- .st_html(.studio_value_ui(x))
  expect_lt(regexpr("Pooled counts", html)[[1L]], regexpr("Share of each category", html)[[1L]])
  expect_match(html, ">30<", fixed = TRUE)
  expect_false(grepl("<details open", html, fixed = TRUE))
  expect_identical(x, before)
})
