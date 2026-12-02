test_that("Studio builds without contacting connections and reports missing Suggests", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("dsBaseClient", "6.3.0")
  app <- ds.omop.studio(list(a = "fake"), run = FALSE)
  expect_s3_class(app, "shiny.appobj")
  ui <- .st_html(.studio_ui())
  for (tab in c("Overview", "Explore", "Concepts", "Builder", "Execute", "Queries", "OHDSI tools", "Settings")) {
    expect_match(ui, tab, fixed = TRUE)
  }
  expect_false(grepl("fonts.googleapis.com|cdn.jsdelivr|unpkg.com", ui))
  expect_error(ds.omop.studio(list("unnamed"), run = FALSE), "named list")
  expect_error(ds.omop.studio(run = FALSE, port = 1.5), "port")
  local_mocked_bindings(.studio_has_package = function(pkg, version) pkg != "shiny", .package = "dsOMOPClient")
  expect_error(ds.omop.studio(run = FALSE), 'optional packages: shiny.*install.packages')
})

test_that("result rendering keeps unknowns, factors, site errors and exact public pools", {
  skip_if_not_installed("shiny")
  x <- .st_result()
  before <- x
  html <- .st_html(.studio_result_ui(list(value = x, sites = c("a", "b"))))
  expect_match(html, "201826", fixed = TRUE)
  expect_match(html, "Not released / unavailable", fixed = TRUE)
  expect_match(html, "b: unavailable", fixed = TRUE)
  expect_match(html, "Pooled", fixed = TRUE)
  expect_identical(x, before)
  listing <- .as_listing(dsomop_result(list(a = data.frame(table_name = "person")),
    pooled = data.frame(table_name = "person"), meta = list(type = "both")))
  expect_identical(.studio_choices(list(value = listing), "table_name"), "person")
  expect_match(.st_html(.studio_result_ui(list(value = listing))), "person")
  suppressed <- .st_html(.studio_value_ui(data.frame(value = "hidden", n = 123, suppressed = TRUE)))
  expect_match(suppressed, "Suppressed")
  expect_false(grepl("123|hidden", suppressed))
  cells <- .st_html(.studio_value_ui(matrix(c(10, NA), nrow = 1, dimnames = list("row", c("a", "b")))))
  expect_match(cells, "Not released / unavailable")
  expect_match(.st_html(.studio_value_ui(c(baseline = "D_baseline"))), "baseline")
  escaped <- .st_html(.studio_value_ui(data.frame(label = "<script>alert(1)</script>")))
  expect_false(grepl("<script>", escaped, fixed = TRUE))
})

test_that("a public call records reproducible connections and preserves refusal", {
  skip_if_not_installed("shiny")
  calls <- .st_public("ds.omop.table.stats", .st_result())
  state <- .st_state()
  answer <- shiny::isolate(.studio_read(state, "ds.omop.table.stats", list(table = "person")))
  expect_identical(calls$log[[1]]$args$datasources, list(a = "fake-a", b = "fake-b"))
  expect_identical(calls$log[[1]]$args$type, "both")
  expect_identical(calls$log[[1]]$args$pooling_policy, "strict")
  expect_match(gsub("[[:space:]]", "", answer$code), 'conns[c("a","b")]', fixed = TRUE)
  calls$value <- simpleError("below disclosure threshold")
  answer <- shiny::isolate(.studio_read(state, "ds.omop.table.stats", list(table = "person")))
  expect_null(answer$value)
  expect_match(.st_html(.studio_result_ui(answer)), "Unavailable / refused")
  expect_match(answer$error, "disclosure threshold")
})

test_that("published factor tables label ambiguous zeros without changing results", {
  skip_if_not_installed("shiny")
  counts <- as.table(matrix(c(10, 0), ncol = 1,
    dimnames = list(category = c("released", "unused or masked"), site = "a")))
  x <- structure(list(output.list = list(TABLE_rvar.by.study_counts = counts,
    TABLES.COMBINED_all.sources_counts = as.table(c(released = 10, unknown = 0)),
    TABLE_rvar.by.study_row.props = counts / 10,
    TABLE_STUDY_counts = array(c(10, 0), dim = c(2, 1, 1),
      dimnames = list(category = c("released", "unknown"), stratum = "all", site = "a"))),
    validity.message = "b: unavailable"), class = c("dsomop_table", "list"))
  before <- x
  html <- .st_html(.studio_value_ui(x))
  expect_match(html, "Zero / possibly suppressed", fixed = TRUE)
  expect_match(html, "previously suppressed category", fixed = TRUE)
  expect_match(html, "b: unavailable", fixed = TRUE)
  expect_match(html, ">10<")
  expect_false(grepl(">0<", html, fixed = TRUE))
  expect_identical(x, before)
  attr(x, "small") <- "missing"
  expect_match(.st_html(.studio_value_ui(x)), "secondary suppression", fixed = TRUE)
  # Ambiguity is specific to factor-table counts/proportions, not all readers.
  expect_match(.st_html(.studio_value_ui(data.frame(n = 0))), ">0<", fixed = TRUE)
})
