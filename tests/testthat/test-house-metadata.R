test_that("prospective reference text and date columns have typed semantics", {
  event <- omop_event("observation", 1L, name = "event")
  recipe <- omop_recipe(events = list(event),
    variables = list(day = omop_date("2020-01-01")),
    outputs = list(omop_output("wide", format = "wide"),
      omop_output("sparse", format = "sparse", columns = character(),
        options = list(sources = list(event), analyses = "count"))))
  books <- recipe_codebook(recipe)
  for (book in books) {
    columns <- book$columns
    expect_false(any(columns$r_type %in% c("Date", "character") &
                       columns$semantic_type == "numeric"))
    expect_true(all(columns$semantic_type[columns$r_type == "Date"] == "date"))
    expect_true(all(columns$unit[columns$r_type == "Date"] == "not_applicable"))
  }
  reference <- books[["sparse/covariateRef"]]$columns
  expect_true(all(reference$semantic_type[reference$r_type == "character"] == "character"))
})

test_that("client and server agree on reviewed Visit and source concept names", {
  skip_if_not_installed("dsOMOP")
  columns <- c(.standardVisitConceptColumns(), "visit_source_concept_id",
    "unit_source_concept_id", "local_source_concept_id", "admitting_source_value")
  expect_identical(vapply(columns, .is_blocked_column, TRUE),
                   vapply(columns, dsOMOP:::.assignmentBlockedColumn, TRUE))
  expect_false(any(vapply(.standardVisitConceptColumns(), .is_blocked_column, TRUE)))
})

test_that("cleanup is silent for absent symbols and preserves genuine failures", {
  symbols <- list(a = "present", b = character())
  removed <- character()
  local_mocked_bindings(datashield.symbols = function(conns, ...) symbols[names(conns)],
    datashield.rm = function(conns, symbol, ...) {
      stopifnot(symbol %in% symbols[[names(conns)]])
      removed <<- c(removed, paste(names(conns), symbol))
    }, .package = "DSI")
  expect_silent(.ds_remove_present(list(a = "a", b = "b"), c("present", "absent")))
  expect_identical(removed, "a present")
  local_mocked_bindings(datashield.rm = function(...) stop("transport failed"), .package = "DSI")
  expect_error(.ds_remove_present(list(a = "a"), "present"), "transport failed")
})

test_that("empty disclosure results are never described as malformed locators", {
  frames <- list(
    concept_locate = data.frame(table_name = character(), concept_column = character(),
      concept_id = integer(), n_records = numeric(), n_persons = numeric()),
    domain_coverage = data.frame(table_name = character(), n_records = numeric()),
    missingness = data.frame(column_name = character(), n_total = numeric(), n_missing = numeric()),
    date_counts = data.frame(period = character(), n_records = numeric()),
    achilles_results = data.frame(analysis_id = integer(), count_value = numeric()),
    achilles_distribution = data.frame(analysis_id = integer(), count_value = numeric(), avg_value = numeric()))
  for (kind in names(frames)) {
    out <- .pool_result(list(a = frames[[kind]]), kind)
    expect_match(paste(out$warnings, collapse = " "), "absent or suppressed below the disclosure threshold", info = kind)
    expect_false(any(grepl("invalid", out$warnings)), info = kind)
    expect_null(out$result)
  }
  expect_match(.pool_histograms(list(a = data.frame()))$warnings, "suppressed")
  expect_match(.pool_top_k(list(a = data.frame()), "n", 5)$warnings, "suppressed")
  expect_match(.pool_result(list(a = "malformed"), "concept_locate")$warnings, "invalid")
})
