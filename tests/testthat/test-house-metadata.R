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

test_that("declared generated types take precedence over date-like names", {
  text <- .codebookPlanColumn("label_date", type = "character", semantic = "structural")
  count <- .codebookPlanColumn("n_event_date", type = "integer", semantic = "numeric")
  date <- .codebookPlanColumn("anchor", type = "Date", semantic = "structural",
    plan = list(options = list(date_spec = list(precision = "day"))))
  expect_identical(c(text$r_type, text$semantic_type), c("character", "character"))
  expect_identical(c(count$r_type, count$semantic_type), c("integer", "numeric"))
  expect_identical(c(date$r_type, date$semantic_type, date$unit),
    c("Date", "date", "not_applicable"))
})

test_that("client and server agree on reviewed Visit and source concept names", {
  skip_if_not_installed("dsOMOP")
  columns <- c(.standardVisitConceptColumns(), "visit_source_concept_id",
    "unit_source_concept_id", "local_source_concept_id", "admitting_source_value")
  for (table in c("visit_occurrence", "visit_detail", "observation")) {
    metadata <- data.frame(column_name = columns, is_blocked = FALSE)
    attr(metadata, "cdm_table") <- table
    expect_identical(vapply(columns, .is_blocked_column, TRUE, table = table),
      vapply(columns, dsOMOP:::.assignmentBlockedColumn, TRUE, col_df = metadata))
  }
  expect_false(any(vapply(.standardVisitConceptColumns(), .is_blocked_column, TRUE, table = "visit_occurrence")))
  expect_true(.is_blocked_column("admitting_source_concept_id", "local_events"))
  for (table in c("visit_occurrence", "visit_detail")) {
    event <- omop_event(table)
    recipe <- omop_recipe(variables = list(admission = omop_variable(event = event,
      reducer = omop_reduce("first_value", value = "admitting_source_concept_id"))))
    expect_s3_class(recipe_to_plan(recipe), "omop_plan_v2")
  }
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

test_that("generated release schemas match actual classes in memory and staging", {
  ctx <- .clf_setup()
  event <- omop_event("observation", 45000120L, name = "observations")
  count <- omop_variable(event = event, reducer = omop_reduce("count"))
  recipe <- omop_recipe(events = list(event),
    populations = omop_population("p", index = omop_index(event)),
    variables = list(day = omop_date("index"),
      bins = omop_number_bins(count, breaks = c(-Inf, 1, 5, Inf))),
    date_spec = omop_date_spec(precision = "day"),
    outputs = list(omop_output("wide", format = "wide", rows = "p"),
      omop_output("long", format = "long", rows = "p", sources = list(event)),
      omop_output("sparse", format = "sparse", rows = "p", columns = character(),
        options = list(sources = list(event), analyses = "count"))))
  for (mode in c("memory", "staged")) {
    out <- setNames(paste0("Typed_", mode, "_", names(recipe$outputs)), names(recipe$outputs))
    result <- recipe_execute(recipe, out = out, output_mode = mode,
      symbol = "labels", datasources = ctx$conns)
    books <- recipe_codebook(result)
    inventory <- .get_session("labels")$last_publication[[1L]]
    for (key in names(books)) {
      parts <- strsplit(key, "/", fixed = TRUE)[[1L]]
      symbols <- inventory[[parts[1L]]]
      symbol <- if (length(symbols) == 1L) unname(symbols) else unname(symbols[parts[2L]])
      columns <- books[[key]]$columns
      for (frame in .clf_frames(ctx, symbol)) {
        types <- vapply(frame, function(value) {
          if (is.ordered(value)) "ordered_factor" else if (is.factor(value)) "factor" else
            if (inherits(value, "Date")) "Date" else if (inherits(value, "integer64")) "integer64" else typeof(value)
        }, "")
        expect_identical(setNames(columns$r_type, columns$name), types, info = key)
        expect_false(any(columns$r_type %in% c("Date", "character") & columns$semantic_type == "numeric"))
        expect_true(all(columns$semantic_type[columns$r_type == "Date"] == "date"))
        expect_false(any(vapply(frame[intersect("bins", names(frame))], inherits, TRUE, "dsomop_date_factor")))
      }
    }
  }
})
