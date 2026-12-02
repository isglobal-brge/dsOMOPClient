test_that("overview uses public person, sex, domain and cohort age readers", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("ds.omop.status", "ds.omop.table.stats", "ds.omop.value.counts",
    "ds.omop.domain.coverage", "ds.omop.distribution"), .st_result())
  shiny::testServer(.studio_overview_server, args = list(state = .st_state()), {
    session$setInputs(refresh = 1)
    expect_identical(vapply(calls$log, `[[`, "", "name"), c("ds.omop.status",
      "ds.omop.table.stats", "ds.omop.value.counts", "ds.omop.domain.coverage"))
    expect_identical(calls$log[[3]]$args$column, "gender_concept_id")
    expect_match(output$people$html, "Not released / unavailable")
    session$setInputs(cohort = "7", load_age = 1)
    expect_identical(tail(calls$log, 1)[[1]]$args$metric, "age")
    expect_identical(tail(calls$log, 1)[[1]]$args$cohort, "7")
    session$setInputs(domains = c("measurement", "observation"), load_domains = 1)
    expect_identical(tail(calls$log, 1)[[1]]$args$table, "observation")
    state$sites <- "a"; session$flushReact()
    expect_null(results$people)
  })
})

test_that("exploration inputs map to the current public readers", {
  skip_if_not_installed("shiny")
  names <- c(prevalence = "concept.prevalence", values = "value.counts", drilldown = "concept.drilldown",
    summary = "concept.summary", crosstab = "crosstab", histogram = "value.histogram",
    quantiles = "value.quantiles", dates = "date.counts", missingness = "missingness",
    tables = "tables", columns = "columns", stats = "table.stats", column_stats = "column.stats", published = "table")
  calls <- .st_public(paste0("ds.omop.", unname(names)), .st_result())
  shiny::testServer(.studio_explore_server, args = list(state = .st_state()), {
    session$setInputs(table = "measurement", column = "value_as_number", column2 = "unit_concept_id",
      concept = "3004249", concept2 = "3005673", cohort = "7", concept_col = "measurement_concept_id",
      metric = "persons", top = 25, offset = 50, bins = 5, granularity = "month", stratify = "gender_concept_id")
    for (i in seq_along(names)) {
      session$setInputs(view = names(names)[[i]], run = i)
      expect_null(result()$error, info = names(names)[[i]])
      expect_identical(tail(calls$log, 1)[[1]]$name, paste0("ds.omop.", names[[i]]))
      expect_match(output$result$html, "Not released / unavailable")
    }
    cross <- Filter(function(x) x$name == "ds.omop.crosstab", calls$log)[[1]]$args
    expect_identical(cross$row_concept_id, 3004249L)
    expect_identical(cross$col_concept_id, 3005673L)
    expect_identical(cross$stratify_by, "gender_concept_id")
    session$setInputs(view = "drilldown", concept = "1.5", run = 99)
    expect_match(result()$error, "concept ID")
    expect_null(result()$value)
    state$sites <- character(); session$flushReact()
    session$setInputs(view = "tables", concept = "", run = 100)
    expect_match(result()$error, "Select at least one")
  })
})

test_that("metadata selectors and factor-valued concept IDs retain their labels", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("ds.omop.concept.search", "ds.omop.concept.lookup",
    "ds.omop.concept.locate", "ds.omop.concept.ancestors", "ds.omop.concept.descendants",
    "ds.omop.concept.synonyms", "ds.omop.concept.relationships"), .st_result())
  shiny::testServer(.studio_concepts_server, args = list(state = .st_state()), {
    session$setInputs(mode = "search", pattern = "Example", domain = "Condition",
      vocabulary = "", standard = TRUE, limit = 10, search = 1)
    expect_identical(choices(), "201826")
    session$setInputs(picked = c("201826", "unreleased"), add = 1)
    expect_identical(state$concepts, "201826")
    for (i in seq_along(c("lookup", "locate", "ancestors", "descendants", "synonyms", "relationships"))) {
      mode <- c("lookup", "locate", "ancestors", "descendants", "synonyms", "relationships")[[i]]
      session$setInputs(mode = mode, ids = "201826", search = i + 1)
      args <- tail(calls$log, 1)[[1]]$args
      expect_identical(args[[if (mode == "descendants") "ancestor_ids" else "concept_ids"]], 201826L)
    }
    session$setInputs(clear = 1)
    expect_length(state$concepts, 0)
  })
})

test_that("queries use the unified catalog and preserve returned refusals", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("ds.omop.analysis.list", "ds.omop.analysis.get", "ds.omop.analysis.run"), .st_result())
  shiny::testServer(.studio_queries_server, args = list(state = .st_state()), {
    session$setInputs(domain = "Condition", catalog = 1)
    session$setInputs(name = "dsomop:fe.prevalence", details = 1)
    session$setInputs(params = '{"top_n":10}', cohort = "7", tables = "D_a,D_b", combine = "intersect", newobj = "", run = 1)
    args <- tail(calls$log, 1)[[1]]$args
    expect_identical(args$params, list(top_n = 10L))
    expect_identical(args$tables, c("D_a", "D_b"))
    expect_identical(args$scope_combine, "intersect")
    expect_identical(args$pooling_policy, "strict")
    calls$value <- simpleError("analysis refused")
    session$setInputs(run = 2)
    expect_match(output$result$html, "analysis refused")
    expect_null(result()$value)
  })
})

test_that("query discovery distinguishes preparation and preserves quoted reference text", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("ds.omop.analysis.list", "ds.omop.analysis.run"),
    dsomop_result(list(a = data.frame(name = "dsomop:querylibrary.COC07",
      availability = "preparation_required"))))
  shiny::testServer(.studio_queries_server, args = list(state = .st_state()), {
    session$setInputs(catalog = 1, name = "dsomop:querylibrary.COC07")
    expect_match(output$run_control$html, "preparation required")
    expect_match(output$run_control$html, "disabled")
    session$setInputs(name = "dsomop:querylibrary.G01", params = '{"keyword":"O\u0027Brien"}',
      combine = "union", run = 1)
    expect_identical(tail(calls$log, 1)[[1]]$args$params$keyword, "O'Brien")
  })
})

test_that("OHDSI readers preserve protected distributions and disabled-tool errors", {
  skip_if_not_installed("shiny")
  views <- c("achilles.status", "achilles.catalog", "achilles.analyses", "achilles.results",
    "achilles.distribution", "achilles.heel", "ohdsi.status", "ohdsi.tables", "ohdsi.results", "ohdsi.summary")
  calls <- .st_public(paste0("ds.omop.", views), .st_result())
  shiny::testServer(.studio_ohdsi_server, args = list(state = .st_state()), {
    session$setInputs(ids = "1,2", domain = "Condition", table = "results", tool = "dqd",
      columns = "check_name,count_value", filters = '{"check_name":"test"}', order = "", limit = 25)
    for (i in seq_along(views)) {
      if (views[[i]] == "ohdsi.summary") calls$value <- dsomop_result(
        list(a = list(dqd = list(tool_name = "Data Quality Dashboard", available = FALSE))))
      session$setInputs(view = views[[i]], run = i)
      expect_identical(tail(calls$log, 1)[[1]]$name, paste0("ds.omop.", views[[i]]))
      expect_null(result()$error)
    }
    calls$value <- simpleError("community tools are disabled on this server")
    session$setInputs(run = 99)
    expect_match(output$result$html, "disabled")
  })
})

test_that("settings read server policy and pass the chosen connections", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("ds.omop.status", "ds.omop.disclosure.settings"), .st_result())
  shiny::testServer(.studio_settings_server, args = list(state = .st_state()), {
    session$flushReact()
    session$setInputs(sites = "b", refresh = 1)
    expect_identical(state$sites, "b")
    expect_identical(tail(calls$log, 1)[[1]]$args$datasources, list(b = "fake-b"))
    expect_match(output$disclosure$html, "Pooled")
    expect_length(state$history, 2)
    expect_match(output$disclosure$html, "Disclosure settings and cross-site compatibility", fixed = TRUE)
    expect_match(output$history$html, "Show 2 recorded calls", fixed = TRUE)
    expect_false(grepl("<details open", output$disclosure$html, fixed = TRUE))
    expect_false(grepl("<details open", output$history$html, fixed = TRUE))
  })
})
