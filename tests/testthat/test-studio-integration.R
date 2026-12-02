test_that("the app server starts without making an automatic remote call", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("dsBaseClient", "6.3.0")
  local_mocked_bindings(.studio_read = function(...) stop("unexpected automatic call"), .package = "dsOMOPClient")
  shiny::testServer(ds.omop.studio(list(a = "fake"), run = FALSE), {
    session$flushReact()
    expect_true(is.function(outputOptions))
  })
})

test_that("the plan diagram follows typed references without resolving clinical values", {
  skip_if_not_installed("shiny")
  recipe <- omop_recipe(concept_sets = omop_concept_set(1, name = "cs"),
    events = omop_event("condition_occurrence", "cs", name = "dx"),
    populations = omop_population("study", index = omop_index("dx")),
    variables = list(count = omop_variable(event = "dx", reducer = omop_reduce("count"))),
    outputs = omop_output("baseline", rows = "study", variables = "count", format = "wide"))
  plan <- recipe_to_plan(recipe)
  graph <- .studio_plan_graph(plan)
  expect_true(all(c("concept_sets:cs", "events:dx", "populations:study", "outputs:baseline") %in% graph$nodes$id))
  expect_true(any(vapply(graph$edges, function(x) identical(unname(x), c("concept_sets:cs", "events:dx")), logical(1))))
  expect_match(.st_html(.studio_plan_graph_ui(plan)), "Explicit plan references")
})

test_that("optional library integration uses only the public discovery interface", {
  skip_if_not_installed("shiny")
  public <- .studio_public
  calls <- list()
  api <- list(
    recipe_library_list = function(query = NULL) {
      calls[[length(calls) + 1L]] <<- list("list", query)
      data.frame(id = "demographics", title = "Demographics")
    },
    recipe_library_describe = function(id, version = NULL) {
      calls[[length(calls) + 1L]] <<- list("describe", id)
      list(summary = "Demographics", inputs = "date")
    },
    recipe_library_instantiate = function(id, version = NULL) {
      calls[[length(calls) + 1L]] <<- list("instantiate", id)
      omop_recipe(variables = list(age = omop_age(reference_date = omop_param("date", "date"))),
        outputs = omop_output("baseline", format = "wide"))
    })
  local_mocked_bindings(.studio_public = function(name) {
    if (name %in% names(api)) api[[name]] else public(name)
  }, .package = "dsOMOPClient")
  shiny::testServer(.studio_library_server, args = list(state = .st_state()), {
    session$setInputs(query = "demo", search = 1)
    expect_identical(catalog()$value$id, "demographics")
    session$setInputs(id = "demographics", version = "", describe = 1)
    expect_match(output$description$html, "Demographics")
    session$setInputs(bindings = '{"date":"2020-01-01"}', create = 1)
    expect_null(feedback()$error)
    expect_identical(state$recipe$variables$age$derived$reference_date, "2020-01-01")
    expect_identical(vapply(calls, `[[`, "", 1L), c("list", "describe", "instantiate"))
  })
})

test_that("table and column discovery handles current listing objects", {
  skip_if_not_installed("shiny")
  value <- .as_listing(dsomop_result(list(a = data.frame(table_name = "person",
    column_name = "gender_concept_id")), pooled = data.frame(table_name = "person", column_name = "gender_concept_id")))
  calls <- .st_public(c("ds.omop.tables", "ds.omop.columns"), value)
  shiny::testServer(.studio_explore_server, args = list(state = .st_state()), {
    session$setInputs(table = "person", catalog = 1)
    expect_identical(.studio_choices(tables(), "table_name"), "person")
    expect_identical(.studio_choices(columns(), "column_name"), "gender_concept_id")
    expect_match(output$metadata$html, "gender_concept_id")
  })
})
