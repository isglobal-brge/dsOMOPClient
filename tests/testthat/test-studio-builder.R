.st_recipe <- function() {
  omop_recipe(
    concept_sets = omop_concept_set(c(201826, 320128), descendants = TRUE,
      exclude = omop_concept_set(1, descendants = TRUE), name = "diagnoses"),
    events = omop_event("condition_occurrence", "diagnoses", name = "dx"),
    populations = omop_population("study", index = omop_index("dx")),
    variables = list(sex = omop_sex(),
      lab = omop_variable(event = omop_event("measurement", 3004410,
        unit = omop_unit(8554, list("8753" = c(factor = 0.0915, offset = 2.15)))),
        reducer = omop_reduce("mean", window = omop_window(-90, 30)))),
    outputs = list(omop_output("baseline", rows = "study", format = "wide", grain = "episode"),
                   omop_output("private", rows = "study", format = "wide", grain = "episode")),
    publish = "baseline", labels = c("201826" = "Example"))
}

test_that("recipe import and generated R round-trip v2 definitions exactly", {
  original <- .st_recipe()
  plan <- recipe_to_plan(original)
  for (format in c("json", "yaml")) {
    rebuilt <- .studio_import_recipe(.studio_export_recipe(original, format), format)
    expect_identical(recipe_to_plan(rebuilt), plan)
    expect_identical(rebuilt$publish, "baseline")
    env <- new.env(parent = asNamespace("dsOMOPClient"))
    eval(parse(text = recipe_to_code(rebuilt)), env)
    expect_identical(recipe_to_plan(env$recipe), plan)
  }
  file <- tempfile(fileext = ".json")
  on.exit(unlink(file), add = TRUE)
  writeLines(recipe_export_json(original), file)
  expect_error(.studio_import_recipe(file, "json"))
  expect_error(.studio_import_recipe('value: !expr stop("must not run")', "yaml"))
})

test_that("builder form edits preserve advanced definitions and publication roots", {
  skip_if_not_installed("shiny")
  original <- .st_recipe()
  state <- .st_state()
  state$recipe <- original
  shiny::testServer(.studio_build_server, args = list(state = state), {
    session$setInputs(format = "json", var_name = "age", var_kind = "age", age_date = "2020-01-01", add_variable = 1)
    expect_null(feedback()$error)
    expect_identical(state$recipe$concept_sets, original$concept_sets)
    expect_identical(state$recipe$variables$lab, original$variables$lab)
    expect_identical(state$recipe$publish, "baseline")
    expect_true(state$recipe$variables$age$derived$bands)
    expect_identical(recipe_to_plan(state$recipe)$version, 2L)
    session$setInputs(var_name = "visits", var_kind = "event", var_table = "visit_occurrence",
      var_concepts = "9201", var_column = "", reducer = "count", start = "-365", end = "0", add_variable = 2)
    expect_null(feedback()$error)
    expect_identical(state$recipe$variables$visits$reducer$window$start, -365L)
    session$setInputs(out_name = "extra", rows = "study", out_format = "wide", grain = "episode",
      variables = "age,visits", out_options = "{}", add_output = 1)
    expect_null(feedback()$error)
    expect_true("extra" %in% names(state$recipe$outputs))
    before <- state$recipe
    session$setInputs(document = '{"invalid":', apply = 1)
    expect_match(feedback()$error, "JSON document")
    expect_identical(state$recipe, before)
    session$setInputs(document = recipe_export_json(original), apply = 2)
    expect_identical(recipe_to_plan(state$recipe), recipe_to_plan(original))
    session$setInputs(remove_kind = "variable", remove_name = "lab", remove = 1)
    expect_false("lab" %in% names(state$recipe$variables))
    expect_identical(state$recipe$variables$sex, original$variables$sex)
    session$setInputs(publish_mode = "none", set_publish = 1)
    expect_identical(state$recipe$publish, character())
    expect_length(recipe_to_plan(state$recipe)$publish, 0)
  })
})

test_that("concept basket, populations, filters, bindings and ATLAS use public editors", {
  skip_if_not_installed("shiny")
  state <- .st_state()
  state$concepts <- c("201826", "320128")
  shiny::testServer(.studio_build_server, args = list(state = state), {
    session$setInputs(format = "yaml", set_name = "dx", set_ids = "", exclude = "1",
      descendants = TRUE, mapped = FALSE, add_set = 1)
    expect_null(feedback()$error)
    expect_identical(recipe_concept_sets(state$recipe)$dx$concepts, c(201826L, 320128L))
    session$setInputs(event_name = "diagnosis", event_table = "condition_occurrence", event_set = "dx", add_event = 1)
    session$setInputs(pop_name = "study", parent = "base", index_event = "diagnosis", cohort_id = "", add_population = 1)
    expect_null(feedback()$error)
    expect_identical(state$recipe$populations$study$index$source, "diagnosis")
    session$setInputs(filter_kind = "has", filter_id = "eligible", filter_event = "diagnosis", add_filter = 1)
    expect_null(feedback()$error)
    expect_s3_class(state$recipe$filters$eligible, "omop_criterion")
    session$setInputs(atlas_mode = "sets", atlas_export = 1)
    expect_null(atlas()$error)
    sets <- atlas()$value
    state$recipe <- omop_recipe()
    session$setInputs(atlas_text = sets, atlas_import = 1)
    expect_null(feedback()$error)
    expect_identical(recipe_concept_sets(state$recipe)$dx$concepts, c(201826L, 320128L))
    state$recipe <- omop_recipe(variables = list(age = omop_age(reference_date = omop_param("date", "date"))),
      outputs = omop_output("baseline", format = "wide"))
    session$setInputs(bindings = '{"date":"2020-01-01"}', bind = 1)
    expect_null(feedback()$error)
    expect_identical(state$recipe$variables$age$derived$reference_date, "2020-01-01")
    before <- state$recipe
    session$setInputs(atlas_mode = "circe", atlas_text = '{"Unsupported":true}', atlas_import = 2)
    expect_false(is.null(feedback()$error))
    expect_identical(state$recipe, before)
    session$setInputs(atlas_check = 1)
    expect_false(is.null(atlas()$value))
  })
})

test_that("execution uses public recipe or plan methods and lists only returned handles", {
  skip_if_not_installed("shiny")
  calls <- .st_public(c("recipe_validate", "recipe_preview", "recipe_execute",
    "ds.omop.plan.validate", "ds.omop.plan.preview", "ds.omop.plan.execute"),
    list(a = list(baseline = list(data = list(symbol = "D_baseline", n_columns = 2))), b = NULL))
  state <- .st_state(); state$recipe <- .st_recipe()
  shiny::testServer(.studio_execute_server, args = list(state = state), {
    session$setInputs(source = "recipe", on_small_site = "skip", small_categories = "keep", out = "")
    session$setInputs(validate = 1); session$setInputs(preview = 1); session$setInputs(run = 1)
    expect_identical(vapply(calls$log, `[[`, "", "name"), c("recipe_validate", "recipe_preview", "recipe_execute"))
    expect_identical(calls$log[[3]]$args$recipe, state$recipe)
    expect_identical(calls$log[[3]]$args$on_small_site, "skip")
    expect_identical(calls$log[[3]]$args$small_categories, "keep")
    expect_match(output$result$html, "D_baseline")
    expect_match(output$result$html, "Not released / unavailable")
    file <- tempfile(fileext = ".json")
    ds.omop.plan.save(recipe_to_plan(state$recipe), file)
    session$setInputs(source = "plan", plan_file = data.frame(name = "plan.json", datapath = file))
    expect_null(plan()$error)
    session$setInputs(run = 2)
    expect_identical(tail(calls$log, 1)[[1]]$name, "ds.omop.plan.execute")
    unlink(file)
    calls$value <- simpleError("small site refused")
    session$setInputs(run = 3)
    expect_null(result()$value)
    expect_match(output$result$html, "small site refused")
  })
})
