test_that("one local interoperability record exists for every admitted column", {
  .numeric_lexer(); ctx <- .study_micro_site()
  r <- .study_change_example()
  result <- recipe_execute(r, out = c(change = "StudyBook"), symbol = "study", datasources = ctx$conns)
  local_mocked_bindings(datashield.aggregate = function(...) stop("unexpected network"),
    datashield.assign.expr = function(...) stop("unexpected network"), .package = "DSI")
  book <- recipe_codebook(result)[[1L]]
  columns <- book$columns
  records <- setNames(columns$interoperability, columns$stable_key)
  expect_length(records, nrow(columns))
  expect_true(all(vapply(records, function(x) identical(x$schema_version, "ohdsi-declaration-1"), logical(1))))
  expect_identical(records$baseline$concept_namespace, "not_applicable")
  expect_identical(records$baseline$inputs[[1L]]$selection$namespace, "vocabulary")
  expect_identical(records$baseline$time_window$windows[[1L]]$declaration$end, -1L)
  expect_identical(records$followup$time_window$windows[[1L]]$declaration$start, 1L)
  expect_identical(records$baseline$cdm_version$per_site$site$cdm_version,
    as.character(.get_session("study")$capabilities$site$cdm_info$cdm_version))
  expect_match(records$difference$method$semantic_version, "^[0-9]")
  # A changed release frame cannot affect a declaration: only the receipt is read.
  different <- structure("arbitrary local handle", omop_codebook = attr(result, "omop_codebook"))
  expect_identical(recipe_codebook(different), recipe_codebook(result))
})

test_that("structural survival and panel columns retain public output windows", {
  outcome <- omop_event("condition_occurrence", 990005L)
  r <- recipe_library_instantiate("survival.first_event",
    index = omop_event("visit_occurrence", 9201L), outcome = outcome, horizon = 180L)
  columns <- recipe_codebook(r)[[1L]]$columns
  records <- setNames(columns$interoperability, columns$stable_key)
  expect_identical(records$follow_up_days$time_window$windows[[1L]]$declaration$end, 180L)
  r <- recipe_library_instantiate("cohort.active_comparator",
    drug_a = 990006L, drug_b = 990007L, outcome = outcome)
  columns <- recipe_codebook(r, output = "itt_analysis")[[1L]]$columns
  records <- setNames(columns$interoperability, columns$stable_key)
  expect_length(records$follow_up_days$time_window$windows, 1L)
  expect_true(any(vapply(records$follow_up_days$method$steps,
    function(x) x$kind == "output" && x$id == "survival", logical(1))))
  r <- recipe_library_instantiate("panel.measurements",
    index = omop_event("visit_occurrence", 9201L),
    measure = omop_event("measurement", 3000963L, name = "measure", unit = omop_unit(8713L)))
  columns <- recipe_codebook(r)[[1L]]$columns
  expect_true(all(lengths(columns$interoperability) > 0L))
  expect_true(any(vapply(columns$interoperability, function(x)
    length(x$time_window$windows) > 0L, logical(1))))
})

test_that("concept roles, formulas, scores and renamed columns retain declaration lineage", {
  ev <- omop_event("measurement", 3000963L, unit = omop_unit(8713L))
  v <- omop_variable(event = ev, reducer = omop_reduce("last_value"))
  expect_identical(.codebookConceptField("condition_occurrence", "condition_source_concept_id")$namespace, "source")
  blocked <- omop_recipe(variables = list(source = omop_variable(event = omop_event("condition_occurrence"),
    reducer = omop_reduce("first_value", value = "condition_source_concept_id"))))
  expect_error(recipe_codebook(blocked), "blocked.*class-1")
  r <- omop_recipe(variables = list(
    admission = omop_variable(event = omop_event("visit_occurrence"), reducer = omop_reduce("first_value", value = "admitting_source_concept_id")),
    ratio = omop_formula_ratio(v, v, unit = "1"), score = omop_score("chads2")),
    options = list(column_names = c(ratio = "renamed_ratio")))
  columns <- recipe_codebook(r)[[1L]]$columns
  records <- setNames(columns$interoperability, columns$stable_key)
  expect_identical(records$admission$concept_namespace, "vocabulary")
  formula <- Filter(function(x) x$kind == "formula", records$ratio$method$steps)
  expect_length(formula, 1L)
  expect_identical(formula[[1L]]$version, "1.0.0")
  expect_identical(formula[[1L]]$id, "dsomop.formula.ratio")
  expect_identical(records$score$method$steps[[1L]]$kind, "score")
  expect_identical(records$score$time_window$windows[[1L]]$declaration$end, 0L)
  expect_identical(records$score$cdm_version$declared, "unresolved")
  expect_length(records$score$cdm_version$per_site, 0L)
})
