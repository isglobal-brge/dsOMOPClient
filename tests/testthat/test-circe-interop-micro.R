test_that("real Circe and PhenotypeLibrary JSON retain their complete semantics", {
  root <- test_path("..", "fixtures", "circe-be")
  pins <- jsonlite::fromJSON(file.path(root, "manifest.json"), simplifyVector = FALSE)
  for (f in pins$fixtures) {
    path <- file.path(root, f$file)
    expect_identical(.circe_hash(rawToChar(readBin(path, "raw", file.info(path)$size))), f$sha256)
    expect_identical(recipe_circe_check(path)$supported, f$supported, info = f$file)
    if (!f$supported) {
      expect_true("ConditionSourceConcept" %in% recipe_circe_check(path)$issues$construct)
      next
    }
    pop <- recipe_import_circe(path, id = "p")
    r <- omop_recipe(populations = pop, outputs = omop_output("o", rows = "p", format = "membership"))
    exported <- jsonlite::fromJSON(recipe_export_circe(r, "p"), simplifyVector = FALSE)
    exported$.dsomop <- NULL
    expect_identical(.jcsCanonical(exported), .jcsCanonical(.ohdsi_read_definition(path)))
    expect_identical(.plan_v2_digest(recipe_to_plan(r))$sha256,
      .plan_v2_digest(recipe_to_plan(recipe_import_json(recipe_export_json(r))))$sha256)
    expect_true("population.circe" %in% .plan_v2_operations(recipe_to_plan(r)))
  }
  for (id in c("304", "10")) {
    path <- test_path("..", "fixtures", "phenotype-library", paste0(id, ".json"))
    expect_true(recipe_circe_check(path)$supported)
    p <- recipe_import_circe(path, id = "p")
    r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
    actual <- .ohdsi_read_definition(recipe_export_circe(r, "p")); actual$.dsomop <- NULL
    expect_identical(.jcsCanonical(actual), .jcsCanonical(.ohdsi_read_definition(path)))
  }
})

test_that("native Circe edits export new semantics and mixed flags remain separate", {
  p <- recipe_import_circe(test_path("..", "fixtures", "phenotype-library", "10.json"), id = "p")
  p$index$circe$collapse_pad <- 4L
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  r$populations <- r$populations["p"]
  expect_true(recipe_circe_check(r, "export")$supported)
  x <- .ohdsi_read_definition(recipe_export_circe(r, "p"))
  expect_equal(x$CollapseSettings$EraPad, 4L)
  expect_equal(recipe_import_circe(x)$index$circe$collapse_pad, 4L)
  expect_identical(.plan_v2_digest(recipe_to_plan(r))$sha256,
    .plan_v2_digest(recipe_to_plan(eval(parse(text = recipe_to_code(r)))))$sha256)
  x$ConceptSets <- list(list(id = 0L, name = "mixed", expression = list(items = list(
    list(concept = list(CONCEPT_ID = 1L), includeDescendants = TRUE),
    list(concept = list(CONCEPT_ID = 2L), includeMapped = TRUE),
    list(concept = list(CONCEPT_ID = 3L), isExcluded = TRUE, includeDescendants = TRUE)))))
  x$PrimaryCriteria$CriteriaList <- list(list(ConditionOccurrence = list(CodesetId = 0L)))
  p <- recipe_import_circe(x, id = "p")
  cs <- p$index$source$concepts
  expect_true(cs$descendants)
  expect_true(cs$circe$union[[1L]]$mapped)
  expect_true(cs$exclude$descendants)
  expect_equal(cs$exclude$concepts, 3L)
  p$index$circe$end_offset <- 5L
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  again <- recipe_import_circe(recipe_export_circe(r, "p"))
  expect_equal(again$index$circe$end_offset, 5L)
  expect_identical(.v2w_concept_set_inline(again$index$source$concepts), .v2w_concept_set_inline(cs))
  r$populations$p$index$source$where <- omop_where_tree(list(var = "value", op = "between",
    value = list(lower = 1, upper = 2, upper_inclusive = FALSE)))
  expect_error(recipe_export_circe(r, "p"), "unsupported_native_export")
})

test_that("blocked constructs have individual diagnoses and Boolean groups remain typed", {
  x <- list(PrimaryCriteria = list(CriteriaList = list(list(ConditionOccurrence = list(
    ConditionSourceConcept = 1L, StopReason = list(Op = "eq", Text = "DO_NOT_ECHO"))))),
    EndStrategy = list(CustomEra = list(DrugCodesetId = 1L)))
  result <- recipe_circe_check(x)
  expect_false(result$supported)
  expect_true(all(c("ConditionSourceConcept", "StopReason", "CustomEra") %in% result$issues$construct))
  expect_false(any(grepl("DO_NOT_ECHO", unlist(result), fixed = TRUE)))
  x$PrimaryCriteria$CriteriaList <- list(list(ConditionOccurrence = list()))
  x$EndStrategy <- NULL
  x$AdditionalCriteria <- list(Type = "AT_MOST", Count = 1L, DemographicCriteriaList = list(
    list(Age = list(Op = "gte", Value = 50L)), list(Gender = list(list(CONCEPT_ID = 8532L)))))
  p <- recipe_import_circe(x, id = "p")
  expect_equal(p$index$circe$additional$circe$group_type, "AT_MOST")
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  expect_equal(recipe_to_plan(r)$populations$p$index$circe$additional$circe_group$count, 1L)
  p$index$circe$collapse_pad <- 1L
  r$populations$p <- p
  expect_true(recipe_circe_check(recipe_export_circe(r, "p"))$supported)
})


test_that("edited export validates native options and file output preserves its contract", {
  p <- recipe_import_circe(test_path("..", "fixtures", "phenotype-library", "10.json"), id = "p")
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  result <- withVisible(recipe_export_circe(r, "p", file = path))
  expect_identical(result, list(value = path, visible = FALSE))
  expect_identical(recipe_import_circe(path)$id, "p")
  r$populations$p$index$circe$unknown <- TRUE
  expect_error(recipe_export_circe(r, "p"), "unsupported_native_export")
})


test_that("Studio ATLAS exchange imports a complete recipe and exports the same definition", {
  skip_if_not_installed("shiny")
  path <- test_path("..", "fixtures", "phenotype-library", "10.json")
  document <- paste(readLines(path, warn = FALSE), collapse = "\n")
  state <- .studio_state()
  shiny::testServer(.studio_build_server, args = list(state = state), {
    session$setInputs(atlas_mode = "circe", atlas_text = document, atlas_import = 1)
    expect_null(feedback()$error)
    expect_s3_class(state$recipe, "omop_recipe")
    expect_equal(recipe_to_plan(state$recipe)$populations$imported$index$circe$primary_limit, "all")
    session$setInputs(atlas_check = 1)
    expect_true(atlas()$value$supported)
    session$setInputs(atlas_population = "imported", atlas_export = 1)
    expect_null(atlas()$error)
    x <- .ohdsi_read_definition(atlas()$value); x$.dsomop <- NULL
    expect_identical(.jcsCanonical(x), .jcsCanonical(.ohdsi_read_definition(document)))
  })
})

test_that("Circe numeric coercion and simultaneous visit selectors preserve semantics", {
  x <- list(PrimaryCriteria = list(CriteriaList = list(list(Measurement = list(
    ValueAsNumber = list(Op = "bt", Value = 1.23445, Extent = 9.99995),
    RangeLowRatio = list(Op = "eq", Value = -0.00005), Age = list(Op = "gte", Value = 50.9))))),
    AdditionalCriteria = list(Type = "ALL", DemographicCriteriaList = list(list(Age = list(Op = "lt", Value = 70.9)))))
  p <- recipe_import_circe(x, id = "p")
  expect_equal(p$index$source$where$tree$value, list(lower = 1.2345, upper = 10, upper_inclusive = TRUE))
  expect_equal(p$index$source$circe$age$value, 50)
  expect_equal(p$index$source$circe$calculated[[1L]]$range$value, -0.0001)
  expect_equal(p$index$circe$additional$circe$demographic$age$value, 70)
  p$index$circe$collapse_pad <- 1L
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  again <- recipe_import_circe(recipe_export_circe(r, "p"))
  expect_equal(again$index$source$where, p$index$source$where)
  r$populations$p$index$source$where <- omop_where_tree(list(var = "value", op = "==", value = 1.23445))
  expect_error(recipe_export_circe(r, "p"), "unsupported_native_export")
  x$PrimaryCriteria$CriteriaList <- list(list(DrugExposure = list(DaysSupply = list(Op = "gte", Value = -1.9))))
  expect_equal(recipe_import_circe(x)$index$source$where$tree$value, -1)

  x <- list(PrimaryCriteria = list(CriteriaList = list(list(ConditionOccurrence = list(
    VisitType = list(list(CONCEPT_ID = 9201L), list(CONCEPT_ID = 9202L)),
    VisitTypeCS = list(CodesetId = 0L, IsExclusion = TRUE))))),
    ConceptSets = list(list(id = 0L, expression = list(items = list(list(concept = list(CONCEPT_ID = 9202L)))))))
  x$AdditionalCriteria <- list(Type = "ALL", CriteriaList = list(list(Criteria = x$PrimaryCriteria$CriteriaList[[1L]], RestrictVisit = TRUE)))
  p <- recipe_import_circe(x, id = "p")
  expect_equal(unlist(p$index$source$circe$visit_concepts), c(9201L, 9202L))
  expect_true(p$index$source$circe$visit_exclude)
  expect_identical(p$index$circe$additional$event$visit, "index")
  p$index$circe$collapse_pad <- 1L
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  again <- recipe_import_circe(recipe_export_circe(r, "p"))
  expect_equal(again$index$source$circe$visit_concepts, p$index$source$circe$visit_concepts)
  expect_true(again$index$source$circe$visit_exclude)
  expect_identical(.plan_v2_digest(recipe_to_plan(r))$sha256,
    .plan_v2_digest(recipe_to_plan(eval(parse(text = recipe_to_code(r)))))$sha256)

  x$PrimaryCriteria$CriteriaList <- list(list(ConditionEra = list(AgeAtEnd = list(Op = "eq", Value = 61.9),
    GenderCS = list(CodesetId = 0L))))
  x$AdditionalCriteria <- NULL
  p <- recipe_import_circe(x, id = "p")
  expect_null(p$index$source$circe[["age"]])
  expect_null(p$index$source$circe[["gender"]])
  p$index$circe$collapse_pad <- 2L
  r <- omop_recipe(populations = p, outputs = omop_output("o", rows = "p", format = "membership"))
  exported <- .ohdsi_read_definition(recipe_export_circe(r, "p"))$PrimaryCriteria$CriteriaList[[1L]]$ConditionEra
  expect_null(exported[["AgeAtStart"]])
  expect_null(exported[["Gender"]])
  expect_equal(exported$AgeAtEnd$Value, 61)
})
