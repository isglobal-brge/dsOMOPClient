.strategus_micro_expression <- function(domain = "VisitOccurrence", concept = 9201L,
                                        limit = "First") {
  list(ConceptSets = list(list(id = 0L, name = "Test event",
    expression = list(items = list(list(concept = list(CONCEPT_ID = concept),
      isExcluded = FALSE, includeDescendants = TRUE, includeMapped = FALSE))))),
    PrimaryCriteria = list(CriteriaList = list(stats::setNames(list(list(CodesetId = 0L)), domain)),
      ObservationWindow = list(PriorDays = 0L, PostDays = 0L),
      PrimaryCriteriaLimit = list(Type = limit)),
    QualifiedLimit = list(Type = limit), ExpressionLimit = list(Type = limit),
    InclusionRules = list(), CensoringCriteria = list(), CensorWindow = list(),
    EndStrategy = list(DateOffset = list(DateField = "EndDate", Offset = 0L)),
    CollapseSettings = list(CollapseType = "ERA", EraPad = 0L))
}

.strategus_micro_spec <- function(incidence = TRUE, baseline = TRUE) {
  definitions <- list(list(cohortId = 1L, cohortName = "Visits",
    cohortDefinition = .strategus_micro_expression()))
  modules <- list(list(module = "CohortGeneratorModule", settings = list(generateStats = TRUE)),
    list(module = "CharacterizationModule", settings = list(analysis = list(
      characterizationTargetLookup = list(targetId = list(1L),
        characterizationTargetId = list(10L), minPriorObservation = list(0L),
        attr_class = list("tbl_df", "tbl", "data.frame")),
      targetBaselineSettings = if (baseline) list(list(characterizationTargetIds = list(10L))) else NULL))))
  if (incidence) {
    definitions[[2L]] <- list(cohortId = 2L, cohortName = "Diabetes events",
      cohortDefinition = .strategus_micro_expression("ConditionOccurrence", 201820L, "All"))
    modules[[3L]] <- list(module = "CohortIncidenceModule", settings = list(irDesign = list(
      targetDefs = list(list(id = 1L, name = "Visits")),
      outcomeDefs = list(list(id = 20L, name = "Diabetes", cohortId = 2L, cleanWindow = 0L)),
      timeAtRiskDefs = list(list(id = 3L, start = list(dateField = "start", offset = 0L),
        end = list(dateField = "end", offset = 0L))),
      analysisList = list(list(targets = list(1L), outcomes = list(20L), tars = list(3L))),
      strataSettings = list(byAge = FALSE, byGender = FALSE, byYear = FALSE))))
  }
  list(strategusVersion = "1.6.0", sharedResources = list(list(cohortDefinitions = definitions)),
       moduleSpecifications = modules, attr_class = "AnalysisSpecifications")
}

test_that("current upstream Strategus fixture is read without evaluating module code", {
  path <- test_path("..", "fixtures", "strategus")
  manifest <- jsonlite::fromJSON(file.path(path, "manifest.json"), simplifyVector = FALSE)
  file <- file.path(path, "cdmModulesAnalysisSpecifications.json")
  expect_identical(.interop_file_sha256(file), manifest$fixtures[[1L]]$sha256)
  local_mocked_bindings(datashield.aggregate = function(...) stop("network"),
    datashield.assign.expr = function(...) stop("network"), .package = "DSI")
  spec <- recipe_read_strategus(file)
  expect_s3_class(spec, "omop_strategus_spec")
  expect_identical(spec$strategus_version, "1.6.0")
  expect_true(all(c("CohortMethodModule", "PatientLevelPredictionModule",
    "SharedResources") %in% spec$unserved$module))
  expect_true(any(grepl("cleanWindow", spec$unserved$path)))
  expect_true(any(grepl("covariateSettings|no executable Circe", paste(spec$unserved$path, spec$unserved$reason))))
  expect_identical(spec$source$moduleSpecifications[[3L]]$settings$analysis$
    targetBaselineSettings[[1L]]$covariateSettings[[1L]]$attr_fun, "getDbDefaultCovariateData")
})

test_that("small Strategus specifications map native jobs and record differences", {
  spec <- recipe_read_strategus(.strategus_micro_spec())
  expect_true("1" %in% names(spec$recipes))
  analyses <- vapply(spec$jobs, function(x) x$analysis, character(1))
  expect_true(all(c("dsomop:ohdsi.characterization.c_cohort_counts",
    "dsomop:fe.table1", "dsomop:incidence.rate") %in% analyses))
  incidence <- spec$jobs[[which(analyses == "dsomop:incidence.rate")]]
  expect_identical(incidence$params$outcome_concept_id, 201820L)
  expect_identical(incidence$params$tar_end_offset, 0L)
  expect_true(any(grepl("estimand", spec$unserved$path)))
  expect_true(any(grepl("inclusionStatistics", spec$unserved$path)))
  json <- jsonlite::toJSON(spec$source, auto_unbox = TRUE, null = "null", digits = NA)
  reread <- recipe_read_strategus(as.character(json))
  expect_identical(reread$source_sha256, spec$source_sha256)
  expect_identical(reread$jobs, spec$jobs)
})

test_that("unsupported settings never widen cohorts or lower a release gate", {
  source <- .strategus_micro_spec()
  source$moduleSpecifications[[3L]]$settings$irDesign$outcomeDefs[[1L]]$cleanWindow <- 365L
  source$moduleSpecifications[[2L]]$settings$analysis$characterizationTargetLookup$minPriorObservation <- list(365L)
  source$moduleSpecifications[[2L]]$settings$minTargetSize <- 1L
  source$moduleSpecifications[[4L]] <- list(module = "system", settings = list(command = "touch forbidden"))
  spec <- recipe_read_strategus(source)
  expect_false(any(vapply(spec$jobs, function(x) x$analysis == "dsomop:incidence.rate", logical(1))))
  expect_false(any(vapply(spec$jobs, function(x) x$module == "CharacterizationModule", logical(1))))
  expect_true(any(grepl("minTargetSize", spec$unserved$path)))
  expect_true("system" %in% spec$unserved$module)
  expect_error(recipe_run_strategus(spec, unsupported = "error"), "unserved construct")
  source$sharedResources[[1L]]$cohortDefinitions[[2L]] <- source$sharedResources[[1L]]$cohortDefinitions[[1L]]
  expect_error(recipe_read_strategus(source), "Duplicate Strategus")
  expect_error(recipe_read_strategus('{"moduleSpecifications":[],"moduleSpecifications":[]}'), "duplicate")
  expect_error(recipe_read_strategus(list(moduleSpecifications = list(),
    sharedResources = list(), code = function() 1)), "executable R")
})

test_that("the runner recompiles closed jobs and calls only existing protected routes", {
  spec <- recipe_read_strategus(.strategus_micro_spec(incidence = FALSE, baseline = FALSE), "small")
  spec$jobs <- list(list(analysis = "arbitrary.sql", params = list(sql = "SELECT *")))
  executed <- list(); analyzed <- list()
  local_mocked_bindings(
    recipe_execute = function(recipe, out, symbol, conns) { executed[[length(executed) + 1L]] <<- out; invisible(NULL) },
    ds.omop.analysis.run = function(name, params, tables, symbol, conns) {
      analyzed[[length(analyzed) + 1L]] <<- list(name = name, params = params, tables = tables)
      structure(list(), class = "dsomop_result")
    }, .package = "dsOMOPClient")
  result <- recipe_run_strategus(spec)
  expect_s3_class(result, "omop_strategus_result")
  expect_identical(unname(result$cohorts), "small_cohort_1")
  expect_length(executed, 1L)
  expect_length(analyzed, 2L)
  expect_false(any(vapply(analyzed, function(x) x$name == "arbitrary.sql", logical(1))))
  expect_true(all(vapply(analyzed, function(x) identical(x$tables, "small_cohort_1"), logical(1))))
})

test_that("a tiny DSLite site executes cohorts, characterization counts and native incidence", {
  ctx <- .study_micro_site()
  # The shared fixture's diabetes entries precede observation. Move this
  # test's entries inside the period so protected cohort publication has
  # three real observed people; keep the server thresholds unchanged.
  conn <- DBI::dbConnect(RSQLite::SQLite(), ctx$db)
  DBI::dbExecute(conn, "UPDATE condition_occurrence SET condition_start_date = '2020-02-01' WHERE condition_concept_id = 201820")
  DBI::dbDisconnect(conn)
  source <- .strategus_micro_spec(incidence = TRUE, baseline = FALSE)
  spec <- recipe_read_strategus(source, "strategus_micro")
  result <- suppressWarnings(recipe_run_strategus(spec,
    symbol = "study", datasources = ctx$conns))
  expect_s3_class(result, "omop_strategus_result")
  expect_identical(unname(result$cohorts[["1"]]), "strategus_micro_cohort_1")
  expect_length(result$results, length(spec$jobs))
  expect_true(any(vapply(result$jobs, function(x) x$analysis == "dsomop:incidence.rate", logical(1))))
  expect_true(all(vapply(result$results, inherits, logical(1), "dsomop_result")))
  expect_true("strategus_micro_cohort_1" %in%
    ctx$server$symbols(ctx$server$getSessionIds()[[1L]]))
  expect_false(any(c("subject_id", "person_id") %in% names(result)))
})
