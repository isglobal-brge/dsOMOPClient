test_that("FeatureExtraction IDs and settings preserve upstream namespaces", {
  expect_equal(omop_fe_id(102, 201820), 201820102)
  expect_equal(omop_fe_id(706, 3004249, "numeric", unit_concept_id = 8876), 3004249876706)
  expect_equal(omop_fe_id(710, 3004249, "range", range_group = 3), 30042493710)
  expect_equal(omop_fe_id(2, kind = "constant"), 1002)
  expect_equal(omop_fe_id(3, kind = "category", value_id = 8), 8003)
  # Independent integer oracle: (concept * 2654435769) modulo 2^32.
  expect_equal(.fe_hash32(c(0, 1, 2147483647)), c(0, 2654435769, 3788015175))
  expect_error(omop_fe_id(1000, 1), "analysis_id")
  s <- omop_feature_settings('{"ConditionOccurrenceLongTerm":true,"longTermStartDays":-10,"endDays":-1}')
  expect_equal(s$analyses[[1]]$startDay, -10)
  expect_equal(s$analyses[[1]]$endDay, -1)
  expect_equal(omop_fe_covariate(s, 102, 201820)$name, "fe_201820102")
  expect_error(omop_feature_settings(list(sql = "SELECT person_id FROM person")), "Unknown")
  expect_error(omop_feature_settings(list(analyses = list(list(analysisId = 1,
    sqlFileName = "../../private.sql", parameters = list(domainTable = "person"))))), "pinned")
  t <- omop_feature_settings(list(temporal = TRUE, ConditionOccurrence = TRUE,
    temporalStartDays = c(-10, -5), temporalEndDays = c(-6, -1)))
  expect_equal(t$timeRef, data.frame(timeId = 1:2, startDay = c(-10, -5), endDay = c(-6, -1)))
  tv <- omop_fe_covariate(t, t$analyses[[1]]$analysisId, 201820, time_id = 2)
  ref <- omop_fe_references(list(omop_fe_covariate(s, 102, 201820), tv))
  expect_equal(nrow(ref$covariateRef), 2)
  expect_equal(ref$covariateRef$conceptId, c(201820, 201820))
  numeric <- omop_feature_settings(list(MeasurementValueLongTerm = TRUE))
  u <- omop_fe_covariate(numeric, 706, 3004249, unit_concept_id = 8876)
  expect_equal(omop_fe_references(u)$covariateRef$unitConceptId, 8876)
  expect_error(omop_fe_references(list(u,
    omop_fe_covariate(numeric, 706, 3004249, unit_concept_id = 9876))), "colliding")
  coded <- omop_feature_settings(list(MeasurementValueAsConceptLongTerm = TRUE))
  aid <- coded$analyses[[1]]$analysisId
  pair <- omop_fe_covariate(coded, aid, 732540, value_as_concept_id = 1)
  expect_equal(omop_fe_references(pair)$covariateRef$valueAsConceptId, 1)
  expect_error(omop_fe_references(list(pair,
    omop_fe_covariate(coded, aid, 1, value_as_concept_id = 1))), "colliding")
  v <- omop_fe_covariate(s, 102, 201820)
  declaration <- .codebookInterop(list(stable_key = v$name, semantic_type = "value"),
    list(variables = stats::setNames(list(list(derived = v$derived)), v$name), outputs = list(x = list())),
    "x", "x", list(), list())
  step <- Filter(function(x) x$id == "FeatureExtraction", declaration$method$steps)[[1L]]
  expect_equal(step$declaration$covariateRef$covariateId, 201820102)
  expect_identical(step$version, "3.14.0")
})

.interop_fe_site <- function(env = parent.frame()) {
  for (p in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(p)
  builders <- new.env()
  sys.source(test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(.local_envir = env); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file", DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_KEY = "",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false"), .local_envir = env)
  db <- file.path(root, "fe.sqlite")
  conn <- builders$create_test_omop_db(db, n_persons = 6L)
  DBI::dbExecute(conn, "DELETE FROM visit_occurrence")
  DBI::dbWriteTable(conn, "visit_occurrence", data.frame(visit_occurrence_id = 1:6,
    person_id = 1:6, visit_concept_id = 9201L, visit_start_date = "2020-01-01",
    visit_end_date = "2020-01-30", visit_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(conn, "DELETE FROM condition_occurrence")
  DBI::dbWriteTable(conn, "condition_occurrence", data.frame(condition_occurrence_id = 1:6,
    person_id = 1:6, condition_concept_id = 201820L,
    condition_start_date = rep(c("2019-12-01", "2019-12-20"), each = 3),
    condition_end_date = rep(c("2019-12-01", "2019-12-20"), each = 3),
    condition_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(conn, "DELETE FROM measurement")
  DBI::dbWriteTable(conn, "measurement", data.frame(measurement_id = 1:12,
    person_id = rep(1:6, each = 2), measurement_concept_id = 3004249L,
    measurement_date = "2019-12-31", measurement_type_concept_id = 0L,
    value_as_number = rep(c(120, 110), 6), unit_concept_id = 8876L), append = TRUE)
  DBI::dbDisconnect(conn)
  resource <- resourcer::newResource("fe", paste0("omop+dbi:sqlite://", db), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "3"; config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "40"; config$Options[["nfilter.levels.density"]] <- "1"
  server <- DSLite::newDSLiteServer(resources = list(fe = resource), config = config)
  key <- "interop_fe_micro_site"; assign(key, server, globalenv())
  withr::defer(rm(list = key, envir = globalenv()), envir = env)
  builder <- DSI::newDSLoginBuilder(); builder$append(server = "site", url = key, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(builder$build())
  withr::defer(DSI::datashield.logout(conns), envir = env)
  ds.omop.connect("fe", symbol = "fe", datasources = conns)
  withr::defer(ds.omop.disconnect("fe", conns = conns), envir = env)
  list(server = server, conns = conns)
}

test_that("FE covariates execute only as private indexed variables", {
  ctx <- .interop_fe_site()
  s <- omop_feature_settings(list(ConditionOccurrenceLongTerm = TRUE,
    MeasurementValueLongTerm = TRUE, DemographicsAge = TRUE, longTermStartDays = -20))
  vars <- list(omop_fe_covariate(s, 102, 201820), omop_fe_covariate(s, 706, 3004249,
    unit_concept_id = 8876), omop_fe_covariate(s, 2))
  temporal <- omop_feature_settings(list(temporal = TRUE, ConditionOccurrence = TRUE,
    temporalStartDays = c(-40, -20), temporalEndDays = c(-21, -1)))
  sequence <- omop_feature_settings(list(temporalSequence = TRUE, ConditionOccurrence = TRUE,
    timePart = "month", timeInterval = 1, sequenceStartDay = -40, sequenceEndDay = -1))
  vars <- c(vars, list(omop_fe_covariate(temporal, 101, 201820, time_id = 1),
    omop_fe_covariate(temporal, 101, 201820, time_id = 2),
    omop_fe_covariate(sequence, 101, 201820, time_id = 1)))
  # Names may be changed without changing the source identity or settings.
  vars[[6]]$name <- "sequence_month1"
  recipe <- omop_recipe(variables = vars,
    populations = omop_population("p", index = omop_index(omop_event("visit_occurrence", 9201))),
    outputs = omop_output("x", rows = "p", format = "wide",
      columns = vapply(vars, `[[`, "", "name"), grain = "episode"))
  recipe_execute(recipe, out = c(x = "FePrivate"), symbol = "fe", datasources = ctx$conns)
  # Fixture inspection only; no analyst-facing data-returning method is added.
  frame <- ctx$server$getSessionData(ctx$server$getSessionIds()[[1L]], "FePrivate")
  expect_equal(sort(frame$fe_201820102), rep(c(0L, 1L), each = 3))
  expect_equal(frame$fe_3004249876706, rep(110, 6))
  expect_equal(sort(frame$fe_201820101_t1), rep(c(0L, 1L), each = 3))
  expect_equal(frame$fe_201820101_t1 + frame$fe_201820101_t2, rep(1L, 6))
  expect_equal(frame$sequence_month1, rep(1L, 6))
  expect_true(all(frame$fe_1002 > 0))
  expect_equal(nrow(frame), 6)
  recipe$populations$p$filters <- list(omop_person(omop_where(year_of_birth == 1962L)))
  expect_error(recipe_execute(recipe, out = c(x = "FeSmall"), symbol = "fe", datasources = ctx$conns),
    "insufficient|refused")
  expect_false("FeSmall" %in% ctx$server$symbols(ctx$server$getSessionIds()[[1L]]))
})
