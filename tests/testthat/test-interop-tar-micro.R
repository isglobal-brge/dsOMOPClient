test_that("CohortMethod offsets, inclusive maximum and prior boundaries round trip", {
  settings <- list(removeSubjectsWithPriorOutcome = TRUE, priorOutcomeLookback = 30L,
    minDaysAtRisk = 4L, maxDaysAtRisk = 30L, riskWindowStart = 2L,
    startAnchor = "cohort end", riskWindowEnd = 90L, endAnchor = "cohort start",
    censorAtNewRiskWindow = TRUE)
  x <- omop_import_time_at_risk(settings, "CohortMethod")
  expect_identical(x$window$start, omop_bound("index_end", 2))
  expect_identical(x$window$end, omop_bound("index", 90))
  expect_identical(x$max_days, 31L)
  expect_identical(x$min_days, 4L)
  expect_identical(x$prior_outcome$window$start, omop_bound("index", -29))
  expect_identical(x$prior_outcome$window$end, omop_bound("index_end", 1))
  expect_identical(x$next_window, "start_offset")
  expect_identical(omop_export_time_at_risk(x, "CohortMethod"), settings)
  json <- omop_export_time_at_risk(x, "CohortMethod", json = TRUE)
  expect_equal(omop_import_time_at_risk(json, "CohortMethod"), x)
  expect_error(omop_import_time_at_risk('{"riskWindowStart":0,"riskWindowStart":1}', "CohortMethod"), "duplicate")
  expect_error(omop_import_time_at_risk(list(riskWindowStart = 0.5), "CohortMethod"), "exact integer")
  expect_error(omop_import_time_at_risk(list(unknown = 1), "CohortMethod"), "Unsupported")
  expect_error(omop_import_time_at_risk(list(startAnchor = "observation end"), "CohortMethod"), "anchor")
  settings$removeSubjectsWithPriorOutcome <- FALSE
  expect_error(omop_import_time_at_risk(list(maxDaysAtRisk = NULL), "CohortMethod"), "exact integer")
  expect_identical(omop_export_time_at_risk(omop_import_time_at_risk(settings, "CohortMethod"),
    "CohortMethod"), settings)
})

test_that("IncidencePrevalence target denominators retain inclusive censoring", {
  x <- omop_import_time_at_risk(list(c(0, 30), c(31, Inf)), "IncidencePrevalence")
  expect_identical(x[[1]]$window, omop_window(0, 30))
  expect_identical(x[[2]]$window, omop_window(31, NULL))
  expect_identical(x[[1]]$censor, list("observation_end", "index_end"))
  expect_identical(x[[1]]$min_days, 1L)
  expect_equal(omop_export_time_at_risk(x, "IncidencePrevalence"), list(c(0, 30), c(31, Inf)))
  expect_equal(omop_import_time_at_risk(omop_export_time_at_risk(x, "IncidencePrevalence", TRUE),
    "IncidencePrevalence"), x)
  expect_error(omop_import_time_at_risk(c(-1, 30), "IncidencePrevalence"), "exact integer")
  expect_error(omop_import_time_at_risk(c(31, 30), "IncidencePrevalence"), "exact integer")
  expect_error(omop_export_time_at_risk(x[[1]], "CohortMethod"), "no exact")
  native <- omop_time_at_risk(omop_window(omop_bound("index_end", 0), omop_bound("index", 40)),
    max_days = 7L, min_days = 3L)
  back <- omop_import_time_at_risk(omop_export_time_at_risk(native, "CohortMethod"), "CohortMethod")
  expect_equal(unclass(back), unclass(native), ignore_attr = TRUE)
})

test_that("private risk arithmetic keeps upstream ordering and disabled minima", {
  skip_if_not_installed("dsOMOP")
  apply <- getFromNamespace(".survivalApplyRiskControls", "dsOMOP")
  roster <- data.frame(person_id = c(1, 1, 2), cohort_start_date = as.Date(c("2020-01-01", "2020-01-11", "2020-01-01")))
  entry <- roster$cohort_start_date
  exit <- as.Date(rep("2020-01-30", 3))
  x <- apply(entry, exit, rep(TRUE, 3), roster,
    list(min_days_at_risk = 15L, next_risk_window = "start_offset"))
  expect_identical(x$eligible, c(FALSE, TRUE, TRUE))
  expect_equal(x$exit, as.Date(c("2020-01-10", "2020-01-30", "2020-01-30")))
  x <- apply(entry, exit, c(TRUE, FALSE, TRUE), roster,
    list(min_days_at_risk = 15L, next_risk_window = "start_offset"))
  expect_identical(x$eligible, c(TRUE, FALSE, TRUE))
  x <- apply(entry, exit, rep(TRUE, 3), roster, list(max_days_at_risk = 7L))
  expect_equal(as.numeric(x$exit - entry) + 1, rep(7, 3))
  x <- apply(entry, entry - 2, rep(TRUE, 3), roster, list(min_days_at_risk = 0L))
  expect_true(all(x$eligible))
})

.interop_tar_site <- function(env = parent.frame()) {
  for (p in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(p)
  builders <- new.env()
  sys.source(test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(.local_envir = env); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file", DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_KEY = "",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false"), .local_envir = env)
  db <- file.path(root, "tar.sqlite")
  conn <- builders$create_test_omop_db(db, n_persons = 6L)
  DBI::dbExecute(conn, "DELETE FROM visit_occurrence")
  DBI::dbExecute(conn, "UPDATE observation_period SET observation_period_start_date = '2019-01-01', observation_period_end_date = '2020-12-31'")
  DBI::dbWriteTable(conn, "visit_occurrence", data.frame(visit_occurrence_id = 1:12,
    person_id = rep(1:6, each = 2), visit_concept_id = 9201L,
    visit_start_date = rep(c("2020-01-01", "2020-01-11"), 6),
    visit_end_date = "2020-01-30", visit_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(conn, "DELETE FROM condition_occurrence")
  DBI::dbWriteTable(conn, "condition_occurrence", data.frame(condition_occurrence_id = 1:6,
    person_id = 1:6, condition_concept_id = 320128L,
    condition_start_date = c(rep("2020-01-02", 3), rep("2020-01-18", 3)),
    condition_end_date = c(rep("2020-01-02", 3), rep("2020-01-18", 3)),
    condition_type_concept_id = 0L), append = TRUE)
  DBI::dbDisconnect(conn)
  resource <- resourcer::newResource("tar", paste0("omop+dbi:sqlite://", db), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "3"; config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "40"; config$Options[["nfilter.levels.density"]] <- "1"
  server <- DSLite::newDSLiteServer(resources = list(tar = resource), config = config)
  key <- "interop_tar_micro_site"; assign(key, server, globalenv())
  withr::defer(rm(list = key, envir = globalenv()), envir = env)
  builder <- DSI::newDSLoginBuilder(); builder$append(server = "site", url = key, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(builder$build())
  withr::defer(DSI::datashield.logout(conns), envir = env)
  ds.omop.connect("tar", symbol = "tar", datasources = conns)
  withr::defer(ds.omop.disconnect("tar", conns = conns), envir = env)
  list(server = server, conns = conns)
}

test_that("DSLite executes imported minima maxima prior exclusions and next windows privately", {
  ctx <- .interop_tar_site()
  cm <- function(minimum, maximum) omop_import_time_at_risk(list(minDaysAtRisk = minimum,
    maxDaysAtRisk = maximum, censorAtNewRiskWindow = TRUE), "CohortMethod")
  outcome <- list(event = omop_event("condition_occurrence", 320128L))
  specs <- list(capped = cm(5L, 6L), nextwindow = cm(5L, 99L), minimum = cm(15L, 99L),
    incidence = omop_import_time_at_risk(c(1, 40), "IncidencePrevalence"))
  outputs <- lapply(names(specs), function(n) omop_output(n, rows = "pop", format = "survival",
    options = omop_time_at_risk_options(specs[[n]], outcome)))
  outputs <- c(outputs, list(omop_output("native", rows = "pop", format = "survival",
    options = list(outcomes = outcome, tar = omop_window(0, omop_bound("index_end", 0)),
      censor = list("observation_end")))))
  recipe <- omop_recipe(populations = list(omop_population("pop", index = omop_index(
    omop_event("visit_occurrence", 9201L), select = "all", end = omop_end("event_end")))), outputs = outputs)
  recipe_execute(recipe, out = c(capped = "TarCap", nextwindow = "TarNext", minimum = "TarMin", incidence = "TarIp", native = "TarNative"),
    symbol = "tar", datasources = ctx$conns)
  # Test oracle only: the analyst API returns private symbols, never these rows.
  frame <- function(n) ctx$server$getSessionData(ctx$server$getSessionIds()[[1L]], n)
  cap <- frame("TarCap"); nextwin <- frame("TarNext"); min <- frame("TarMin"); ip <- frame("TarIp")
  expect_equal(nrow(cap), 9L)
  expect_equal(cap$time_at_risk, rep(7L, 9L))
  expect_equal(sort(cap$follow_up_days), c(rep(2L, 3), rep(7L, 6)))
  expect_equal(sort(nextwin$time_at_risk), rep(c(10L, 20L, 30L), each = 3))
  expect_equal(sort(nextwin$follow_up_days), rep(c(2L, 8L, 10L), each = 3))
  expect_equal(nrow(min), 6L)
  expect_equal(sort(min$follow_up_days), rep(c(2L, 8L), each = 3))
  expect_equal(sort(ip$time_at_risk), rep(c(19L, 29L), each = 6))
  expect_equal(sort(ip$follow_up_days), rep(c(1L, 7L, 17L, 19L), each = 3))
  native <- frame("TarNative")
  expect_false("time_at_risk" %in% names(native))
  expect_equal(sort(native$follow_up_days), rep(c(1L, 7L, 17L, 19L), each = 3))
  recipe$populations$pop$filters <- list(omop_person(omop_where(year_of_birth == 1962L)))
  expect_error(recipe_execute(recipe, out = c(capped = "TarTooSmall"), symbol = "tar", datasources = ctx$conns),
    "insufficient|refused")
  expect_false("TarTooSmall" %in% ctx$server$symbols(ctx$server$getSessionIds()[[1L]]))
})
