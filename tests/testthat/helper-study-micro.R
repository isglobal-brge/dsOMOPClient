.study_micro_site <- function(env = parent.frame()) {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) testthat::skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(testthat::test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(.local_envir = env); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file", DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_KEY = "",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false"), .local_envir = env)
  db <- file.path(root, "study.sqlite")
  conn <- builders$create_test_omop_db(db, n_persons = 6L)
  DBI::dbExecute(conn, "DELETE FROM visit_occurrence")
  DBI::dbWriteTable(conn, "visit_occurrence", data.frame(visit_occurrence_id = 1:6,
    person_id = 1:6, visit_concept_id = 9201L, visit_start_date = "2020-01-10",
    visit_end_date = "2020-12-31", visit_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(conn, "DELETE FROM measurement")
  DBI::dbWriteTable(conn, "measurement", data.frame(measurement_id = 1:24, person_id = rep(1:6, 4),
    measurement_concept_id = 3000963L, measurement_date = rep(c("2020-01-01", "2020-01-09", "2020-01-11", "2020-02-01"), each = 6),
    measurement_type_concept_id = 0L, unit_concept_id = 8713L,
    value_as_number = c(rep(999, 6), c(10, 0, NA, -4, 8, 10), c(15, 2, 4, -2, NA, 5), rep(888, 6))), append = TRUE)
  DBI::dbDisconnect(conn)
  resource <- resourcer::newResource("study", paste0("omop+dbi:sqlite://", db), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "3"; config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "40"; config$Options[["nfilter.levels.density"]] <- "1"
  server <- DSLite::newDSLiteServer(resources = list(study = resource), config = config)
  key <- "study_micro_site"; assign(key, server, globalenv())
  withr::defer(rm(list = key, envir = globalenv()), envir = env)
  builder <- DSI::newDSLoginBuilder(); builder$append(server = "site", url = key, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(builder$build())
  withr::defer(DSI::datashield.logout(conns), envir = env)
  ds.omop.connect("study", symbol = "study", datasources = conns)
  withr::defer(ds.omop.disconnect("study", conns = conns), envir = env)
  list(server = server, conns = conns, db = db)
}

.study_change_example <- function() recipe_study_change(
  omop_event("visit_occurrence", 9201L),
  omop_event("measurement", 3000963L, unit = omop_unit(8713L)))
