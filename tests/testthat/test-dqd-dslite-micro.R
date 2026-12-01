# One tiny site per new protection family; no federation or full-suite run.
test_that("DQD counts and decisions cross the existing protected DSLite route", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
                       DSOMOP_PSEUDONYM_PROVIDER = "file"))
  withr::local_options(list(dsstaging.base_dir = root))
  path <- file.path(root, "catalogue.sqlite")
  db <- builders$create_test_omop_db(path, n_persons = 40)
  DBI::dbExecute(db, "DELETE FROM measurement")
  DBI::dbExecute(db, "INSERT INTO measurement (measurement_id, person_id, measurement_concept_id, measurement_date, unit_concept_id, value_as_number, range_low, range_high) SELECT person_id, person_id, 3004410, '2021-01-01', 8554, 7, 4, 6 FROM person")
  DBI::dbExecute(db, "UPDATE person SET gender_concept_id = NULL WHERE person_id <= 12")
  DBI::dbDisconnect(db)
  resource <- resourcer::newResource(name = "catmicro",
    url = paste0("omop+dbi:sqlite://", path), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "5"
  config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "100"
  server <- DSLite::newDSLiteServer(resources = list(catmicro = resource), config = config)
  assign("catalogue_micro_server", server, globalenv())
  withr::defer(rm("catalogue_micro_server", envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "micro", url = "catalogue_micro_server", driver = "DSLiteDriver")
  connections <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(connections))
  ds.omop.connect("catmicro", symbol = "catmicro", conns = connections)
  withr::defer(ds.omop.disconnect("catmicro", conns = connections))
  run <- function(name) ds.omop.analysis.run(name, type = "split", symbol = "catmicro", conns = connections)

  a <- suppressWarnings(ds.omop.dqd(check_id = "field_isrequired_person_gender_concept_id",
    symbol = "catmicro", conns = connections)$per_site[[1L]])
  expect_equal(a$status, "released")
  expect_equal(a$violated, 10)
  expect_equal(a$denominator, 35)
  expect_equal(a$decision, "fail")
  expect_true(a$percent_low <= 30 && a$percent_high >= 30)
  b <- ds.omop.dqd(check_id = "field_isrequired_person_gender_concept_id",
    symbol = "catmicro", conns = connections)$per_site[[1L]]
  expect_identical(a, b)
  expect_false(any(grepl("person_id|source_value|violation_persons|supported", names(a))))
  structural <- ds.omop.dqd(check_id = "table_cdmtable_person",
    symbol = "catmicro", conns = connections)$per_site[[1L]]
  expect_equal(structural$status, "structural")
  expect_equal(structural$decision, "pass")
  expect_true(is.na(structural$violated))
})
