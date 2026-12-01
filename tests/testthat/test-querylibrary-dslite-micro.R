# One tiny site exercises only the new QueryLibrary routes. Run this file alone.
test_that("QueryLibrary reference and bounded alternatives work through DSLite", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) {
    skip_if_not_installed(pkg)
  }
  fixture <- test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R")
  builders <- new.env()
  sys.source(fixture, builders)
  root <- withr::local_tempdir()
  Sys.chmod(root, "0700")
  withr::local_envvar(c(
    DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file"
  ))
  withr::local_options(list(dsstaging.base_dir = root))
  path <- file.path(root, "querylibrary.sqlite")
  con <- builders$create_test_omop_db(path, n_persons = 18)
  DBI::dbExecute(con, "UPDATE person SET gender_concept_id = CASE WHEN person_id = 1 THEN 8507 ELSE 8532 END")
  DBI::dbExecute(con, "CREATE TABLE care_site (care_site_id INTEGER, place_of_service_concept_id INTEGER)")
  DBI::dbExecute(con, "INSERT INTO care_site VALUES (1, 8507)")
  DBI::dbExecute(con, "ALTER TABLE person ADD COLUMN location_id INTEGER")
  DBI::dbExecute(con, "CREATE TABLE location (location_id INTEGER, zip TEXT)")
  DBI::dbExecute(con, "INSERT INTO location VALUES (1, '12345')")
  DBI::dbExecute(con, "UPDATE person SET location_id=1")
  DBI::dbExecute(con, "ALTER TABLE condition_occurrence ADD COLUMN stop_reason TEXT")
  DBI::dbExecute(con, "UPDATE condition_occurrence SET stop_reason=CASE WHEN person_id=1 THEN 'INVALID' ELSE 'uncontrolled-private-label' END")
  DBI::dbDisconnect(con)
  resource <- resourcer::newResource(
    name = "qlmicro", url = paste0("omop+dbi:sqlite://", path), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "5"
  config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "100"
  server <- DSLite::newDSLiteServer(resources = list(qlmicro = resource), config = config)
  assign("querylibrary_micro_server", server, globalenv())
  withr::defer(rm("querylibrary_micro_server", envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "micro", url = "querylibrary_micro_server", driver = "DSLiteDriver")
  connections <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(connections))
  ds.omop.connect("qlmicro", symbol = "qlmicro", conns = connections)
  withr::defer(ds.omop.disconnect("qlmicro", conns = connections))

  reference <- ds.omop.analysis.run("dsomop:querylibrary.G15", type = "split",
                                    symbol = "qlmicro", conns = connections)
  expect_true(is.data.frame(reference$per_site[[1L]]))
  expect_true("num_records" %in% names(reference$per_site[[1L]]))
  structural <- ds.omop.analysis.run("dsomop:querylibrary.CS01", type = "split",
                                     symbol = "qlmicro", conns = connections)
  expect_equal(nrow(structural$per_site[[1L]]), 0L)
  for (id in c("CO20", "PE08", "CO16", "OP02", "OP10")) {
    direct <- ds.omop.analysis.run(paste0("dsomop:querylibrary.", id),
      type = "split", symbol = "qlmicro", conns = connections)$per_site[[1L]]
    expect_true(is.data.frame(direct), info = id)
    expect_false(any(grepl("person_id|stop_reason|(^|_)zip$", names(direct))), info = id)
    expect_false(any(vapply(direct, function(x) any(as.character(x) %in%
      c("INVALID", "12345", "uncontrolled-private-label")), logical(1))), info = id)
  }

  recipe <- omop_recipe(
    variables = list(
      omop_variable("gender_concept_id", table = "person", column = "gender_concept_id"),
      omop_variable("value", table = "person", column = "month_of_birth")
    ), outputs = omop_output(name = "persons", type = "wide")
  )
  release <- function(spec) ds.omop.querylibrary.sticky.release(
    spec, type = "split", format = "raw", symbol = "qlmicro", datasources = connections)
  source_spec <- omop_querylibrary_sticky(
    "CO20", variable = "gender_concept_id", levels = c("8507", "8532", "8551"),
    max_contributions = 1L, order_by = "value", preparation = recipe)
  first <- release(source_spec)
  second <- release(source_spec)
  expect_equal(first$per_site, second$per_site)
  expect_false(any(grepl("person_id|stop_reason", names(first$per_site[[1L]]))))
  # Both known-empty and rare categories use the complete public domain.
  expect_match(paste(capture.output(str(first$per_site)), collapse = " "), "8551")
  for (spec in list(
    omop_querylibrary_sticky("PE08", variable = "value", breaks = seq(0, 1000, 100), preparation = recipe),
    omop_querylibrary_sticky("COC07", preparation = recipe),
    omop_querylibrary_sticky("CO16", variable = "value", breaks = c(0, 5, 10, 20), preparation = recipe)
  )) {
    result <- release(spec)
    expect_s3_class(result, "dsomop_result")
    expect_false(any(grepl("person_id", names(result$per_site[[1L]]))))
  }
})
