# Round-3 p21, through the real public client and default DSLite method list.
test_that("R3-1 p21: composed attrition bounds reveal only a calendar month", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(testthat::test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  base <- withr::local_tempdir(); Sys.chmod(base, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = base, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_PROVIDER = "file",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false", DSOMOP_PSEUDONYM_KEY = ""))
  withr::local_options(list(dsstaging.base_dir = base))
  path <- file.path(base, "site.sqlite")
  db <- builders$create_test_omop_db(path, n_persons = 20)
  DBI::dbWriteTable(db, "concept_ancestor", data.frame(ancestor_concept_id = 3004410L,
    descendant_concept_id = 3004410L, min_levels_of_separation = 0L,
    max_levels_of_separation = 0L), append = TRUE)
  DBI::dbExecute(db, "DELETE FROM measurement")
  DBI::dbWriteTable(db, "measurement", data.frame(measurement_id = 1:3, person_id = 1:3,
    measurement_concept_id = 3004410L, measurement_date = c("2020-03-11", "2020-05-20", "2020-08-08"),
    measurement_type_concept_id = 44818702L, value_as_number = c(5.1, 6.2, 7.3)), append = TRUE)
  DBI::dbDisconnect(db)
  resource <- resourcer::newResource("omop", paste0("omop+dbi:sqlite://", path), format = "omop.dbi.db")
  server <- DSLite::newDSLiteServer(resources = list(omop = resource),
    config = DSLite::defaultDSConfiguration(include = "dsOMOP"))
  assign("final_review3_site", server, globalenv())
  withr::defer(rm("final_review3_site", envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "site", url = "final_review3_site", driver = "DSLiteDriver")
  conns <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(conns))
  ds.omop.connect(resource = "omop", conns = conns)
  withr::defer(ds.omop.disconnect(conns = conns))
  bound <- function(day) {
    day <- as.Date(day)
    grid <- dsOMOP:::.dsomopReleaseSignedDayGrid()
    offsets <- grid[format(day - grid, "%d") == "01"]
    offset <- offsets[which.min(abs(offsets))]
    list(anchor = list(date = format(day - offset)), offset = as.integer(offset))
  }
  run <- function(day) ds.omop.analysis.run("dsomop:derived.attrition", params = list(
    attrition_spec = list(kind = "recipe", population = "p", plan = list(version = 2L,
      meta = list(language_version = "2.0", semantic_version = "2.0.0", generated_by = "review3-test"),
      events = list(m = list(table = "measurement", concept_set = list(concepts = list(3004410L)))),
      populations = list(p = list(kind = "criteria", where = list(has = list(source = list(event = "m"),
        window = list(start = bound("2000-01-01"), end = bound(day)))))),
      outputs = list(o_p = list(rows = "p", format = "wide"))))), datasources = conns)$per_site[[1L]]
  a <- run("2020-08-07"); b <- run("2020-08-08")
  expect_identical(a$status, b$status)
  expect_identical(a$person_count, b$person_count)
  expect_identical(tail(a$status, 1L), "released")
  lo <- as.Date("2020-01-01"); hi <- as.Date("2020-12-31")
  while (as.numeric(hi - lo) > 1) {
    mid <- lo + floor(as.numeric(hi - lo) / 2)
    if (identical(tail(run(format(mid))$status, 1L), "released")) hi <- mid else lo <- mid
  }
  expect_identical(format(hi), "2020-08-01")
})
