test_that("public treatment pathways refuse every one-person date probe uniformly", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(testthat::test_path("..", "fixtures", "create_test_db.R"), builders)
  base <- withr::local_tempdir(); Sys.chmod(base, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = base, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_PROVIDER = "file",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false", DSOMOP_PSEUDONYM_KEY = ""))
  withr::local_options(list(dsstaging.base_dir = base))
  path <- file.path(base, "site.sqlite")
  db <- builders$create_test_omop_db(path, n_persons = 20)
  DBI::dbExecute(db, "ALTER TABLE drug_exposure ADD COLUMN days_supply INTEGER")
  DBI::dbExecute(db, "ALTER TABLE drug_exposure ADD COLUMN route_concept_id INTEGER")
  DBI::dbWriteTable(db, "concept_ancestor", data.frame(ancestor_concept_id = c(1124300L, 1154029L),
    descendant_concept_id = c(1124300L, 1154029L), min_levels_of_separation = 0L,
    max_levels_of_separation = 0L), append = TRUE)
  DBI::dbDisconnect(db)
  resource <- resourcer::newResource("omop", paste0("omop+dbi:sqlite://", path), format = "omop.dbi.db")
  server <- DSLite::newDSLiteServer(resources = list(omop = resource),
    config = DSLite::defaultDSConfiguration(include = "dsOMOP"))
  assign("final_pathways_site", server, globalenv())
  withr::defer(rm("final_pathways_site", envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "site", url = "final_pathways_site", driver = "DSLiteDriver")
  conns <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(conns))
  ds.omop.connect(resource = "omop", conns = conns)
  withr::defer(ds.omop.disconnect(conns = conns))
  first <- TRUE
  for (day in c("2018-07-14", "2018-07-15", "2024-12-31", "2025-01-01")) {
    for (width in c(0, 60)) {
      request <- function() ds.omop.treatment_pathways(start_date = day,
        end_date = as.character(as.Date(day) + width), cohort = 30L, conns = conns)
      if (first) {
        expect_warning(probe <- request(), "some entries depend on resources not present")
        first <- FALSE
      } else probe <- request()
      expect_s3_class(probe$per_site[[1L]], "data.frame")
      expect_equal(nrow(probe$per_site[[1L]]), 0L)
    }
  }
  # With sufficient scope, an empty window is a valid protected answer.
  empty <- ds.omop.treatment_pathways(start_date = "2030-01-01", end_date = "2030-03-31", conns = conns)
  expect_s3_class(empty$per_site[[1L]], "data.frame")
  expect_equal(nrow(empty$per_site[[1L]]), 0L)
})
