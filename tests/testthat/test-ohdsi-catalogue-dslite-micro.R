# One tiny site exercises each admitted OHDSI summary surface.
test_that("all OHDSI surfaces return nfilter-gated results through DSLite", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(test_path("..", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
                       DSOMOP_PSEUDONYM_PROVIDER = "file"))
  withr::local_options(list(dsstaging.base_dir = root))
  path <- file.path(root, "catalogue.sqlite")
  db <- builders$create_test_omop_db(path, n_persons = 40)
  DBI::dbExecute(db, "DELETE FROM measurement")
  DBI::dbExecute(db, "INSERT INTO measurement (measurement_id, person_id, measurement_concept_id, measurement_date, unit_concept_id, value_as_number, range_low, range_high) SELECT person_id, person_id, 3004410, '2021-01-01', 8554, 7, 4, 6 FROM person")
  # A high record total cannot stand in for two people.
  DBI::dbWriteTable(db, "target_counts", data.frame(characterization_target_id = 1:2,
    setting_id = 1L, n_events = c(1000L, 50L), n_people = c(2L, 40L)), overwrite = TRUE)
  DBI::dbExecute(db, "CREATE TABLE location (location_id INTEGER, zip TEXT)")
  DBI::dbExecute(db, "INSERT INTO location VALUES (1, '12345')")
  DBI::dbExecute(db, "ALTER TABLE person ADD COLUMN location_id INTEGER")
  DBI::dbExecute(db, "UPDATE person SET location_id = 1")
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

  expect_warning(first <- run("dsomop:achilles.1815"),
                 "some entries depend on resources not present")
  second <- run("dsomop:achilles.1815")
  expect_identical(first$per_site, second$per_site)
  expect_equal(first$per_site[[1L]]$avg_value, 7)
  expect_equal(first$per_site[[1L]]$stdev_value, 0)
  expect_false(any(grepl("person_id|min_value|max_value", names(first$per_site[[1L]]))))

  counts <- run("dsomop:hades.characterization.target_counts")$per_site[[1L]]
  expect_equal(nrow(counts), 0L)
  geo <- run("dsomop:achilles.1100")$per_site[[1L]]
  expect_identical(geo$stratum_1, "1")
  expect_false(any(grepl("12345", as.character(unlist(geo)))))
  # Precomputed Achilles, imported results and reviewed QueryLibrary all retain results.
  achilles <- ds.omop.achilles.results(1L, symbol = "catmicro", datasources = connections)
  expect_true(nrow(achilles$per_site[[1L]]) > 0)
  imported <- ds.omop.ohdsi.results("cohort_count", symbol = "catmicro", datasources = connections)
  expect_equal(nrow(imported$per_site[[1L]]), 0L)
  query <- ds.omop.analysis.run("person.gender_by_age_decade", type = "split",
    symbol = "catmicro", datasources = connections)
  expect_equal(nrow(query$per_site[[1L]]), 0L)
  # Prepare with the ordinary plan method, then exercise the typed release surface.
  recipe <- omop_recipe(variables = list(sex = omop_sex()),
    outputs = omop_output("people", format = "wide", grain = "person"))
  recipe_execute(recipe, out = c(people = "summary_people"), symbol = "catmicro",
                 datasources = connections)
  typed <- ds.omop.table.summary("summary_people", omop_summary("count"),
    datasources = connections, type = "split")
  expect_equal(typed$per_site[[1L]]$count, 40)

})
