test_that("calibration input declarations keep study identities and missing estimates", {
  a <- omop_negative_control(20, omop_concept_set(201820, descendants = TRUE,
    exclude = omop_concept_set(201826, descendants = FALSE)))
  expect_false(a$outcome_definition$exclude_descendants)
  expect_error(omop_negative_control(20), "exactly one")
  expect_error(omop_negative_control(20, 1, 2), "exactly one")
  expect_error(.interop_controls(list(a, a)), "unique")
  x <- data.frame(database_id = c("a", "b"), analysis_id = 1L, target_id = 2L,
    comparator_id = 3L, outcome_id = 20L, log_rr = c(.1, NA_real_), se_log_rr = c(.2, NA_real_))
  out <- omop_calibration_inputs(dsomop_result(list(site = x)), a)$site
  expect_identical(out$database_id, c("a", "b"))
  expect_true(is.na(out$log_rr[2]))
  expect_equal(out$true_log_rr, c(0, 0))
  expect_error(omop_calibration_inputs(dsomop_result(list(site = rbind(x, x))), a), "unique")
})

test_that("DSLite releases negative controls and physical CM identities through existing methods", {
  for (p in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(p)
  builders <- new.env()
  sys.source(test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  root <- withr::local_tempdir(); Sys.chmod(root, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file", DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_KEY = ""))
  withr::local_options(list(dsomop.dp.noise_root = paste(rep("5a", 32), collapse = "")))
  db <- file.path(root, "nc.sqlite"); conn <- builders$create_test_omop_db(db, n_persons = 80L)
  DBI::dbExecute(conn, "DELETE FROM cohort")
  DBI::dbExecute(conn, "DELETE FROM condition_occurrence")
  DBI::dbExecute(conn, "UPDATE observation_period SET observation_period_start_date = '2019-01-01', observation_period_end_date = '2021-01-01'")
  DBI::dbWriteTable(conn, "cohort", data.frame(cohort_definition_id = rep(c(1L, 2L), each = 40),
    subject_id = 1:80, cohort_start_date = "2020-01-01", cohort_end_date = "2020-02-01"), append = TRUE)
  people <- c(1:10, 41:50)
  DBI::dbWriteTable(conn, "cohort", data.frame(cohort_definition_id = 9L, subject_id = people,
    cohort_start_date = "2020-01-15", cohort_end_date = "2020-01-15"), append = TRUE)
  DBI::dbWriteTable(conn, "condition_occurrence", data.frame(condition_occurrence_id = 1:20,
    person_id = people, condition_concept_id = 201820L, condition_start_date = "2020-01-15",
    condition_end_date = "2020-01-15", condition_type_concept_id = 0L), append = TRUE)
  DBI::dbWriteTable(conn, "cm_result", data.frame(database_id = "source-a", analysis_id = 1L,
    target_comparator_id = 5L, outcome_id = 20L, target_subjects = 40L, comparator_subjects = 40L,
    target_outcomes = 10L, comparator_outcomes = 10L, log_rr = .1, se_log_rr = .2), overwrite = TRUE)
  DBI::dbWriteTable(conn, "cm_target_comparator", data.frame(target_comparator_id = 5L, target_id = 1L,
    comparator_id = 2L))
  DBI::dbWriteTable(conn, "target_counts", data.frame(characterization_target_id = 1L,
    setting_id = "settings-a", database_id = "source-a", n_events = 80L, n_people = 40L))
  DBI::dbDisconnect(conn)
  resource <- resourcer::newResource("nc", paste0("omop+dbi:sqlite://", db), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "3"; config$Options[["nfilter.tab"]] <- "3"
  server <- DSLite::newDSLiteServer(resources = list(nc = resource), config = config)
  key <- "interop_controls_micro_site"; assign(key, server, globalenv())
  withr::defer(rm(list = key, envir = globalenv()))
  builder <- DSI::newDSLoginBuilder(); builder$append(server = "site", url = key, driver = "DSLiteDriver")
  conns <- DSI::datashield.login(builder$build()); withr::defer(DSI::datashield.logout(conns))
  ds.omop.connect("nc", symbol = "nc", datasources = conns)
  withr::defer(ds.omop.disconnect("nc", datasources = conns))
  controls <- list(omop_negative_control(20, concepts = 201820L, descendants = FALSE),
    omop_negative_control(21, cohort_id = 9L))
  x <- ds.omop.negative_controls(controls, 1L, 2L, params = list(model_type = "poisson"),
    symbol = "nc", datasources = conns)
  expect_equal(x$per_site$site$outcome_id, c(20L, 21L))
  expect_equal(x$per_site$site$log_rr[1], x$per_site$site$log_rr[2])
  expect_equal(x$per_site$site$se_log_rr[1], x$per_site$site$se_log_rr[2])
  expect_true(length(x$meta$protection) == 2)
  expect_null(x$pooled)
  physical <- ds.omop.ohdsi.results("cm_result", symbol = "nc", datasources = conns)
  selected <- omop_calibration_inputs(physical, controls)$site
  expect_equal(selected$target_id, 1L)
  expect_identical(selected$database_id, "source-a")
  expect_equal(selected$log_rr, .1)
  counts <- ds.omop.analysis.run("hades.characterization.target_counts", type = "split",
    symbol = "nc", datasources = conns)$per_site$site
  expect_identical(counts$setting_id, "settings-a")
  expect_identical(counts$database_id, "source-a")
})
