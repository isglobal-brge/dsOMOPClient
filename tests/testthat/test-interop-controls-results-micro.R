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
  # Distinct concept/cohort definitions own independent sticky noise, even
  # when their exact outcome rows coincide. Small protected estimates may be
  # unavailable, and their uncertainty must remain unavailable with them.
  estimates <- x$per_site$site
  expect_identical(is.na(estimates$log_rr), is.na(estimates$se_log_rr))
  expect_true(all(is.finite(estimates$log_rr) | is.na(estimates$log_rr)))
  expect_true(all(is.finite(estimates$se_log_rr) & estimates$se_log_rr > 0 |
    is.na(estimates$se_log_rr)))
  expect_true(length(x$meta$protection) == 2)
  expect_identical(names(x$meta$protection), c("20", "21"))
  expect_output(print(x), "Protection for outcome 20:")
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

test_that("negative-control printing keeps outcomes and servers distinct with missing estimates", {
  controls <- list(omop_negative_control(20, cohort_id = 9L),
    omop_negative_control(21, cohort_id = 10L))
  estimate <- data.frame(arm = c("target", "comparator"),
    log_estimate = rep(.1, 2), se_log_estimate = rep(.2, 2))
  hidden <- estimate
  hidden$log_estimate[] <- hidden$se_log_estimate[] <- NA_real_
  calls <- 0L
  testthat::local_mocked_bindings(ds.omop.analysis.run = function(...) {
    calls <<- calls + 1L
    dsomop_result(per_site = list(site_a = if (calls == 1L) estimate else hidden,
      site_b = if (calls == 1L) data.frame() else estimate),
      meta = list(protection = list(site_a = list(protection = "realised_sticky",
        noise_reference_epsilon = .1), site_b = if (calls == 1L) NULL else
        list(protection = "standard"))))
  }, .package = "dsOMOPClient")
  x <- ds.omop.negative_controls(controls, 1L, 2L)
  expect_identical(names(x$meta$protection), c("20", "21"))
  expect_identical(names(x$meta$protection[[1L]]), c("site_a", "site_b"))
  expect_equal(x$per_site$site_a$log_rr, c(.1, NA_real_))
  expect_equal(x$per_site$site_b$log_rr, c(NA_real_, .1))
  out <- capture.output(print(x))
  expect_true(any(grepl("Servers: site_a, site_b", out, fixed = TRUE)))
  expect_true(all(paste0("Protection for outcome ", c(20, 21), ":") %in% out))
  expect_true(any(grepl("site_b: not reported", out, fixed = TRUE)))
  expect_false(any(grepl("Servers: 20|Servers: 21", out)))
  expect_null(x$pooled)
})

test_that("unnamed legacy negative-control protection also prints without treating controls as sites", {
  x <- dsomop_result(per_site = list(site = data.frame(outcome_id = 20L, log_rr = .1)),
    meta = list(protection = list(list(site = list(protection = "realised_sticky",
      noise_reference_epsilon = .1)))))
  out <- capture.output(print(x))
  expect_true("Servers: site" %in% out)
  expect_true("Protection for control 1:" %in% out)
  expect_true(any(grepl("all servers: heuristic", out, fixed = TRUE)))
})
