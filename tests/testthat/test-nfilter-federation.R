test_that("two and three DSLite centres preserve suppression and label partial pools", {
  for (p in c("DSLite", "DSI", "dsOMOP", "RSQLite", "resourcer")) skip_if_not_installed(p)
  root <- withr::local_tempdir(); Sys.chmod(root, '0700')
  withr::local_envvar(c(DSOMOP_STATE_DIR = root, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = '1'))
  withr::local_options(list(dsomop.state_dir = NULL, dsstaging.base_dir = root))
  login <- DSI::newDSLoginBuilder()
  objects <- character()
  for (site in c('A', 'B', 'C')) {
    h <- .federation_fixture()
    if (site == 'C') for (table in DBI::dbListTables(h$conn)) {
      for (key in intersect(c('person_id', 'subject_id'), DBI::dbListFields(h$conn, table)))
      DBI::dbExecute(h$conn, paste0('DELETE FROM ', DBI::dbQuoteIdentifier(h$conn, table), ' WHERE ', DBI::dbQuoteIdentifier(h$conn, key), ' > 2'))
    }
    if (site == 'B') {
      DBI::dbExecute(h$conn, 'UPDATE person SET gender_concept_id = NULL WHERE person_id <= 4')
      DBI::dbExecute(h$conn, 'UPDATE measurement SET value_as_number = 5')
    }
    if (site == 'C') DBI::dbExecute(h$conn, 'UPDATE person SET gender_concept_id = NULL WHERE person_id = 1')
    # Adherence summaries have known values in both releasing centres.
    DBI::dbExecute(h$conn, "INSERT INTO concept (concept_id, concept_class_id) VALUES (996416, 'Ingredient')")
    DBI::dbExecute(h$conn, "INSERT INTO concept_ancestor (ancestor_concept_id, descendant_concept_id, min_levels_of_separation, max_levels_of_separation) VALUES (996416, 1, 0, 0)")
    DBI::dbExecute(h$conn, "UPDATE drug_era SET drug_concept_id = 996416, drug_era_start_date = '2020-01-01', drug_era_end_date = '2020-07-19'")
    DBI::dbExecute(h$conn, paste0("UPDATE drug_exposure SET days_supply = ", if (site == 'B') 150 else 100))
    path <- file.path(root, paste0(site, '.sqlite'))
    database <- DBI::dbConnect(RSQLite::SQLite(), path)
    RSQLite::sqliteCopyDatabase(h$conn, database)
    DBI::dbDisconnect(database); DBI::dbDisconnect(h$conn)
    resource <- resourcer::newResource(name = 'fixture', url = paste0('omop+dbi:sqlite://', path), format = 'omop.dbi.db')
    config <- DSLite::defaultDSConfiguration(include = 'dsOMOP')
    config$Options[['datashield.seed']] <- '7231'
    config$Options[['nfilter.tab']] <- config$Options[['nfilter.subset']] <- '3'
    name <- paste0('nfilter_federation_', site)
    assign(name, DSLite::newDSLiteServer(resources = list(fixture = resource), config = config), globalenv())
    objects <- c(objects, name)
    login$append(server = site, url = name, driver = 'DSLiteDriver')
  }
  withr::defer(rm(list = objects, envir = globalenv()))
  conns <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(conns))
  ds.omop.connect('fixture', symbol = 'fed', conns = conns)
  withr::defer(ds.omop.disconnect('fed', conns = conns))
  run <- function(id, type, sites = names(conns), policy = 'strict')
    ds.omop.analysis.run(id, symbol = 'fed', conns = conns[sites], type = type, pooling_policy = policy)
  for (type in c('split', 'combine', 'both')) {
    good <- run('dsomop:achilles.1', type, c('A', 'B'))
    if (type != 'split') expect_equal(good$pooled$count_value, 80)
    if (type != 'combine') expect_length(good$per_site, 2L)
    if (type == 'combine') expect_error(run('dsomop:achilles.1', type), 'safe|suppressed|group') else {
      all <- run('dsomop:achilles.1', type)
      expect_equal(nrow(all$per_site$C), 0L)
      if (type == 'both') expect_null(all$pooled)
    }
    partial <- run('dsomop:achilles.1', type, policy = 'pooled_only_ok')
    if (type != 'split') {
      expect_equal(partial$pooled$count_value, 80)
      expect_equal(partial$pooled$pooled_sites, 'A, B')
      expect_equal(partial$pooled$suppressed_sites, 'C')
      expect_equal(partial$pooled$pooling_status, 'partial')
    }
    q <- run('dsomop:achilles.1815', type, c('A', 'B'))
    if (type != 'split') expect_equal(q$pooled$median_value, 3)
    adherence <- run('dsomop:querylibrary.DEX16', type, c('A', 'B'))
    if (type != 'split') {
      expect_equal(adherence$pooled$median_value[adherence$pooled$measure_code == 1], .625)
      expect_equal(adherence$pooled$median_value[adherence$pooled$measure_code == 2], 200)
      expect_equal(adherence$pooled$count_value, c(80, 80))
    }
    partial_adherence <- run('dsomop:querylibrary.DEX16', type, policy = 'pooled_only_ok')
    if (type != 'split') {
      expect_equal(partial_adherence$pooled$pooling_status, c('partial', 'partial'))
      expect_equal(partial_adherence$pooled$pooled_sites, c('A, B', 'A, B'))
      expect_equal(partial_adherence$pooled$suppressed_sites, c('C', 'C'))
    }
    if (type != 'combine') expect_equal(nrow(partial_adherence$per_site$C), 0L)
    dqd <- ds.omop.dqd(check_id = 'field_isrequired_person_gender_concept_id',
      symbol = 'fed', conns = conns, type = type)
    if (type != 'split') {
      expect_equal(dqd$pooled$pass_sites, 'A')
      expect_equal(dqd$pooled$fail_sites, 'B')
      expect_equal(dqd$pooled$suppressed_sites, 'C')
      expect_equal(dqd$pooled$pooled_sites, 'A, B')
      expect_equal(dqd$pooled$pooled_percent, 5)
      expect_equal(dqd$pooled$pooling_status, 'partial')
    }
    for (id in names(.omopClosedAnalyses()))
      expect_error(run(id, type), 'Closed:', info = paste(type, id))
  }
  # Non-constant person values exercise each dsBase histogram method on the
  # same shared boundaries and the core weighted-quantile reader.
  for (site in c("A", "B")) {
    conn <- DBI::dbConnect(RSQLite::SQLite(), file.path(root, paste0(site, ".sqlite")))
    DBI::dbExecute(conn, paste0("UPDATE measurement SET value_as_number = person_id + ",
      if (site == "B") 4 else 0))
    DBI::dbDisconnect(conn)
  }
  for (type in c("split", "combine", "both")) {
    q <- ds.omop.value.quantiles("measurement", "value_as_number", probs = .5,
      type = type, symbol = "fed", datasources = conns[c("A", "B")])
    if (type != "split") {
      expect_equal(q$pooled$value, 22.5)
      expect_equal(q$pooled$count, 80)
    }
    for (method in c("smallCellsRule", "deterministic", "probabilistic")) {
      out <- ds.omop.value.histogram("measurement", "value_as_number", bins = 2L,
        method = method, type = type, symbol = "fed", datasources = conns[c("A", "B")])
      if (type != "split") expect_equal(sum(out$pooled$count), 80, info = method)
      if (type == "combine") expect_error(ds.omop.value.histogram("measurement", "value_as_number", bins = 2L,
        method = method, type = type, symbol = "fed", datasources = conns), "complete|safe|unavailable") else {
        hidden <- ds.omop.value.histogram("measurement", "value_as_number", bins = 2L,
          method = method, type = type, symbol = "fed", datasources = conns)
        expect_null(hidden$pooled)
      }
    }
  }
})

test_that("DQD network distinguishes suppression and institutional absence", {
  released <- data.frame(check_id = "check", status = "released", decision = "pass",
    violated = 0, compliant = 40, denominator = 40, percent = 0, threshold = 0)
  hidden <- released; hidden$status <- "suppressed"
  hidden[c("violated", "compliant", "denominator", "percent")] <- NA_real_
  hidden$decision <- NA_character_
  absent <- hidden; absent$status <- "not_served_institution"
  out <- .pool_dqd_network(list(A = released, B = hidden, C = absent))$result
  expect_equal(out$pooled_percent, 0)
  expect_identical(out$pooling_status, "partial")
  expect_identical(out$pooled_sites, "A")
  expect_identical(out$suppressed_sites, "B")
  expect_identical(out$not_served_sites, "C")
  expect_equal(out$n_pass + out$n_fail + out$n_suppressed + out$n_not_served, 3)
  expect_error(ds.omop.cohort.definition(1L), "Closed:")
})
