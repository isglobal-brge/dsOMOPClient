test_that("DDD reference format rejects ambiguous or invalid references", {
  expect_equal(omop_ddd_reference(11, 1, .75, "g")$ddd, .75)
  expect_error(omop_ddd_reference(c(11, 11), 1, c(1, 2), "mg"), "unique")
  expect_error(omop_ddd_reference(11, 1, 0, "mg"), "positive")
  expect_error(omop_pregnancy_source(start_date = "2020-02-31"), "ISO")
  expect_error(omop_pregnancy_source(min_age = 56, max_age = 55), "ordered")
})

test_that("pooled attrition restores public steps without reconstructing suppressed counts", {
  a <- data.frame(step = 0:2, inclusion = c("initial", "inclusion_1", "inclusion_2"),
    person_count = c(20, 10, NA), status = c("released", "released", "suppressed"))
  b <- a; b$person_count <- c(15, NA, 5)
  partial <- a; partial$person_count <- c(35, 10, 5)
  safe <- dsOMOPClient:::.derivedAttritionPooledDisplay(list(a, b), partial)
  expect_equal(safe$person_count, c(35, NA, NA))
  expect_equal(safe$status, c("released", "suppressed", "suppressed"))
  expect_true(all(is.na(dsOMOPClient:::.derivedAttritionPooledDisplay(list(a), NULL)$person_count)))
})

test_that("derived paths execute through one tiny DSLite site with closed releases", {
  for (pkg in c("DSLite", "DSI", "dsOMOP", "resourcer", "RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(test_path("..", "..", "..", "dsOMOP", "tests", "fixtures", "create_test_db.R"), builders)
  base <- withr::local_tempdir(); Sys.chmod(base, "0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR = base, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1",
    DSOMOP_PSEUDONYM_PROVIDER = "file", DSOMOP_PSEUDONYM_ROOT = "", DSOMOP_PSEUDONYM_KEY = "",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING = "false"))
  db <- file.path(base, "derived.sqlite")
  con <- builders$create_test_omop_db(db, n_persons = 20L)
  for (table in c("drug_exposure", "condition_occurrence", "observation", "measurement", "procedure_occurrence"))
    DBI::dbExecute(con, paste("DELETE FROM", table))
  for (col in setdiff(c("days_supply", "route_concept_id"), DBI::dbListFields(con, "drug_exposure")))
    DBI::dbExecute(con, paste("ALTER TABLE drug_exposure ADD COLUMN", col, "INTEGER"))
  DBI::dbExecute(con, "UPDATE person SET gender_concept_id = 8532, year_of_birth = 1990, month_of_birth = 1, day_of_birth = 1")
  DBI::dbWriteTable(con, "cohort", data.frame(cohort_definition_id = 9802L,
    subject_id = 1:6, cohort_start_date = "2020-01-01", cohort_end_date = "2020-12-31"), append = TRUE)
  # Include Date metadata for the native recipe compiler.
  for (table in c("observation_period", "condition_occurrence", "observation", "drug_exposure")) {
    ddl <- DBI::dbGetQuery(con, paste0("SELECT sql FROM sqlite_master WHERE name='", table, "'"))$sql[1]
    ddl <- gsub("([a-z_]+_date) TEXT", "\\1 DATE", ddl, perl = TRUE)
    DBI::dbExecute(con, paste("ALTER TABLE", table, "RENAME TO derived_old"))
    DBI::dbExecute(con, ddl)
    DBI::dbExecute(con, paste("INSERT INTO", table, "SELECT * FROM derived_old"))
    DBI::dbExecute(con, "DROP TABLE derived_old")
  }
  ids <- c(990101:990104, 990011:990014, 990201L, 990301L, 990001L, 990401L)
  concepts <- data.frame(concept_id = ids, concept_name = paste("Synthetic", ids),
    domain_id = c(rep("Drug", 8), "Condition", "Observation", "Unit", "Drug"),
    vocabulary_id = c(rep("RxNorm", 8), "SNOMED", "SNOMED", "UCUM", "ATC"),
    concept_class_id = c(rep("Clinical Drug", 4), rep("Ingredient", 4), "Clinical Finding", "Clinical Finding", "Unit", "ATC 4th"),
    standard_concept = "S", concept_code = c(as.character(ids[1:10]), "mg", "A01AA"),
    valid_start_date = "1900-01-01", valid_end_date = "2099-12-31", invalid_reason = NA_character_)
  DBI::dbWriteTable(con, "concept", concepts, append = TRUE)
  ancestors <- data.frame(ancestor_concept_id = c(ids, 990011:990014, rep(990401L, 4)),
    descendant_concept_id = c(ids, 990101:990104, 990101:990104), min_levels_of_separation = 0L, max_levels_of_separation = 1L)
  DBI::dbWriteTable(con, "concept_ancestor", ancestors, append = TRUE)
  strengths <- data.frame(drug_concept_id = 990101:990104, ingredient_concept_id = 990011:990014,
    amount_value = 500, amount_unit_concept_id = 990001L, numerator_value = NA_real_,
    numerator_unit_concept_id = NA_integer_, denominator_value = NA_real_, denominator_unit_concept_id = NA_integer_,
    box_size = NA_integer_, valid_start_date = "1900-01-01", valid_end_date = "2099-12-31", invalid_reason = NA_character_)
  DBI::dbWriteTable(con, "drug_strength", strengths, overwrite = TRUE)
  drug <- data.frame(drug_exposure_id = 1:60, person_id = rep(1:20, 3),
    drug_concept_id = c(rep(990101L, 40), rep(c(990102L, 990103L, 990104L), c(12, 4, 4))),
    drug_exposure_start_date = rep(c("2020-01-01", "2020-01-06", "2020-01-20"), each = 20),
    drug_exposure_end_date = rep(c("2020-01-10", "2020-01-15", "2020-01-21"), each = 20),
    quantity = rep(c(20, 10, 2), each = 20), days_supply = rep(c(10, 10, 2), each = 20), route_concept_id = 1L)
  DBI::dbWriteTable(con, "drug_exposure", drug, append = TRUE)
  DBI::dbWriteTable(con, "condition_occurrence", data.frame(condition_occurrence_id = 1:12,
    person_id = 1:12, condition_concept_id = 990201L, condition_start_date = "2020-01-01"), append = TRUE)
  DBI::dbWriteTable(con, "observation", data.frame(observation_id = 1:2,
    person_id = 1:2, observation_concept_id = 990301L, observation_date = "2020-01-01"), append = TRUE)
  hip <- dsOMOP:::.derivedPregnancyConcepts()
  lb <- hip$concept_id[hip$category == "LB"][1]
  gest <- hip$concept_id[which(hip$category == "PREG" & hip$gest_value == 30)][1]
  DBI::dbWriteTable(con, "condition_occurrence", data.frame(condition_occurrence_id = 101:124,
    person_id = rep(1:12, 2), condition_concept_id = rep(c(gest, lb), each = 12),
    condition_start_date = rep(as.character(as.Date("2020-01-01") + c(210, 280)), each = 12)), append = TRUE)
  DBI::dbDisconnect(con)
  resource <- resourcer::newResource("derived", paste0("omop+dbi:sqlite://", db), format = "omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
  config$Options[["nfilter.subset"]] <- "10"; config$Options[["nfilter.tab"]] <- "5"
  config$Options[["dsomop.nfilter.band"]] <- "5"
  server <- DSLite::newDSLiteServer(resources = list(derived = resource), config = config)
  assign("derived_micro_server", server, globalenv())
  withr::defer(rm("derived_micro_server", envir = globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server = "tiny", url = "derived_micro_server", driver = "DSLiteDriver")
  conns <- DSI::datashield.login(login$build()); withr::defer(DSI::datashield.logout(conns))
  ds.omop.connect("derived", symbol = "derived", datasources = conns)
  withr::defer(ds.omop.disconnect("derived", datasources = conns))
  # Test-only local inspection: no aggregate method retrieves patient rows.
  frame <- function(name) server$getSessionData(server$getSessionIds()[1], name)
  run <- function(fn, ...) fn(..., symbol = "derived", datasources = conns)
  ref <- omop_ddd_reference(990011L, 1L, .75, "g")
  run(ds.omop.dose, ddd_reference = ref, newobj = "dose_micro")
  doses <- frame("dose_micro")
  z <- doses[as.character(doses$ingredient_concept_id) == "990011", ]
  expect_equal(z$cumulative_dose, rep(15000, 20)); expect_equal(z$exposed_days, rep(15, 20))
  expect_equal(z$cumulative_ddd, rep(20, 20))
  expect_false(any(as.character(z$person_id) %in% as.character(1:20)))
  adherence <- recipe_library_instantiate("drug.adherence_components",
    index = omop_event("drug_exposure", concepts = 990101L, name = "entry"),
    drug = 990101L, horizon = 20L)
  run(recipe_execute, adherence, out = c(adherence = "adherence_existing_micro"))
  expect_equal(frame("adherence_existing_micro")$recorded_covered_days, rep(15, 20))
  expect_equal(frame("adherence_existing_micro")$effective_covered_days, rep(20, 20))
  run(ds.omop.polypharmacy, start_date = "2020-01-05", end_date = "2020-01-21", newobj = "poly_micro")
  expect_equal(frame("poly_micro")$n_treatments, rep(2L, 20))
  run(ds.omop.polypharmacy, grouping = "atc", newobj = "atc_micro")
  expect_equal(frame("atc_micro")$n_treatments, rep(1L, 20))
  paths <- run(ds.omop.treatment_pathways, type = "split")$per_site[[1]]
  expect_setequal(paths$pathway, c("990011 > gap > 990012", "other"))
  expect_equal(sort(paths$person_count), c(5, 10))
  expect_false(any(grepl("990013|990014", unlist(paths))))
  # Every analysis scope must pass the central minimum of ten before the
  # pathway reducer runs, even if a final cell could pass the table floor.
  expect_error(run(ds.omop.treatment_pathways, cohort = 9802L, type = "split"),
               "Disclosive")
  run(ds.omop.pregnancy_episodes, date_handling = "relative", newobj = "preg_micro")
  preg <- frame("preg_micro")
  expect_equal(nrow(preg), 12L); expect_true(all(preg$outcome == "LB"))
  expect_false(any(vapply(preg, inherits, logical(1), "Date")))
  cohort <- run(ds.omop.pregnancy_episodes, as_cohort = TRUE, cohort_id = 9801L)
  expect_s3_class(cohort, "dsomop_cohort_handle")
  scoped_path <- run(ds.omop.treatment_pathways, cohort = cohort, type = "split")$per_site[[1]]
  expect_equal(scoped_path$person_count, 10)
  run(ds.omop.polypharmacy, cohort = cohort, newobj = "preg_poly_micro")
  expect_equal(nrow(frame("preg_poly_micro")), 12L)
  pregnancy_recipe <- omop_recipe(
    populations = omop_population("pregnancies", index = omop_index(
      omop_pregnancy_source(outcome = "LB"), select = "all", end = omop_end("interval_end"))),
    variables = list(duration = omop_time_between("index", "index_end")),
    outputs = omop_output("pregnancies", rows = "pregnancies", variables = "duration"))
  expect_equal(recipe_to_plan(recipe_import_json(recipe_export_json(pregnancy_recipe))),
               recipe_to_plan(pregnancy_recipe))
  run(recipe_execute, pregnancy_recipe, out = c(pregnancies = "preg_index_micro"))
  expect_equal(frame("preg_index_micro")$duration, rep(280, 12))
  initial <- run(recipe_attrition, pregnancy_recipe, population = "pregnancies", type = "split")$per_site[[1]]
  expect_equal(initial$person_count, 10)
  expect_equal(initial$inclusion, "initial")
  spec <- list(type = "drug", concept_set = 990101L, inclusion_criteria = list(
    list(table = "condition_occurrence", concept_set = 990201L),
    list(table = "observation", concept_set = 990301L)))
  combined <- run(ds.omop.cohort.attrition, spec, type = "both")
  attrition <- combined$per_site[[1]]
  expect_equal(attrition$person_count, c(20, 10, NA))
  expect_equal(attrition$status, c("released", "released", "suppressed"))
  expect_equal(combined$pooled$person_count, attrition$person_count)
  expect_equal(combined$pooled$status, attrition$status)
  recipe <- omop_recipe(populations = omop_population("study", filters = list(
    omop_has(omop_event("condition_occurrence", concepts = 990201L)),
    omop_has(omop_event("observation", concepts = 990301L)))),
    variables = list(age = omop_age()),
    outputs = omop_output("people", rows = "study", variables = "age", grain = "person"))
  attrition <- run(recipe_attrition, recipe, population = "study", type = "split")$per_site[[1]]
  expect_equal(attrition$person_count, c(20, 10, NA))
  expect_equal(attrition$status, c("released", "released", "suppressed"))
  expect_equal(names(attrition), c("step", "inclusion", "person_count", "status"))
  scoped <- run(recipe_attrition, recipe_set_scope(recipe, cohort = cohort),
                population = "study", type = "split")$per_site[[1]]
  expect_equal(scoped$person_count, c(10, 10, NA))
  # Private attrition work must neither publish intermediate person tables nor
  # remove the caller-owned pregnancy cohort.
  run(ds.omop.polypharmacy, cohort = cohort, newobj = "preg_poly_after_attrition")
  expect_equal(nrow(frame("preg_poly_after_attrition")), 12L)
})
