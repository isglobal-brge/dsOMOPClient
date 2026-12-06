# Clinical selections release exact counts or dsBase numeric summaries; a
# singleton in an outcome table withholds the complete table.
test_that("clinical QueryLibrary selections use whole-table and dsBase summary controls", {
  for (pkg in c("DSLite","DSI","dsOMOP","resourcer","RSQLite")) skip_if_not_installed(pkg)
  builders <- new.env()
  sys.source(test_path("..","fixtures","create_test_db.R"),builders)
  root <- withr::local_tempdir(); Sys.chmod(root,"0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR=root,DSOMOP_TEST_ALLOW_EPHEMERAL_STATE="1",DSOMOP_PSEUDONYM_PROVIDER="file"))
  withr::local_options(list(dsstaging.base_dir=root))
  path <- file.path(root,"clinical.sqlite")
  con <- builders$create_test_omop_db(path,n_persons=18)
  for (table in c("drug_exposure","concept_ancestor","observation_period","death")) DBI::dbExecute(con,paste("DELETE FROM",table))
  DBI::dbExecute(con,"ALTER TABLE drug_exposure ADD COLUMN days_supply INTEGER")
  DBI::dbExecute(con,"CREATE TABLE condition_era(condition_era_id INTEGER,person_id INTEGER,condition_concept_id INTEGER,condition_era_start_date TEXT,condition_era_end_date TEXT)")
  DBI::dbExecute(con,"CREATE TABLE drug_era(drug_era_id INTEGER,person_id INTEGER,drug_concept_id INTEGER,drug_era_start_date TEXT,drug_era_end_date TEXT)")
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT person_id,person_id,900002,'2020-07-01','2020-07-31' FROM person")
  DBI::dbExecute(con,"INSERT INTO observation_period SELECT person_id,person_id,'2019-01-01','2022-01-01',0 FROM person")
  DBI::dbExecute(con,"INSERT INTO death(person_id,death_date) VALUES(1,'2020-07-02')")
  DBI::dbExecute(con,"INSERT INTO concept_ancestor VALUES(900001,900002,0,1),(900010,900012,0,1)")
  DBI::dbExecute(con,"INSERT INTO concept(concept_id,concept_name,domain_id,vocabulary_id,concept_class_id,standard_concept,concept_code) VALUES(900010,'Public ingredient','Drug','RxNorm','Ingredient','S','public')")
  DBI::dbExecute(con,"INSERT INTO drug_era SELECT person_id,person_id,900010,'2020-01-01','2020-07-19' FROM person")
  DBI::dbExecute(con,"INSERT INTO drug_exposure(drug_exposure_id,person_id,drug_concept_id,drug_exposure_start_date,drug_exposure_end_date,days_supply) SELECT person_id,person_id,900012,'2020-02-01','2020-03-01',100 FROM person")
  DBI::dbDisconnect(con)
  resource <- resourcer::newResource(name="qlclinical",url=paste0("omop+dbi:sqlite://",path),format="omop.dbi.db")
  config <- DSLite::defaultDSConfiguration(include="dsOMOP")
  config$Options[["nfilter.subset"]] <- "5"; config$Options[["nfilter.tab"]] <- "3"
  config$Options[["nfilter.levels.max"]] <- "100"
  server <- DSLite::newDSLiteServer(resources=list(qlclinical=resource),config=config)
  assign("querylibrary_clinical_micro_server",server,globalenv())
  withr::defer(rm("querylibrary_clinical_micro_server",envir=globalenv()))
  login <- DSI::newDSLoginBuilder()
  login$append(server="micro",url="querylibrary_clinical_micro_server",driver="DSLiteDriver")
  connections <- DSI::datashield.login(login$build())
  withr::defer(DSI::datashield.logout(connections))
  ds.omop.connect("qlclinical",symbol="qlclinical",conns=connections)
  withr::defer(ds.omop.disconnect("qlclinical",conns=connections))
  run <- function(id,params) ds.omop.analysis.run(paste0("dsomop:querylibrary.",id),params=params,
    type="split",symbol="qlclinical",conns=connections)$per_site[[1L]]
  expect_warning(mortality <- run("COC05",list(phenotype_ancestor_id=900001L)),
                 "some entries depend on resources not present")
  expect_identical(names(mortality),c("case_status","n_persons","n_records"))
  expect_equal(nrow(mortality), 0L)
  adherence <- run("DEX16",list(ingredient_concept_id=900010L))
  expect_identical(names(adherence),c("measure_code", "n_persons", "count_value",
    "avg_value", "stdev_value", "median_value", "p10_value", "p25_value",
    "p75_value", "p90_value"))
  expect_setequal(adherence$measure_code,c(1,2))
  expect_equal(adherence$median_value[adherence$measure_code == 1], .5)
  expect_equal(adherence$median_value[adherence$measure_code == 2], 200)
  expect_equal(adherence$n_persons, c(18, 18))
  expect_equal(adherence$count_value, c(18, 18))
  expect_equal(adherence$stdev_value, c(0, 0))
  expect_equal(run("DEX16",list(ingredient_concept_id=900010L)),adherence)
})
