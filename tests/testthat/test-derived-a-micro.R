.derived_site <- function(env=parent.frame()) {
  for(pkg in c("DSLite","DSI","dsOMOP","resourcer","RSQLite"))testthat::skip_if_not_installed(pkg)
  builders<-new.env();sys.source(testthat::test_path("..","..","..","dsOMOP","tests","fixtures","create_test_db.R"),builders)
  base<-withr::local_tempdir(.local_envir=env);Sys.chmod(base,"0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR=base,DSOMOP_TEST_ALLOW_EPHEMERAL_STATE="1",
    DSOMOP_PSEUDONYM_PROVIDER="file",DSOMOP_PSEUDONYM_ROOT="",DSOMOP_PSEUDONYM_KEY="",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING="false"),.local_envir=env)
  withr::local_options(list(dsstaging.base_dir=base),.local_envir=env)
  path<-file.path(base,"derived.sqlite");con<-builders$create_test_omop_db(path,n_persons=6L)
  DBI::dbExecute(con,"DELETE FROM measurement");DBI::dbExecute(con,"DELETE FROM condition_occurrence")
  # The fixture has no datetime by default; add the standard CDM column if needed.
  if(!"measurement_datetime" %in% DBI::dbListFields(con,"measurement"))DBI::dbExecute(con,"ALTER TABLE measurement ADD COLUMN measurement_datetime TEXT")
  values<-list(age=c(0,0,100,365,731,1000),height=c(49.8842,49.1477,61.25,74,86.55,95),
    weight=c(3.3464,3.2322,6,9,12,16),sex=c(1,2,1,2,2,1),renal=c(1,1,1,NA,2,0))
  for(i in seq_along(values))DBI::dbWriteTable(con,"measurement",data.frame(
    measurement_id=i*100L+1:6,person_id=1:6,measurement_concept_id=9000000L+i,
    measurement_date="2020-01-10",measurement_type_concept_id=0L,value_as_number=values[[i]],unit_concept_id=9001L),append=TRUE)
  t<-c("2020-01-03 00:00:00","2020-01-03 00:00:01","2020-01-07 00:00:00",
       "2020-01-08 00:00:00","2020-01-08 00:00:01","2020-01-01 00:00:00")
  scr<-data.frame(measurement_id=1000L+1:11,person_id=c(1:5,1:6),measurement_concept_id=9000010L,
    measurement_date=c(rep("2020-01-01",5),substr(t,1,10)),measurement_datetime=c(rep("2020-01-01 00:00:00",5),t),
    measurement_type_concept_id=0L,value_as_number=c(rep(1,5),1.3,1.3,2,3,1.5,1),unit_concept_id=9001L)
  # Both source units enter the same normalized event; the second output
  # also tests a micromol/L presented coordinate.
  scr$value_as_number[scr$person_id==3]<-scr$value_as_number[scr$person_id==3]*88.4
  scr$unit_concept_id[scr$person_id==3]<-9002L
  DBI::dbWriteTable(con,"measurement",scr,append=TRUE)
  # Published prefix definitions map through local vocabulary, then descendants.
  codes<-c("E66","F32","K70","C18","C78")
  for(i in seq_along(codes)) {
    DBI::dbWriteTable(con,"concept",data.frame(concept_id=c(9200000L+i,9300000L+i),concept_name="test",
      domain_id="Condition",vocabulary_id=c("ICD10","SNOMED"),concept_class_id="Clinical Finding",
      standard_concept=c(NA,"S"),concept_code=c(codes[i],paste0("test",i)),
      valid_start_date="1970-01-01",valid_end_date="2099-12-31",invalid_reason=NA_character_),append=TRUE)
    DBI::dbWriteTable(con,"concept_relationship",data.frame(concept_id_1=9200000L+i,concept_id_2=9300000L+i,
      relationship_id="Maps to",valid_start_date="1970-01-01",valid_end_date="2099-12-31",invalid_reason=NA_character_),append=TRUE)
  }
  DBI::dbWriteTable(con,"concept",data.frame(concept_id=9300010L,concept_name="test descendant",
    domain_id="Condition",vocabulary_id="SNOMED",concept_class_id="Clinical Finding",standard_concept="S",
    concept_code="test10",valid_start_date="1970-01-01",valid_end_date="2099-12-31",invalid_reason=NA_character_),append=TRUE)
  DBI::dbWriteTable(con,"concept_ancestor",data.frame(ancestor_concept_id=316139L,descendant_concept_id=9300010L,
    min_levels_of_separation=1L,max_levels_of_separation=1L),append=TRUE)
  DBI::dbWriteTable(con,"condition_occurrence",data.frame(condition_occurrence_id=9900000L+1:8,
    person_id=c(1,1,1,2,3,4,4,5),condition_concept_id=c(9300010,9300001,9300002,9300001,9300003,9300004,9300005,316139),
    condition_start_date=c(rep("2019-01-01",7),"2021-01-01"),condition_type_concept_id=0L),append=TRUE)
  DBI::dbDisconnect(con)
  resource<-resourcer::newResource("derived",paste0("omop+dbi:sqlite://",path),format="omop.dbi.db")
  config<-DSLite::defaultDSConfiguration(include="dsOMOP")
  config$Options[["nfilter.subset"]]<-"3";config$Options[["nfilter.tab"]]<-"3"
  config$Options[["nfilter.levels.max"]]<-"40";config$Options[["nfilter.levels.density"]]<-"1"
  server<-DSLite::newDSLiteServer(resources=list(derived=resource),config=config)
  name<-"derived_a_micro_site";assign(name,server,globalenv());withr::defer(rm(list=name,envir=globalenv()),envir=env)
  login<-DSI::newDSLoginBuilder();login$append(server="site",url=name,driver="DSLiteDriver")
  conns<-DSI::datashield.login(login$build());withr::defer(DSI::datashield.logout(conns),envir=env)
  ds.omop.connect(resource="derived",symbol="derived",conns=conns)
  withr::defer(ds.omop.disconnect("derived",conns=conns),envir=env)
  list(server=server,conns=conns,values=values)
}

test_that("new derivations execute privately through one tiny DSLite site and existing gate", {
  .numeric_lexer()
  ctx<-.derived_site()
  ev<-function(i)omop_event("measurement",9000000L+i,unit=omop_unit(9001L))
  input<-function(i,unit)omop_number(omop_variable(event=ev(i),reducer=omop_reduce("first_value",missing="keep")),
    omop_number_spec(unit=omop_number_unit("unit:9001",unit,1)))
  growth<-function(ind,output="zscore")omop_growth_zscore(ind,input(1,"days"),input(4,"1"),
    height=input(2,"coordinate:cm"),weight=input(3,"coordinate:kg"),measure="length",output=output)
  scr_event<-omop_event("measurement",9000010L,unit=omop_unit(9001L,convert=list("9002"=c(factor=1/88.4))))
  scr<-omop_number(omop_number_rows(scr_event),omop_number_spec(unit=omop_number_unit("unit:9001","coordinate:creatinine_mg_dl",1)))
  scr_si<-omop_number(omop_number_rows(scr_event),omop_number_spec(unit=omop_number_unit("unit:9001","coordinate:creatinine_umol_l",88.4)))
  constants<-function(x).formulaDerive(list(x=input(1,"days")),.formulaLit(x),"1")
  components<-setNames(lapply(c(1,1,0,0,0,0,1,1,0),constants),
    c("hypertension","renal","liver","stroke","bleeding","labile_inr","elderly","drugs","alcohol"))
  components$renal<-input(5,"1")
  vars<-list(hfa=growth("height_for_age"),wfa=growth("weight_for_age"),wfh=growth("weight_for_height"),
    bfa=growth("bmi_for_age"),flag=growth("height_for_age","flag"),
    aki=omop_kdigo_aki(scr),aki_si=omop_kdigo_aki(scr_si),
    aki_window=omop_kdigo_aki(scr,omop_reduce("max",window=omop_window(-7,-7))),
    elix=omop_score("elixhauser"),bled=omop_score("has_bled",components=components))
  vars$aki_bin<-omop_number_bins(vars$aki,breaks=c(-Inf,1,2,3,Inf),labels=c("none","one","two","three"))
  # Integer expressions retain integer64 on the server. Clinical fractional
  # arithmetic must agree with ordinary doubles and never warn on large ages.
  integer_operand<-function(x,unit).formulaDerive(list(x=input(1,"days")),list(lit=x,as="integer"),unit)
  vars$hfa_integer<-omop_growth_zscore("height_for_age",integer_operand(731,"days"),integer_operand(2,"1"),
    height=integer_operand(86,"coordinate:cm"),measure="length")
  large_age<-.formulaDerive(list(x=input(1,"days")),list(ifelse=list(test=.formulaTest("x",">",0),
    yes=list(lit=2^60,as="integer"),no=list(lit=1,as="integer"))),"months")
  vars$large_age<-omop_growth_zscore("height_for_age",large_age,integer_operand(2,"1"),
    height=integer_operand(86,"coordinate:cm"),measure="length",age_unit="months")
  r<-omop_recipe(variables=vars,populations=omop_population("p",index=omop_index(ev(1))),outputs=omop_output("o",rows="p"))
  wire<-recipe_to_plan(r,version=2)
  expect_true(all(c("number.growth","number.aki") %in% dsOMOP:::.irOperations(dsOMOP:::.planNormalizeV2(wire))))
  expect_warning(result<-recipe_execute(r,out=c(o="DerivedMicro"),symbol="derived",conns=ctx$conns),NA)
  # Local test oracle only: no API provides these person-level rows.
  f<-ctx$server$getSessionData(ctx$server$getSessionIds()[[1L]],"DerivedMicro")
  expect_equal(f$aki,c(1,0,2,3,NA,NA))
  expect_equal(f$aki_si,f$aki)
  # Only January 3 is assessed, using January 1 baselines outside this window.
  expect_equal(f$aki_window,c(1,0,NA,NA,NA,NA))
  expect_equal(as.character(f$aki_bin),c("one","none","two","three",NA,NA))
  expect_equal(f$elix,c(0,-4,11,12,0,0))
  expect_equal(f$bled,c(4,4,4,NA,NA,3))
  expect_equal(f$hfa,c(0,0,-.45,0,.04,.09),tolerance=.01)
  expect_equal(f$hfa_integer,rep(-.13,6))
  expect_true(all(is.na(f$large_age[3:6])))
  # All four indicator results are checked against the independent frozen WHO
  # cases in the server micro file; here the compiler's input alignment is tested.
  expect_true(all(is.finite(f$wfa)));expect_true(all(is.finite(f$wfh)));expect_true(all(is.finite(f$bfa)))
  expect_equal(f$flag,rep(0L,6))
  expect_identical(attr(f,"omop_numbers")$aki$privacy_class,2L)
  expect_identical(attr(f,"omop_numbers")$hfa$privacy_class,2L)
  expect_false(any(c("observed_at","aki_time","event_id") %in% names(f)))
  # One person still cannot pass the unchanged final release gate.
  r$populations$p$filters<-list(omop_person(omop_where(year_of_birth == 1962)))
  expect_error(recipe_execute(r,out=c(o="SmallDerivedMicro"),symbol="derived",conns=ctx$conns))
  expect_false("SmallDerivedMicro" %in% ctx$server$symbols(ctx$server$getSessionIds()[[1L]]))
})

test_that("growth and KDIGO declarations reject wrong units and unsupported references", {
  e<-omop_event("measurement",9000001L,unit=omop_unit(9001L))
  input<-function(unit)omop_number(omop_variable(event=e,reducer=omop_reduce("first_value")),
    omop_number_spec(unit=omop_number_unit("unit:9001",unit,1)))
  expect_error(omop_growth_zscore("weight_for_height",input("months"),input("1"),
    weight=input("coordinate:kg"),height=input("coordinate:cm"),reference="who2007"),"no weight-for-height")
  expect_error(omop_growth_zscore("height_for_age",input("years"),input("1"),height=input("coordinate:cm")),"formula_unit_mismatch")
  expect_error(omop_kdigo_aki(input("coordinate:creatinine_mg_dl")),"unreduced")
  expect_error(omop_has_bled(list()),"nine named")
})
