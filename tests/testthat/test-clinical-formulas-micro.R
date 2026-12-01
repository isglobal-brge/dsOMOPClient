.clinical_input <- function(id=3000963L,unit="coordinate:mg_dl") {
  e<-omop_event("measurement",id,unit=omop_unit(9001L))
  v<-omop_variable(event=e,reducer=omop_reduce("first_value",missing="keep"))
  omop_number(v,omop_number_spec(unit=omop_number_unit("unit:9001",unit,1)))
}

test_that("clinical declarations validate units, alignment and provenance", {
  u<-function(unit).clinical_input(unit=unit)
  expect_error(omop_formula_ldl_friedewald(u("coordinate:mg_dl"),u("coordinate:mmol_l"),u("coordinate:mg_dl")),"formula_unit_mismatch")
  expect_error(omop_formula_qtc(u("coordinate:milliseconds"),u("days")),"formula_unit_mismatch")
  expect_error(omop_formula_bsa(u("coordinate:kg"),u("coordinate:cm"),version="latest"),"formula_version_unsupported")
  expect_error(omop_formula_corrected_calcium(u("coordinate:mmol_l"),u("coordinate:g_dl")),"formula_unit_mismatch")
  bmi<-omop_formula_bmi(u("coordinate:kg"),u("coordinate:metres"))
  plain<-bmi;attr(plain,"omop_formula")<-NULL;plain$name<-NULL
  expect_identical(.formulaExpansionHash(bmi),paste(openssl::sha256(charToRaw(.numberJson(.v2_plain_value(plain))))))
  expect_true(.formulaProvenance(omop_number_bins(bmi,breaks=c(-Inf,25,30,Inf)))$derivative)
  hb<-u("coordinate:g_l");sex<-omop_variable(table="person",column="gender_concept_id")
  map<-list(female="concept:8532",male="concept:8507")
  age<-omop_age_at(omop_anchor(hb$event,which="first",scope="episode"),unit="months")
  expect_error(omop_formula_anaemia_who(hb,omop_age_at(unit="months"),sex,map),"formula_age_anchor")
  shifted<-omop_number(age,omop_number_spec(transform=omop_number_transform("affine",factor=1,offset=1)))
  expect_error(omop_formula_anaemia_who(hb,shifted,sex,map),"formula_age_anchor")
  expect_error(omop_formula_anaemia_who(hb,age,sex,list(female="concept:8507",male="concept:8507")),"formula_sex_map")
  v<-omop_formula_anaemia_who(hb,age,sex,map,pregnancy="not_pregnant")
  r<-omop_recipe(variables=list(anaemia=v,ldl=omop_formula_ldl_friedewald(u("coordinate:mg_dl"),u("coordinate:mg_dl"),u("coordinate:mg_dl"))))
  restored<-recipe_import_json(recipe_export_json(r))
  expect_identical(.numberJson(.formulaInventory(restored)),.numberJson(.formulaInventory(r)))
  expect_identical(.planNormalizedDigest(recipe_to_plan(restored,version=2))$sha256,.planNormalizedDigest(recipe_to_plan(r,version=2))$sha256)
})

# One tiny site. Session inspection below is strictly a test oracle, never API.
.clinical_site <- function(values,age_months,sex,env=parent.frame()) {
  for(pkg in c("DSLite","DSI","dsOMOP","resourcer","RSQLite"))testthat::skip_if_not_installed(pkg)
  builders<-new.env();sys.source(testthat::test_path("..","..","..","dsOMOP","tests","fixtures","create_test_db.R"),builders)
  base<-withr::local_tempdir(.local_envir=env);Sys.chmod(base,"0700")
  withr::local_envvar(c(DSOMOP_STATE_DIR=base,DSOMOP_TEST_ALLOW_EPHEMERAL_STATE="1",
    DSOMOP_PSEUDONYM_PROVIDER="file",DSOMOP_PSEUDONYM_ROOT="",DSOMOP_PSEUDONYM_KEY="",
    DSOMOP_PSEUDONYM_REQUIRE_EXISTING="false"),.local_envir=env)
  withr::local_options(list(dsstaging.base_dir=base),.local_envir=env)
  path<-file.path(base,"clinical.sqlite")
  con<-builders$create_test_omop_db(path,n_persons=length(age_months))
  DBI::dbExecute(con,"DELETE FROM measurement")
  for(i in seq_along(values)) {
    DBI::dbWriteTable(con,"measurement",data.frame(measurement_id=(i-1L)*length(age_months)+seq_along(age_months),
      person_id=seq_along(age_months),measurement_concept_id=9000000L+i,measurement_date="2020-01-01",
      measurement_type_concept_id=0L,value_as_number=values[[i]],unit_concept_id=9001L),append=TRUE)
  }
  for(i in seq_along(age_months)) {
    birth<-seq(as.Date("2020-01-01"),by="-1 month",length.out=age_months[i]+1L)[age_months[i]+1L]
    DBI::dbExecute(con,"UPDATE person SET year_of_birth=?, month_of_birth=?, day_of_birth=1, gender_concept_id=? WHERE person_id=?",
      params=list(as.integer(format(birth,"%Y")),as.integer(format(birth,"%m")),sex[i],i))
  }
  DBI::dbDisconnect(con)
  resource<-resourcer::newResource("clinical",paste0("omop+dbi:sqlite://",path),format="omop.dbi.db")
  config<-DSLite::defaultDSConfiguration(include="dsOMOP")
  config$Options[["nfilter.subset"]]<-"5";config$Options[["nfilter.tab"]]<-"3"
  config$Options[["nfilter.levels.max"]]<-"40";config$Options[["nfilter.levels.density"]]<-"1"
  server<-DSLite::newDSLiteServer(resources=list(clinical=resource),config=config)
  name<-"clinical_formula_micro_site";assign(name,server,globalenv())
  withr::defer(rm(list=name,envir=globalenv()),envir=env)
  login<-DSI::newDSLoginBuilder();login$append(server="site",url=name,driver="DSLiteDriver")
  conns<-DSI::datashield.login(login$build());withr::defer(DSI::datashield.logout(conns),envir=env)
  ds.omop.connect(resource="clinical",symbol="clinical",conns=conns)
  withr::defer(ds.omop.disconnect("clinical",conns=conns),envir=env)
  list(server=server,conns=conns)
}

test_that("published clinical equations and boundary answers execute privately at one tiny site", {
  .numeric_lexer()
  age_months<-c(5,6,23,24,59,60,143,144,179,180,780,791,792,300,300,300,300,300,300,300)
  sex<-c(rep(8507L,13),rep(8532L,4),0L,8532L,8532L)
  threshold<-c(NA,105,105,110,110,115,115,120,120,130,130,130,NA,120,110,105,110,NA,NA,NA)
  haemoglobin<-ifelse(is.na(threshold),120,threshold-rep(c(0,1),10))
  values<-list(tc=rep(200,20),hdl=rep(50,20),tg=rep(c(150,399,400,-1,NA),4),
    qt=rep(400,20),rr=rep(c(.64,1,.125,0,-1),4),weight=rep(80,20),height=rep(c(180,200,NA,0,-1),4),
    calcium=rep(7.7,20),albumin=rep(1.9,20),sodium=rep(c(140,20,NA,140,140),4),chloride=rep(104,20),bicarbonate=rep(24,20),potassium=rep(4,20),
    hba1c=rep(c(5.69,5.7,6.49,6.5,-1),4),ifcc=rep(c(38.9,39,47.9,48,NA),4),
    haemoglobin=haemoglobin,pregnancy=c(rep(0,14),1,2,3,0,4,NA),tg_si=rep(c(2.2,4.499,4.5,-1,NA),4))
  ctx<-.clinical_site(values,age_months,sex)
  input<-function(name,unit).clinical_input(9000000L+match(name,names(values)),unit)
  constant<-function(value,unit).formulaDerive(list(x=input("tc","coordinate:mg_dl")),.formulaLit(value),unit)
  hb<-input("haemoglobin","coordinate:g_l")
  age<-omop_age_at(omop_anchor(hb$event,which="first",scope="episode"),unit="months")
  sex_var<-omop_variable(table="person",column="gender_concept_id")
  sex_map<-list(female="concept:8532",male="concept:8507")
  anaemia<-function(result,pregnancy=input("pregnancy","1"))omop_formula_anaemia_who(hb,age,sex_var,sex_map,pregnancy,result)
  vars<-list(
    ldl=omop_formula_ldl_friedewald(input("tc","coordinate:mg_dl"),input("hdl","coordinate:mg_dl"),input("tg","coordinate:mg_dl")),
    ldl_si=omop_formula_ldl_friedewald(constant(5.2,"coordinate:mmol_l"),constant(1.3,"coordinate:mmol_l"),input("tg_si","coordinate:mmol_l")),
    bazett=omop_formula_qtc(input("qt","coordinate:milliseconds"),input("rr","coordinate:seconds"),"bazett"),
    fridericia=omop_formula_qtc(input("qt","coordinate:milliseconds"),input("rr","coordinate:seconds"),"fridericia"),
    rr_ms=omop_formula_qtc(input("qt","coordinate:milliseconds"),constant(640,"coordinate:milliseconds")),
    mosteller=omop_formula_bsa(input("weight","coordinate:kg"),input("height","coordinate:cm")),
    dubois=omop_formula_bsa(input("weight","coordinate:kg"),input("height","coordinate:cm"),"dubois"),
    metres=omop_formula_bsa(constant(80,"coordinate:kg"),constant(1.8,"coordinate:metres")),
    calcium=omop_formula_corrected_calcium(input("calcium","coordinate:mg_dl"),input("albumin","coordinate:g_dl")),
    calcium_si=omop_formula_corrected_calcium(constant(2,"coordinate:mmol_l"),constant(30,"coordinate:g_l")),
    gap=omop_formula_anion_gap(input("sodium","coordinate:mmol_l"),input("chloride","coordinate:mmol_l"),input("bicarbonate","coordinate:mmol_l")),
    gap_k=omop_formula_anion_gap(input("sodium","coordinate:mmol_l"),input("chloride","coordinate:mmol_l"),input("bicarbonate","coordinate:mmol_l"),input("potassium","coordinate:mmol_l")),
    hba1c=omop_formula_hba1c_category(input("hba1c","coordinate:hba1c_percent")),
    ifcc=omop_formula_hba1c_category(input("ifcc","coordinate:hba1c_mmol_mol")),
    anaemia=anaemia("category"),threshold=anaemia("threshold"),unknown_pregnancy=anaemia("threshold",NULL),
    hb_g_dl=omop_formula_anaemia_who(omop_number(hb,omop_number_spec(unit=omop_number_unit("unit:9001","coordinate:g_dl",.1))),
      age,sex_var,sex_map,input("pregnancy","1"),"difference"))
  r<-omop_recipe(variables=vars,populations=omop_population("p",index=omop_index(hb$event)),outputs=omop_output("o",rows="p"))
  result<-recipe_execute(r,out=c(o="ClinicalMicro"),symbol="clinical",conns=ctx$conns)
  f<-ctx$server$getSessionData(ctx$server$getSessionIds()[[1L]],"ClinicalMicro")
  # Pseudonymous rows retain declared index order. Numerical oracles use the
  # published arithmetic directly, independently of the closed log/exp trees.
  expect_equal(f$ldl,rep(c(120,70.2,NA,NA,NA),4),tolerance=1e-12)
  expect_equal(f$ldl_si,rep(c(2.9,5.2-1.3-4.499/2.2,NA,NA,NA),4),tolerance=1e-12)
  expect_equal(f$bazett,rep(c(500,400,400/sqrt(.125),NA,NA),4),tolerance=1e-12)
  expect_equal(f$fridericia,rep(c(400/.64^(1/3),400,800,NA,NA),4),tolerance=1e-12)
  expect_equal(f$rr_ms,rep(500,20),tolerance=1e-12)
  expect_equal(f$mosteller,rep(c(2,sqrt(80*200/3600),NA,NA,NA),4),tolerance=1e-12)
  expect_equal(f$dubois,rep(c(.007184*80^.425*180^.725,.007184*80^.425*200^.725,NA,NA,NA),4),tolerance=1e-12)
  expect_equal(f$metres,rep(2,20),tolerance=1e-12)
  # ASHP Basic Skills in Interpreting Laboratory Data, chapter 12, case:
  # calcium 7.7 and albumin 1.9 -> 9.4 mg/dL rounded (unrounded 9.38).
  expect_equal(f$calcium,rep(9.38,20),tolerance=1e-12)
  expect_equal(f$calcium_si,rep(2.2,20),tolerance=1e-12)
  expect_equal(f$gap,rep(c(12,-108,NA,12,12),4))
  expect_equal(f$gap_k,rep(c(16,-104,NA,16,16),4))
  expect_equal(as.character(f$hba1c),rep(c("below_prediabetes","prediabetes_range","prediabetes_range","diabetes_range",NA),4))
  expect_identical(as.character(f$hba1c),as.character(f$ifcc))
  expect_true(is.ordered(f$hba1c));expect_true(is.ordered(f$anaemia))
  expect_equal(f$threshold,threshold)
  expect_equal(f$unknown_pregnancy,c(threshold[1:13],rep(NA_real_,7)))
  expect_equal(as.character(f$anaemia),ifelse(is.na(threshold),NA,ifelse(haemoglobin<threshold,"anaemia","not_anaemia")))
  expect_equal(f$hb_g_dl,haemoglobin-threshold,tolerance=1e-12)
  expect_true(length(recipe_codebook(result)[[1L]]$formulas)>=7)
  expect_identical(attr(f,"omop_numbers")$threshold$privacy_class,2L)
})
