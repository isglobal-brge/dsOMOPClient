# These definitions expand into the already admitted private numeric grammar.
.clinicalFormulaDefinitions <- function() {
  definition<-function(name,equation,source,...) c(list(id=paste0("dsomop.formula.",name),
    version="1.0.0",equation=equation,source=source),list(...))
  list(
    ldl_friedewald=definition("ldl_friedewald","total-HDL-triglycerides/divisor",
      "https://doi.org/10.1016/j.atherosclerosis.2016.08.018",
      mg_dl=list(divisor=5,triglycerides_below=400),mmol_l=list(divisor=2.2,triglycerides_below=4.5),
      eligibility="nonnegative finite aligned lipids; triglycerides strictly below limit; negative estimate becomes NA",
      meaning="Friedewald calculated LDL cholesterol; protocol must establish fasting suitability and absence of chylomicronaemia"),
    qtc=definition("qtc","QT/RR^power",
      "https://www.fda.gov/media/71372/download",bazett_power=.5,fridericia_power=1/3,
      eligibility="positive QT and RR; RR expressed in seconds; result has QT unit"),
    bsa=definition("bsa","Mosteller: sqrt(height_cm*weight_kg/3600); DuBois: 0.007184*height_cm^0.725*weight_kg^0.425",
      "https://www.eviq.org.au/clinical-resources/eviq-calculators/3198-body-surface-area-calculator",
      unit="coordinate:m2",eligibility="positive finite weight and height"),
    corrected_calcium=definition("corrected_calcium","calcium+coefficient*(reference_albumin-albumin)",
      "https://kidneyfoundation.cachefly.net/professionals/KDOQI/guidelines_bone/guide6.htm",
      mg_dl=list(coefficient=.8,reference_albumin_g_dl=4),mmol_l=list(coefficient=.02,reference_albumin_g_l=40),
      eligibility="positive finite total calcium and albumin; negative estimate becomes NA",
      meaning="conventional albumin-adjusted total calcium; not measured ionized calcium"),
    anion_gap=definition("anion_gap","sodium+optional_potassium-chloride-bicarbonate",
      "https://doi.org/10.2215/CJN.03020906",eligibility="nonnegative finite monovalent electrolytes in matching mmol/L or mEq/L"),
    hba1c_category=definition("hba1c_category","unit-specific left-closed diagnostic-range categories",
      "https://doi.org/10.2337/dc26-S002",percent_cutpoints=c(5.7,6.5),mmol_mol_cutpoints=c(39,48),
      levels=c("below_prediabetes","prediabetes_range","diabetes_range"),
      meaning="ADA 2026 ranges for nonpregnant individuals; a category alone is not a diagnosis"),
    anaemia_who=definition("anaemia_who","haemoglobin below age/sex/pregnancy threshold",
      "https://www.who.int/publications/i/item/9789240088542",guideline_year=2024L,
      thresholds_g_l=list(age_6_23_months=105,age_24_59_months=110,age_5_11_years=115,
        age_12_14_years=120,female_15_65_years=120,male_15_65_years=130,
        trimester_1=110,trimester_2=105,trimester_3=110),
      eligibility="6 months through 65 completed years; known mapped sex; known pregnancy status for females aged 12 years or older",
      meaning="WHO 2024 Table 2; no automatic altitude or smoking adjustment"))
}
.clinicalPositive <- function(names,zero=FALSE) list(and=lapply(names,function(n).formulaTest(n,if(zero) ">=" else ">",0)))
.clinicalNonnegative <- function(variable,unit) .formulaDerive(list(x=variable),
  .formulaIf(.formulaTest("x",">=",0),.formulaCol("x")),unit)
.clinicalPower <- function(variable,power,scale=1) .formulaDerive(list(x=variable),
  .formulaIf(.formulaTest("x",">",0),.formulaOp("*",.formulaCol("x"),.formulaLit(scale))),"1",
  omop_number_spec(transform=list(omop_number_transform("log"),
    omop_number_transform("affine",factor=power),omop_number_transform("exp"))))

#' Clinical formulas and reference categories as private numeric declarations
#'
#' These versioned constructors expand into existing numeric operations. All
#' patient computation stays on the server and final releases use the existing
#' release gate. Inputs bind at their presented stage, preserving explicit unit
#' conversions. Sources and selection windows must be aligned by the protocol.
#'
#' @param total_cholesterol,hdl,triglycerides Selected lipid variables in matching
#'   coordinate:mg_dl or coordinate:mmol_l.
#' @param qt,rr QT and RR intervals in coordinate:milliseconds or
#'   coordinate:seconds. QTc retains the QT coordinate.
#' @param weight,height Weight in coordinate:kg; height in coordinate:cm or
#'   coordinate:metres.
#' @param method QTc: bazett or fridericia. BSA: mosteller or dubois.
#' @param calcium,albumin Total calcium and albumin: respectively coordinate:mg_dl
#'   and coordinate:g_dl, or coordinate:mmol_l and coordinate:g_l.
#' @param sodium,chloride,bicarbonate,potassium Selected electrolyte variables in
#'   matching coordinate:mmol_l or coordinate:meq_l. NULL potassium omits it.
#' @param hba1c HbA1c in coordinate:hba1c_percent (NGSP/DCCT) or
#'   coordinate:hba1c_mmol_mol (IFCC).
#' @param haemoglobin Selected haemoglobin in coordinate:g_l or coordinate:g_dl.
#' @param age Completed calendar months from omop_age_at at the selected
#'   haemoglobin observation, using a first/last/nth selector with missing=keep,
#'   or age at index with a day-zero haemoglobin selection.
#' @param sex Categorical variable explicitly mapped to equation sex by the study.
#' @param sex_map Named list female and male containing disjoint known category
#'   identities, as for omop_formula_egfr_ckdepi2021.
#' @param pregnancy Numeric variable in unit 1: 0 = known not pregnant, 1/2/3 =
#'   known trimester. NULL means unknown; the public string "not_pregnant" asserts
#'   the study excludes pregnancy. Unknown/invalid values produce NA for females
#'   aged 12 or older. Sex and pregnancy must refer to the haemoglobin anchor.
#' @param result Anaemia result: category (ordered anaemia/not_anaemia), threshold
#'   (g/L), or difference (haemoglobin minus threshold, g/L).
#' @param version Installed exact formula version, currently 1.0.0.
#' @return An ordinary numeric or ordered-category variable with immutable formula
#'   provenance. Apply omop_number to numeric results for conversions, rounding,
#'   bins and categories; use ordinary numeric dependencies for further formulas.
#' @details
#' Friedewald uses TG/5 in mg/dL and TG/2.2 in mmol/L, strictly below TG 400 mg/dL
#' or 4.5 mmol/L. The study must establish fasting suitability and absence of
#' chylomicronaemia. Negative LDL estimates become NA. QTc uses the square root
#' (Bazett) or cube root (Fridericia) of RR in seconds. Mosteller and DuBois BSA
#' use centimetres and kilograms. Corrected calcium uses 0.8*(4-albumin) in
#' mg/dL/g/dL or 0.02*(40-albumin) in mmol/L/g/L; this conventional estimate is
#' not measured ionized calcium and can be inaccurate with altered protein or pH.
#' Anion gap includes potassium only when supplied; negative gaps are retained.
#'
#' HbA1c ranges use ADA 2026 boundaries 5.7/6.5 percent or 39/48 mmol/mol directly,
#' without rounding or converting between the two published unit conventions.
#' Boundaries belong to the higher category. These nonpregnant diagnostic ranges
#' do not establish a diagnosis by themselves.
#'
#' WHO 2024 Table 2 anaemia cutoffs in g/L are 105 (6-23 months), 110 (24-59
#' months), 115 (5-11 years), 120 (12-14 years and nonpregnant women 15-65 years),
#' 130 (men 15-65 years), and 110/105/110 in pregnancy trimesters 1/2/3.
#' Age below 6 months or 66 years and above has no supported threshold and gives
#' NA. Unknown sex and unknown pregnancy when needed give NA. No altitude or
#' smoking correction is inferred; supply appropriately adjusted haemoglobin
#' when the protocol requires it. Equality with a cutoff is not anaemia.
#'
#' Missing/invalid arithmetic becomes private NA; unavailable inputs retain
#' unavailability. Numeric results compose with the existing numeric presentation
#' and same-event expression facilities. Independently selected source values
#' do not imply contemporaneity.
#' @references
#' ESC/EAS 2016, doi:10.1016/j.atherosclerosis.2016.08.018 (Friedewald).
#' FDA ICH E14, section 3.1.1 (QTc).
#' Mosteller 1987, doi:10.1056/NEJM198710223171717; DuBois and DuBois 1916,
#' as reproduced in the eviQ Body Surface Area Calculator.
#' KDOQI Bone Metabolism guideline 6 (corrected calcium).
#' Kraut and Madias 2007, doi:10.2215/CJN.03020906 (anion gap).
#' ADA Standards of Care 2026, doi:10.2337/dc26-S002, Tables 2.1-2.2 (HbA1c).
#' WHO 2024, ISBN 9789240088542, Table 2 (anaemia).
#' @examples
#' # Illustrative protocol identifiers: replace concepts and source units with
#' # the study's validated declarations. These are recipes, not patient values.
#' lab <- function(concept, coordinate) {
#'   event <- omop_event("measurement", concept, unit = omop_unit(9001L))
#'   value <- omop_variable(event = event,
#'     reducer = omop_reduce("first_value", missing = "keep"))
#'   omop_number(value, omop_number_spec(
#'     unit = omop_number_unit("unit:9001", coordinate, 1)))
#' }
#' ldl <- omop_formula_ldl_friedewald(lab(1L, "coordinate:mg_dl"),
#'   lab(2L, "coordinate:mg_dl"), lab(3L, "coordinate:mg_dl"))
#' # TC=200, HDL=50, TG=150 -> LDL=120 mg/dL; TG=400 -> NA.
#' qtc <- omop_formula_qtc(lab(4L, "coordinate:milliseconds"),
#'   lab(5L, "coordinate:seconds"), method = "bazett")
#' # QT=400 ms, RR=0.64 s -> Bazett QTc=500 ms.
#' qtc_f <- omop_formula_qtc(lab(4L, "coordinate:milliseconds"),
#'   lab(5L, "coordinate:seconds"), method = "fridericia")
#' # The same intervals give Fridericia QTc=464.158883 ms.
#' bsa <- omop_formula_bsa(lab(6L, "coordinate:kg"),
#'   lab(7L, "coordinate:cm"), method = "mosteller")
#' # Weight=80 kg, height=180 cm -> Mosteller BSA=2 m2.
#' bsa_d <- omop_formula_bsa(lab(6L, "coordinate:kg"),
#'   lab(7L, "coordinate:cm"), method = "dubois")
#' # The same height/weight give DuBois BSA=1.996421 m2.
#' corrected <- omop_formula_corrected_calcium(lab(8L, "coordinate:mg_dl"),
#'   lab(9L, "coordinate:g_dl"))
#' # Calcium=7.7 mg/dL, albumin=1.9 g/dL -> 9.38 mg/dL.
#' gap <- omop_formula_anion_gap(lab(10L, "coordinate:mmol_l"),
#'   lab(11L, "coordinate:mmol_l"), lab(12L, "coordinate:mmol_l"))
#' # Sodium=140, chloride=104, bicarbonate=24 -> gap=12 mmol/L.
#' gap_k <- omop_formula_anion_gap(lab(10L, "coordinate:mmol_l"),
#'   lab(11L, "coordinate:mmol_l"), lab(12L, "coordinate:mmol_l"),
#'   potassium = lab(15L, "coordinate:mmol_l"))
#' # With potassium=4 mmol/L the gap is 16 mmol/L.
#' glycaemia <- omop_formula_hba1c_category(lab(13L, "coordinate:hba1c_percent"))
#' # HbA1c=5.7 -> prediabetes_range; 6.5 -> diabetes_range.
#' glycaemia_ifcc <- omop_formula_hba1c_category(
#'   lab(13L, "coordinate:hba1c_mmol_mol"))
#' # IFCC HbA1c=39 -> prediabetes_range; 48 -> diabetes_range.
#' hb <- lab(14L, "coordinate:g_l")
#' age <- omop_age_at(omop_anchor(hb$event, which = "first", scope = "episode"),
#'   unit = "months")
#' anaemia <- omop_formula_anaemia_who(hb, age,
#'   omop_variable(table = "person", column = "gender_concept_id"),
#'   list(female = "concept:8532", male = "concept:8507"),
#'   pregnancy = "not_pregnant")
#' # A 24-month-old with Hb=109 g/L is anaemic; Hb=110 g/L is not.
#' recipe_to_plan(omop_recipe(variables = list(ldl = ldl, qtc = qtc, bsa = bsa,
#'   calcium = corrected, gap = gap, glycaemia = glycaemia, anaemia = anaemia)),
#'   version = 2)
#' @export
omop_formula_ldl_friedewald <- function(total_cholesterol,hdl,triglycerides,version="1.0.0") {
  .formulaVersion(version)
  unit<-.formulaUnit(total_cholesterol,c("coordinate:mg_dl","coordinate:mmol_l"),"/total_cholesterol")
  .formulaUnit(hdl,unit,"/hdl");.formulaUnit(triglycerides,unit,"/triglycerides")
  mg<-unit=="coordinate:mg_dl"
  good<-list(and=c(.clinicalPositive(c("tc","hdl","tg"),TRUE)$and,
    list(.formulaTest("tg","<",if(mg)400 else 4.5))))
  expr<-.formulaOp("-",.formulaOp("-",.formulaCol("tc"),.formulaCol("hdl")),
    .formulaOp("/",.formulaCol("tg"),.formulaLit(if(mg)5 else 2.2)))
  value<-.formulaDerive(list(tc=total_cholesterol,hdl=hdl,tg=triglycerides),.formulaIf(good,expr),unit)
  .formulaStamp(.clinicalNonnegative(value,unit),"ldl_friedewald",list(unit=unit))
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_qtc <- function(qt,rr,method=c("bazett","fridericia"),version="1.0.0") {
  .formulaVersion(version);method<-match.arg(method)
  unit<-.formulaUnit(qt,c("coordinate:milliseconds","coordinate:seconds"),"/qt")
  rr_unit<-.formulaUnit(rr,c("coordinate:milliseconds","coordinate:seconds"),"/rr")
  denominator<-.clinicalPower(rr,if(method=="bazett").5 else 1/3,
    if(rr_unit=="coordinate:milliseconds").001 else 1)
  value<-.formulaDerive(list(qt=qt,d=denominator),.formulaIf(.clinicalPositive(c("qt","d")),
    .formulaOp("/",.formulaCol("qt"),.formulaCol("d"))),unit)
  .formulaStamp(value,"qtc",list(method=method,qt_unit=unit,rr_unit=rr_unit))
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_bsa <- function(weight,height,method=c("mosteller","dubois"),version="1.0.0") {
  .formulaVersion(version);method<-match.arg(method)
  .formulaUnit(weight,"coordinate:kg","/weight")
  height_unit<-.formulaUnit(height,c("coordinate:cm","coordinate:metres"),"/height")
  cm<-if(height_unit=="coordinate:metres")100 else 1
  if(method=="mosteller") {
    expr<-.formulaOp("/",.formulaOp("*",.formulaOp("*",.formulaCol("h"),.formulaLit(cm)),.formulaCol("w")),.formulaLit(3600))
    value<-.formulaDerive(list(w=weight,h=height),.formulaIf(.clinicalPositive(c("w","h")),expr),
      "coordinate:m2",omop_number_spec(transform=omop_number_transform("sqrt")))
  } else {
    expr<-.formulaOp("*",.formulaLit(.007184),.formulaOp("*",.formulaCol("w"),.formulaCol("h")))
    value<-.formulaDerive(list(w=.clinicalPower(weight,.425),h=.clinicalPower(height,.725,cm)),expr,"coordinate:m2")
  }
  .formulaStamp(value,"bsa",list(method=method,height_unit=height_unit))
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_corrected_calcium <- function(calcium,albumin,version="1.0.0") {
  .formulaVersion(version)
  unit<-.formulaUnit(calcium,c("coordinate:mg_dl","coordinate:mmol_l"),"/calcium")
  mg<-unit=="coordinate:mg_dl"
  .formulaUnit(albumin,if(mg)"coordinate:g_dl" else "coordinate:g_l","/albumin")
  correction<-.formulaOp("*",.formulaLit(if(mg).8 else .02),
    .formulaOp("-",.formulaLit(if(mg)4 else 40),.formulaCol("alb")))
  value<-.formulaDerive(list(ca=calcium,alb=albumin),.formulaIf(.clinicalPositive(c("ca","alb")),
    .formulaOp("+",.formulaCol("ca"),correction)),unit)
  .formulaStamp(.clinicalNonnegative(value,unit),"corrected_calcium",list(unit=unit))
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_anion_gap <- function(sodium,chloride,bicarbonate,potassium=NULL,version="1.0.0") {
  .formulaVersion(version)
  unit<-.formulaUnit(sodium,c("coordinate:mmol_l","coordinate:meq_l"),"/sodium")
  .formulaUnit(chloride,unit,"/chloride");.formulaUnit(bicarbonate,unit,"/bicarbonate")
  inputs<-list(na=sodium,cl=chloride,hco3=bicarbonate);cation<-.formulaCol("na")
  if(!is.null(potassium)) {
    .formulaUnit(potassium,unit,"/potassium");inputs$k<-potassium
    cation<-.formulaOp("+",cation,.formulaCol("k"))
  }
  expr<-.formulaOp("-",cation,.formulaOp("+",.formulaCol("cl"),.formulaCol("hco3")))
  value<-.formulaDerive(inputs,.formulaIf(.clinicalPositive(names(inputs),TRUE),expr),unit)
  .formulaStamp(value,"anion_gap",list(potassium_included=!is.null(potassium),unit=unit))
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_hba1c_category <- function(hba1c,version="1.0.0") {
  .formulaVersion(version)
  unit<-.formulaUnit(hba1c,c("coordinate:hba1c_percent","coordinate:hba1c_mmol_mol"),"/hba1c")
  cutpoints<-if(unit=="coordinate:hba1c_percent")c(5.7,6.5) else c(39,48)
  value<-.clinicalNonnegative(hba1c,unit)
  value<-omop_number_bins(value,breaks=c(-Inf,cutpoints,Inf),closed="left",
    labels=c("below_prediabetes","prediabetes_range","diabetes_range"))
  .formulaStamp(value,"hba1c_category",list(unit=unit))
}
.clinicalSexInputs <- function(sex,sex_map) {
  bad<-function().formulaReject("formula_sex_map","/sex_map","declare disjoint nonempty known female and male category identities.")
  if(!inherits(sex,"omop_variable")||!is.list(sex_map)||anyDuplicated(names(sex_map))||
    !setequal(names(sex_map),c("female","male")))bad()
  keys<-lapply(sex_map,function(x)unlist(x,use.names=FALSE))
  if(any(!vapply(keys,function(x)is.character(x)&&length(x)>0L&&!anyNA(x)&&!anyDuplicated(x),logical(1)))||
    length(intersect(keys$female,keys$male))||any(grepl("^special:|^concept:0$|[*]",unlist(keys))))bad()
  for(k in keys)tryCatch(.categoryKeys(k,FALSE),error=function(e)bad())
  lapply(keys,function(k) {
    vars<-omop_category_indicators(sex,setNames(k,paste0("i",seq_along(k))),missing="propagate")
    .formulaDerive(unclass(vars),Reduce(function(a,b).formulaOp("+",a,b),lapply(names(vars),.formulaCol)),"1")
  })
}
.clinicalAgeCheck <- function(age,measurement) {
  a<-age$derived;r<-measurement$reducer;ref<-a$reference
  valid<-identical(a$kind,"age_at")&&identical(a$unit,"months")&&!isTRUE(a$bands)
  identity<-vapply(.numberEffective(age$number_spec)$pipeline,function(s) {
    s$kind=="transform"&&s$method=="identity" || s$kind=="round"&&s$method=="none" ||
      s$kind=="fixed_unit"&&s$from=="months"&&s$to=="months"&&s$factor==1&&s$offset==0
  },logical(1))
  at_index<-identical(ref,"index")&&identical(r$window$anchor,"index")&&
    identical(as.numeric(r$window$start),0)&&identical(as.numeric(r$window$end),0)
  maps<-Filter(function(s)s$kind=="event_unit",.numberEffective(measurement$number_spec)$pipeline)
  shared<-!inherits(ref,"omop_anchor")||!length(maps)||all(vapply(maps,function(s)
    identical(.jcsCanonical(.v2_plain_value(s$spec)),.jcsCanonical(.v2_plain_value(ref$event$unit))),logical(1)))
  selected<-inherits(ref,"omop_anchor")&&r$fn %in% c("first_value","last_value","nth_value")&&
    identical(r$missing,"keep")&&identical(ref$field,"start")&&identical(ref$scope,"episode")&&
    identical(ref$which,switch(r$fn,first_value="first",last_value="last",nth_value="nth"))&&
    identical(.v2_plain_value(ref$event),.v2_plain_value(measurement$event))&&
    identical(.v2_plain_value(ref$search),.v2_plain_value(r$window))&&
    (r$fn!="nth_value"||identical(ref$n,r$n))
  if(!isTRUE(valid&&all(identity)&&shared&&(at_index||selected)))
    .formulaReject("formula_age_anchor","/age","declare unchanged completed months at the selected haemoglobin anchor; put source-unit maps on the shared event.")
}
#' @rdname omop_formula_ldl_friedewald
#' @export
omop_formula_anaemia_who <- function(haemoglobin,age,sex,sex_map,pregnancy=NULL,
  result=c("category","threshold","difference"),version="1.0.0") {
  .formulaVersion(version);result<-match.arg(result)
  unit<-.formulaUnit(haemoglobin,c("coordinate:g_l","coordinate:g_dl"),"/haemoglobin")
  .formulaUnit(age,"months","/age");.clinicalAgeCheck(age,haemoglobin)
  sexes<-.clinicalSexInputs(sex,sex_map)
  inputs<-list(age=age,f=sexes$female,m=sexes$male)
  pregnant<-if(is.null(pregnancy)) .formulaLit(NULL) else if(identical(pregnancy,"not_pregnant")) .formulaLit(0) else {
    .formulaUnit(pregnancy,"1","/pregnancy");inputs$p<-pregnancy;.formulaCol("p")
  }
  inputs$p<-.formulaDerive(if(!is.null(inputs$p))list(p=inputs$p) else list(age=age),pregnant,"1")
  female<-.formulaIf(.formulaTest("p","==",0),.formulaLit(120),
    .formulaIf(.formulaTest("p","in",c(1,3)),.formulaLit(110),
      .formulaIf(.formulaTest("p","==",2),.formulaLit(105))))
  older<-.formulaIf(.formulaTest("f","==",1),female,
    .formulaIf(.formulaTest("age","<",180),.formulaLit(120),.formulaLit(130)))
  threshold<-.formulaIf(.formulaTest("age","<",24),.formulaLit(105),
    .formulaIf(.formulaTest("age","<",60),.formulaLit(110),
      .formulaIf(.formulaTest("age","<",144),.formulaLit(115),older)))
  known_sex<-list(or=list(list(and=list(.formulaTest("f","==",1),.formulaTest("m","==",0))),
    list(and=list(.formulaTest("f","==",0),.formulaTest("m","==",1)))))
  good<-list(and=list(.formulaTest("age",">=",6),.formulaTest("age","<",792),known_sex))
  value<-.formulaDerive(inputs,.formulaIf(good,threshold),"coordinate:g_l")
  if(result!="threshold") {
    delta<-.formulaOp("-",.formulaOp("*",.formulaCol("hb"),.formulaLit(if(unit=="coordinate:g_dl")10 else 1)),.formulaCol("t"))
    value<-.formulaDerive(list(hb=haemoglobin,t=value),.formulaIf(.formulaTest("hb",">",0),delta),"coordinate:g_l")
    if(result=="category")value<-omop_number_bins(value,breaks=c(-Inf,0,Inf),closed="left",labels=c("anaemia","not_anaemia"))
  }
  .formulaStamp(value,"anaemia_who",list(sex_map=sex_map,pregnancy=if(is.null(pregnancy))"unknown" else if(is.character(pregnancy))pregnancy else "per_person_trimester_code",
    result=result,haemoglobin_unit=unit,age_convention="completed months at haemoglobin measurement"))
}
