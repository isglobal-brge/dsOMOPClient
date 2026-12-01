#' HAS-BLED and Elixhauser clinical scores
#'
#' @param components Named list of nine aligned unit-1 numeric variables:
#'   hypertension, renal, liver, stroke, bleeding, labile_inr, elderly, drugs,
#'   alcohol. Each must contain 0 (absent), 1 (present) or missing.
#' @return An ordinary numeric variable containing HAS-BLED, range 0--9.
#'   Unknown or nonbinary components produce private NA, not zero.
#' @details
#' HAS-BLED assigns one point per component. The component definitions are
#' uncontrolled systolic pressure >160 mmHg; abnormal renal function
#' (dialysis, transplant or creatinine >200 micromol/L); abnormal liver
#' function (cirrhosis or bilirubin >2 times the upper limit with AST/ALT/ALP
#' >3 times the upper limit); prior stroke; bleeding history/predisposition;
#' labile INR (unstable/high INR or time in therapeutic range <60%);
#' age >65 years; antiplatelet/NSAID use; and excessive alcohol (at least
#' 8 drinks/week in the ESC 2020 definition). Both renal/liver and drugs/alcohol
#' contribute separately. Bind these to the study's assessment time and
#' observation policy. Diagnosis presence alone cannot establish control,
#' labile INR, drug exposure or alcohol use, so all components are explicit.
#' Equivalent construction: omop_score("has_bled", components=components).
#'
#' omop_score("elixhauser") computes the van Walraven weighted Elixhauser
#' index from condition_occurrence on/before the index (or reference_date).
#' Uses Quan ICD-10 categories mapped to standard SNOMED through valid local
#' Maps-to relationships, with descendants; CHF and chronic pulmonary disease
#' additionally reuse OHDSI FeatureExtraction Charlson concept roots. Negative
#' weights are retained. Uncomplicated diabetes/hypertension and nonmetastatic
#' solid tumour are suppressed when the corresponding complicated/metastatic
#' category is present. This is a condition-history adaptation: no inpatient
#' DRG or present-on-admission exclusions. It is the original van Walraven
#' weighting, not the later AHRQ refined mortality/readmission indices.
#' Requires an installed local ICD10/ICD10CM-to-SNOMED vocabulary; no mappings
#' refuses rather than producing an all-zero score. Incomplete vocabulary can
#' miss categories. The server's clinical/elixhauser.csv is independently
#' transcribed from Quan (2005), Table 2, and van Walraven (2009)'s point table;
#' clinical/README.md records the provenance and the reproducible build script.
#'
#' Both scores use existing numeric presentation and the existing final release
#' gate; no person-level component or score is returned to the client.
#' @references
#' Pisters et al. (2010), Chest 138:1093--1100, doi:10.1378/chest.10-0134.
#' ESC 2020 atrial fibrillation guideline, Table 10,
#' \url{https://academic.oup.com/eurheartj/article/42/5/373/5899003}.
#' van Walraven et al. (2009), Medical Care 47:626--633,
#' doi:10.1097/MLR.0b013e31819432e5.
#' Quan et al. (2005), Medical Care 43:1130--1139,
#' doi:10.1097/01.mlr.0000182534.19832.83.
#' OHDSI FeatureExtraction CharlsonIndex.sql, commit
#' 53266f0233c2ee7cae127e8669ad35b0d60406ae.
#' @examples
#' # Illustrative local observation concepts storing the nine binary components;
#' # replace these with the study's adjudicated component concepts and anchors.
#' component_names <- c("hypertension", "renal", "liver", "stroke", "bleeding",
#'   "labile_inr", "elderly", "drugs", "alcohol")
#' components <- setNames(lapply(seq_along(component_names), function(i) {
#'   omop_number_flag(omop_variable(
#'     event = omop_event("observation", 2000000000L + i),
#'     reducer = omop_reduce("last_value", missing = "keep")),
#'     op = "eq", thresholds = 1)
#' }), component_names)
#' # A measured component can replace an adjudicated observation.
#' high_bp <- omop_number_flag(omop_variable(
#'   event = omop_event("measurement", 3004249, unit = omop_unit(8876)),
#'   reducer = omop_reduce("last_value")), op = "gt", thresholds = 160)
#' components$hypertension <- high_bp
#' has_bled <- omop_score("has_bled", components = components)
#' # Example known answer: hypertension + renal + elderly + drugs = 4.
#' elix <- omop_score("elixhauser", reference_date = "2020-01-01")
#' # CHF (7), obesity (-4), depression (-3): index 0.
#' @export
omop_has_bled <- function(components) {
  required<-c("hypertension","renal","liver","stroke","bleeding","labile_inr","elderly","drugs","alcohol")
  if(!is.list(components)||anyDuplicated(names(components))||!setequal(names(components),required))
    .numberReject("HAS-BLED requires the nine named binary component declarations.","number_dependency_invalid")
  components<-components[required]
  for(n in required).formulaUnit(components[[n]],"1",paste0("/components/",n))
  valid<-list(and=lapply(required,function(n)list(or=list(.formulaTest(n,"==",0),.formulaTest(n,"==",1)))))
  sum<-Reduce(function(a,b).formulaOp("+",a,b),lapply(required,.formulaCol))
  .formulaDerive(components,.formulaIf(valid,sum),"1")
}
