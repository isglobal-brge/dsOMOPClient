# Maintainer-only additions to the public 48-person questionnaire fixture.
# Each named resource is independent; no chapter edits or inspects private rows.
book_advanced_data <- function(db, resource) {
  stopifnot(resource %in% c("clinical", "growth", "medicines", "ohdsi"))
  concept <- function(id, name, domain, vocabulary = "Questionnaire", code = as.character(id),
                      class = domain, standard = "S") {
    DBI::dbWriteTable(db, "concept", data.frame(concept_id = id, concept_name = name,
      domain_id = domain, vocabulary_id = vocabulary, concept_class_id = class,
      standard_concept = standard, concept_code = code, valid_start_date = "1970-01-01",
      valid_end_date = "2099-12-31", invalid_reason = NA_character_), append = TRUE)
  }
  DBI::dbWriteTable(db, "condition_occurrence", data.frame(condition_occurrence_id = integer(),
    person_id = integer(), condition_concept_id = integer(), condition_start_date = character(),
    condition_end_date = character(), condition_type_concept_id = integer()))
  DBI::dbWriteTable(db, "procedure_occurrence", data.frame(procedure_occurrence_id = integer(),
    person_id = integer(), procedure_concept_id = integer(), procedure_date = character(),
    procedure_type_concept_id = integer()))
  if (!DBI::dbExistsTable(db, "concept_relationship"))
    DBI::dbWriteTable(db, "concept_relationship", data.frame(concept_id_1 = integer(),
      concept_id_2 = integer(), relationship_id = character(), valid_start_date = character(),
      valid_end_date = character(), invalid_reason = character()))
  DBI::dbWriteTable(db, "relationship", data.frame(relationship_id = "Maps to",
    relationship_name = "Maps to", is_hierarchical = "0", defines_ancestry = "0",
    reverse_relationship_id = "Mapped from", relationship_concept_id = 0L))
  if (!DBI::dbExistsTable(db, "concept_synonym"))
    DBI::dbWriteTable(db, "concept_synonym", data.frame(concept_id = integer(),
      concept_synonym_name = character(), language_concept_id = integer()))
  if (resource == "clinical") {
    concept(c(980001L, 980002L, 980003L, 980004L),
      c("Teaching total cholesterol", "Teaching HDL cholesterol", "Teaching triglycerides", "Teaching height"),
      "Measurement")
    concept(c(8840L, 8582L), c("milligram per deciliter", "centimeter"), "Unit", "UCUM",
      c("mg/dL", "cm"))
    DBI::dbExecute(db, "ALTER TABLE measurement ADD COLUMN measurement_datetime TEXT")
    for (j in 1:4) DBI::dbWriteTable(db, "measurement", data.frame(
      measurement_id = j * 1000L + 1:48, person_id = 1:48, measurement_concept_id = 980000L + j,
      measurement_date = "2020-06-01", measurement_type_concept_id = 0L,
      value_as_number = if (j == 3L) rep(c(150, 200, 400, NA), each = 12) else c(200, 50, 0, 180)[j],
      unit_concept_id = if (j == 4L) 8582L else 8840L), append = TRUE)
    concept(970001L, "Teaching serum creatinine", "Measurement")
    scr <- data.frame(measurement_id = 5000L + 1:96, person_id = rep(1:48, 2),
      measurement_concept_id = 970001L, measurement_date = rep(c("2020-06-01", "2020-06-03"), each = 48),
      measurement_datetime = rep(c("2020-06-01 08:00:00", "2020-06-03 08:00:00"), each = 48),
      measurement_type_concept_id = 0L, value_as_number = c(rep(1, 48), rep(c(1, 1.3, 2, 3), each = 12)),
      unit_concept_id = 8840L)
    DBI::dbWriteTable(db, "measurement", scr, append = TRUE)
    # Explicit, adjudicated numeric components, all at the same assessment.
    component_names <- c("hypertension", "renal", "liver", "stroke", "bleeding", "labile INR",
      "elderly", "drugs", "alcohol")
    concept(989001L, "Teaching dimensionless unit", "Unit")
    DBI::dbExecute(db, "ALTER TABLE observation ADD COLUMN unit_concept_id INTEGER")
    concept(981001:981009, paste("Teaching adjudicated", component_names), "Observation")
    for (j in 1:9) DBI::dbWriteTable(db, "observation", data.frame(
      observation_id = j * 1000L + 1:48, person_id = 1:48, observation_concept_id = 981000L + j,
      observation_date = "2020-06-01", observation_type_concept_id = 0L,
      value_as_number = if (j == 2L) rep(c(1, 0, NA, 1), each = 12) else c(1, 1, 0, 0, 0, 0, 0, 1, 0)[j],
      value_as_concept_id = NA_integer_, unit_concept_id = 989001L), append = TRUE)
    concept(c(982001L, 982002L, 982003L), c("Teaching obesity code", "Teaching liver code", "Teaching depression code"),
      "Condition", "ICD10", c("E66", "K70", "F32"), "Clinical Finding", NA_character_)
    concept(c(983001L, 983002L, 983003L), c("Teaching obesity", "Teaching liver disease", "Teaching depression"),
      "Condition", "SNOMED", class = "Clinical Finding")
    DBI::dbWriteTable(db, "concept_relationship", data.frame(concept_id_1 = 982001:982003,
      concept_id_2 = 983001:983003, relationship_id = "Maps to", valid_start_date = "1970-01-01",
      valid_end_date = "2099-12-31", invalid_reason = NA_character_), append = TRUE)
    DBI::dbWriteTable(db, "condition_occurrence", data.frame(condition_occurrence_id = 1:36,
      person_id = 1:36, condition_concept_id = rep(983001:983003, each = 12),
      condition_start_date = "2019-12-01", condition_end_date = "2019-12-01",
      condition_type_concept_id = 0L), append = TRUE)
  }
  if (resource == "growth") {
    DBI::dbExecute(db, "UPDATE person SET year_of_birth = 2018, month_of_birth = 1, day_of_birth = 1")
    DBI::dbExecute(db, "DELETE FROM measurement")
    concept(c(980004L, 8582L), c("Teaching length", "centimeter"), c("Measurement", "Unit"))
    DBI::dbWriteTable(db, "measurement", data.frame(measurement_id = 1:48, person_id = 1:48,
      measurement_concept_id = 980004L, measurement_date = "2020-01-02", measurement_type_concept_id = 0L,
      value_as_number = rep(c(82, 86.55, 90, 150), each = 12), unit_concept_id = 8582L), append = TRUE)
  }
  if (resource == "medicines") {
    DBI::dbExecute(db, "DELETE FROM drug_exposure")
    DBI::dbExecute(db, "ALTER TABLE drug_exposure ADD COLUMN quantity REAL")
    DBI::dbExecute(db, "ALTER TABLE drug_exposure ADD COLUMN route_concept_id INTEGER")
    concept(c(984001L, 984002L), c("Teaching ingredient A", "Teaching ingredient B"),
      "Drug", "RxNorm", class = "Ingredient")
    concept(984101L, "Teaching medicine B", "Drug", "RxNorm", class = "Clinical Drug")
    concept(8576L, "milligram", "Unit", "UCUM", "mg")
    DBI::dbWriteTable(db, "concept_ancestor", data.frame(ancestor_concept_id = c(984001L, 984002L),
      descendant_concept_id = c(950001L, 984101L), min_levels_of_separation = 1L,
      max_levels_of_separation = 1L), append = TRUE)
    DBI::dbWriteTable(db, "drug_strength", data.frame(drug_concept_id = c(950001L, 984101L),
      ingredient_concept_id = c(984001L, 984002L), amount_value = 500,
      amount_unit_concept_id = 8576L, numerator_value = NA_real_, numerator_unit_concept_id = NA_integer_,
      denominator_value = NA_real_, denominator_unit_concept_id = NA_integer_, box_size = NA_integer_,
      valid_start_date = "1970-01-01", valid_end_date = "2099-12-31", invalid_reason = NA_character_))
    DBI::dbWriteTable(db, "drug_exposure", data.frame(drug_exposure_id = 1:120,
      person_id = c(1:48, 1:48, 1:24), drug_concept_id = c(rep(950001L, 96), rep(984101L, 24)),
      drug_exposure_start_date = c(rep("2020-01-01", 48), rep("2020-01-06", 48), rep("2020-01-20", 24)),
      drug_exposure_end_date = c(rep("2020-01-10", 48), rep("2020-01-15", 48), rep("2020-01-21", 24)),
      drug_type_concept_id = 0L, days_supply = c(rep(10L, 96), rep(2L, 24)),
      quantity = c(rep(20, 48), rep(10, 48), rep(2, 24)), route_concept_id = 0L), append = TRUE)
    hip <- read.csv(system.file("derived/pregnancy_hip_concepts.csv", package = "dsOMOP"))
    lb <- hip$concept_id[hip$category == "LB"][1]
    gest <- hip$concept_id[which(hip$category == "PREG" & hip$gest_value == 30)][1]
    stopifnot(length(lb) == 1L, !is.na(lb), length(gest) == 1L, !is.na(gest))
    female <- DBI::dbGetQuery(db, "SELECT person_id FROM person WHERE gender_concept_id = 8532")$person_id
    DBI::dbWriteTable(db, "condition_occurrence", data.frame(condition_occurrence_id = seq_len(2 * length(female)),
      person_id = rep(female, 2), condition_concept_id = rep(c(gest, lb), each = length(female)),
      condition_start_date = rep(as.character(as.Date("2020-01-01") + c(210, 280)), each = length(female)),
      condition_end_date = rep(as.character(as.Date("2020-01-01") + c(210, 280)), each = length(female)),
      condition_type_concept_id = 0L), append = TRUE)
  }
  if (resource == "ohdsi") {
    DBI::dbExecute(db, "UPDATE person SET gender_concept_id = NULL WHERE person_id <= 12")
    DBI::dbWriteTable(db, "achilles_analysis", data.frame(analysis_id = 1L,
      analysis_name = "Number of persons", stratum_1_name = NA_character_, stratum_2_name = NA_character_,
      stratum_3_name = NA_character_, stratum_4_name = NA_character_, stratum_5_name = NA_character_))
    DBI::dbWriteTable(db, "achilles_results", data.frame(analysis_id = 1L, stratum_1 = NA_character_,
      stratum_2 = NA_character_, stratum_3 = NA_character_, stratum_4 = NA_character_,
      stratum_5 = NA_character_, count_value = 48L))
    DBI::dbWriteTable(db, "cohort_count", data.frame(cohort_id = 1L, cohort_subjects = 24L,
      cohort_entries = 24L, database_id = "database_1"))
    DBI::dbWriteTable(db, "target_counts", data.frame(database_id = "database_1",
      characterization_target_id = 1L, setting_id = "baseline", n_events = 48L, n_people = 24L))
    DBI::dbWriteTable(db, "cm_result", data.frame(database_id = "database_1", analysis_id = 1L,
      target_comparator_id = 5L, outcome_id = c(20L, 21L), target_subjects = 24L,
      comparator_subjects = 24L, target_outcomes = c(12L, 2L), comparator_outcomes = c(12L, 12L),
      log_rr = c(.1, -.1), se_log_rr = .2))
    DBI::dbWriteTable(db, "cm_target_comparator", data.frame(target_comparator_id = 5L,
      target_id = 1L, comparator_id = 2L))
    DBI::dbWriteTable(db, "cohort", data.frame(cohort_definition_id = rep(c(1L, 2L), each = 24),
      subject_id = 1:48, cohort_start_date = "2020-01-01", cohort_end_date = "2020-02-01"), overwrite = TRUE)
    DBI::dbWriteTable(db, "condition_occurrence", data.frame(condition_occurrence_id = 1:24,
      person_id = c(1:12, 25:36), condition_concept_id = 900201L,
      condition_start_date = "2020-01-15", condition_end_date = "2020-01-15",
      condition_type_concept_id = 0L), append = TRUE)
  }
  invisible(NULL)
}
