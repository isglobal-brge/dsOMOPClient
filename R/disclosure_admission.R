.omopRefuseClosedAnalysis <- function(name, assign = FALSE) {
  if (assign) return(invisible(TRUE))
  closed <- .omopClosedAnalyses()
  if (!grepl(":", name, fixed = TRUE)) name <- paste0("dsomop:", name)
  reason <- if (name %in% names(closed)) closed[[name]] else NULL
  if (!is.null(reason))
    stop("Closed: ", name, ". ", reason,
         " Server settings cannot enable this analyst release.", call. = FALSE)
  invisible(TRUE)
}

.omopRefuseClosedPhysical <- function(table) {
  closed <- c("c_analysis_ref", "c_covariate_ref", "c_covariates", "c_covariates_continuous", "c_dechallenge_rechallenge", "c_settings", "c_time_to_event", "cm_attrition", "cm_covariate_balance", "cm_diagnostics_summary", "cm_follow_up_dist", "cm_interaction_result", "cm_kaplan_meier_dist", "cm_result", "cm_shared_covariate_balance", "concept_sets", "es_cm_diagnostics_summary", "es_cm_result", "es_sccs_diagnostics_summary", "es_sccs_result", "incidence_rate", "included_source_concept", "orphan_concept", "outcome_def", "plp_attrition", "plp_calibration_summary", "plp_covariate_summary", "plp_diagnostic_summary", "plp_model_design", "plp_performances", "plp_threshold_summary", "resolved_concepts", "sccs_attrition", "sccs_covariate_result", "sccs_diagnostics_summary", "sccs_result", "tar_def", "target_def", "temporal_covariate_value", "temporal_covariate_value_dist")
  if (length(table) == 1L && any(vapply(closed, function(x)
      table == x || endsWith(table, paste0("_", x)), logical(1))))
    stop("Closed: physical OHDSI table ", table, ". No dsBase-equivalent public disclosure contract. This refusal cannot be disabled by server settings.", call. = FALSE)
  invisible(TRUE)
}
