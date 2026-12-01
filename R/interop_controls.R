#' Declare a negative-control outcome
#'
#' A negative control is a study assumption (true relative risk 1), not a claim
#' established from the site's data. Concept sets are resolved privately at each
#' site; cohort inputs use the controller's existing cohort table.
#' @param outcome_id Study outcome identifier.
#' @param concepts Numeric concept IDs or an omop_concept_set without mappings.
#' @param cohort_id Existing outcome cohort ID; alternative to concepts.
#' @param domain OMOP event table for a concept outcome.
#' @param descendants,exclude_descendants Expand included/excluded concepts.
#' @param exclude Excluded concept IDs.
#' @return An omop_negative_control definition, containing no patient data.
#' @export
omop_negative_control <- function(outcome_id, concepts = NULL, cohort_id = NULL,
    domain = "condition_occurrence", descendants = TRUE, exclude = numeric(),
    exclude_descendants = TRUE) {
  outcome_id <- .v2_int(outcome_id, "outcome_id", min = 0)
  if (is.null(concepts) == is.null(cohort_id))
    stop("Supply exactly one of concepts or cohort_id.", call. = FALSE)
  if (!is.null(cohort_id)) {
    definition <- list(cohort_id = .v2_int(cohort_id, "cohort_id", min = 0))
  } else {
    if (inherits(concepts, "omop_concept_set")) {
      if (isTRUE(concepts$mapped) || !is.null(concepts$validity_policy))
        stop("Negative-control concept sets do not accept mappings or validity overrides.", call. = FALSE)
      descendants <- concepts$descendants
      exclude <- concepts$exclude %||% numeric()
      concepts <- concepts$concepts
      if (inherits(exclude, "omop_concept_set")) {
        if (isTRUE(exclude$mapped) || !is.null(exclude$validity_policy) || !is.null(exclude$exclude))
          stop("Nested exclusions and exclusion mappings are not supported.", call. = FALSE)
        exclude_descendants <- exclude$descendants
        exclude <- exclude$concepts
      }
    }
    definition <- list(concepts = .v2_ids(concepts, "concepts"),
      exclude = .v2_ids(exclude, "exclude", allow_empty = TRUE),
      descendants = .v2_flag(descendants, "descendants"),
      exclude_descendants = .v2_flag(exclude_descendants, "exclude_descendants"),
      domain = match.arg(domain, c("condition_occurrence", "drug_exposure",
        "procedure_occurrence", "measurement", "observation")))
  }
  structure(list(outcome_id = outcome_id, outcome_definition = definition,
    true_log_rr = 0), class = c("omop_negative_control", "list"))
}

.interop_controls <- function(controls) {
  if (inherits(controls, "omop_negative_control")) controls <- list(controls)
  if (!is.list(controls) || !length(controls) ||
      !all(vapply(controls, inherits, logical(1), "omop_negative_control")))
    stop("controls must contain omop_negative_control() definitions.", call. = FALSE)
  ids <- vapply(controls, function(x) as.character(x$outcome_id), character(1))
  if (anyDuplicated(ids)) stop("Control outcome IDs must be unique.", call. = FALSE)
  controls
}

#' Compute protected negative-control estimates at each site
#'
#' Uses the existing CohortMethod effect-estimate protection route separately
#' for each declared outcome. The result retains one log estimate and standard
#' error per site and outcome, including NA when protection prevents estimation.
#' It does not pool sites or fit a calibration distribution. Pass finite rows
#' from one site's analysis to EmpiricalCalibration on the client. Protection
#' changes the estimand/uncertainty; calibration does not undo that change.
#' @param controls One or more omop_negative_control definitions.
#' @param target_id,comparator_id Existing exposure cohort IDs.
#' @param analysis_id Analyst-declared analysis identifier.
#' @param params CohortMethod native parameters, including model and TAR settings.
#' @param symbol Resource symbol.
#' @param datasources DataSHIELD connections.
#' @return dsomop_result with per-site calibration input frames; protection
#'   labels and outcome definitions are retained in meta.
#' @export
ds.omop.negative_controls <- function(controls, target_id, comparator_id,
    analysis_id = 1L, params = list(), symbol = "omop", datasources = NULL) {
  controls <- .interop_controls(controls)
  target_id <- .v2_int(target_id, "target_id", min = 1)
  comparator_id <- .v2_int(comparator_id, "comparator_id", min = 1)
  analysis_id <- .v2_int(analysis_id, "analysis_id", min = 0)
  if (target_id == comparator_id) stop("Target and comparator must differ.", call. = FALSE)
  if (!is.list(params) || any(c("outcome_definition", "outcome_concept_id") %in% names(params)))
    stop("Outcome parameters come from controls.", call. = FALSE)
  runs <- lapply(controls, function(control) {
    p <- params
    p$outcome_definition <- as.character(jsonlite::toJSON(control$outcome_definition,
      auto_unbox = TRUE, null = "null", digits = NA))
    ds.omop.analysis.run("cm.effect_estimate", params = p,
      cohort = list(target_id, comparator_id), type = "split", symbol = symbol,
      datasources = datasources)
  })
  sites <- names(runs[[1L]]$per_site)
  if (!all(vapply(runs, function(x) identical(names(x$per_site), sites), logical(1))))
    stop("Control results have inconsistent site identities.", call. = FALSE)
  frames <- lapply(stats::setNames(sites, sites), function(site) {
    do.call(rbind, lapply(seq_along(controls), function(i) {
      x <- runs[[i]]$per_site[[site]]
      value <- se <- NA_real_
      if (is.data.frame(x) && all(c("arm", "log_estimate", "se_log_estimate") %in% names(x)) &&
          nrow(x) == 2L && setequal(x$arm, c("target", "comparator")) &&
          identical(x$log_estimate[1L], x$log_estimate[2L]) &&
          identical(x$se_log_estimate[1L], x$se_log_estimate[2L])) {
        value <- x$log_estimate[1L]; se <- x$se_log_estimate[1L]
      }
      data.frame(analysis_id = analysis_id, target_id = target_id,
        comparator_id = comparator_id, outcome_id = controls[[i]]$outcome_id,
        log_rr = value, se_log_rr = se, true_log_rr = 0)
    }))
  })
  dsomop_result(per_site = frames, meta = list(controls = controls,
    protection = stats::setNames(lapply(runs, function(x) x$meta$protection),
      vapply(controls, function(x) as.character(x$outcome_id), character(1))),
    estimand = "Protected native CohortMethod estimates; calibrate separately by site and analysis."))
}

#' Select calibration inputs from released physical CohortMethod results
#' @param result A dsomop_result returned by ds.omop.ohdsi.results("cm_result").
#' @param controls Declared negative controls.
#' @return Named per-site data frames preserving database and study identities,
#'   with true_log_rr = 0. Unavailable estimates stay NA.
#' @export
omop_calibration_inputs <- function(result, controls) {
  controls <- .interop_controls(controls)
  if (!inherits(result, "dsomop_result") || !is.list(result$per_site))
    stop("Supply per-site released CohortMethod results.", call. = FALSE)
  ids <- vapply(controls, function(x) as.character(x$outcome_id), character(1))
  lapply(result$per_site, function(x) {
    required <- c("analysis_id", "target_id", "comparator_id", "outcome_id", "log_rr", "se_log_rr")
    if (!is.data.frame(x) || !all(required %in% names(x)))
      stop("CohortMethod results need complete study identities, log_rr and se_log_rr.", call. = FALSE)
    keys <- c(intersect(c("database_id", "target_comparator_id"), names(x)), required[1:4])
    if (anyDuplicated(x[keys])) stop("Calibration identities must be unique within each site.", call. = FALSE)
    out <- x[as.character(x$outcome_id) %in% ids, c(keys, "log_rr", "se_log_rr"), drop = FALSE]
    out$true_log_rr <- rep(0, nrow(out))
    out
  })
}
