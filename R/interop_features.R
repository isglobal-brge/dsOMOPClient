#' Import FeatureExtraction settings and construct covariates
#'
#' Accepts FeatureExtraction 3.14.0 prespecified or detailed settings objects,
#' JSON text or a client-side JSON file. Template names are matched to the pinned
#' catalogue; supplied R functions and SQL are never executed. Select explicit
#' covariates using public vocabulary IDs (or a study's upstream covariateRef).
#' Person values remain private in ordinary indexed recipes.
#' Numeric variables select the declared full unit ID even when upstream's
#' modulo encoding collides. Ambiguous containing observation periods produce
#' private missing observation-time values. Reference names describe the
#' selected declarations; they do not infer vocabulary labels or occurrence.
#' Annual settings support DomainConcept analyses and cannot be combined with
#' temporal/sequence modes. Post-coordinated covariates select the declared full
#' concept/value pair, retaining the upstream hash ID without selecting an
#' observed-population collision winner. This keeps each person's contribution
#' independent of other people. Colliding declarations require separate references.
#' @param settings FeatureExtraction settings or an omop_fe_settings object.
#' @return omop_feature_settings returns parsed analyses and temporal reference
#'   definitions. omop_fe_covariate returns a native recipe variable whose name
#'   contains the upstream covariate ID. omop_fe_references returns analysisRef,
#'   covariateRef and timeRef for the selected declarations.
#'   References describe declarations, so observed hash-collision counts are not
#'   returned. unitConceptId, valueAsConceptId and eventYear preserve the declared
#'   identities.
#' @export
omop_feature_settings <- function(settings) .fe_settings(settings, allow_file = TRUE)

#' @rdname omop_feature_settings
#' @param analysis_id FeatureExtraction analysis ID in this settings namespace.
#' @param concept_id Vocabulary concept ID (0 for non-concept covariates).
#' @param unit_concept_id Unit ID for numeric-value covariates.
#' @param range_group 1 below, 2 within, 3 above the recorded reference range.
#' @param value_as_concept_id Coded measurement/observation result concept ID.
#' @param value_id Category number for age group (floor(age/5)), calendar year,
#'   month, year*100+month, or care site. These have conceptId 0 in covariateRef.
#' @param time_id Temporal interval number (starting at 1) or upstream sequence
#'   bucket; demographics have no timeId. Sequence buckets follow upstream SQL
#'   FLOOR(DATEDIFF(part,event,index)/interval), including negative values.
#' @param event_year Event year when temporalAnnual is requested.
#' @export
omop_fe_covariate <- function(settings, analysis_id, concept_id = 0,
    unit_concept_id = NULL, range_group = NULL, value_as_concept_id = NULL,
    value_id = NULL, time_id = NULL, event_year = NULL) {
  settings <- omop_feature_settings(settings)
  analysis_id <- .fe_integer(analysis_id, "analysis_id", 0, 999)
  d <- Filter(function(x) x$analysisId == analysis_id, settings$analyses)
  if (length(d) != 1L) stop("The analysis is not enabled in these settings.", call. = FALSE)
  d <- d[[1L]]
  kind <- .fe_kind(d)
  concept_id <- .fe_integer(concept_id, "concept_id", 0)
  id <- .fe_id(analysis_id, concept_id, kind, unit_concept_id, range_group, value_as_concept_id, value_id)
  if (kind %in% c("constant", "category") && concept_id != 0)
    stop("Non-concept covariates require concept_id = 0.", call. = FALSE)
  if (length(d$filters$covariates) && !id %in% d$filters$covariates)
    stop("The covariate ID is excluded by includedCovariateIds.", call. = FALSE)
  timed <- nzchar(d$domainTable %||% "")
  if (timed && (settings$temporal || settings$temporalSequence)) {
    time_id <- .fe_integer(time_id, "time_id")
    if (settings$temporal && !time_id %in% settings$timeRef$timeId)
      stop("Unknown temporal time_id.", call. = FALSE)
  } else if (!is.null(time_id)) stop("This covariate has no time_id.", call. = FALSE)
  if (settings$temporalAnnual && timed) event_year <- .fe_integer(event_year, "event_year", 1, 9999)
  else if (!is.null(event_year)) stop("event_year needs temporalAnnual.", call. = FALSE)
  derived <- list(kind = "feature_extraction",
    settings = as.character(jsonlite::toJSON(settings$source, auto_unbox = TRUE, null = "null", digits = NA)),
    analysis_id = analysis_id, concept_id = concept_id,
    unit_concept_id = unit_concept_id, range_group = range_group,
    value_as_concept_id = value_as_concept_id, value_id = value_id,
    time_id = time_id, event_year = event_year)
  derived <- derived[!vapply(derived, is.null, logical(1))]
  name <- paste0("fe_", format(id, scientific = FALSE, trim = TRUE),
    if (!is.null(time_id)) paste0("_t", if (time_id < 0) "m" else "", abs(time_id)),
    if (!is.null(event_year)) paste0("_y", event_year))
  .v2_variable("derived", derived = derived, name = name)
}

#' @rdname omop_feature_settings
#' @param variables List of variables constructed by omop_fe_covariate.
#' @export
omop_fe_references <- function(variables) {
  if (inherits(variables, "omop_variable")) variables <- list(variables)
  if (!is.list(variables) || !length(variables)) stop("Supply FE variables.", call. = FALSE)
  refs <- lapply(variables, function(v) {
    x <- v$derived
    if (!identical(x$kind, "feature_extraction")) stop("Only FE variables have FE references.", call. = FALSE)
    s <- omop_feature_settings(x$settings)
    d <- Filter(function(d) d$analysisId == x$analysis_id, s$analyses)[[1L]]
    id <- .fe_id(x$analysis_id, x$concept_id, .fe_kind(d), x$unit_concept_id,
      x$range_group, x$value_as_concept_id, x$value_id)
    kind <- .fe_kind(d)
    binary <- kind %in% c("concept", "category", "range", "value_concept") && d$sqlFileName != "ConceptCounts.sql"
    window_ref <- d$sqlFileName %in% c("DomainConcept.sql", "DomainConceptGroup.sql",
      "MeasurementRangeGroup.sql", "MeasObsValueAsConcept.sql")
    score_ref <- d$sqlFileName %in% c("CharlsonIndex.sql", "Dcsi.sql", "Chads2.sql", "Chads2Vasc.sql", "Hfrs.sql")
    start_ref <- if (!s$temporal && window_ref) {
      if (s$temporalSequence && !isTRUE(d$anyTimePrior)) s$sequence$sequenceStartDay else d$startDay
    } else NULL
    end_ref <- if (!s$temporal && (window_ref || score_ref)) {
      if (s$temporalSequence) s$sequence$sequenceEndDay else d$endDay
    } else NULL
    time <- s$timeRef
    if (!is.null(time)) time$namespace <- s$namespace
    list(covariate = data.frame(column = v$name, covariateId = id,
      covariateName = paste(d$analysisName, x$concept_id), analysisId = x$analysis_id,
      conceptId = x$concept_id, unitConceptId = x$unit_concept_id %||% NA_real_,
      valueAsConceptId = x$value_as_concept_id %||% NA_real_,
      timeId = x$time_id %||% NA_real_, eventYear = x$event_year %||% NA_real_, namespace = s$namespace),
      analysis = data.frame(analysisId = x$analysis_id, analysisName = d$analysisName,
        domainId = d$domainId, startDay = start_ref %||% NA_real_, endDay = end_ref %||% NA_real_,
        isBinary = if (binary) "Y" else "N",
        missingMeansZero = if (binary) NA_character_ else if (kind == "numeric") "N" else "Y",
        namespace = s$namespace), time = time,
      definition = as.character(jsonlite::toJSON(d, auto_unbox = TRUE, null = "null", digits = NA)))
  })
  cov <- do.call(rbind, lapply(refs, `[[`, "covariate"))
  if (anyDuplicated(cov[c("covariateId", "timeId", "eventYear", "namespace")]))
    stop("Selected FE declarations have colliding covariate IDs; keep unit/post-coordination identities separate.", call. = FALSE)
  definitions <- unique(data.frame(namespace = cov$namespace, analysisId = cov$analysisId,
    definition = vapply(refs, `[[`, "", "definition")))
  if (anyDuplicated(definitions[c("namespace", "analysisId")]))
    stop("One FeatureExtraction analysis ID has conflicting definitions; assign distinct detailed analysis IDs.", call. = FALSE)
  times <- Filter(Negate(is.null), lapply(refs, `[[`, "time"))
  time_columns <- unique(unlist(lapply(times, names), use.names = FALSE))
  times <- lapply(times, function(t) {
    for (n in setdiff(time_columns, names(t))) t[[n]] <- NA
    t[time_columns]
  })
  list(covariateRef = cov, analysisRef = unique(do.call(rbind, lapply(refs, `[[`, "analysis"))),
    timeRef = unique(do.call(rbind, times)))
}

#' Compute a FeatureExtraction covariate identifier
#' @inheritParams omop_fe_covariate
#' @param kind ID encoding: concept, numeric, range, value_concept, category or constant.
#' @return Exact numeric ID, within binary64 integer precision for OMOP INT concepts.
#' @export
omop_fe_id <- function(analysis_id, concept_id = 0,
    kind = c("concept", "numeric", "range", "value_concept", "category", "constant"),
    unit_concept_id = NULL, range_group = NULL, value_as_concept_id = NULL, value_id = NULL) {
  .fe_id(analysis_id, concept_id, match.arg(kind), unit_concept_id, range_group, value_as_concept_id, value_id)
}
