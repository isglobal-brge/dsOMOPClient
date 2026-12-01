# Inverse for executable Circe operators. Unknown or conflicting native edits
# refuse instead of replaying stale imported JSON.
.circeNativeExport <- function(pop) {
  fail <- function() stop("unsupported_native_export: this native edit has no exact Circe representation.", call. = FALSE)
  idx <- pop[["index"]]
  if (is.null(idx) || is.null(idx$circe) || !is.null(pop$parent_id) || !is.null(pop$setop) ||
      !is.null(pop$match) || !is.null(pop$cohort_definition_id)) fail()
  if (!identical(idx$select, "all") || idx$offset != 0L || !isTRUE(idx$restrict_to_observation) ||
      !identical(idx$end, omop_end("observation_end")) ||
      (!is.null(pop$coverage) && !identical(.v2w_coverage(pop$coverage), .v2w_coverage(omop_coverage("unique"))))) fail()
  # Validate the executable wire declaration before translating an edited
  # object. The inverse must not silently discard malformed native options.
  tryCatch(recipe_to_plan(omop_recipe(populations = pop,
    outputs = omop_output("circe_export", rows = pop$id, format = "membership"))),
    error = function(e) fail())
  closed <- function(x, fields) { if (any(!names(x) %in% fields)) fail() }
  closed(idx$circe, names(.v2_schema_def("circe_index")$properties))
  sets <- list()
  items <- function(cs, excluded = FALSE) {
    closed(cs$circe, "union")
    if (!inherits(cs, "omop_concept_set") || !is.null(cs$exclude) && excluded) fail()
    if (!is.null(cs$validity_policy) && !identical(cs$validity_policy, "ohdsi-import-1")) fail()
    out <- lapply(as.list(cs$concepts), function(cid) list(concept = list(CONCEPT_ID = cid),
      isExcluded = excluded, includeDescendants = isTRUE(cs$descendants), includeMapped = isTRUE(cs$mapped)))
    for (part in cs$circe$union) { if (!is.null(part$exclude)) fail(); out <- c(out, items(part, excluded)) }
    if (!is.null(cs$exclude)) {
      e <- cs$exclude
      if (!inherits(e, "omop_concept_set")) e <- omop_concept_set(e)
      out <- c(out, items(e, TRUE))
    }; out
  }
  codeset <- function(cs) {
    if (!identical(cs$validity_policy, "ohdsi-import-1")) fail()
    x <- list(items = items(cs)); key <- .jcsCanonical(x)
    for (i in seq_along(sets)) if (identical(.jcsCanonical(sets[[i]]$expression), key)) return(i - 1L)
    id <- length(sets)
    sets[[id + 1L]] <<- list(id = id, name = paste0("Concept set ", id), expression = x)
    id
  }
  concepts <- function(ids) lapply(as.list(ids), function(id) list(CONCEPT_ID = id))
  exact_bound <- function(value, integer) {
    if (is.numeric(value) && any(vapply(as.list(value), function(v)
      !identical(as.numeric(v), as.numeric(.circeNumericBound(v, integer))), logical(1)))) fail()
  }
  numeric <- function(x, integer = TRUE) {
    exact_bound(x$value, integer)
    exact_bound(x$extent, integer)
    y <- list(Op = if (x$op == "neq") "!eq" else x$op, Value = x$value)
    if (!is.null(x$extent)) y$Extent <- x$extent
    y
  }
  leaf <- function(p) {
    negated <- !is.null(p$not)
    if (negated) p <- p$not
    if (p$op == "between" && isFALSE(p$value$upper_inclusive)) fail()
    if (p$op == "between") return(list(Op = if (negated) "!bt" else "bt", Value = p$value$lower, Extent = p$value$upper))
    if (negated) fail()
    op <- unname(c(`<` = "lt", `<=` = "lte", `==` = "eq", `!=` = "!eq", `>` = "gt", `>=` = "gte")[p$op])
    if (length(op) != 1L || is.na(op)) fail()
    list(Op = op, Value = p$value)
  }
  event <- function(ev) {
    if (!inherits(ev, "omop_event") || !identical(ev$kind, "table") || is.null(ev$circe) ||
        !is.null(ev$unit) || !is.null(ev$concept_col) || !is.null(ev$end) ||
        identical(ev$on_missing_table, "unavailable") || (!is.null(ev$value) && ev$value != "value_as_number")) fail()
    typ <- names(.CIRCE_TABLES)[match(ev$table, .CIRCE_TABLES)]
    if (length(typ) != 1L || is.na(typ)) fail()
    opts <- ev$circe; out <- list()
    closed(opts, names(.v2_schema_def("circe_event")$properties))
    if (!is.null(ev$concepts)) out$CodesetId <- codeset(ev$concepts)
    if (isTRUE(opts$first)) out$First <- TRUE
    if (!is.null(opts[["age"]])) out[[if ("Age" %in% .CIRCE_FIELDS[[typ]]) "Age" else "AgeAtStart"]] <- numeric(opts[["age"]])
    if (!is.null(opts$age_end)) out$AgeAtEnd <- numeric(opts$age_end)
    if (length(opts[["gender"]])) out$Gender <- concepts(unlist(opts[["gender"]]))
    if (!is.null(opts$gender_set)) out$GenderCS <- list(CodesetId = codeset(opts$gender_set), IsExclusion = isTRUE(opts$gender_exclude))
    if (!is.null(opts$start_field)) out$DateAdjustment <- list(StartWith = if (opts$start_field == "start") "START_DATE" else "END_DATE",
      StartOffset = opts$start_offset, EndWith = if (opts$end_field == "end") "END_DATE" else "START_DATE", EndOffset = opts$end_offset)
    if (!is.null(opts$period_start) || !is.null(opts$period_end)) out$UserDefinedPeriod <- Filter(Negate(is.null), list(StartDate = opts$period_start, EndDate = opts$period_end))
    if (!is.null(opts$abnormal)) out$Abnormal <- opts$abnormal
    if (!is.null(opts$visit_set)) {
      cs <- opts$visit_set
      if (is.null(cs$validity_policy) && !isTRUE(cs$descendants) && !isTRUE(cs$mapped) && is.null(cs$exclude) && is.null(cs$circe)) {
        out$VisitType <- concepts(cs$concepts)
        if (isTRUE(opts$visit_exclude)) fail()
      } else out$VisitTypeCS <- list(CodesetId = codeset(cs), IsExclusion = isTRUE(opts$visit_exclude))
    }
    if (!is.null(opts$visit_concepts)) {
      if (!is.null(out[["VisitType"]])) fail()
      out$VisitType <- concepts(unlist(opts$visit_concepts))
    }
    # These are the inverse of the closed table/attribute mapping in import.
    map <- c(condition_type_concept_id = "ConditionType", condition_status_concept_id = "ConditionStatus", drug_type_concept_id = "DrugType",
      route_concept_id = "RouteConcept", device_type_concept_id = "DeviceType", measurement_type_concept_id = "MeasurementType",
      operator_concept_id = "Operator", value_as_concept_id = "ValueAsConcept", unit_concept_id = "Unit", observation_type_concept_id = "ObservationType",
      qualifier_concept_id = "Qualifier", period_type_concept_id = "PeriodType", death_type_concept_id = "DeathType", procedure_type_concept_id = "ProcedureType",
      modifier_concept_id = "Modifier", specimen_type_concept_id = "SpecimenType", anatomic_site_concept_id = "AnatomicSite", disease_status_concept_id = "DiseaseStatus",
      visit_type_concept_id = "VisitType", visit_detail_type_concept_id = "VisitDetailType", episode_object_concept_id = "EpisodeObjectConcept",
      episode_type_concept_id = "EpisodeType", payer_concept_id = "PayerConcept", plan_concept_id = "PlanConcept", sponsor_concept_id = "SponsorConcept", stop_reason_concept_id = "StopReasonConcept",
      refills = "Refills", quantity = "Quantity", days_supply = "DaysSupply", dose_value = "DoseValue", value = "ValueAsNumber", range_low = "RangeLow", range_high = "RangeHigh",
      gap_days = "GapDays", episode_number = "EpisodeNumber", condition_occurrence_count = "OccurrenceCount", drug_exposure_count = "OccurrenceCount")
    start <- intersect(c("OccurrenceStartDate", "EraStartDate", "PeriodStartDate", "VisitDetailStartDate", "EpisodeStartDate"), .CIRCE_FIELDS[[typ]])
    end <- intersect(c("OccurrenceEndDate", "EraEndDate", "PeriodEndDate", "VisitDetailEndDate", "EpisodeEndDate"), .CIRCE_FIELDS[[typ]])
    if (length(start)) map <- c(map, start_date = start[[1L]])
    if (length(end)) map <- c(map, end_date = end[[1L]])
    put <- function(key, value) { if (is.na(key) || !key %in% .CIRCE_FIELDS[[typ]] || !is.null(out[[key]])) fail(); out[[key]] <<- value }
    predicates <- function(p) {
      if (!is.null(p$and)) { for (part in p$and) predicates(part); return(invisible(NULL)) }
      column <- if (!is.null(p$not)) p$not$var else p$var
      key <- unname(map[column]); if (length(key) != 1L || is.na(key)) fail()
      if ((p$op %||% "") %in% c("in", "not_in")) {
        put(key, concepts(unlist(p$value)))
        if (p$op == "not_in") put(paste0(key, "Exclude"), TRUE)
      } else {
        value <- leaf(p)
        exact_bound(value$Value, !.circeDecimalField(key, typ))
        exact_bound(value$Extent, !.circeDecimalField(key, typ))
        put(key, value)
      }
    }
    if (!is.null(ev$where)) predicates(ev$where$tree)
    for (f in opts$concept_filters) put(paste0(unname(map[f$column]), "CS"), list(CodesetId = codeset(f$concept_set), IsExclusion = isTRUE(f$exclude)))
    for (r in opts$calculated) {
      key <- if (r$field == "duration") intersect(c("EraLength", "PeriodLength", "VisitLength", "VisitDetailLength"), .CIRCE_FIELDS[[typ]]) else
        if (r$field == "range_low_ratio") "RangeLowRatio" else "RangeHighRatio"
      if (length(key) != 1L) fail()
      put(key, numeric(r$range, r$field == "duration"))
    }
    if (!is.null(ev$visit) && !identical(ev$visit, "index")) put("VisitType", concepts(ev$visit$type))
    setNames(list(if (length(out)) out else structure(list(), names = character())), typ)
  }
  win <- function(w) {
    b <- function(side) {
      value <- w[[side]]; observed <- w[[paste0(side, "_observation")]]
      list(Days = if (!is.null(value)) abs(value), Coeff = if (!is.null(value)) { if (value < 0) -1L else 1L } else if (observed == "end") 1L else -1L)
    }
    list(Start = b("lower"), End = b("upper"), UseIndexEnd = w$anchor == "index_end", UseEventEnd = w$field == "end")
  }
  demo <- function(d) {
    out <- list()
    if (!is.null(d$age)) out$Age <- numeric(d$age)
    if (!is.null(d$dates)) {
      ps <- d$dates$and %||% list(d$dates)
      for (p in ps) {
        key <- if ((p$var %||% p$not$var) == "cohort_start_date") "OccurrenceStartDate" else "OccurrenceEndDate"
        if (!is.null(out[[key]])) fail()
        out[[key]] <- leaf(p)
      }
    }
    result <- if (length(out)) list(out) else list()
    for (f in d$concept_filters) {
      key <- unname(c(gender_concept_id = "GenderCS", race_concept_id = "RaceCS", ethnicity_concept_id = "EthnicityCS")[f$column])
      if (length(key) != 1L || is.na(key)) fail()
      cs <- f$concept_set
      if (is.null(cs$validity_policy) && !isTRUE(f$exclude) && !isTRUE(cs$descendants) && !isTRUE(cs$mapped) && is.null(cs$exclude) && is.null(cs$circe))
        result <- c(result, list(setNames(list(concepts(cs$concepts)), sub("CS$", "", key))))
      else result <- c(result, list(setNames(list(list(CodesetId = codeset(cs), IsExclusion = isTRUE(f$exclude))), key)))
    }; result
  }
  group <- function(c) {
    if (!inherits(c, "omop_criterion")) fail()
    closed(c$circe, if (!is.null(c$circe$demographic)) "demographic" else
      if (!is.null(c$circe$group_type)) c("group_type", "group_count") else c("ignore_observation", "windows"))
    result <- list(Type = "ALL", CriteriaList = list(), DemographicCriteriaList = list(), Groups = list())
    if (!is.null(c$circe$demographic)) result$DemographicCriteriaList <- demo(c$circe$demographic)
    else if (c$kind %in% c("all", "any")) {
      result$Type <- c$circe$group_type %||% if (c$kind == "any") "ANY" else "ALL"
      if (!is.null(c$circe$group_count)) result$Count <- c$circe$group_count
      result$Groups <- lapply(c$criteria, group)
    } else if (c$kind %in% c("has", "count_is")) {
      if (is.null(c$circe) && c$n == 0L && c$op == ">=") return(result)
      if (is.null(c$circe) || !is.null(c$window) || c$op == "between") fail()
      x <- list(Criteria = event(c$event), Occurrence = list(Type = match(c$op, c("==", "<=", ">=")) - 1L,
        Count = c$n, IsDistinct = c$distinct != "row"), IgnoreObservationPeriod = isTRUE(c$circe$ignore_observation))
      if (c$distinct != "row") x$Occurrence$CountColumn <- unname(c(concept = "DOMAIN_CONCEPT", day = "START_DATE", visit = "VISIT_ID")[c$distinct])
      if (identical(c$event$visit, "index")) x$RestrictVisit <- TRUE
      x$StartWindow <- win(c$circe$windows[[1L]])
      if (length(c$circe$windows) == 2L) x$EndWindow <- win(c$circe$windows[[2L]])
      result$CriteriaList <- list(x)
    } else fail()
    result
  }
  o <- idx$circe
  source <- if (inherits(idx$source, "omop_any_of")) idx$source$arms else list(idx$source)
  limit <- function(x) list(Type = paste0(toupper(substr(x, 1L, 1L)), substring(x, 2L)))
  result <- list(PrimaryCriteria = list(CriteriaList = lapply(source, event),
    PrimaryCriteriaLimit = limit(o$primary_limit), ObservationWindow = list(PriorDays = o$prior_days, PostDays = o$post_days)),
    QualifiedLimit = limit(o$qualified_limit), ExpressionLimit = limit(o$expression_limit),
    InclusionRules = lapply(seq_along(pop$filters), function(i) list(name = paste0("Rule ", i), expression = group(pop$filters[[i]]))),
    CensoringCriteria = lapply(o$censors, event), CollapseSettings = list(CollapseType = "ERA", EraPad = o$collapse_pad))
  if (!is.null(o$additional)) result$AdditionalCriteria <- group(o$additional)
  if (o$end_field != "observation_end") result$EndStrategy <- list(DateOffset = list(DateField = if (o$end_field == "start") "StartDate" else "EndDate", Offset = o$end_offset))
  if (!is.null(o$censor_start) || !is.null(o$censor_end)) result$CensorWindow <- Filter(Negate(is.null), list(StartDate = o$censor_start, EndDate = o$censor_end))
  result$ConceptSets <- sets
  .circe_require_supported(recipe_circe_check(result))
  result
}
