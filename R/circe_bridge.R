# Typed translation of Circe-BE 43c407c9. Public JSON never supplies SQL,
# functions, column expressions or a server method. Native gates remain final.
.circeWrap <- function(object, options) {
  if (!inherits(object, c("omop_event", "omop_index", "omop_criterion", "omop_concept_set")) || !is.list(options))
    stop("Invalid Circe compatibility declaration.", call. = FALSE)
  object$circe <- options
  object
}

# BuilderUtils uses Number.intValue() and Locale.US %.4f, respectively.
# Decimal ties round away from zero; R's round()/sprintf() use a different
# tie rule. Work on the shortest decimal digits rather than scaling a double.
.circeNumericBound <- function(value, integer = FALSE) {
  if (integer) return(trunc(value))
  if (value == 0) return(0)
  dec <- .jcsShortestDigits(abs(value))
  keep <- dec$n + 4L
  if (keep >= nchar(dec$digits)) return(value)
  if (keep < 0L) return(0)
  digits <- if (keep) substring(dec$digits, 1L, keep) else "0"
  if (as.integer(substring(dec$digits, keep + 1L, keep + 1L)) >= 5L) {
    d <- as.integer(strsplit(digits, "", fixed = TRUE)[[1L]])
    i <- length(d)
    while (i > 0L && d[[i]] == 9L) { d[[i]] <- 0L; i <- i - 1L }
    if (i) d[[i]] <- d[[i]] + 1L else d <- c(1L, d)
    digits <- paste(d, collapse = "")
  }
  jsonlite::fromJSON(paste0(if (value < 0) "-", digits, "e-4"))
}

.circeDecimalField <- function(field, type) {
  field %in% c("ValueAsNumber", "RangeLow", "RangeHigh", "DoseValue", "RangeLowRatio", "RangeHighRatio") ||
    (field == "Quantity" && type %in% c("DrugExposure", "Specimen"))
}

.CIRCE_TABLES <- c(ConditionOccurrence = "condition_occurrence", ConditionEra = "condition_era",
  DrugExposure = "drug_exposure", DrugEra = "drug_era", DoseEra = "dose_era",
  DeviceExposure = "device_exposure", Measurement = "measurement", Observation = "observation",
  ObservationPeriod = "observation_period", Death = "death", ProcedureOccurrence = "procedure_occurrence",
  Specimen = "specimen", VisitOccurrence = "visit_occurrence", VisitDetail = "visit_detail",
  PayerPlanPeriod = "payer_plan_period", Episode = "episode")

.CIRCE_FIELDS <- list(
  ConditionOccurrence = c("CodesetId", "First", "OccurrenceStartDate", "OccurrenceEndDate", "ConditionType", "ConditionTypeCS", "ConditionTypeExclude", "StopReason", "ConditionSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "ConditionStatus", "ConditionStatusCS", "CorrelatedCriteria", "DateAdjustment"),
  ConditionEra = c("CodesetId", "First", "EraStartDate", "EraEndDate", "OccurrenceCount", "EraLength", "AgeAtStart", "AgeAtEnd", "Gender", "GenderCS", "CorrelatedCriteria", "DateAdjustment"),
  DrugExposure = c("CodesetId", "First", "OccurrenceStartDate", "OccurrenceEndDate", "DrugType", "DrugTypeCS", "DrugTypeExclude", "StopReason", "Refills", "Quantity", "DaysSupply", "RouteConcept", "RouteConceptCS", "EffectiveDrugDose", "DoseUnit", "DoseUnitCS", "LotNumber", "DrugSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "CorrelatedCriteria", "DateAdjustment"),
  DrugEra = c("CodesetId", "First", "EraStartDate", "EraEndDate", "OccurrenceCount", "GapDays", "EraLength", "AgeAtStart", "AgeAtEnd", "Gender", "GenderCS", "CorrelatedCriteria", "DateAdjustment"),
  DoseEra = c("CodesetId", "First", "EraStartDate", "EraEndDate", "Unit", "UnitCS", "DoseValue", "EraLength", "AgeAtStart", "AgeAtEnd", "Gender", "GenderCS", "CorrelatedCriteria", "DateAdjustment"),
  DeviceExposure = c("CodesetId", "First", "OccurrenceStartDate", "OccurrenceEndDate", "DeviceType", "DeviceTypeCS", "DeviceTypeExclude", "UniqueDeviceId", "Quantity", "DeviceSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "CorrelatedCriteria", "DateAdjustment"),
  Measurement = c("CodesetId", "First", "OccurrenceStartDate", "MeasurementType", "MeasurementTypeCS", "MeasurementTypeExclude", "Operator", "OperatorCS", "ValueAsNumber", "ValueAsConcept", "ValueAsConceptCS", "Unit", "UnitCS", "RangeLow", "RangeHigh", "RangeLowRatio", "RangeHighRatio", "Abnormal", "MeasurementSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "CorrelatedCriteria", "DateAdjustment"),
  Observation = c("CodesetId", "First", "OccurrenceStartDate", "ObservationType", "ObservationTypeCS", "ObservationTypeExclude", "ValueAsNumber", "ValueAsString", "ValueAsConcept", "ValueAsConceptCS", "Qualifier", "QualifierCS", "Unit", "UnitCS", "ObservationSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "CorrelatedCriteria", "DateAdjustment"),
  ObservationPeriod = c("First", "PeriodStartDate", "PeriodEndDate", "UserDefinedPeriod", "PeriodType", "PeriodTypeCS", "PeriodLength", "AgeAtStart", "AgeAtEnd", "CorrelatedCriteria", "DateAdjustment"),
  Death = c("CodesetId", "OccurrenceStartDate", "DeathType", "DeathTypeCS", "DeathTypeExclude", "DeathSourceConcept", "Age", "Gender", "GenderCS", "CorrelatedCriteria", "DateAdjustment"),
  ProcedureOccurrence = c("CodesetId", "First", "OccurrenceStartDate", "ProcedureType", "ProcedureTypeCS", "ProcedureTypeExclude", "Modifier", "ModifierCS", "Quantity", "ProcedureSourceConcept", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "VisitType", "VisitTypeCS", "CorrelatedCriteria", "DateAdjustment"),
  Specimen = c("CodesetId", "First", "OccurrenceStartDate", "SpecimenType", "SpecimenTypeCS", "SpecimenTypeExclude", "Quantity", "Unit", "UnitCS", "AnatomicSite", "AnatomicSiteCS", "DiseaseStatus", "DiseaseStatusCS", "SourceId", "SpecimenSourceConcept", "Age", "Gender", "GenderCS", "CorrelatedCriteria", "DateAdjustment"),
  VisitOccurrence = c("CodesetId", "First", "OccurrenceStartDate", "OccurrenceEndDate", "VisitType", "VisitTypeCS", "VisitTypeExclude", "VisitSourceConcept", "VisitLength", "Age", "Gender", "GenderCS", "ProviderSpecialty", "ProviderSpecialtyCS", "PlaceOfService", "PlaceOfServiceCS", "PlaceOfServiceLocation", "CorrelatedCriteria", "DateAdjustment"),
  VisitDetail = c("CodesetId", "First", "VisitDetailStartDate", "VisitDetailEndDate", "VisitDetailTypeCS", "VisitDetailSourceConcept", "VisitDetailLength", "Age", "GenderCS", "ProviderSpecialtyCS", "PlaceOfServiceCS", "PlaceOfServiceLocation", "CorrelatedCriteria", "DateAdjustment"),
  PayerPlanPeriod = c("First", "PeriodStartDate", "PeriodEndDate", "UserDefinedPeriod", "PeriodLength", "AgeAtStart", "AgeAtEnd", "Gender", "GenderCS", "PayerConcept", "PlanConcept", "SponsorConcept", "StopReasonConcept", "PayerSourceConcept", "PlanSourceConcept", "SponsorSourceConcept", "StopReasonSourceConcept", "CorrelatedCriteria", "DateAdjustment"),
  Episode = c("CodesetId", "First", "EpisodeStartDate", "EpisodeEndDate", "EpisodeNumber", "Age", "GenderCS", "EpisodeObjectConceptCS", "EpisodeTypeCS", "CorrelatedCriteria", "DateAdjustment"))

.circeTranslate <- function(expr, id = NULL, label = NULL) {
  issues <- list()
  add <- function(path, construct, remedy, code = "unsupported_circe_construct") {
    issues[[length(issues) + 1L]] <<- data.frame(path = path, construct = construct,
      reason_code = code, remedy = remedy, stringsAsFactors = FALSE)
  }
  fields <- function(x, allowed, path) {
    if (!is.list(x) || (length(x) && is.null(names(x)))) {
      add(path, "Object", "Use the documented object fields.", "invalid_definition"); return(list())
    }
    for (i in which(!names(x) %in% allowed)) add(paste0(path, "[field:", i, "]"), "UnknownField",
      "This field has no protected translation; retain the complete source definition.")
    x
  }
  int <- function(x, path, min = -.Machine$integer.max, default = 0L) {
    x <- x %||% default
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) || x != trunc(x) ||
        x < min || x > .Machine$integer.max) {
      add(path, "Integer", "Supply a bounded integral value.", "invalid_definition"); return(default)
    }
    as.integer(x)
  }
  flag <- function(x, path, default = FALSE) {
    if (is.null(x)) return(default)
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
      add(path, "Boolean", "Supply a JSON Boolean.", "invalid_definition"); return(default)
    }; x
  }
  choice <- function(x, choices, path, default = choices[[1L]]) {
    x <- x %||% default
    if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices) {
      add(path, "Option", "Use a documented option supported by this bridge."); return(default)
    }; x
  }
  date <- function(x, path) {
    valid <- is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
    if (valid) valid <- !is.na(as.Date(x, "%Y-%m-%d")) && identical(format(as.Date(x, "%Y-%m-%d")), x)
    if (!valid) { add(path, "Date", "Supply an ISO calendar date.", "invalid_definition"); return("1970-01-01") }; x
  }
  range <- function(x, column, path, kind = "number") {
    x <- fields(x, c("Value", "Op", "Extent"), path)
    op <- choice(x$Op, c("lt", "lte", "eq", "!eq", "gt", "gte", "bt", "!bt"), paste0(path, ".Op"))
    val <- function(v, at) {
      if (kind == "date") return(date(v, at))
      if (!is.numeric(v) || length(v) != 1L || is.na(v) || !is.finite(v)) {
        add(at, "NumericRange", "Supply a finite numeric value.", "invalid_definition"); return(0)
      }
      v <- .circeNumericBound(v, kind == "integer")
      if (kind == "integer" && abs(v) > .Machine$integer.max) {
        add(at, "NumericRange", "Supply a bound within the protected signed integer range.", "invalid_definition"); return(0)
      }
      v
    }
    lo <- val(x$Value, paste0(path, ".Value"))
    if (op %in% c("bt", "!bt")) {
      hi <- val(x$Extent, paste0(path, ".Extent"))
      if (lo > hi) { add(path, "Range", "Range endpoints must be ordered.", "invalid_definition"); hi <- lo }
      p <- list(var = column, op = "between", value = list(lower = lo, upper = hi, upper_inclusive = TRUE))
      if (op == "!bt") p <- list(not = p)
    } else p <- list(var = column, op = unname(c(lt = "<", lte = "<=", eq = "==", `!eq` = "!=", gt = ">", gte = ">=")[op]), value = lo)
    p
  }
  nr <- function(x, path, integer = TRUE) {
    p <- range(x, "calculated", path, if (integer) "integer" else "number")
    negated <- !is.null(p$not)
    if (negated) p <- p$not
    if (p$op == "between") return(list(op = if (negated) "!bt" else "bt",
      value = p$value$lower, extent = p$value$upper))
    list(op = unname(c(`<` = "lt", `<=` = "lte", `==` = "eq", `!=` = "neq", `>` = "gt", `>=` = "gte")[p$op]), value = p$value)
  }
  concepts <- function(x, path) {
    # The existing strict reader validates integer IDs and Boolean flags, also
    # on excluded/unreferenced items. Descriptive concept metadata is inert.
    vapply(seq_along(x), function(i) {
      item <- x[[i]]
      v <- item$CONCEPT_ID %||% item$conceptId
      if (is.null(v)) add(path, "ConceptReference", "Every concept needs an integer ID.", "invalid_definition")
      int(v, paste0(path, "[", i, "].CONCEPT_ID"), 0L, default = 0L)
    }, 1L)
  }
  combine <- function(items, type = "ALL") {
    if (!length(items)) return(NULL)
    if (length(items) == 1L) return(items[[1L]])
    do.call(if (type == "ANY") omop_any else omop_all, items)
  }
  sets <- list()
  set_names <- character()
  for (i in seq_along(expr$ConceptSets %||% list())) {
    at <- paste0("$.ConceptSets[", i, "]")
    s <- fields(expr$ConceptSets[[i]], c("id", "name", "expression"), at)
    sid <- as.character(int(s$id, paste0(at, ".id"), 0L))
    if (!is.null(sets[[sid]])) add(at, "ConceptSets", "Use unique concept-set IDs.", "invalid_definition")
    items <- tryCatch(.ohdsi_concept_items(s$expression), error = function(e) {
      # Preserve the shared importer's public reason codes without copying
      # arbitrary error messages or values into the structural report.
      code <- sub(":.*$", "", conditionMessage(e))
      if (!code %in% c("invalid_concept_expression", "invalid_concept_item",
          "invalid_concept_id", "invalid_concept_flag")) code <- "invalid_definition"
      add(paste0(at, ".expression"), "ConceptSets",
        "Use integer concept IDs and Boolean item flags.", code); list()
    })
    node <- function(items) {
      keys <- vapply(items, function(it) paste(it$include_descendants, it$include_mapped), "")
      parts <- lapply(unique(keys), function(key) {
        group <- items[keys == key]; it <- group[[1L]]
        omop_concept_set(vapply(group, `[[`, 1L, "concept_id"), descendants = it$include_descendants,
          mapped = it$include_mapped, validity_policy = "ohdsi-import-1")
      })
      if (!length(parts)) return(omop_concept_set(integer(), validity_policy = "ohdsi-import-1"))
      base <- parts[[1L]]
      if (length(parts) > 1L) base <- .circeWrap(base, list(union = parts[-1L]))
      base
    }
    exclude <- vapply(items, function(x) isTRUE(x$is_excluded), logical(1))
    cs <- node(items[!exclude])
    if (any(exclude)) cs$exclude <- node(items[exclude])
    # Preserve the public A-9 names when the complete importer replaces the
    # legacy lowering. Distinct Circe IDs must not alias after sanitization.
    name <- if (is.character(s$name) && length(s$name) == 1L &&
      !is.na(s$name) && nzchar(s$name)) .sanitize_name(s$name) else paste0("concept_set_", sid)
    cs$name <- .v2_free_name(name, set_names)
    set_names <- c(set_names, cs$name)
    sets[[sid]] <- cs
  }
  codeset <- function(sid, path) {
    if (is.null(sid)) add(path, "ConceptReference", "A concept-set selection needs CodesetId.", "invalid_definition")
    sid <- as.character(int(sid, path, 0L))
    if (is.null(sets[[sid]])) {
      add(path, "ConceptReference", "Reference a declared concept-set ID.", "invalid_definition")
      return(omop_concept_set(integer()))
    }; sets[[sid]]
  }
  event <- function(x, path) {
    if (!is.list(x) || length(x) != 1L || is.null(names(x)) || !names(x) %in% names(.CIRCE_TABLES)) {
      add(path, if (is.list(x) && length(x) == 1L && names(x) %in% c("CustomEra", "LocationRegion")) names(x) else "CriteriaType", "CustomEra and LocationRegion have no protected table-event equivalent; use a supported CDM event type.")
      return(.circeWrap(omop_event("condition_occurrence"), list()))
    }
    typ <- names(x); tab <- unname(.CIRCE_TABLES[typ]); s <- x[[1L]]
    # Circe attribute names map only to typed, filterable OMOP fields. Source
    # values, provider/location linkage and source-concept selectors stay closed.
    types <- c(ConditionType = "condition_type_concept_id", ConditionStatus = "condition_status_concept_id",
      DrugType = "drug_type_concept_id", RouteConcept = "route_concept_id", DeviceType = "device_type_concept_id",
      MeasurementType = "measurement_type_concept_id", Operator = "operator_concept_id", ValueAsConcept = "value_as_concept_id",
      Unit = "unit_concept_id", ObservationType = "observation_type_concept_id", Qualifier = "qualifier_concept_id",
      PeriodType = "period_type_concept_id", DeathType = "death_type_concept_id", ProcedureType = "procedure_type_concept_id",
      Modifier = "modifier_concept_id", SpecimenType = "specimen_type_concept_id", AnatomicSite = "anatomic_site_concept_id",
      DiseaseStatus = "disease_status_concept_id", VisitType = "visit_type_concept_id", VisitDetailType = "visit_detail_type_concept_id",
      EpisodeObjectConcept = "episode_object_concept_id", EpisodeType = "episode_type_concept_id",
      PayerConcept = "payer_concept_id", PlanConcept = "plan_concept_id", SponsorConcept = "sponsor_concept_id", StopReasonConcept = "stop_reason_concept_id")
    numbers <- c(Refills = "refills", Quantity = "quantity", DaysSupply = "days_supply", DoseValue = "dose_value",
      ValueAsNumber = "value", RangeLow = "range_low", RangeHigh = "range_high", GapDays = "gap_days", EpisodeNumber = "episode_number",
      OccurrenceCount = if (typ == "ConditionEra") "condition_occurrence_count" else "drug_exposure_count")
    dates <- c(OccurrenceStartDate = "start_date", OccurrenceEndDate = "end_date", EraStartDate = "start_date", EraEndDate = "end_date",
      PeriodStartDate = "start_date", PeriodEndDate = "end_date", VisitDetailStartDate = "start_date", VisitDetailEndDate = "end_date",
      EpisodeStartDate = "start_date", EpisodeEndDate = "end_date")
    allowed <- c("CodesetId", "First", "Age", "AgeAtStart", "AgeAtEnd", "Gender", "GenderCS", "DateAdjustment", "EraLength", "PeriodLength", "VisitLength", "VisitDetailLength", "RangeLowRatio", "RangeHighRatio", "Abnormal", "UserDefinedPeriod", names(numbers), names(dates),
      names(types), paste0(names(types), "CS"), paste0(names(types), "Exclude"))
    at <- paste0(path, ".", typ)
    s <- fields(s, .CIRCE_FIELDS[[typ]], at)
    for (k in intersect(setdiff(names(s), allowed), .CIRCE_FIELDS[[typ]])) if (.circe_has_content(s[[k]])) {
      why <- if (grepl("Source|Reason|String|LotNumber|UniqueDeviceId", k)) "Source values, source-concept selectors and identifiers are blocked by the protected recipe contract." else
        if (grepl("Provider|PlaceOfService", k)) "Provider and location linkage has no protected recipe predicate." else
        if (k == "CorrelatedCriteria") "Nested event-level correlation has no native event predicate; population criteria groups remain supported." else
        "This attribute has no protected native event equivalent."
      add(paste0(at, ".", k), k, why)
    }
    # Reject fields borrowed from another event type, even if a native column
    # with a similar name happens to exist at a site.
    s <- s[intersect(names(s), .CIRCE_FIELDS[[typ]])]
    for (k in grep("Exclude$", names(s), value = TRUE)) flag(s[[k]], paste0(at, ".", k))
    predicates <- list(); opts <- list(first = flag(s$First, paste0(at, ".First")))
    cf <- list(); visit <- NULL
    for (k in intersect(names(types), names(s))) {
      if (is.null(s[[k]]) || !length(s[[k]])) next
      ids <- concepts(s[[k]], paste0(at, ".", k)); excluded <- flag(s[[paste0(k, "Exclude")]], paste0(at, ".", k, "Exclude"))
      if (k == "VisitType" && !typ %in% c("VisitOccurrence", "VisitDetail")) {
        opts$visit_concepts <- as.list(ids)
      } else predicates[[length(predicates) + 1L]] <- list(var = types[[k]], op = if (excluded) "not_in" else "in", value = as.list(ids))
    }
    for (k in intersect(paste0(names(types), "CS"), names(s))) {
      if (is.null(s[[k]])) next
      selection <- fields(s[[k]], c("CodesetId", "IsExclusion"), paste0(at, ".", k))
      key <- sub("CS$", "", k)
      if (key == "VisitType" && !typ %in% c("VisitOccurrence", "VisitDetail")) {
        opts$visit_set <- codeset(selection$CodesetId, paste0(at, ".", k, ".CodesetId"))
        opts$visit_exclude <- flag(selection$IsExclusion, paste0(at, ".", k, ".IsExclusion"))
        next
      }
      cf[[length(cf) + 1L]] <- list(column = types[[key]], concept_set = codeset(selection$CodesetId, paste0(at, ".", k, ".CodesetId")),
        exclude = flag(selection$IsExclusion, paste0(at, ".", k, ".IsExclusion")))
    }
    if (length(cf)) opts$concept_filters <- cf
    for (k in intersect(names(numbers), names(s))) if (!is.null(s[[k]])) predicates[[length(predicates) + 1L]] <- range(s[[k]], numbers[[k]], paste0(at, ".", k),
      if (.circeDecimalField(k, typ)) "number" else "integer")
    calculated <- c(EraLength = "duration", PeriodLength = "duration", VisitLength = "duration", VisitDetailLength = "duration", RangeLowRatio = "range_low_ratio", RangeHighRatio = "range_high_ratio")
    for (k in intersect(names(calculated), names(s))) if (!is.null(s[[k]])) opts$calculated <- c(opts$calculated,
      list(list(field = calculated[[k]], range = nr(s[[k]], paste0(at, ".", k), calculated[[k]] == "duration"))))
    if (!is.null(s$AgeAtEnd)) opts$age_end <- nr(s$AgeAtEnd, paste0(at, ".AgeAtEnd"))
    if (!is.null(s$Abnormal)) opts$abnormal <- flag(s$Abnormal, paste0(at, ".Abnormal"))
    if (!is.null(s$UserDefinedPeriod)) {
      per <- fields(s$UserDefinedPeriod, c("StartDate", "EndDate"), paste0(at, ".UserDefinedPeriod"))
      if (!is.null(per$StartDate)) opts$period_start <- date(per$StartDate, paste0(at, ".UserDefinedPeriod.StartDate"))
      if (!is.null(per$EndDate)) opts$period_end <- date(per$EndDate, paste0(at, ".UserDefinedPeriod.EndDate"))
    }
    for (k in intersect(names(dates), names(s))) if (!is.null(s[[k]])) predicates[[length(predicates) + 1L]] <- range(s[[k]], dates[[k]], paste0(at, ".", k), "date")
    age <- s[["Age"]] %||% s[["AgeAtStart"]]
    if (!is.null(age)) opts$age <- nr(age, paste0(at, ".Age"))
    if (length(s[["Gender"]])) opts$gender <- as.list(concepts(s[["Gender"]], paste0(at, ".Gender")))
    if (!is.null(s$GenderCS)) {
      sel <- fields(s$GenderCS, c("CodesetId", "IsExclusion"), paste0(at, ".GenderCS"))
      opts$gender_set <- codeset(sel$CodesetId, paste0(at, ".GenderCS.CodesetId"))
      opts$gender_exclude <- flag(sel$IsExclusion, paste0(at, ".GenderCS.IsExclusion"))
    }
    if (!is.null(s$DateAdjustment)) {
      if (typ == "Specimen") add(paste0(at, ".DateAdjustment"), "DateAdjustment", "The current Circe specimen builder does not implement date adjustment.")
      if (typ == "Death" && ((!is.null(s$DateAdjustment$StartWith) && s$DateAdjustment$StartWith != "START_DATE") ||
          (!is.null(s$DateAdjustment$EndWith) && s$DateAdjustment$EndWith != "END_DATE")))
        add(paste0(at, ".DateAdjustment"), "DateAdjustment", "The current Circe death builder supports offsets only, without swapping date fields.")
      da <- fields(s$DateAdjustment, c("StartWith", "StartOffset", "EndWith", "EndOffset"), paste0(at, ".DateAdjustment"))
      opts$start_field <- if (choice(da$StartWith, c("START_DATE", "END_DATE"), paste0(at, ".DateAdjustment.StartWith")) == "START_DATE") "start" else "end"
      opts$end_field <- if (choice(da$EndWith, c("END_DATE", "START_DATE"), paste0(at, ".DateAdjustment.EndWith")) == "END_DATE") "end" else "start"
      opts$start_offset <- int(da$StartOffset, paste0(at, ".DateAdjustment.StartOffset"))
      opts$end_offset <- int(da$EndOffset, paste0(at, ".DateAdjustment.EndOffset"))
    }
    p <- if (length(predicates) == 1L) predicates[[1L]] else if (length(predicates)) list(and = predicates)
    .circeWrap(omop_event(tab, if (!is.null(s$CodesetId)) codeset(s$CodesetId, paste0(at, ".CodesetId")),
      where = if (!is.null(p)) omop_where_tree(p), visit = visit), opts)
  }
  primary <- fields(expr$PrimaryCriteria, c("CriteriaList", "ObservationWindow", "PrimaryCriteriaLimit"), "$.PrimaryCriteria")
  events <- lapply(seq_along(primary$CriteriaList), function(i) event(primary$CriteriaList[[i]], paste0("$.PrimaryCriteria.CriteriaList[", i, "]")))
  if (!length(events)) { add("$.PrimaryCriteria.CriteriaList", "EntryCriteria", "Supply at least one entry event.", "invalid_definition"); events <- list(omop_event("condition_occurrence")) }
  neutral <- function(value = TRUE) { c <- omop_has(events[[1L]], n = 0L); if (value) c else omop_not(c) }
  window <- function(w, path, end_window = FALSE, ignore = FALSE) {
    w <- fields(w, c("Start", "End", "UseIndexEnd", "UseEventEnd"), path)
    out <- list(field = if (flag(w$UseEventEnd, paste0(path, ".UseEventEnd"), end_window)) "end" else "start",
      anchor = if (flag(w$UseIndexEnd, paste0(path, ".UseIndexEnd"))) "index_end" else "index")
    for (side in c("Start", "End")) {
      b <- fields(w[[side]] %||% list(), c("Days", "Coeff"), paste0(path, ".", side))
      coeff <- int(b$Coeff, paste0(path, ".", side, ".Coeff"), -1L, if (side == "Start") -1L else 1L)
      if (!coeff %in% c(-1L, 1L)) add(paste0(path, ".", side), "Window", "Window coefficients must be -1 or 1.", "invalid_definition")
      key <- if (side == "Start") "lower" else "upper"
      out[key] <- list(if (!is.null(b$Days)) coeff * int(b$Days, paste0(path, ".", side, ".Days"), 0L))
      out[[paste0(key, "_observation")]] <- if (ignore || !is.null(b$Days)) "none" else if (coeff == -1L) "start" else "end"
    }; out
  }
  criterion <- function(x, path) {
    x <- fields(x, c("Criteria", "StartWindow", "EndWindow", "Occurrence", "RestrictVisit", "IgnoreObservationPeriod"), path)
    ev <- event(x$Criteria, paste0(path, ".Criteria"))
    if (flag(x$RestrictVisit, paste0(path, ".RestrictVisit"))) ev$visit <- "index"
    occurrence <- fields(x$Occurrence %||% list(), c("Type", "Count", "IsDistinct", "CountColumn"), paste0(path, ".Occurrence"))
    type <- int(occurrence$Type, paste0(path, ".Occurrence.Type"), 0L, if (is.null(x$Occurrence)) 2L else 0L)
    if (!type %in% 0:2) { add(paste0(path, ".Occurrence.Type"), "Occurrence", "Use Exactly, At most or At least."); type <- 2L }
    distinct <- "row"
    if (flag(occurrence$IsDistinct, paste0(path, ".Occurrence.IsDistinct"))) {
      key <- choice(occurrence$CountColumn, c("DOMAIN_CONCEPT", "START_DATE", "VISIT_ID"), paste0(path, ".Occurrence.CountColumn"))
      distinct <- unname(c(DOMAIN_CONCEPT = "concept", START_DATE = "day", VISIT_ID = "visit")[key])
    }
    ignore <- flag(x$IgnoreObservationPeriod, paste0(path, ".IgnoreObservationPeriod"))
    windows <- list(window(x$StartWindow %||% list(), paste0(path, ".StartWindow"), ignore = ignore))
    if (!is.null(x$EndWindow)) windows[[2L]] <- window(x$EndWindow, paste0(path, ".EndWindow"), TRUE, ignore)
    .circeWrap(omop_count_is(ev, c("==", "<=", ">=")[[type + 1L]], int(occurrence$Count, paste0(path, ".Occurrence.Count"), 0L, if (is.null(x$Occurrence)) 1L else 0L), distinct = distinct),
      list(ignore_observation = ignore, windows = windows))
  }
  demographic <- function(x, path) {
    x <- fields(x, c("Age", "Gender", "GenderCS", "Race", "RaceCS", "Ethnicity", "EthnicityCS", "OccurrenceStartDate", "OccurrenceEndDate"), path)
    opts <- list()
    if (!is.null(x$Age)) opts$age <- nr(x$Age, paste0(path, ".Age"))
    for (k in c("Gender", "Race", "Ethnicity")) {
      col <- paste0(tolower(k), "_concept_id")
      if (length(x[[k]])) opts$concept_filters <- c(opts$concept_filters,
        list(list(column = col, concept_set = omop_concept_set(concepts(x[[k]], paste0(path, ".", k))), exclude = FALSE)))
      if (!is.null(x[[paste0(k, "CS")]])) {
        a <- fields(x[[paste0(k, "CS")]], c("CodesetId", "IsExclusion"), paste0(path, ".", k, "CS"))
        opts$concept_filters <- c(opts$concept_filters, list(list(column = col, concept_set = codeset(a$CodesetId, paste0(path, ".", k, "CS.CodesetId")),
          exclude = flag(a$IsExclusion, paste0(path, ".", k, "CS.IsExclusion")))))
      }
    }
    dates <- list()
    if (!is.null(x$OccurrenceStartDate)) dates <- c(dates, list(range(x$OccurrenceStartDate, "cohort_start_date", paste0(path, ".OccurrenceStartDate"), "date")))
    if (!is.null(x$OccurrenceEndDate)) dates <- c(dates, list(range(x$OccurrenceEndDate, "cohort_end_date", paste0(path, ".OccurrenceEndDate"), "date")))
    if (length(dates)) opts$dates <- if (length(dates) == 1L) dates[[1L]] else list(and = dates)
    if (!length(opts)) return(neutral())
    .circeWrap(omop_person(omop_where_tree(list(var = "year_of_birth", op = "not_null"))), list(demographic = opts))
  }
  group <- function(g, path) {
    g <- fields(g, c("Type", "Count", "CriteriaList", "DemographicCriteriaList", "Groups"), path)
    parts <- c(lapply(seq_along(g$CriteriaList), function(i) criterion(g$CriteriaList[[i]], paste0(path, ".CriteriaList[", i, "]"))),
      lapply(seq_along(g$DemographicCriteriaList), function(i) demographic(g$DemographicCriteriaList[[i]], paste0(path, ".DemographicCriteriaList[", i, "]"))),
      lapply(seq_along(g$Groups), function(i) group(g$Groups[[i]], paste0(path, ".Groups[", i, "]"))))
    type <- choice(g$Type, c("ALL", "ANY", "AT_LEAST", "AT_MOST"), paste0(path, ".Type"))
    if (!length(parts)) return(neutral())
    if (type %in% c("ALL", "ANY")) return(combine(parts, type))
    .circeWrap(do.call(omop_all, parts), list(group_type = type, group_count = int(g$Count, paste0(path, ".Count"), 0L)))
  }
  fields(expr, c("cdmVersionRange", "Title", "PrimaryCriteria", "AdditionalCriteria", "ConceptSets", "QualifiedLimit", "ExpressionLimit",
    "InclusionRules", "EndStrategy", "CensoringCriteria", "CollapseSettings", "CensorWindow", ".dsomop"), "$")
  limit <- function(x, path) { x <- fields(x %||% list(), "Type", path); tolower(choice(x$Type, c("First", "Last", "All"), paste0(path, ".Type"))) }
  ow <- fields(primary$ObservationWindow %||% list(), c("PriorDays", "PostDays"), "$.PrimaryCriteria.ObservationWindow")
  opts <- list(primary_limit = limit(primary$PrimaryCriteriaLimit, "$.PrimaryCriteria.PrimaryCriteriaLimit"),
    qualified_limit = limit(expr$QualifiedLimit, "$.QualifiedLimit"), expression_limit = limit(expr$ExpressionLimit, "$.ExpressionLimit"),
    prior_days = int(ow$PriorDays, "$.PrimaryCriteria.ObservationWindow.PriorDays", 0L), post_days = int(ow$PostDays, "$.PrimaryCriteria.ObservationWindow.PostDays", 0L),
    end_field = "observation_end", end_offset = 0L,
    censors = lapply(seq_along(expr$CensoringCriteria), function(i) event(expr$CensoringCriteria[[i]], paste0("$.CensoringCriteria[", i, "]"))), collapse_pad = 0L)
  if (!is.null(expr$AdditionalCriteria)) opts$additional <- group(expr$AdditionalCriteria, "$.AdditionalCriteria")
  if (length(expr$EndStrategy)) {
    es <- fields(expr$EndStrategy, c("DateOffset", "CustomEra"), "$.EndStrategy")
    if (!is.null(es$CustomEra)) add("$.EndStrategy.CustomEra", "CustomEra", "Circe drug eras also match drug_source_concept_id, a blocked source selector; no protected equivalent preserves that rule.")
    if (!is.null(es$DateOffset)) {
      off <- fields(es$DateOffset, c("DateField", "Offset"), "$.EndStrategy.DateOffset")
      opts$end_field <- if (choice(off$DateField, c("StartDate", "EndDate"), "$.EndStrategy.DateOffset.DateField") == "StartDate") "start" else "end"
      opts$end_offset <- int(off$Offset, "$.EndStrategy.DateOffset.Offset")
    }
  }
  if (!is.null(expr$CollapseSettings)) {
    c <- fields(expr$CollapseSettings, c("CollapseType", "EraPad"), "$.CollapseSettings")
    choice(c$CollapseType, "ERA", "$.CollapseSettings.CollapseType")
    opts$collapse_pad <- int(c$EraPad, "$.CollapseSettings.EraPad", 0L)
  }
  if (!is.null(expr$CensorWindow)) {
    c <- fields(expr$CensorWindow, c("StartDate", "EndDate"), "$.CensorWindow")
    if (!is.null(c$StartDate)) opts$censor_start <- date(c$StartDate, "$.CensorWindow.StartDate")
    if (!is.null(c$EndDate)) opts$censor_end <- date(c$EndDate, "$.CensorWindow.EndDate")
  }
  filters <- lapply(seq_along(expr$InclusionRules), function(i) {
    path <- paste0("$.InclusionRules[", i, "]")
    rule <- fields(expr$InclusionRules[[i]], c("name", "description", "expression"), path)
    group(rule$expression, paste0(path, ".expression"))
  })
  # Duplicate arms have set-union meaning upstream; normalize only byte-equal
  # typed declarations, retaining every genuinely distinct entry definition.
  keys <- vapply(events, function(e) .jcsCanonical(.v2_plain_value(e)), "")
  events <- events[!duplicated(keys)]
  index <- .circeWrap(omop_index(if (length(events) == 1L) events[[1L]] else do.call(omop_any_of, events), select = "all"), opts)
  hint <- expr$.dsomop %||% list()
  pop <- omop_population(id = id %||% hint$population_id %||% "imported", label = label %||% hint$label %||% "Imported from Circe",
    index = index, filters = filters, coverage = omop_coverage("unique"))
  list(population = pop, check = .circe_check_result(issues))
}

.circe_import_unchecked <- function(file_or_json, id = NULL, label = NULL) {
  expr <- .ohdsi_read_definition(file_or_json)
  translated <- .circeTranslate(expr, id, label)
  .circe_require_supported(translated$check)
  legacy <- tryCatch(.circe_import_legacy(expr, id, label), error = function(e) NULL)
  if (is.null(legacy)) return(translated$population)
  legacy$circe_v2 <- list(index = translated$population$index, filters = translated$population$filters,
    coverage = translated$population$coverage)
  legacy
}

.circeOriginalExport <- function(pop) {
  provenance <- pop$circe_provenance
  if (is.null(provenance$original_json)) return(NULL)
  baseline <- tryCatch(.circe_import_unchecked(provenance$original_json, pop$id, pop$label), error = function(e) NULL)
  if (is.null(baseline) || !identical(.circe_population_digest(pop), .circe_population_digest(baseline))) return(NULL)
  .ohdsi_read_definition(provenance$original_json)
}

.circeNativeCandidate <- function(pop) {
  if (!is.null(pop[["index"]])) return(pop)
  if (is.null(pop$circe_v2) || is.null(pop$circe_provenance$original_json)) return(NULL)
  baseline <- .circe_import_unchecked(pop$circe_provenance$original_json, pop$id, pop$label)
  legacy <- function(p) .circe_hash(.jcsCanonical(.recipe_strip_classes(list(index_event = p$index_event, filters = p$filters))))
  prior_legacy <- pop$circe_provenance$translation_legacy_digest %||% legacy(baseline)
  prior_shadow <- pop$circe_provenance$translation_digest %||% .circe_hash(.jcsCanonical(.recipe_strip_classes(baseline$circe_v2)))
  if (!identical(legacy(pop), prior_legacy)) {
    if (!identical(.circe_hash(.jcsCanonical(.recipe_strip_classes(pop$circe_v2))), prior_shadow))
      stop("ambiguous_circe_edit: both imported representations changed.", call. = FALSE)
    return(NULL)
  }
  shadow <- pop$circe_v2
  pop$index <- shadow$index; pop$filters <- shadow$filters
  pop$coverage <- pop$coverage %||% shadow$coverage
  pop$index_event <- NULL; pop$circe_v2 <- NULL
  pop
}

.circe_check_impl <- function(x, direction) {
  if (direction == "import") return(.circeTranslate(.ohdsi_read_definition(x))$check)
  if (inherits(x, "omop_recipe")) {
    x$populations <- Filter(function(pop) {
      if (!is.null(.circeOriginalExport(pop))) return(FALSE)
      native <- .circeNativeCandidate(pop)
      if (is.null(native)) return(TRUE)
      is.null(tryCatch(.circeNativeExport(native), error = function(e) NULL))
    }, x$populations)
    if (!length(x$populations)) return(.circe_check_result(list()))
  }
  .circe_check_legacy_impl(x, direction)
}
