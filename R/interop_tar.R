# Public temporal definitions; no result tables or patient data are read here.
.interopTarInteger <- function(x, name, minimum = -.Machine$integer.max,
                               maximum = .Machine$integer.max) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      x != trunc(x) || x < minimum || x > maximum) {
    stop(name, " must be one exact integer in ", minimum, "..", maximum, ".", call. = FALSE)
  }
  as.integer(x)
}

.interopTarBound <- function(window, side) {
  x <- window[[side]]
  if (is.null(x)) return(NULL)
  if (inherits(x, "omop_bound")) return(x)
  omop_bound(window$anchor, x)
}

#' Exchange OHDSI time-at-risk definitions
#'
#' Translate CohortMethod study-population settings or IncidencePrevalence
#' target-denominator timeAtRisk offsets to native, independently anchored
#' \code{omop_window()} bounds and explicit censoring controls. These functions
#' exchange definitions. \code{omop_time_at_risk_options()} supplies the options
#' of an ordinary private \code{omop_output(format = "survival", ...)}.
#'
#' @param window Native \code{omop_window()} with a finite start.
#' @param censor Explicit survival censor sources. OHDSI imports never add death
#'   censoring. CohortMethod caps at observation end; IncidencePrevalence also
#'   caps at target cohort end.
#' @param min_days Minimum inclusive risk duration. Zero reproduces
#'   CohortMethod's disabled duration filter, including empty windows.
#' @param max_days Maximum inclusive risk duration, or \code{NULL} for no cap.
#' @param next_window \code{"none"}, chronological \code{"entry"}, or
#'   \code{"start_offset"}, the CohortMethod 6.0.3 ordering by risk-start offset
#'   within person. Ties use the native roster order (cohort row ID).
#' @param observation_anchor \code{"entry"} for native observed-block semantics,
#'   or \code{"index"} for the observation period containing the cohort index.
#' @param prior_outcome Optional native \code{list(window = omop_window(),
#'   action = "exclude")} declaration.
#' @param x Settings object/list, JSON string/file, native definition, or, for
#'   IncidencePrevalence, a two-element numeric vector or list of these vectors.
#' @param package \code{"CohortMethod"} or \code{"IncidencePrevalence"}.
#' @param json Return JSON instead of an R list/vector. JSON represents an
#'   unbounded IncidencePrevalence upper endpoint as \code{"Inf"}.
#' @param outcomes Named list of native outcome events for survival output.
#' @return An \code{omop_time_at_risk}, list of such objects, upstream settings,
#'   or native survival options.
#' @details
#' CohortMethod 6.0.3 is pinned to commit
#' \code{dd1a2a856ef608547a99d3db2d60d5c872f80dc6}. Both ends are inclusive.
#' Its implementation caps risk end at start + maxDaysAtRisk, so a setting of
#' 30 permits 31 days; the native maximum is therefore 31. The minimum uses
#' end - start + 1 and is tested before any outcome shortens survival time.
#' Prior-outcome exclusion uses (index - priorOutcomeLookback, risk start),
#' with both boundaries open. Next-window censoring ends the preceding window
#' one day before the next start, after prior-outcome exclusion and before the
#' minimum-duration filter. Upstream ties depend on input order; reproducible
#' cross-tool comparisons must use the same cohort-row order. The adapter
#' accepts the documented start/end anchor strings, not undocumented aliases.
#'
#' IncidencePrevalence 1.2.1 is pinned to commit
#' \code{1bbb79f5f1f61ed51da107e5edb061d0d852150f}. Its target-denominator
#' offsets are nonnegative, anchored to target entry, and inclusive; Inf is
#' unbounded before observation/cohort-end censoring. Empty windows contribute
#' no time. Denominator eligibility (age, sex, study dates, prior observation)
#' must already be represented by the population. This is the timeAtRisk
#' convention of generateTargetDenominatorCohortSet, not an adapter for all
#' estimateIncidence washout, repeated-event or calendar-interval settings.
#'
#' Native survival options explicitly request inclusive day counts and expose
#' time_at_risk (before outcome censoring) alongside follow_up_days (through
#' the first outcome). All rows remain server-private and existing publication
#' and aggregate gates apply. Export refuses native controls that the selected
#' upstream representation cannot express rather than silently dropping them.
#' @examples
#' tar <- omop_import_time_at_risk(list(riskWindowStart = 1,
#'   riskWindowEnd = 30, endAnchor = "cohort start"), "CohortMethod")
#' omop_export_time_at_risk(tar, "CohortMethod")
#' omop_time_at_risk_options(tar,
#'   list(outcome = omop_event("condition_occurrence", 4329847)))
#' omop_import_time_at_risk(c(0, Inf), "IncidencePrevalence")
#' @export
omop_time_at_risk <- function(window, censor = list("observation_end"),
                              min_days = 1L, max_days = NULL,
                              next_window = "none", observation_anchor = "index",
                              prior_outcome = NULL) {
  if (!inherits(window, "omop_window") || is.null(window$start)) {
    stop("window must be an omop_window() with a finite start.", call. = FALSE)
  }
  min_days <- .interopTarInteger(min_days, "min_days", 0L)
  if (!is.null(max_days)) max_days <- .interopTarInteger(max_days, "max_days", 1L)
  next_window <- .v2_choice(next_window, c("none", "entry", "start_offset"), "next_window")
  observation_anchor <- .v2_choice(observation_anchor, c("entry", "index"), "observation_anchor")
  if (is.character(censor)) censor <- as.list(censor)
  if (!is.list(censor) || !length(censor)) stop("censor must explicitly list censor sources.", call. = FALSE)
  if (!is.null(prior_outcome) &&
      (!is.list(prior_outcome) || !inherits(prior_outcome$window, "omop_window") ||
       !identical(prior_outcome$action %||% "exclude", "exclude") ||
       length(setdiff(names(prior_outcome), c("window", "action"))))) {
    stop("prior_outcome must contain window = omop_window() and action = 'exclude'.", call. = FALSE)
  }
  structure(list(window = window, censor = unname(censor), min_days = min_days,
    max_days = max_days, next_window = next_window, observation_anchor = observation_anchor,
    prior_outcome = prior_outcome), class = c("omop_time_at_risk", "list"))
}

.interopTarCmDefaults <- function() list(removeSubjectsWithPriorOutcome = TRUE,
  priorOutcomeLookback = 99999L, minDaysAtRisk = 1L, maxDaysAtRisk = 99999L,
  riskWindowStart = 0L, startAnchor = "cohort start", riskWindowEnd = 0L,
  endAnchor = "cohort end", censorAtNewRiskWindow = FALSE)

#' @rdname omop_time_at_risk
#' @export
omop_import_time_at_risk <- function(x, package = c("CohortMethod", "IncidencePrevalence")) {
  package <- match.arg(package)
  if (package == "CohortMethod") {
    if (inherits(x, "CreateStudyPopulationArgs") && is.environment(x)) {
      # Read only the documented scalar members; never deserialize code.
      x <- lapply(names(.interopTarCmDefaults()), function(n) x[[n]]) |>
        stats::setNames(names(.interopTarCmDefaults()))
    } else if (is.list(x) && inherits(x, "CreateStudyPopulationArgs")) x <- unclass(x)
    x <- .ohdsi_read_definition(x)
    defaults <- .interopTarCmDefaults()
    if (length(x) && (is.null(names(x)) || length(setdiff(names(x), names(defaults))))) {
      stop("Unsupported CohortMethod study-population setting.", call. = FALSE)
    }
    args <- defaults
    for (n in names(x)) args[n] <- x[n]
    for (n in c("priorOutcomeLookback", "minDaysAtRisk", "maxDaysAtRisk",
                "riskWindowStart", "riskWindowEnd")) {
      args[[n]] <- .interopTarInteger(args[[n]], n,
        if (n %in% c("riskWindowStart", "riskWindowEnd")) -.Machine$integer.max + 1L else 0L,
        if (n == "maxDaysAtRisk") .Machine$integer.max - 1L else .Machine$integer.max)
    }
    for (n in c("removeSubjectsWithPriorOutcome", "censorAtNewRiskWindow")) {
      args[[n]] <- .v2_flag(args[[n]], n)
    }
    anchor <- function(x) {
      x <- .v2_choice(x, c("cohort start", "cohort end"), "CohortMethod anchor")
      if (x == "cohort start") "index" else "index_end"
    }
    start <- omop_bound(anchor(args$startAnchor), args$riskWindowStart)
    end <- omop_bound(anchor(args$endAnchor), args$riskWindowEnd)
    prior <- if (args$removeSubjectsWithPriorOutcome) list(action = "exclude",
      window = omop_window(omop_bound("index", 1L - args$priorOutcomeLookback),
        omop_bound(start$anchor, start$offset - 1L))) else NULL
    out <- omop_time_at_risk(omop_window(start, end), min_days = args$minDaysAtRisk,
      max_days = args$maxDaysAtRisk + 1L,
      next_window = if (args$censorAtNewRiskWindow) "start_offset" else "none",
      prior_outcome = prior)
    attr(out, "upstream") <- list(package = package, version = "6.0.3",
      commit = "dd1a2a856ef608547a99d3db2d60d5c872f80dc6", settings = args)
    return(out)
  }
  if (is.character(x)) x <- .ohdsi_read_definition(x)
  if (is.list(x) && identical(names(x), "timeAtRisk")) x <- x$timeAtRisk
  if (is.list(x) && is.null(names(x)) && length(x) == 2L &&
      all(vapply(x, function(y) is.atomic(y) && length(y) == 1L, logical(1)))) x <- unlist(x)
  if (is.list(x)) {
    if (!is.null(names(x)) || !length(x)) stop("Supply timeAtRisk offsets or a list of offset pairs.", call. = FALSE)
    return(lapply(x, omop_import_time_at_risk, package = package))
  }
  if (is.character(x) && length(x) == 2L && identical(x[[2L]], "Inf")) {
    x <- c(suppressWarnings(as.numeric(x[[1L]])), Inf)
  }
  if (!is.numeric(x) || length(x) != 2L || anyNA(x)) stop("timeAtRisk needs two numeric offsets.", call. = FALSE)
  start <- .interopTarInteger(x[[1L]], "timeAtRisk start", 0L)
  end <- if (identical(x[[2L]], Inf)) NULL else .interopTarInteger(x[[2L]], "timeAtRisk end", start)
  out <- omop_time_at_risk(omop_window(start, end), censor = c("observation_end", "index_end"))
  attr(out, "upstream") <- list(package = package, version = "1.2.1",
    commit = "1bbb79f5f1f61ed51da107e5edb061d0d852150f")
  out
}

#' @rdname omop_time_at_risk
#' @export
omop_export_time_at_risk <- function(x, package = c("CohortMethod", "IncidencePrevalence"), json = FALSE) {
  package <- match.arg(package)
  json <- .v2_flag(json, "json")
  if (is.list(x) && !inherits(x, "omop_time_at_risk") && is.null(names(x)) && length(x)) {
    if (package != "IncidencePrevalence") stop("CohortMethod exports one risk window.", call. = FALSE)
    out <- lapply(x, omop_export_time_at_risk, package = package)
  } else {
    if (!inherits(x, "omop_time_at_risk")) stop("x must be an omop_time_at_risk().", call. = FALSE)
    upstream <- attr(x, "upstream", exact = TRUE)
    x <- do.call(omop_time_at_risk, unclass(x))
    a <- .interopTarBound(x$window, "start"); b <- .interopTarBound(x$window, "end")
    if (package == "CohortMethod") {
      fail <- function() stop("Native time-at-risk controls have no exact CohortMethod representation.", call. = FALSE)
      if (!identical(x$censor, list("observation_end")) || x$observation_anchor != "index" ||
          !x$next_window %in% c("none", "start_offset") || is.null(b) || is.null(x$max_days)) fail()
      anchor <- function(z) {
        if (!is.character(z$anchor) || length(z$anchor) != 1L || !z$anchor %in% c("index", "index_end")) fail()
        if (z$anchor == "index") "cohort start" else "cohort end"
      }
      out <- .interopTarCmDefaults()
      out$riskWindowStart <- a$offset; out$startAnchor <- anchor(a)
      out$riskWindowEnd <- b$offset; out$endAnchor <- anchor(b)
      out$minDaysAtRisk <- x$min_days
      out$maxDaysAtRisk <- x$max_days - 1L
      out$censorAtNewRiskWindow <- x$next_window == "start_offset"
      out$removeSubjectsWithPriorOutcome <- !is.null(x$prior_outcome)
      if (is.null(x$prior_outcome) && identical(upstream$package, "CohortMethod") &&
          !is.null(upstream$settings$priorOutcomeLookback)) {
        out$priorOutcomeLookback <- .interopTarInteger(upstream$settings$priorOutcomeLookback,
          "priorOutcomeLookback", 0L)
      }
      if (!is.null(x$prior_outcome)) {
        p <- .interopTarBound(x$prior_outcome$window, "start")
        q <- .interopTarBound(x$prior_outcome$window, "end")
        if (is.null(p) || is.null(q) || !identical(p$anchor, "index") || p$offset > 1L ||
            !identical(q$anchor, a$anchor) || q$offset != a$offset - 1L) fail()
        out$priorOutcomeLookback <- 1L - p$offset
      }
    } else {
      if (!identical(x$censor, list("observation_end", "index_end")) ||
          !identical(a$anchor, "index") || a$offset < 0L ||
          (!is.null(b) && (!identical(b$anchor, "index") || b$offset < a$offset)) ||
          x$min_days != 1L || !is.null(x$max_days) || x$next_window != "none" ||
          x$observation_anchor != "index" || !is.null(x$prior_outcome)) {
        stop("Native time-at-risk controls have no exact IncidencePrevalence representation.", call. = FALSE)
      }
      out <- c(a$offset, if (is.null(b)) Inf else b$offset)
    }
  }
  if (json) jsonlite::toJSON(out, auto_unbox = TRUE, null = "null", na = "string", digits = NA) else out
}

#' @rdname omop_time_at_risk
#' @export
omop_time_at_risk_options <- function(x, outcomes) {
  if (!inherits(x, "omop_time_at_risk")) stop("x must be an omop_time_at_risk().", call. = FALSE)
  x <- do.call(omop_time_at_risk, unclass(x))
  out <- list(outcomes = outcomes, tar = x$window, censor = x$censor,
    min_days_at_risk = x$min_days, next_risk_window = x$next_window,
    observation_anchor = x$observation_anchor, day_count = "inclusive",
    format = "survival", event_order = "first", same_day_priority = "event")
  if (!is.null(x$max_days)) out$max_days_at_risk <- x$max_days
  if (!is.null(x$prior_outcome)) out$prior_outcome <- x$prior_outcome
  out
}
