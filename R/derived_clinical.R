# Clinical derivations share the catalogue's assignment, scope and release APIs.

#' Supply a licensed defined daily dose reference
#'
#' Creates a reference with exactly four columns: integer OMOP
#' \code{ingredient_concept_id}, integer \code{route_concept_id}, positive numeric
#' \code{ddd}, and \code{unit} (mg, g, ug, mL, L, IU, mmol or mol). One row per
#' ingredient/route pair is required. Route 0 matches only an unknown route;
#' it is not a wildcard. Select the intended ATC indication and reference year
#' before constructing this table. Keep that provenance in the study protocol.
#'
#' No WHO ATC/DDD values are shipped. The index restricts commercial copying and
#' redistribution and modification. Supply a reference you are entitled to use,
#' either as an analyst or through your data manager. A CSV with these column
#' names can be read with \code{read.csv()} and passed directly to
#' \code{ds.omop.dose(ddd_reference = ...)}. Missing ingredient/route matches
#' produce missing DDD values, never zero or an inferred reference.
#'
#' @param ingredient_concept_id,route_concept_id Integer concept identifiers.
#' @param ddd Positive reference daily amounts.
#' @param unit Units of the reference amounts.
#' @return A data frame of reference data, not patient data.
#' @references \url{https://atcddd.fhi.no/copyright_disclaimer/416.html}
#' @examples
#' # Invented reference values, not WHO DDD values.
#' reference <- omop_ddd_reference(900001L, 900002L, 0.75, "g")
#' reference$ddd
#' @export
omop_ddd_reference <- function(ingredient_concept_id, route_concept_id, ddd, unit) {
  x <- data.frame(ingredient_concept_id, route_concept_id, ddd, unit, stringsAsFactors = FALSE)
  if (!nrow(x) || !is.numeric(x$ingredient_concept_id) || !is.numeric(x$route_concept_id) ||
      !is.numeric(x$ddd) || any(!is.finite(x$ddd)) || any(x$ddd <= 0) ||
      anyNA(x$ingredient_concept_id) || anyNA(x$route_concept_id) ||
      any(x$ingredient_concept_id <= 0 | x$ingredient_concept_id != floor(x$ingredient_concept_id)) ||
      any(x$route_concept_id < 0 | x$route_concept_id != floor(x$route_concept_id)) ||
      anyNA(x$unit) || any(!x$unit %in% c("mg", "g", "ug", "mL", "L", "IU", "mmol", "mol")) ||
      anyDuplicated(x[c("ingredient_concept_id", "route_concept_id")]))
    stop("Provide unique ingredient/route keys, positive DDD amounts and supported units.", call. = FALSE)
  x
}

#' Derive cumulative and average daily ingredient doses on the server
#'
#' Joins \code{drug_exposure} to \code{drug_strength}. Fixed amounts multiply
#' quantity by amount; quantified packs and actuations multiply quantity by
#' numerator. For unquantified concentrations, OMOP quantities are mL or g and
#' are converted to the denominator unit. A supplied \code{quantity_unit}
#' instead treats quantity as that physical amount and divides by the stated
#' denominator value (or one when absent). It is appropriate only for a scope
#' consisting of divisible products. Mass is normalised to mg, volume to mL,
#' activity to IU and molar amounts to mmol; different dimensions are not added.
#'
#' Recorded end dates are inclusive, with days supply used when end is missing.
#' Windows include carry-in exposure and prorate dose uniformly over its recorded
#' duration. Average daily dose divides cumulative dose by the union of exposed
#' days per ingredient; overlapping prescriptions add dose but not days. There
#' is no stockpiling assumption. Missing duration leaves the daily dose missing.
#' Missing quantity, unsupported strength/unit (including percent or time-release
#' rates), conflicting strength rows or mixed dimensions leave totals missing.
#' DDD totals sum route-matched dose/reference ratios; any missing match makes
#' the person's ingredient DDD total missing.
#'
#' @param start_date,end_date Optional inclusive ISO dates for the exposure window.
#' @param ddd_reference Reference from \code{\link{omop_ddd_reference}}, or a
#'   data frame of the same format. NULL computes doses without DDDs.
#' @param quantity_unit \code{"omop"} (default), mg, g, mL or L.
#' @param ... Arguments to \code{\link{ds.omop.analysis.run}}, including
#'   \code{cohort}, \code{tables}, \code{newobj}, \code{symbol}, and \code{datasources}.
#' @return Assignment result identifying a protected server-side table with
#'   person, ingredient, unit, cumulative dose, exposed days, average daily dose,
#'   cumulative DDD and average daily DDD. No per-person values are returned.
#' @references \url{https://ohdsi.github.io/CommonDataModel/drug_dose.html}
#' @examples
#' \dontrun{
#' # Two 10-day prescriptions, 20 and 10 tablets of 500 mg, overlap by 5 days:
#' # cumulative dose = 15000 mg; exposed days = 15; daily dose = 1000 mg/day.
#' ds.omop.dose(start_date = "2020-01-01", end_date = "2020-01-31",
#'              newobj = "doses")
#' }
#' @export
ds.omop.dose <- function(start_date = NULL, end_date = NULL, ddd_reference = NULL,
                         quantity_unit = "omop", ...) {
  ds.omop.analysis.run("dsomop:derived.dose", params = list(start_date = start_date,
    end_date = end_date, ddd_reference = ddd_reference, quantity_unit = quantity_unit), ...)
}

#' Count distinct treatments exposed in a window on the server
#'
#' Counts distinct RxNorm ingredients (including every ingredient in a
#' combination product), or ATC ancestors at the requested level, across any
#' exposure overlapping the inclusive window. This is window prevalence, not
#' maximum simultaneous treatment. Recorded end dates take precedence over days
#' supply; when both are missing a record covers its start day. Unmapped drugs
#' are excluded from ingredient/class counts. Persons without mapped exposure
#' receive zero. Repeated prescriptions never inflate the count.
#'
#' @param grouping \code{"ingredient"} or \code{"atc"}.
#' @param atc_level ATC level 1 through 5, default 4, using the site's vocabulary.
#' @inheritParams ds.omop.dose
#' @return Assignment result for server-side person, \code{n_treatments} and
#'   \code{polypharmacy} (0-4, 5-9, 10+) columns.
#' @examples
#' \dontrun{
#' # Six prescriptions containing five distinct ingredients yield 5 and "5-9".
#' ds.omop.polypharmacy("2020-01-01", "2020-01-31", newobj = "medicines")
#' }
#' @export
ds.omop.polypharmacy <- function(start_date = NULL, end_date = NULL,
                                 grouping = "ingredient", atc_level = 4L, ...) {
  ds.omop.analysis.run("dsomop:derived.polypharmacy", params = list(start_date = start_date,
    end_date = end_date, grouping = grouping, atc_level = atc_level), ...)
}

#' Release protected treatment-era pathway counts
#'
#' Builds ingredient or ATC eras per person, merging consecutive exposures of
#' the same treatment across at most \code{gap_days} uncovered days. Closed
#' date intervals follow \code{\link{ds.omop.polypharmacy}}. Overlapping eras
#' form sorted combinations (\code{11+12}); uncovered internal intervals become
#' \code{gap}; consecutive identical states collapse. The complete sequence is
#' counted once per distinct person. People without mapped exposure contribute
#' no path. Counts pass the existing minimum-person and count-small-cell suppression gate.
#' Rare complete sequences pool into \code{other}, which must also pass the gate.
#' No individual sequence or rare sequence label is released or assigned.
#'
#' This implements TreatmentPatterns-style era/gap/combination semantics with
#' one-day minimum overlap; it does not claim parity with all upstream switching,
#' combination-window or minimum-duration options.
#'
#' @param gap_days Non-negative number of uncovered days allowed within an era.
#' @inheritParams ds.omop.polypharmacy
#' @return Protected aggregate analysis result, with pathway and person count.
#' @references \url{https://darwin-eu.github.io/TreatmentPatterns/articles/ComputingTreatmentPathways.html}
#' @examples
#' \dontrun{
#' # A on days 1-5 and 8-10, B on 3-6 -> A > A+B > B > gap > A.
#' ds.omop.treatment_pathways("2020-01-01", "2020-12-31", gap_days = 0)
#' }
#' @export
ds.omop.treatment_pathways <- function(start_date = NULL, end_date = NULL,
                                       grouping = "ingredient", atc_level = 4L,
                                       gap_days = 0L, ...) {
  ds.omop.analysis.run("dsomop:derived.pathways", params = list(start_date = start_date,
    end_date = end_date, grouping = grouping, atc_level = atc_level, gap_days = gap_days), ...)
}

#' Create outcome-anchored HIP pregnancy episodes on the server
#'
#' Uses the published Hierarchy-based Inference of Pregnancy (HIP) outcome
#' hierarchy, outcome spacing and gestational evidence. The maintained
#' PregnancyIdentifier implementation and its reference concept sets are pinned
#' in the server package; gestation-only pregnancies are excluded from this
#' outcome-anchored route. Default eligibility is recorded female sex and age
#' 15 through 55 at each evidence event. Missing birth month/day uses January/1.
#' The date window restricts evidence events before inference; an inferred start
#' can precede \code{start_date}. Inconsistent outcome anchors may become PREG.
#'
#' \code{as_cohort = TRUE} creates a temporary cohort for population scoping.
#' Use \code{omop_pregnancy_source()} within \code{omop_index()} to index a
#' recipe directly on inferred pregnancy start/end dates.
#' Otherwise an assigned table includes episode start/end, outcome and episode
#' number for covariate use. Date presentation follows the existing assignment
#' policy (default removal; use \code{date_handling = "relative"} for offsets).
#' Absolute dates used for inference and indexing remain private.
#'
#' @param as_cohort Create a temporary population cohort instead of assigning covariates.
#' @param min_age,max_age Inclusive ages at evidence events.
#' @param outcome Optional outcome category (LB, SB, SA, AB, ECT, DELIV or PREG);
#'   \code{"all"} keeps every outcome. Applied after episode inference.
#' @param ... For covariates, arguments to \code{\link{ds.omop.analysis.run}};
#'   for a cohort, arguments to \code{\link{ds.omop.cohort.create}}.
#' @inheritParams ds.omop.dose
#' @return Assignment result or a temporary cohort handle. \code{omop_pregnancy_source()}
#'   returns a declarative index source. No person episodes are returned to the analyst.
#' @references \url{https://darwin-eu.github.io/PregnancyIdentifier/articles/hip.html}
#'   \url{https://github.com/jonessarae/n3c_pregnancy_cohort}
#' @examples
#' \dontrun{
#' pregnancies <- ds.omop.pregnancy_episodes(as_cohort = TRUE)
#' # Use pregnancies as the cohort in subsequent analyses.
#' ds.omop.polypharmacy(cohort = pregnancies, newobj = "pregnancy_medicines")
#' ds.omop.pregnancy_episodes(date_handling = "relative", newobj = "pregnancy_covariates")
#' # A 30-week record on day 210 and live birth on day 280 anchor days 0-280.
#' recipe <- omop_recipe(
#'   populations = omop_population("pregnancies", index = omop_index(
#'     omop_pregnancy_source(outcome = "LB"), select = "all",
#'     end = omop_end("interval_end"))),
#'   variables = list(age = omop_age()),
#'   outputs = omop_output("baseline", rows = "pregnancies", variables = "age"))
#' recipe_execute(recipe)
#' }
#' @export
ds.omop.pregnancy_episodes <- function(start_date = NULL, end_date = NULL,
                                       min_age = 15L, max_age = 55L,
                                       as_cohort = FALSE, outcome = "all", ...) {
  params <- list(start_date = start_date, end_date = end_date, min_age = min_age, max_age = max_age,
                 outcome = outcome)
  if (isTRUE(as_cohort)) return(ds.omop.cohort.create(
    list(type = "pregnancy_hip", pregnancy = params), ...))
  ds.omop.analysis.run("dsomop:derived.pregnancy", params = params, ...)
}

#' @rdname ds.omop.pregnancy_episodes
#' @export
omop_pregnancy_source <- function(start_date = NULL, end_date = NULL,
                                  min_age = 15L, max_age = 55L, outcome = "all") {
  date <- function(x) {
    if (is.null(x)) return(NULL)
    if (!is.character(x) || length(x) != 1L || is.na(x) ||
        !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) ||
        is.na(as.Date(x, format = "%Y-%m-%d")) ||
        as.character(as.Date(x, format = "%Y-%m-%d")) != x)
      stop("Pregnancy source dates must be ISO dates.", call. = FALSE)
    x
  }
  start_date <- date(start_date); end_date <- date(end_date)
  min_age <- .v2_int(min_age, "min_age", min = 0L, max = 120L)
  max_age <- .v2_int(max_age, "max_age", min = 0L, max = 120L)
  if (!is.numeric(min_age) || !is.numeric(max_age) || min_age > max_age ||
      (!is.null(start_date) && !is.null(end_date) && start_date > end_date))
    stop("Pregnancy source requires ordered age and date bounds.", call. = FALSE)
  outcome <- .v2_choice(outcome, c("all", "LB", "SB", "SA", "AB", "ECT", "DELIV", "PREG"), "outcome")
  list(pregnancy_hip = list(start_date = start_date, end_date = end_date,
    min_age = min_age, max_age = max_age, outcome = outcome))
}

#' Release an attrition table for a cohort or recipe
#'
#' Recomputes inclusion steps privately in one request. Cohort steps follow
#' \code{inclusion_criteria} in order. Recipe steps are the ordered children of
#' the selected population's top-level AND criterion; an OR or NOT tree
#' is a single step. The initial row retains index selection, parent and
#' coverage policies, but removes that population's eligibility criteria.
#' Each later row applies one more criterion. Counts are distinct persons,
#' never episode counts. No output table is published while counting.
#'
#' Every count passes the existing minimum-person and small-cell suppression rule. Publicly
#' specified steps that fail the gate remain present with an NA count and
#' \code{status = "suppressed"}; zero and small steps are indistinguishable.
#' Per-site and pooled displays retain suppressed steps. A pooled count requires
#' a released count from every site, including with permissive pooling settings;
#' missing counts are never inferred from other steps.
#'
#' @param spec Cohort specification accepted by \code{\link{ds.omop.cohort.create}}.
#' @param recipe An \code{omop_recipe}.
#' @param population Name of the recipe's criteria or index population.
#' @param ... Arguments to \code{\link{ds.omop.analysis.run}} such as
#'   \code{symbol}, \code{datasources} and \code{type}. Scope belongs in the
#'   recipe/cohort definition, not an additional analysis scope.
#'   Convert a workspace-table recipe scope to a cohort with
#'   \code{ds.omop.cohort.from_table()} before requesting attrition.
#' @return Protected aggregate analysis result, including suppressed rows.
#' @examples
#' \dontrun{
#' spec <- list(type = "drug", concept_set = 1124300,
#'   inclusion_criteria = list(list(table = "condition_occurrence", concept_set = 201826)))
#' ds.omop.cohort.attrition(spec)
#' # A 20-person initial cohort narrowed to 12 then 2 persons returns released
#' # supported counts and a final suppressed row, never the number 2.
#' recipe <- recipe_library_instantiate("cohort.new_users", drug = 1124300L)
#' recipe_attrition(recipe, population = "new_users")
#' }
#' @export
ds.omop.cohort.attrition <- function(spec, ...) {
  ds.omop.analysis.run("dsomop:derived.attrition",
    params = list(attrition_spec = list(kind = "cohort", cohort = spec)), ...)
}

#' @rdname ds.omop.cohort.attrition
#' @export
recipe_attrition <- function(recipe, population = "study", ...) {
  plan <- recipe_to_plan(recipe)
  ds.omop.analysis.run("dsomop:derived.attrition",
    params = list(attrition_spec = list(kind = "recipe", plan = plan, population = population)), ...)
}

# Only public step identities and already released counts enter this display.
# Never sum here: the common pooling contract authorises any combined value.
.derivedAttritionPooledDisplay <- function(per_site, pooled) {
  if (!length(per_site)) return(pooled)
  skeleton <- data.frame(step = per_site[[1L]]$step, inclusion = per_site[[1L]]$inclusion)
  same_steps <- vapply(per_site, function(x)
    identical(x$step, skeleton$step) && identical(x$inclusion, skeleton$inclusion), logical(1L))
  if (!all(same_steps)) stop("Attrition step definitions differ between sites.", call. = FALSE)
  count <- if (is.null(pooled)) rep(NA_real_, nrow(skeleton)) else
    pooled$person_count[match(skeleton$step, pooled$step)]
  complete <- Reduce(`&`, lapply(per_site, function(x) is.finite(x$person_count)))
  count[!complete] <- NA_real_
  skeleton$person_count <- count
  skeleton$status <- ifelse(is.na(count), "suppressed", "released")
  skeleton
}
