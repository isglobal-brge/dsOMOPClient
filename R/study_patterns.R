#' Compare baseline and follow-up measurements in one indexed study
#'
#' Creates an ordinary language-2 recipe with five columns: baseline, followup,
#' difference (followup minus baseline), ratio (followup divided by baseline),
#' and percent_change (100 times difference divided by baseline). Selection and
#' arithmetic occur privately on the server when the recipe is executed.
#'
#' @param index Typed event defining study entry.
#' @param measure Numeric measurement or observation event with an explicit
#'   \code{omop_unit()} policy. Define the clinical concept and comparable scale.
#' @param baseline,followup Index-relative windows. Defaults are days -365 to -1
#'   and 1 to 365, inclusive. Windows must be ordered and disjoint.
#' @param select Index selection, using the recipe library's conventions:
#'   first_eligible, first, last or all.
#' @return An editable \code{omop_recipe}, with episode grain, output
#'   \code{change}, and provenance ID \code{study.baseline_followup}, version 1.0.0.
#' @details The last baseline record and first follow-up record are selected
#' with \code{missing = "keep"}. A missing selected value is not replaced by a
#' more distant measurement. Ties follow the native reducer's stable ordering.
#' Zero baseline makes ratio and percentage change NA; difference remains
#' defined. Negative denominators are permitted. Windows describe selection,
#' not complete observation or a causal treatment effect. Coverage uses the
#' library defaults (unique, drop ambiguous/missing, gap zero). No full-window
#' coverage restriction is added. Repeated index episodes stay separate.
#' Intermediate variables are private; publication and later aggregates keep
#' their existing gates. Use \code{recipe_library_list()} for complementary
#' cohort, survival, adherence and longitudinal workflows; see \link{study_patterns}.
#' @examples
#' change <- recipe_study_change(
#'   index = omop_event("visit_occurrence", 9201),
#'   measure = omop_event("measurement", 3025315, unit = omop_unit(9529)),
#'   followup = omop_window(30L, 90L))
#' recipe_explain(change)
#' recipe_codebook(change)
#' @export
recipe_study_change <- function(index, measure,
                                baseline = omop_window(-365L, -1L),
                                followup = omop_window(1L, 365L),
                                select = "first_eligible") {
  if (!inherits(index, "omop_event") || !inherits(measure, "omop_event"))
    stop("Supply typed index and measure events with omop_event().", call. = FALSE)
  .library_check_value(measure, list(numeric_event = TRUE), "measure", omop_recipe())
  if (is.null(measure$unit)) stop("The study change pattern requires omop_unit() on measure.", call. = FALSE)
  select <- match.arg(select, c("first_eligible", "first", "last", "all"))
  for (window in list(baseline, followup)) {
    if (!inherits(window, "omop_window") || !identical(window$anchor, "index") ||
        any(vapply(list(window$start, window$end), function(x)
          !is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x), logical(1))))
      stop("Study change windows need finite day offsets relative to index.", call. = FALSE)
  }
  if (baseline$start > baseline$end || followup$start > followup$end || baseline$end >= followup$start)
    stop("Baseline and follow-up windows must be ordered and disjoint.", call. = FALSE)
  before <- omop_variable(event = measure,
    reducer = omop_reduce("last_value", window = baseline, missing = "keep"))
  after <- omop_variable(event = measure,
    reducer = omop_reduce("first_value", window = followup, missing = "keep"))
  unit <- .formulaUnit(before)
  delta <- .formulaOp("-", .formulaCol("followup"), .formulaCol("baseline"))
  quotient <- .formulaOp("/", .formulaCol("followup"), .formulaCol("baseline"))
  percentage <- .formulaOp("*", .formulaLit(100),
    .formulaOp("/", delta, .formulaCol("baseline")))
  inputs <- list(baseline = before, followup = after)
  variables <- list(baseline = before, followup = after,
    difference = .formulaDerive(inputs, delta, unit),
    ratio = .formulaDerive(inputs, quotient, "1"),
    percent_change = .formulaDerive(inputs, percentage, "percent"))
  recipe <- omop_recipe(variables = variables,
    populations = list(omop_population("study",
      index = omop_index(index, select = select, end = omop_end("observation_end")),
      coverage = omop_coverage(policy = "unique", on_ambiguous = "drop", on_missing = "drop", gap = 0L))),
    outputs = list(omop_output("change", rows = "study", format = "wide",
      grain = "episode", columns = names(variables))), publish = "change")
  recipe$meta$study_pattern <- list(id = "study.baseline_followup", version = "1.0.0")
  recipe
}

#' Worked study patterns
#'
#' Start with \code{recipe_study_change()} for baseline/follow-up comparisons.
#' The installed library supplies the other study building blocks:
#' \describe{
#'   \item{Cohort comparison}{\code{cohort.active_comparator}: new users of two
#'     declared treatments, baseline variables and survival on the same roster.}
#'   \item{Adherence}{\code{drug.adherence_components}: private covered-days and
#'     observation denominators. Their ratio needs the study's denominator rule.}
#'   \item{Survival}{\code{survival.first_event}, \code{survival.competing_risk},
#'     and \code{survival.recurrent_events}: declare outcomes and risk windows.}
#'   \item{Longitudinal}{\code{panel.measurements}, \code{panel.incidence},
#'     \code{panel.sccs}, \code{longitudinal.event_log}: period or event rows;
#'     these tables do not themselves fit a longitudinal model.}
#'   \item{Derived variables}{\code{comorbidity.*} and typed \code{omop_formula_*}
#'     constructors: fixed clinical definitions with declared units and inputs.}
#' }
#' Discover exact inputs with \code{recipe_library_describe(id)}, bind with
#' \code{recipe_bind()}, inspect with \code{recipe_explain()} and publish with
#' \code{recipe_execute()}. A table that passes publication still needs the
#' chosen analysis endpoint's disclosure checks. The accompanying
#' \code{study-patterns} vignette contains complete client declarations.
#' @name study_patterns
#' @seealso \code{\link{recipe_study_change}}, \code{\link{recipe_library_list}},
#'   \code{\link{recipe_study_bundle}}
NULL
