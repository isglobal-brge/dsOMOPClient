# Exchange OHDSI time-at-risk definitions

Translate CohortMethod study-population settings or IncidencePrevalence
target-denominator timeAtRisk offsets to native, independently anchored
`omop_window()` bounds and explicit censoring controls. These functions
exchange definitions. `omop_time_at_risk_options()` supplies the options
of an ordinary private `omop_output(format = "survival", ...)`.

## Usage

``` r
omop_time_at_risk(
  window,
  censor = list("observation_end"),
  min_days = 1L,
  max_days = NULL,
  next_window = "none",
  observation_anchor = "index",
  prior_outcome = NULL
)

omop_import_time_at_risk(x, package = c("CohortMethod", "IncidencePrevalence"))

omop_export_time_at_risk(
  x,
  package = c("CohortMethod", "IncidencePrevalence"),
  json = FALSE
)

omop_time_at_risk_options(x, outcomes)
```

## Arguments

  - window:
    
    Native `omop_window()` with a finite start.

  - censor:
    
    Explicit survival censor sources. OHDSI imports never add death
    censoring. CohortMethod caps at observation end; IncidencePrevalence
    also caps at target cohort end.

  - min\_days:
    
    Minimum inclusive risk duration. Zero reproduces CohortMethod's
    disabled duration filter, including empty windows.

  - max\_days:
    
    Maximum inclusive risk duration, or `NULL` for no cap.

  - next\_window:
    
    `"none"`, chronological `"entry"`, or `"start_offset"`, the
    CohortMethod 6.0.3 ordering by risk-start offset within person. Ties
    use the native roster order (cohort row ID).

  - observation\_anchor:
    
    `"entry"` for native observed-block semantics, or `"index"` for the
    observation period containing the cohort index.

  - prior\_outcome:
    
    Optional native `list(window = omop_window(), action = "exclude")`
    declaration.

  - x:
    
    Settings object/list, JSON string/file, native definition, or, for
    IncidencePrevalence, a two-element numeric vector or list of these
    vectors.

  - package:
    
    `"CohortMethod"` or `"IncidencePrevalence"`.

  - json:
    
    Return JSON instead of an R list/vector. JSON represents an
    unbounded IncidencePrevalence upper endpoint as `"Inf"`.

  - outcomes:
    
    Named list of native outcome events for survival output.

## Value

An `omop_time_at_risk`, list of such objects, upstream settings, or
native survival options.

## Details

CohortMethod 6.0.3 is pinned to commit
`dd1a2a856ef608547a99d3db2d60d5c872f80dc6`. Both ends are inclusive. Its
implementation caps risk end at start + maxDaysAtRisk, so a setting of
30 permits 31 days; the native maximum is therefore 31. The minimum uses
end - start + 1 and is tested before any outcome shortens survival time.
Prior-outcome exclusion uses (index - priorOutcomeLookback, risk start),
with both boundaries open. Next-window censoring ends the preceding
window one day before the next start, after prior-outcome exclusion and
before the minimum-duration filter. Upstream ties depend on input order;
reproducible cross-tool comparisons must use the same cohort-row order.
The adapter accepts the documented start/end anchor strings, not
undocumented aliases.

IncidencePrevalence 1.2.1 is pinned to commit
`1bbb79f5f1f61ed51da107e5edb061d0d852150f`. Its target-denominator
offsets are nonnegative, anchored to target entry, and inclusive; Inf is
unbounded before observation/cohort-end censoring. Empty windows
contribute no time. Denominator eligibility (age, sex, study dates,
prior observation) must already be represented by the population. This
is the timeAtRisk convention of generateTargetDenominatorCohortSet, not
an adapter for all estimateIncidence washout, repeated-event or
calendar-interval settings.

Native survival options explicitly request inclusive day counts and
expose time\_at\_risk (before outcome censoring) alongside
follow\_up\_days (through the first outcome). All rows remain
server-private and existing publication and aggregate gates apply.
Export refuses native controls that the selected upstream representation
cannot express rather than silently dropping them.

## Examples

``` r
tar <- omop_import_time_at_risk(list(riskWindowStart = 1,
  riskWindowEnd = 30, endAnchor = "cohort start"), "CohortMethod")
omop_export_time_at_risk(tar, "CohortMethod")
omop_time_at_risk_options(tar,
  list(outcome = omop_event("condition_occurrence", 4329847)))
omop_import_time_at_risk(c(0, Inf), "IncidencePrevalence")
```
