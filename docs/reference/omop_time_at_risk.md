<div id="main" class="col-md-9" role="main">

# Exchange OHDSI time-at-risk definitions

<div class="ref-description section level2">

Translate CohortMethod study-population settings or IncidencePrevalence
target-denominator timeAtRisk offsets to native, independently anchored
`omop_window()` bounds and explicit censoring controls. These functions
exchange definitions. `omop_time_at_risk_options()` supplies the options
of an ordinary private `omop_output(format = "survival", ...)`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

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

</div>

</div>

<div class="section level2">

## Arguments

-   window:

    Native `omop_window()` with a finite start.

-   censor:

    Explicit survival censor sources. OHDSI imports never add death
    censoring. CohortMethod caps at observation end; IncidencePrevalence
    also caps at target cohort end.

-   min_days:

    Minimum inclusive risk duration. Zero reproduces CohortMethod's
    disabled duration filter, including empty windows.

-   max_days:

    Maximum inclusive risk duration, or `NULL` for no cap.

-   next_window:

    `"none"`, chronological `"entry"`, or `"start_offset"`, the
    CohortMethod 6.0.3 ordering by risk-start offset within person. Ties
    use the native roster order (cohort row ID).

-   observation_anchor:

    `"entry"` for native observed-block semantics, or `"index"` for the
    observation period containing the cohort index.

-   prior_outcome:

    Optional native `list(window = omop_window(), action = "exclude")`
    declaration.

-   x:

    Settings object/list, JSON string/file, native definition, or, for
    IncidencePrevalence, a two-element numeric vector or list of these
    vectors.

-   package:

    `"CohortMethod"` or `"IncidencePrevalence"`.

-   json:

    Return JSON instead of an R list/vector. JSON represents an
    unbounded IncidencePrevalence upper endpoint as `"Inf"`.

-   outcomes:

    Named list of native outcome events for survival output.

</div>

<div class="section level2">

## Value

An `omop_time_at_risk`, list of such objects, upstream settings, or
native survival options.

</div>

<div class="section level2">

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
expose time_at_risk (before outcome censoring) alongside follow_up_days
(through the first outcome). All rows remain server-private and existing
publication and aggregate gates apply. Export refuses native controls
that the selected upstream representation cannot express rather than
silently dropping them.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
tar <- omop_import_time_at_risk(list(riskWindowStart = 1,
  riskWindowEnd = 30, endAnchor = "cohort start"), "CohortMethod")
omop_export_time_at_risk(tar, "CohortMethod")
#> $removeSubjectsWithPriorOutcome
#> [1] TRUE
#>
#> $priorOutcomeLookback
#> [1] 99999
#>
#> $minDaysAtRisk
#> [1] 1
#>
#> $maxDaysAtRisk
#> [1] 99999
#>
#> $riskWindowStart
#> [1] 1
#>
#> $startAnchor
#> [1] "cohort start"
#>
#> $riskWindowEnd
#> [1] 30
#>
#> $endAnchor
#> [1] "cohort start"
#>
#> $censorAtNewRiskWindow
#> [1] FALSE
#>
omop_time_at_risk_options(tar,
  list(outcome = omop_event("condition_occurrence", 4329847)))
#> $outcomes
#> $outcomes$outcome
#> omop_event : condition_occurrence
#>   concepts: 4329847
#>
#>
#> $tar
#> omop_window: [index+1, index+30] days from index
#>
#> $censor
#> $censor[[1]]
#> [1] "observation_end"
#>
#>
#> $min_days_at_risk
#> [1] 1
#>
#> $next_risk_window
#> [1] "none"
#>
#> $observation_anchor
#> [1] "index"
#>
#> $day_count
#> [1] "inclusive"
#>
#> $format
#> [1] "survival"
#>
#> $event_order
#> [1] "first"
#>
#> $same_day_priority
#> [1] "event"
#>
#> $max_days_at_risk
#> [1] 100000
#>
#> $prior_outcome
#> $prior_outcome$action
#> [1] "exclude"
#>
#> $prior_outcome$window
#> omop_window: [index-99998, index+0] days from index
#>
#>
omop_import_time_at_risk(c(0, Inf), "IncidencePrevalence")
#> $window
#> omop_window: [0, Inf] days from index
#>
#> $censor
#> $censor[[1]]
#> [1] "observation_end"
#>
#> $censor[[2]]
#> [1] "index_end"
#>
#>
#> $min_days
#> [1] 1
#>
#> $max_days
#> NULL
#>
#> $next_window
#> [1] "none"
#>
#> $observation_anchor
#> [1] "index"
#>
#> $prior_outcome
#> NULL
#>
#> attr(,"class")
#> [1] "omop_time_at_risk" "list"
#> attr(,"upstream")
#> attr(,"upstream")$package
#> [1] "IncidencePrevalence"
#>
#> attr(,"upstream")$version
#> [1] "1.2.1"
#>
#> attr(,"upstream")$commit
#> [1] "1bbb79f5f1f61ed51da107e5edb061d0d852150f"
#>
```

</div>

</div>

</div>
