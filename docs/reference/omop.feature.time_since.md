<div id="main" class="col-md-9" role="main">

# Create a time-since-event feature specification

<div class="ref-description section level2">

Produces a feature spec that computes the elapsed time between the most
recent matching event and a reference date. The result is expressed in
the specified `unit` (days or months). Useful for calculating recency of
diagnoses, procedures, or measurements.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.time_since(
  concept_set,
  reference_date = NULL,
  unit = "day",
  name = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs, or an `omop_concept_set` object
    defining the concepts to match.

-   reference_date:

    Character/Date; fixed ISO 8601 date used as the reference point. It
    is required: cohort-index recency is episode-specific and is not
    supported by the person-level feature reducer.

-   unit:

    Character; time unit for the result. One of `"day"` or `"month"`;
    months mean complete calendar months rather than fixed 30-day
    intervals.

-   name:

    Character; optional custom name for the feature column. If `NULL`,
    auto-generated from the concept and table context.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "time_since"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.boolean`, `omop.feature.count`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.time_since(c(201826),
  reference_date = "2024-01-01", unit = "day")
plan <- ds.omop.plan.features(plan, "recency",
  "condition_occurrence",
  specs = list(days_since_diabetes = spec))
} # }
```

</div>

</div>

</div>
