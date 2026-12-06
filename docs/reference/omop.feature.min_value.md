<div id="main" class="col-md-9" role="main">

# Create a minimum value feature specification

<div class="ref-description section level2">

Produces a feature spec that computes the minimum of a numeric column
across all records matching the concept set for each person. Useful for
identifying the lowest recorded value (e.g. nadir hemoglobin, minimum
blood pressure).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.min_value(
  concept_set,
  value_column = "value_as_number",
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

-   value_column:

    Character; name of the numeric column from which to find the minimum
    (default `"value_as_number"`).

-   name:

    Character; optional custom name for the feature column. If `NULL`,
    auto-generated from the concept and table context.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "min_value"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.max_value`,
`omop.feature.mean_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.min_value(c(3000963),
  value_column = "value_as_number")
plan <- ds.omop.plan.features(plan, "labs",
  "measurement", specs = list(min_hemoglobin = spec))
} # }
```

</div>

</div>

</div>
