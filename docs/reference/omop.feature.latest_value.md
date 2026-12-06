<div id="main" class="col-md-9" role="main">

# Create a most-recent-value feature specification

<div class="ref-description section level2">

Produces a feature spec that extracts the value from the most recent
(latest) record matching the concept set. Ordered by the table's date
column, the last record's `value_column` is returned. Commonly used for
lab measurements where the latest reading is clinically relevant (e.g.
most recent HbA1c).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.latest_value(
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

    Character; name of the column from which to extract the value
    (default `"value_as_number"`).

-   name:

    Character; optional custom name for the feature column. If `NULL`,
    auto-generated from the concept and table context.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "latest_value"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.first_value`,
`omop.feature.mean_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.latest_value(c(3004410),
  value_column = "value_as_number")
plan <- ds.omop.plan.features(plan, "labs",
  "measurement", specs = list(latest_glucose = spec))
} # }
```

</div>

</div>

</div>
