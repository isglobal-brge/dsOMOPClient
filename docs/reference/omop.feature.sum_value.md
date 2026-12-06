<div id="main" class="col-md-9" role="main">

# Create a sum value feature specification

<div class="ref-description section level2">

Produces a feature spec that sums a numeric column across all records
matching the concept set for each person. Useful for computing total
days supply, total quantity, etc.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.sum_value(concept_set, value_column = "days_supply", name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs, or an `omop_concept_set` object.

-   value_column:

    Character; name of the numeric column to sum (default
    `"days_supply"`).

-   name:

    Character; optional custom name for the feature column.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "sum_value"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.mean_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.sum_value(c(1124300),
  value_column = "days_supply")
} # }
```

</div>

</div>

</div>
