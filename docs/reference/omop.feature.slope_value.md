<div id="main" class="col-md-9" role="main">

# Create a slope (linear trend) feature specification

<div class="ref-description section level2">

Produces a feature spec that fits a linear model of value over time per
person and extracts the slope coefficient. Requires at least 2 data
points.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.slope_value(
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

    Numeric vector of concept IDs.

-   value_column:

    Character; numeric column (default `"value_as_number"`).

-   name:

    Character; optional custom column name.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` with `type = "slope_value"`.

</div>

</div>
