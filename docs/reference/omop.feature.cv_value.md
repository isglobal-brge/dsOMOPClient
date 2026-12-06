<div id="main" class="col-md-9" role="main">

# Create a coefficient of variation feature specification

<div class="ref-description section level2">

Produces a feature spec that computes `sd / mean * 100` per person.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.cv_value(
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

An `omop_feature_spec` with `type = "cv_value"`.

</div>

</div>
