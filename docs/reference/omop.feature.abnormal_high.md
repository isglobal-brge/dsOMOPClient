<div id="main" class="col-md-9" role="main">

# Create an abnormal-high count feature specification

<div class="ref-description section level2">

Counts records where `value_as_number > range_high` per person.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.abnormal_high(concept_set, name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs.

-   name:

    Character; optional custom column name.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` with `type = "abnormal_high"`.

</div>

</div>
