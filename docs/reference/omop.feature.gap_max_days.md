<div id="main" class="col-md-9" role="main">

# Create a maximum gap (days) feature specification

<div class="ref-description section level2">

Computes the maximum number of days between consecutive events per
person. Returns NA for persons with only one event.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.gap_max_days(concept_set, name = NULL)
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

An `omop_feature_spec` with `type = "gap_max_days"`.

</div>

</div>
