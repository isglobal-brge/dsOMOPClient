<div id="main" class="col-md-9" role="main">

# Create a duration sum feature specification

<div class="ref-description section level2">

Sums `end_date - start_date` (in days) for each person across all
records in tables that have start/end date columns.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.duration_sum(concept_set, name = NULL)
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

An `omop_feature_spec` with `type = "duration_sum"`.

</div>

</div>
