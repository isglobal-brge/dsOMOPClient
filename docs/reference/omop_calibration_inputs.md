<div id="main" class="col-md-9" role="main">

# Select calibration inputs from existing effect estimates

<div class="ref-description section level2">

This is client-side post-processing of supplied data. Stored model
tables remain closed on the server.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_calibration_inputs(result, controls)
```

</div>

</div>

<div class="section level2">

## Arguments

-   result:

    A dsomop_result containing previously released or analyst-supplied
    effect estimates with complete study identities.

-   controls:

    Declared negative controls.

</div>

<div class="section level2">

## Value

Named per-site data frames preserving database and study identities,
with true_log_rr = 0. Unavailable estimates stay NA.

</div>

</div>
