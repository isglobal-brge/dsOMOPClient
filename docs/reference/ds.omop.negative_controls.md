<div id="main" class="col-md-9" role="main">

# Compute negative-control estimates at each site

<div class="ref-description section level2">

Applies the native CohortMethod analysis and its dsBase disclosure
controls separately to each declared outcome. Each centre retains its
log estimate and standard error, or NA when its support checks withhold
the result. Use compatible released estimates from one centre and
analysis as inputs to EmpiricalCalibration on the client.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.negative_controls(
  controls,
  target_id,
  comparator_id,
  analysis_id = 1L,
  params = list(),
  symbol = "omop",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   controls:

    One or more omop_negative_control definitions.

-   target_id, comparator_id:

    Existing exposure cohort IDs.

-   analysis_id:

    Analyst-declared analysis identifier.

-   params:

    CohortMethod native parameters, including model and TAR settings.

-   symbol:

    Resource symbol.

-   datasources:

    DataSHIELD connections.

</div>

<div class="section level2">

## Value

dsomop_result with per-site calibration input frames and outcome
definitions in meta.

</div>

</div>
