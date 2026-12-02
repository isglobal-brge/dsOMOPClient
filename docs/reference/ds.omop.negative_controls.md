# Compute protected negative-control estimates at each site

Uses the existing CohortMethod effect-estimate protection route
separately for each declared outcome. The result retains one log
estimate and standard error per site and outcome, including NA when
protection prevents estimation. It does not pool sites or fit a
calibration distribution. Pass finite rows from one site's analysis to
EmpiricalCalibration on the client. Protection changes the
estimand/uncertainty; calibration does not undo that change.

## Usage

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

## Arguments

  - controls:
    
    One or more omop\_negative\_control definitions.

  - target\_id, comparator\_id:
    
    Existing exposure cohort IDs.

  - analysis\_id:
    
    Analyst-declared analysis identifier.

  - params:
    
    CohortMethod native parameters, including model and TAR settings.

  - symbol:
    
    Resource symbol.

  - datasources:
    
    DataSHIELD connections.

## Value

dsomop\_result with per-site calibration input frames; protection labels
and outcome definitions are retained in meta.
