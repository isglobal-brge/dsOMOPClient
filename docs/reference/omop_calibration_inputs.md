# Select calibration inputs from released physical CohortMethod results

Select calibration inputs from released physical CohortMethod results

## Usage

``` r
omop_calibration_inputs(result, controls)
```

## Arguments

  - result:
    
    A dsomop\_result returned by ds.omop.ohdsi.results("cm\_result").

  - controls:
    
    Declared negative controls.

## Value

Named per-site data frames preserving database and study identities,
with true\_log\_rr = 0. Unavailable estimates stay NA.
