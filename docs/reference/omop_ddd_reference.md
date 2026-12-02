# Supply a licensed defined daily dose reference

Creates a reference with exactly four columns: integer OMOP
`ingredient_concept_id`, integer `route_concept_id`, positive numeric
`ddd`, and `unit` (mg, g, ug, mL, L, IU, mmol or mol). One row per
ingredient/route pair is required. Route 0 matches only an unknown
route; it is not a wildcard. Select the intended ATC indication and
reference year before constructing this table. Keep that provenance in
the study protocol.

## Usage

``` r
omop_ddd_reference(ingredient_concept_id, route_concept_id, ddd, unit)
```

## Arguments

  - ingredient\_concept\_id, route\_concept\_id:
    
    Integer concept identifiers.

  - ddd:
    
    Positive reference daily amounts.

  - unit:
    
    Units of the reference amounts.

## Value

A data frame of reference data, not patient data.

## Details

No WHO ATC/DDD values are shipped. The index restricts commercial
copying and redistribution and modification. Supply a reference you are
entitled to use, either as an analyst or through your data manager. A
CSV with these column names can be read with `read.csv()` and passed
directly to `ds.omop.dose(ddd_reference = ...)`. Missing
ingredient/route matches produce missing DDD values, never zero or an
inferred reference.

## References

<https://atcddd.fhi.no/copyright_disclaimer/416.html>

## Examples

``` r
# Invented reference values, not WHO DDD values.
reference <- omop_ddd_reference(900001L, 900002L, 0.75, "g")
reference$ddd
```
