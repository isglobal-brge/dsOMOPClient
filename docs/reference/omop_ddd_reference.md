<div id="main" class="col-md-9" role="main">

# Supply a licensed defined daily dose reference

<div class="ref-description section level2">

Creates a reference with exactly four columns: integer OMOP
`ingredient_concept_id`, integer `route_concept_id`, positive numeric
`ddd`, and `unit` (mg, g, ug, mL, L, IU, mmol or mol). One row per
ingredient/route pair is required. Route 0 matches only an unknown
route; it is not a wildcard. Select the intended ATC indication and
reference year before constructing this table. Keep that provenance in
the study protocol.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_ddd_reference(ingredient_concept_id, route_concept_id, ddd, unit)
```

</div>

</div>

<div class="section level2">

## Arguments

-   ingredient_concept_id, route_concept_id:

    Integer concept identifiers.

-   ddd:

    Positive reference daily amounts.

-   unit:

    Units of the reference amounts.

</div>

<div class="section level2">

## Value

A data frame of reference data, not patient data.

</div>

<div class="section level2">

## Details

No WHO ATC/DDD values are shipped. The index restricts commercial
copying and redistribution and modification. Supply a reference you are
entitled to use, either as an analyst or through your data manager. A
CSV with these column names can be read with `read.csv()` and passed
directly to `ds.omop.dose(ddd_reference = ...)`. Missing
ingredient/route matches produce missing DDD values, never zero or an
inferred reference.

</div>

<div class="section level2">

## References

<https://atcddd.fhi.no/copyright_disclaimer/416.html>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
# Invented reference values, not WHO DDD values.
reference <- omop_ddd_reference(900001L, 900002L, 0.75, "g")
reference$ddd
#> [1] 0.75
```

</div>

</div>

</div>
