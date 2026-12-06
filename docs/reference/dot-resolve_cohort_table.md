<div id="main" class="col-md-9" role="main">

# Resolve a cohort reference to its server-side table name

<div class="ref-description section level2">

Maps the various forms a caller may supply for a cohort – a
`dsomop_cohort_handle` (as returned by `ds.omop.cohort.create` or
`ds.omop.cohort.combine`), a cohort definition ID, or a server-side name
string – to the deterministic temp table name the server expects.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.resolve_cohort_table(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A `dsomop_cohort_handle`, a numeric cohort definition ID, or a
    character table/symbol name.

</div>

<div class="section level2">

## Value

Character; the server-side cohort table name.

</div>

</div>
