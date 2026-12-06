<div id="main" class="col-md-9" role="main">

# Normalize imported filter params back to their constructed form

<div class="ref-description section level2">

JSON parsing (`simplifyVector = FALSE`) turns atomic vectors into
unnamed lists of scalars, and loses the integer/double distinction. This
restores atomic vectors and re-applies the canonical storage types used
by the `omop_filter_*` constructors so an export/import round-trip
compares `identical()`. Named lists (e.g. `window`, `value`) are kept
intact.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.recipe_restore_params(params)
```

</div>

</div>

<div class="section level2">

## Arguments

-   params:

    Named list of filter parameters.

</div>

<div class="section level2">

## Value

The normalized parameter list.

</div>

</div>
