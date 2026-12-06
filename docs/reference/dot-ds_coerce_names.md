<div id="main" class="col-md-9" role="main">

# Recursively coerce named atomic vectors to lists

<div class="ref-description section level2">

`jsonlite::toJSON` drops the names of a named atomic vector (it emits a
bare array), but keeps the names of a list (as object keys). Walking the
structure and converting every named atomic vector to a list makes names
survive the JSON round-trip at any nesting depth. Unnamed atomic vectors
are left untouched so they stay JSON arrays, and data frames are left to
`toJSON`'s native row-wise encoding.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ds_coerce_names(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    An R object (list, vector, or scalar).

</div>

<div class="section level2">

## Value

`x` with every named atomic vector turned into a named list.

</div>

</div>
