<div id="main" class="col-md-9" role="main">

# Restore atomic vectors and integer types in a parsed plan

<div class="ref-description section level2">

`jsonlite::fromJSON(simplifyVector = FALSE)` (and `yaml.load`) turn
atomic vectors into unnamed lists of scalars and read every number as a
double. This walks the parsed structure, collapses unnamed all-scalar
lists back to atomic vectors, and coerces the known integer fields
(`.plan_int_fields`) to integer, so the reconstructed plan re-encodes to
byte-identical transport JSON. Mirrors `.recipe_restore_params`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_restore(x, key = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A parsed plan substructure.

-   key:

    Character; the name this node was stored under (drives integer
    coercion). `NULL` at the top level.

</div>

<div class="section level2">

## Value

The normalized substructure.

</div>

</div>
