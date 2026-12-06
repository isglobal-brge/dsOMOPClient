<div id="main" class="col-md-9" role="main">

# Reduce explicitly transformed event category identities

<div class="ref-description section level2">

Reduce explicitly transformed event category identities

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_category_reduce(
  variable,
  reducer,
  category_spec = NULL,
  broadcast = FALSE
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   variable:

    Typed event category or indicator projection.

-   reducer:

    Existing typed selector, mode, count, distinct or flag reducer.

-   category_spec:

    Optional final presentation (after reduction).

-   broadcast:

    Explicit scalar broadcast.

</div>

<div class="section level2">

## Value

A scalar variable declaration (or the reducer's nth-value columns).

</div>

</div>
