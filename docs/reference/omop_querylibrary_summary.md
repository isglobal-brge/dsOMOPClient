<div id="main" class="col-md-9" role="main">

# Prepare a typed QueryLibrary summary specification

<div class="ref-description section level2">

Prepare a typed QueryLibrary summary specification

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_querylibrary_summary(
  upstream_id,
  variable = NULL,
  levels = NULL,
  breaks = NULL,
  lower = NULL,
  upper = NULL,
  positive = NULL,
  order_by = NULL,
  preparation = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   upstream_id:

    Pinned QueryLibrary question ID.

-   variable, levels, breaks, lower, upper, positive, order_by:

    Summary parameters.

-   preparation:

    Optional recipe or plan with one private output.

</div>

<div class="section level2">

## Value

An omop_querylibrary_summary specification.

</div>

</div>
