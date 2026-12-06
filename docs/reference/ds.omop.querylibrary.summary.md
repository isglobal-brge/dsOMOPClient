<div id="main" class="col-md-9" role="main">

# Run a typed QueryLibrary summary

<div class="ref-description section level2">

Run a typed QueryLibrary summary

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.querylibrary.summary(
  x = NULL,
  redesign,
  datasources = NULL,
  type = "both",
  symbol = "omop"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Shared server table symbol; omitted when preparation is supplied.

-   redesign:

    Specification from omop_querylibrary_summary().

-   datasources:

    Named DataSHIELD connections.

-   type:

    Result view: both, split or combine.

-   symbol:

    OMOP connection symbol used for preparation.

</div>

<div class="section level2">

## Value

A dsomop_result.

</div>

</div>
