<div id="main" class="col-md-9" role="main">

# Dispatch pooling by result type

<div class="ref-description section level2">

Dispatch pooling by result type

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pool_result(
  per_site,
  result_type,
  policy = "strict",
  harmonization = NULL,
  options = list()
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site:

    Named list of per-server results

-   result_type:

    Character; one of the recognized result types

-   policy:

    Character; "strict" or "pooled_only_ok"

-   harmonization:

    Optional negotiated federation contract.

-   options:

    Named list of request options that shape the pooled view (`metric`
    and `top_n` for concept prevalence).

</div>

<div class="section level2">

## Value

List with $result and $warnings

</div>

</div>
