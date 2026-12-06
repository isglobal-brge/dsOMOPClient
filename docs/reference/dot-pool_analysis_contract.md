<div id="main" class="col-md-9" role="main">

# Pool an analysis-catalog result using only its server-owned contract

<div class="ref-description section level2">

Pool an analysis-catalog result using only its server-owned contract

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pool_analysis_contract(
  per_site,
  contract,
  policy = c("strict", "pooled_only_ok"),
  harmonization = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site:

    Named per-server data frames.

-   contract:

    Valid pooling contract from analysis metadata.

-   policy:

    Suppression policy: `"strict"` or `"pooled_only_ok"`.

-   harmonization:

    Optional negotiated federation contract.

</div>

<div class="section level2">

## Value

List with `result`, `warnings`, and `harmonization`.

</div>

</div>
