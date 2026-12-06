<div id="main" class="col-md-9" role="main">

# Pool variance using Cochrane formula

<div class="ref-description section level2">

Pool variance using Cochrane formula

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pool_variance(
  per_site_var,
  per_site_means,
  per_site_counts,
  policy = "strict"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site_var:

    Named numeric vector of variances

-   per_site_means:

    Named numeric vector of means

-   per_site_counts:

    Named numeric vector of counts

-   policy:

    Character; pooling policy

</div>

<div class="section level2">

## Value

List with $result and $warnings

</div>

</div>
