<div id="main" class="col-md-9" role="main">

# Semantic digest of a v2 plan over its normal form

<div class="ref-description section level2">

normaliser (R/plan_normalize_v2.R), i.e. SHA-256 of the RFC 8785
serialisation of the normalised plan without its advisory fields.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_v2_digest(plan)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    A v2 plan.

</div>

<div class="section level2">

## Value

A list with `payload` and `sha256`.

</div>

</div>
