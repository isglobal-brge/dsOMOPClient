<div id="main" class="col-md-9" role="main">

# Verify that generic raw-container AggregateMethods are unavailable

<div class="ref-description section level2">

A DataSHIELD aggregate method mapped directly to base `c` or `list` can
wrap a protected server object and return it without a reviewed
disclosure gate. Connection therefore fails before resource assignment
unless every server provides a verifiable aggregate-method inventory
free of both direct names and aliases to those functions.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.assert_safe_aggregate_methods(conns)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    Named DataSHIELD connections.

</div>

<div class="section level2">

## Value

The verified method inventory, invisibly.

</div>

</div>
