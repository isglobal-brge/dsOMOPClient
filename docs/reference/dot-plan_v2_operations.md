<div id="main" class="col-md-9" role="main">

# Language operations a v2 plan needs from a server

<div class="ref-description section level2">

The same inventory the server computes (`.irOperations()`), over the
normal form of the plan, so the client sends a v2 plan exactly when
every server advertises what it needs (design section 4.4).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_v2_operations(plan)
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

A sorted character vector of operation names and, as attribute
`"reducers"`, the reducer functions used.

</div>

</div>
