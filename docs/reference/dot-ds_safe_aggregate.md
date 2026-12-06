<div id="main" class="col-md-9" role="main">

# Resilient datashield.aggregate that tolerates per-server failures

<div class="ref-description section level2">

Calls each server individually and returns partial results when some
servers fail (e.g., table not present on one server). Failed servers —
including a missing or NULL DSI response — are omitted from the result
and their errors are attached as an attribute. A server reporting that
the OHDSI community tools are disabled stops the operation with that
reason.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ds_safe_aggregate(conns, expr)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    DSI connections object.

-   expr:

    The call expression to evaluate.

</div>

<div class="section level2">

## Value

Named list of results (only successful servers).

</div>

</div>
