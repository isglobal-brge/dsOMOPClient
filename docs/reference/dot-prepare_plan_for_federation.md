<div id="main" class="col-md-9" role="main">

# Prepare a plan for the exact federation used by an operation

<div class="ref-description section level2">

Multi-server validate, preview and execute all use the same strict
schema and semantic binding. A newly harmonized contract is checked
structurally and against the plan signature; a pre-existing contract is
fully re-introspected.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.prepare_plan_for_federation(plan, symbol, conns)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan`.

-   symbol:

    Client OMOP session name.

-   conns:

    DSI connections.

</div>

<div class="section level2">

## Value

The prepared plan.

</div>

</div>
