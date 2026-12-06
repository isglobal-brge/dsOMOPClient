<div id="main" class="col-md-9" role="main">

# Operations a v2 plan needs that each server lacks

<div class="ref-description section level2">

Operations a v2 plan needs that each server lacks

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.v2_support_gaps(plan, session, servers, extra = character(0))
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    A v2 plan.

-   session:

    The OMOP session.

-   servers:

    Server names.

-   extra:

    Additional operations required for execution.

</div>

<div class="section level2">

## Value

Named list: per server, the missing operations (empty when ok).

</div>

</div>
