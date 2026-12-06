<div id="main" class="col-md-9" role="main">

# Which execution protocol the participating sites support

<div class="ref-description section level2">

Which execution protocol the participating sites support

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_protocol_route(
  conns,
  server_method = "omopPlanExecuteDS",
  harmonizes = FALSE
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    DSI connections of the execution.

-   server_method:

    The assign method the execution calls (`omopPlanExecuteDS`).

-   harmonizes:

    Whether the execution harmonises concept factors afterwards
    (`omopFactorLevelsDS`, `omopAsFactorColumnsDS`).

</div>

<div class="section level2">

## Value

`list(protocol, old, missing)`: `protocol` is TRUE when every site
publishes the publication protocol; `old` names the sites that do not
and `missing` their missing protocol methods. A site whose profile
cannot be listed, or that lacks a method the call needs on any route,
stops the execution before anything is assigned.

</div>

</div>
