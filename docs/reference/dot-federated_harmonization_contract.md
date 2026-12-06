<div id="main" class="col-md-9" role="main">

# Release counts under the DataSHIELD small-cell rule

<div class="ref-description section level2">

Release counts under the DataSHIELD small-cell rule

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.federated_harmonization_contract(
  settings,
  expected_servers = names(settings),
  fail = TRUE
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   settings:

    Named list of per-server disclosure settings.

-   expected_servers:

    Character vector of servers that must be represented.

-   fail:

    Logical; stop when no common semantic/age contract exists.

</div>

<div class="section level2">

## Value

A named harmonisation-contract list.

</div>

</div>
