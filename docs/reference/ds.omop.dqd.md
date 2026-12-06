<div id="main" class="col-md-9" role="main">

# Run DataQualityDashboard checks and display the network view

<div class="ref-description section level2">

Uses pinned check definitions and thresholds. Each centre releases its
exact two-cell result under nfilter.tab. Suppressed checks have no
counts, percentage or decision. The network view lists centres in each
state and labels the pooled violation share as partial when any centre
did not release the check. Pooling uses only the released counts.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.dqd(
  check_id = "all",
  table = "all",
  check = "all",
  symbol = "omop",
  conns = NULL,
  type = "both"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   check_id:

    One pinned DQD ID, or `"all"`.

-   table:

    One lower-case CDM table, or `"all"`.

-   check:

    One DQD check name, or `"all"`.

-   symbol:

    CDM handle symbol.

-   conns:

    DataSHIELD connections.

-   type:

    Result view: `"both"`, `"split"`, or `"combine"`.

</div>

<div class="section level2">

## Value

A `dsomop_result` with per-site checks and a network view.

</div>

</div>
