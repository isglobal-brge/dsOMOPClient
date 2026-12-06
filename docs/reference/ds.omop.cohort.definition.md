<div id="main" class="col-md-9" role="main">

# Refuse stored cohort definition text

<div class="ref-description section level2">

Stored definition text and SQL are closed. Use ds.omop.cohort.list() for
supported cohort IDs, names and counts, or supply analyst-authored
criteria.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.cohort.definition(
  id,
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   id:

    Cohort definition ID.

-   symbol:

    OMOP handle symbol.

-   conns, datasources:

    DataSHIELD connections.

</div>

<div class="section level2">

## Value

Always raises a clear refusal.

</div>

</div>
