<div id="main" class="col-md-9" role="main">

# Get record counts by time period

<div class="ref-description section level2">

Aggregates records in an OMOP CDM table by time period (year, quarter,
or month) and returns disclosure-safe counts. The date column is
auto-detected from the table schema if not specified. This is useful for
understanding temporal trends in data coverage and identifying gaps or
spikes in data collection.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.date.counts(
  table,
  date_col = NULL,
  granularity = "year",
  cohort_table = NULL,
  window = NULL,
  scope = c("per_site", "pooled"),
  pooling_policy = "strict",
  symbol = "omop",
  conns = NULL,
  execute = TRUE,
  type = "both",
  cohort = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   table:

    Character; the CDM table name (e.g., `"condition_occurrence"`,
    `"drug_exposure"`).

-   date_col:

    Character; the date column to aggregate by, or NULL for automatic
    detection based on the table's standard date column (default: NULL).

-   granularity:

    Character; the time granularity for aggregation: `"year"` (default),
    `"quarter"`, or `"month"`.

-   cohort_table:

    Character; name of a server-side cohort temp table for filtering, or
    NULL (default: NULL).

-   window:

    List with `start`/`end` date strings for temporal filtering, or NULL
    (default: NULL).

-   scope:

    Deprecated alias of `type` (`"per_site"` or `"pooled"`).

-   pooling_policy:

    Character; `"strict"` (default) or `"pooled_only_ok"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   symbol:

    Character; the session symbol (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   execute:

    Logical; if `FALSE`, return a dry-run result containing only the
    generated call code (default: `TRUE`).

-   type:

    Result view: `"both"` (default), `"split"`, or `"combine"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   cohort:

    Cohort reference (a `dsomop_cohort_handle`, a
    `cohort_definition_id`, or a server-side cohort table name), or
    NULL. Takes precedence over `cohort_table`.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. Each `$per_site` entry is a data frame with `period`,
`n_records` and `n_persons` (released; periods below the threshold are
left out). `$pooled` sums the counts per period; a period missing on a
server is not treated as zero. An optional count column unavailable on a
server is retained as `NA`; the released record counts can still be
summed.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
monthly <- ds.omop.date.counts("condition_occurrence",
                                granularity = "month",
                                scope = "pooled")
monthly$pooled
} # }
```

</div>

</div>

</div>
