<div id="main" class="col-md-9" role="main">

# Release counts under the DataSHIELD small-cell rule

<div class="ref-description section level2">

Release counts under the DataSHIELD small-cell rule

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.cohort.list(
  symbol = "omop",
  conns = NULL,
  type = "split",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"split"` (default) or `"both"`. Cohort catalogs are
    site-specific: `"both"` returns `pooled = NULL` with
    `meta$pooling_reason`, and `"combine"` stops before contacting the
    servers.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. `$per_site` is the named list (one entry per server)
of data frames with cohort metadata returned by earlier versions, and
`res$<server>` or `res[["<server>"]]` still reaches one server's frame.
Each row is a cohort at or above the server's support thresholds; its
reported size is exact. Sub-threshold cohorts are intentionally absent;
a server with no cohort above the threshold returns an empty data frame.

</div>

<div class="section level2">

## Disclosure control

Each cohort is a separate stratum. Its exact distinct-subject count is
released only when it reaches both `nfilter.subset` and `nfilter.tab`.
Smaller cohorts are absent from discovery. The listing contains only the
cohort identifier, capped name and supported size.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
cohorts <- ds.omop.cohort.list()
cohorts[["server_a"]]
} # }
```

</div>

</div>

</div>
