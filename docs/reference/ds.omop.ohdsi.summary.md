<div id="main" class="col-md-9" role="main">

# Get OHDSI tool summary

<div class="ref-description section level2">

Returns a summary of available result tables for a specific OHDSI tool.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.ohdsi.summary(
  tool_id,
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

-   tool_id:

    Character; which tool to summarize (e.g., `"cohort_diagnostics"`,
    `"cohort_incidence"`, `"characterization"`).

-   symbol:

    Character; the session symbol (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"split"` (default) or `"both"`. Tool summaries are
    site-specific: `"both"` returns `pooled = NULL` with
    `meta$pooling_reason`, and `"combine"` stops before contacting the
    servers. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` object (per-server view).

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
cd_summary <- ds.omop.ohdsi.summary("cohort_diagnostics")
cd_summary$per_site
} # }
```

</div>

</div>

</div>
