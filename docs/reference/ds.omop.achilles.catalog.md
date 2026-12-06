<div id="main" class="col-md-9" role="main">

# Get Achilles analysis catalog

<div class="ref-description section level2">

Returns the full catalog of available Achilles analyses from the server.
If the `achilles_analysis` table exists, its contents are returned
directly; otherwise, the server discovers available analyses by
inspecting distinct `analysis_id` values in the `achilles_results`
table. The pooled result is the catalog every server returned
identically; when the servers' catalogs differ, or a server is
unavailable, `$pooled` is `NULL` with `meta$pooling_reason`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.achilles.catalog(
  symbol = "omop",
  conns = NULL,
  type = "both",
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

    Result view: `"both"` (default), `"split"`, or `"combine"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. Each `$per_site` entry and the pooled consensus are
data frames listing the available analysis IDs and their descriptions.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
catalog <- ds.omop.achilles.catalog()
head(catalog$pooled)
} # }
```

</div>

</div>

</div>
