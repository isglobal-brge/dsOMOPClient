<div id="main" class="col-md-9" role="main">

# List discovered OHDSI result tables

<div class="ref-description section level2">

Returns a catalog of all OHDSI result tables found across connected
servers, including tool identification and reviewed schema metadata.
Physical row counts and closed tables are not released.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.ohdsi.tables(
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

    Character; the session symbol (default: `"omop"`).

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

A `dsomop_result`. `$pooled` stacks the servers' catalogs with a
`.server` column; it is `NULL` (with `meta$pooling_reason`) when a
server is unavailable. All released columns are retained, with typed
`NA` where a server's catalog omits a field.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
tables <- ds.omop.ohdsi.tables()
tables$pooled
} # }
```

</div>

</div>

</div>
