<div id="main" class="col-md-9" role="main">

# Keep a subset of columns of a server-side omop.table data frame

<div class="ref-description section level2">

Projects a server-side, token-keyed data frame to `cols`. The person
token column is always retained server-side so the result stays a valid,
joinable `omop.table`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.select(
  x = NULL,
  cols,
  newobj = NULL,
  symbol = "omop",
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Character; name of the server-side `omop.table` symbol. If `NULL`
    (the default), the session's most recently produced output symbol is
    used.

-   cols:

    Character vector; the columns to keep.

-   newobj:

    Character; name of the server-side symbol to create. If `NULL`
    (default), a unique name is generated.

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

Invisibly, the name of the created server-side symbol (`newobj`).

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.filter`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
slim <- ds.omop.select("features", cols = c("age", "sex"))
} # }
```

</div>

</div>

</div>
