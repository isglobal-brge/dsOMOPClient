<div id="main" class="col-md-9" role="main">

# Release counts under the DataSHIELD small-cell rule

<div class="ref-description section level2">

Release counts under the DataSHIELD small-cell rule

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.preview(
  plan,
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

-   plan:

    An `omop_plan` object.

-   symbol:

    Character; name of the OMOP session symbol on the server (default
    `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"split"` (default) or `"both"`. Previews are per
    server: `"both"` returns `pooled = NULL` with `meta$pooling_reason`,
    and `"combine"` stops before contacting the servers. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` whose `$per_site` is the named list (one element per
server) returned by earlier versions; `res$<server>` still reaches one
server's payload. Each server's result holds `$validation` (see
`ds.omop.plan.validate`), a per-output list with `columns`,
`missing_columns`, `n_persons` (released when available),
`n_persons_available`, `n_persons_unavailable_reason`,
`n_persons_released`, `disclosive`, and `representation`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.validate`, `ds.omop.plan.execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
preview <- ds.omop.plan.preview(my_plan)
# Resolvable columns for the "baseline" output on one server
preview$server1$outputs$baseline$columns
# Disclosure-released count, or NA plus a reason for scoped outputs
preview$server1$outputs$baseline$n_persons
preview$server1$outputs$baseline$n_persons_available
preview$server1$outputs$baseline$n_persons_unavailable_reason
} # }
```

</div>

</div>

</div>
